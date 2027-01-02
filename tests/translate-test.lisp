;;;; Unit tests for the translator (src/translate.lisp, src/rt.lisp): what the translated code computes, and that its
;;;; temporaries are bound wherever they are read (scope-temps).
;;;; sbcl --non-interactive --load scripts/load.lisp --load tests/translate-test.lisp
;;;; With UNKERNEL_WASM set, every function of the kernel is translated and checked too (not compiled).
(in-package :cl-linux)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (unless ok (incf *fails*))
  (format t "~&~:[FAIL~;ok  ~] ~a~%" ok name))

;;; Guest memory: 1 MiB
(use-new-state)
(setf cl-linux.kernel::**mem** (sb-posix:mmap nil (* 16 65536)
                                              (logior sb-posix:prot-read sb-posix:prot-write)
                                              (logior sb-posix:map-private sb-posix:map-anon) -1 0)
      cl-linux.kernel::**mem-pages** 16)

(defun sleb (n)
  (loop for b = (ldb (byte 7 0) n) do (setf n (ash n -7))
        if (or (and (= n 0) (not (logbitp 6 b))) (and (= n -1) (logbitp 6 b))) collect b and do (loop-finish)
        else collect (logior b #x80)))

(defun wasm (body &key (locals 4) (results '(#x7e)))
  "A module that imports a 32-bit memory and has the function 0, (i64 i64 i64 i64) -> i64, with `locals' more i64
   locals and then two f64, and the function 1, (i64) -> (i64 i64), to call. Its type 2 is (i64 i64) -> i64."
  (flet ((section (id bytes) `(,id ,@(uleb (length bytes)) ,@bytes)))
    (let ((code `(2 ,locals #x7e 2 #x7c ,@body #x0b))
          (code1 '(0 #x20 0 #x20 0 #x0b)))
      (coerce `(0 #x61 #x73 #x6d 1 0 0 0
                ,@(section 1 `(3 #x60 4 #x7e #x7e #x7e #x7e ,(length results) ,@results #x60 1 #x7e 2 #x7e #x7e #x60 2 #x7e #x7e 1 #x7e))
                ,@(section 2 '(1 3 #x65 #x6e #x76 6 #x6d #x65 #x6d #x6f #x72 #x79 2 0 1))
                ,@(section 3 '(2 0 1))
                ,@(section 6 '(2 #x7e 1 #x42 0 #x0b #x7f 1 #x41 0 #x0b)) ; the globals 0 (i64) and 1 (i32)
                ,@(section 10 `(2 ,@(uleb (length code)) ,@code ,@(uleb (length code1)) ,@code1)))
              '(vector (unsigned-byte 8))))))

(defun form-of (body)
  (let ((m (read-module-octets (wasm body)))) (translate-function m (aref (module-funcs m) 0))))
(defun as-lambda (defun) `(lambda ,@(cddr defun)))
(defun compiled (body)
  (let ((*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning)) (compile nil (as-lambda (form-of body))))))
(defun run (body &optional (a 0) (b 0) (c 0) (d 0)) (funcall (compiled body) a b c d))
(defun s64 (x) (sb-c::mask-signed-field 64 (ldb (byte 64 0) x)))

(defun variable-name-p (x)
  (and (symbolp x) (eq (symbol-package x) (find-package :cl-linux.kernel))
       (let ((n (symbol-name x))) (and (> (length n) 1) (find (char n 0) "TPRV") (every #'digit-char-p (subseq n 1))))))
(defun unbound (form)
  "The translator's variables read or set in the defun form where nothing binds them. (A compile does not fail for
   one: it only warns.)"
  (let ((env (make-hash-table :test 'eq)) (found '()))
    (labels ((with (vars thunk)
               (dolist (v vars) (incf (gethash v env 0)))
               (funcall thunk)
               (dolist (v vars) (decf (gethash v env))))
             (walk (x)
               (cond ((consp x)
                      (case (first x)
                        (let (dolist (b (second x)) (walk (second b)))
                          (with (mapcar #'first (second x)) (lambda () (mapc #'walk (cddr x)))))
                        (t (loop for y = x then (cdr y) while (consp y) do (walk (car y))))))
                     ((and x (variable-name-p x) (zerop (gethash x env 0))) (pushnew x found)))))
      (with (third form) (lambda () (mapc #'walk (cdddr form)))))
    found))
(defun unscoped (x)
  "The form (or list of statements) x with each let of scope-temps turned back into the setq it was."
  (flet ((scope-let-p (s)                 ; one binding, of a T, to its value: (let ((T1 val)) (declare ...) ...)
           (and (consp s) (eq (first s) 'let) (= (length (second s)) 1)
                (equal (assoc 'ignorable (cdr (third s))) `(ignorable ,(first (first (second s))))))))
    (cond ((atom x) x)
          ((scope-let-p (first x)) (append (unscoped `((setq ,@(first (second (first x)))))) (unscoped (cdddr (first x)))))
          (t (cons (unscoped (first x)) (unscoped (rest x)))))))
(defun same-statements-p (m f)
  "Whether binding function f's temporaries where they are set left its statements, and their order, as they were."
  (flet ((body (form) (labels ((find-fn (x) (when (consp x)
                                             (if (and (eq (first x) 'block) (eq (second x) (wk-sym "FN"))) x
                                                 (loop for y = x then (cdr y) while (consp y) thereis (find-fn (car y)))))))
                        (find-fn form))))
    (equal (body (let ((*scope-depth* 0)) (translate-function m f)))
           (unscoped (body (translate-function m f))))))
(defun head-temporaries (form)
  "The temporaries (T) that are not bound to the value they are set to."
  (let ((n 0))
    (labels ((walk (x) (when (consp x)
                         (when (and (eq (first x) 'setq) (char= (char (symbol-name (second x)) 0) #\T)) (incf n))
                         (loop for y = x then (cdr y) while (consp y) do (walk (car y))))))
      (walk form))
    n))

;;; ---- Arithmetic at the edges of 64 bits ----
(let ((values (list 0 1 -1 2 63 64 (1- (expt 2 63)) (- (expt 2 63)) (expt 2 32) #x123456789abcdef -987654321987)))
  (loop for (name op f) in `(("add" #x7c ,#'+) ("sub" #x7d ,#'-) ("mul" #x7e ,#'*)
                             ("shl" #x86 ,(lambda (a b) (ash a (logand b 63)))))
        do (let ((fn (compiled `(#x20 0 #x20 1 ,op))))
             (check (format nil "i64.~a wraps as wasm's" name)
                    (loop for a in values always (loop for b in values
                                                       always (= (funcall fn a b 0 0) (s64 (funcall f a b)))))))
           ;; and with a constant operand
           (check (format nil "i64.~a by a constant" name)
                  (loop for b in values
                        for fn = (compiled `(#x20 0 #x42 ,@(sleb b) ,op))
                        always (loop for a in values always (= (funcall fn a 0 0 0) (s64 (funcall f a b))))))))

;;; ---- Addresses: only the low 32 bits count, unsigned ----
(setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 4104) 4242)
(check "an address cut from an i64 with higher bits set" (= 4242 (run '(#x20 0 #xa7 #x29 3 8) (+ 4096 (ash 5 32)))))
(check "an address computed as an i32 that wraps"        ; (wrap(a) + wrap(b)) as i32, a + b = 4096 mod 2^32
       (= 4242 (run '(#x20 0 #xa7 #x20 1 #xa7 #x6a #x29 3 8) (+ 4096 (expt 2 31)) (expt 2 31))))
(check "an i32 widened without its sign"
       (= #xfffffffe (run '(#x20 0 #xa7 #x20 1 #xa7 #x6a #xad) -3 1)))
(check "an i32 difference that borrows, widened without its sign"
       (= #xffffffff (run '(#x20 0 #xa7 #x20 1 #xa7 #x6b #xad) 1 2)))
(check "an i32 product widened without its sign"
       (= (ldb (byte 32 0) (* #x7fffffff #x7ffffff1)) (run '(#x20 0 #xa7 #x20 1 #xa7 #x6c #xad) #x7fffffff #x7ffffff1)))

;;; ---- Temporaries and control flow ----
;;; Loads always go to a temporary.
(defparameter *load* '(#xa7 #x29 3 0))
(loop for i below 8 do (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** (* 8 i)) (* 11 (1+ i))))
;;; The sum goes through a local: what the function returns is read outside the run, and stays outside (below).
(let ((form (form-of `(#x20 0 ,@*load* #x20 1 ,@*load* #x7c #x21 4 #x20 4))))
  (check "straight code binds its temporaries where they are set" (zerop (head-temporaries form))))
(check "a temporary read past a block that ends before it"
       (= 33 (run `(#x20 0 ,@*load* #x02 #x40 #x20 1 #x50 #x0d 0 #x0b #x20 1 ,@*load* #x7c) 0 8)))
(check "a block's result, from a br and from its end"
       (let ((f (compiled `(#x02 #x7e #x20 0 ,@*load* #x20 1 #x50 #x0d 0 #x1a #x20 1 ,@*load* #x0b))))
         (and (= 11 (funcall f 0 0 0 0)) (= 22 (funcall f 0 8 0 0)))))
(check "both arms of an if"
       (let ((f (compiled `(#x20 0 #x50 #x04 #x7e #x20 1 ,@*load* #x05 #x20 2 ,@*load* #x0b))))
         (and (= 22 (funcall f 0 8 16 0)) (= 33 (funcall f 1 8 16 0)))))
(check "a loop that sums loads, with a value held across it"
       ;; hold = load(8); loop: v4 += load(v5); v5 += 8; br_if v5 < 64; hold + v4
       (= (+ 22 (* 11 36))
          (run `(#x42 8 ,@*load*
                 #x03 #x40
                 #x20 4 #x20 5 ,@*load* #x7c #x21 4
                 #x20 5 #x42 8 #x7c #x22 5 #x42 ,@(sleb 64) #x54 #x0d 0
                 #x0b #x20 4 #x7c))))
(check "a local set after it was pushed keeps the value pushed"
       (= 11 (run `(#x20 0 ,@*load* #x21 4 #x20 4 #x42 5 #x21 4))))
(let* ((k (find-package :cl-linux.kernel)) (t1 (intern "T1" k)) (t2 (intern "T2" k)) (t3 (intern "T3" k)) (v (intern "V9" k)))
  (flet ((left (body &optional ret (temps (list t1 t2 t3)))
           (mapcar #'car (nth-value 1 (scope-temps body ret (mapcar (lambda (x) (cons x :i64)) temps))))))
    (check "variables of a call with several results stay outside"
           (equal (list t1 t2) (left `((multiple-value-setq (,t1 ,t2) (f)) (setq ,v (+ ,t1 ,t2))) nil (list t1 t2))))
    (check "one set twice stays outside" (member t1 (left `((setq ,t1 1) (setq ,v ,t1) (setq ,t1 2) (setq ,v ,t1)))))
    (check "one set twice before it is read stays outside" (member t1 (left `((setq ,t1 1) (setq ,t1 2) (setq ,v ,t1)))))
    (check "one a psetq sets too stays outside"
           (member t1 (left `((setq ,t1 1) (when c (progn (psetq ,t1 2))) (setq ,v ,t1)))))
    (check "one a call with several results sets too stays outside"
           (member t1 (left `((setq ,t1 1) (multiple-value-setq (,t1 ,t2) (f)) (setq ,v ,t1)))))
    (check "one that a later if tests stays outside"
           (member t1 (left `((block b (setq ,t1 1)) (if (/= ,t1 0) (progn (f)) (progn))))))
    (check "one read after its block stays outside" (member t1 (left `((block b (setq ,t1 1)) (setq ,v ,t1)))))
    (check "one read past a tag stays outside" (member t1 (left `((tagbody (setq ,t1 1) l (setq ,v ,t1))))))
    (check "one read before it is set (a loop's last pass) stays outside"
           (member t1 (left `((tagbody l (setq ,v ,t1) (setq ,t1 1) (go l))))))
    (check "one the function returns stays outside" (member t1 (left `((setq ,t1 1)) `((values ,t1)))))
    (let ((*scope-depth* 2))
      (check "past the depth, temporaries stay outside"
             (equal (list t3) (left `((setq ,t1 1) (setq ,t2 ,t1) (setq ,t3 ,t2) (setq ,v ,t3))))))))

;;; ---- Random programs, against the same operations on Lisp's integers ----
(defun random-program (n)
  "n operations over the locals 0-7: the octets, and a function from the four arguments to the result."
  (let ((code '()) (steps '()) (depth 0))
    (flet ((op (octets step delta) (setf code (append (reverse octets) code)) (push step steps) (incf depth delta)))
      (loop repeat n
            do (let ((r (random 12)))
                 (cond ((or (< depth 2) (< r 3))
                        (if (zerop (random 3))
                            (let ((c (s64 (random (expt 2 64))))) (op `(#x42 ,@(sleb c)) (lambda (st l) (declare (ignore l)) (cons c st)) 1))
                            (let ((i (random 8))) (op `(#x20 ,i) (lambda (st l) (cons (aref l i) st)) 1))))
                       ((= r 3) (let ((i (random 8))) (op `(#x21 ,i) (lambda (st l) (setf (aref l i) (first st)) (rest st)) -1)))
                       ((= r 4) (op `(#x42 56 #x83 ,@*load*)     ; load(x & 56): below the 8 words stored
                                    (lambda (st l) (declare (ignore l)) (cons (* 11 (1+ (ash (logand (first st) 56) -3))) (rest st))) 0))
                       ((= r 5) (op '(#xa7 #xad) (lambda (st l) (declare (ignore l)) (cons (ldb (byte 32 0) (first st)) (rest st))) 0))
                       ((= r 6) (op '(#xa7 #xac) (lambda (st l) (declare (ignore l)) (cons (sb-c::mask-signed-field 32 (ldb (byte 32 0) (first st))) (rest st))) 0))
                       (t (destructuring-bind (o f) (nth (random 8) `((#x7c ,#'+) (#x7d ,#'-) (#x7e ,#'*) (#x83 ,#'logand) (#x84 ,#'logior)
                                                                      (#x85 ,#'logxor) (#x86 ,(lambda (a b) (ash a (logand b 63))))
                                                                      (#x87 ,(lambda (a b) (ash a (- (logand b 63)))))))
                            (op (list o) (lambda (st l) (declare (ignore l)) (cons (s64 (funcall f (second st) (first st))) (cddr st))) -1))))))
      (loop while (> depth 1) do (op '(#x85) (lambda (st l) (declare (ignore l)) (cons (logxor (first st) (second st)) (cddr st))) -1))
      (when (zerop depth) (op '(#x20 0) (lambda (st l) (cons (aref l 0) st)) 1)))
    (let ((steps (reverse steps)))
      (values (reverse code)
              (lambda (&rest args)
                (let ((l (make-array 8 :initial-element 0)) (st '()))
                  (replace l args)
                  (dolist (s steps (first st)) (setf st (funcall s st l)))))))))
(let ((*random-state* (sb-ext:seed-random-state 1)) (bad '()))
  (dotimes (i 200)
    (multiple-value-bind (code model) (random-program (+ 5 (random 60)))
      (let ((args (loop repeat 4 collect (s64 (random (expt 2 64))))) (form (form-of code)))
        (unless (and (null (unbound form)) (= (apply (compiled code) args) (apply model args))) (push i bad)))))
  (check (format nil "200 random programs compute what the model does~@[ (not: ~a)~]" bad) (null bad)))

;;; ---- Functions split into pieces ----
(defmacro with-splitting ((size &optional (min 1) (loop 0)) &body body)
  "Split every function translated in body, however small, into pieces of min to size conses, and loops of up to loop conses."
  `(let ((*split-bytes* 0) (*piece-size* ,size) (*piece-min* ,min) (*loop-size* ,loop)) ,@body))
(defun split-form (body &rest options)
  "The defun of a function of body, and the defuns of its pieces."
  (let ((m (read-module-octets (apply #'wasm body options))))
    (multiple-value-bind (form unsupported pieces) (translate-function m (aref (module-funcs m) 0))
      (declare (ignore unsupported))
      (values form pieces))))
(defun split-compiled (body &rest options)
  "The compiled function, its pieces defined; and how many they are."
  (multiple-value-bind (form pieces) (apply #'split-form body options)
    (let ((*error-output* (make-broadcast-stream)))
      (handler-bind ((warning #'muffle-warning))
        (dolist (p pieces) (setf (fdefinition (second p)) (compile nil (as-lambda p))))
        (values (compile nil (as-lambda form)) (length pieces))))))
(defun random-control (n)
  "The octets of a random program with blocks, ifs, loops, branches out of them (br, br_if, br_table; with a value
   too), returns and calls with two results, over the locals 0-5 (6 and 7 count the loops' passes) and the f64 8 and 9."
  (labels ((value () (if (zerop (random 3)) `(#x42 ,@(sleb (s64 (random (expt 2 64))))) `(#x20 ,(random 6))))
           (test () `(,@(value) #x42 ,(ash 1 (random 6)) #x83 #x50)) ; (x & bit) == 0
           (assign () `(,@(value) ,@(value) ,(nth (random 5) '(#x7c #x7d #x7e #x85 #x84)) #x21 ,(random 6)))
           (statements (n depth loops) (loop repeat n append (statement (floor n 2) depth loops)))
           ;; depth: the labels around that have no result; the function's own (one result) is left to return
           (statement (n depth loops)
             (let ((k (if (plusp n) (random 14) (random 3))))
               (cond ((<= k 3) (assign))
                     ((= k 4) `(#x02 #x40 ,@(statements n (1+ depth) loops) #x0b))
                     ((= k 5) `(,@(test) #x04 #x40 ,@(statements n (1+ depth) loops)
                                #x05 ,@(statements n (1+ depth) loops) #x0b))
                     ((and (= k 6) (< loops 2)) ; block { counter = 0; loop { if (++counter > 5) leave; ...; again } }
                      (let ((c (+ 6 loops)))
                        `(#x42 0 #x21 ,c #x02 #x40 #x03 #x40 #x20 ,c #x42 1 #x7c #x22 ,c #x42 5 #x55 #x0d 1
                          ,@(statements n (+ depth 2) (1+ loops)) #x0c 0 #x0b #x0b)))
                     ((and (= k 7) (plusp depth)) `(,@(test) #x0d ,(random depth)))
                     ((and (= k 8) (plusp depth)) ; in an if, so that what follows can be reached
                      `(,@(test) #x04 #x40 ,@(value) #x42 3 #x83 #xa7
                        #x0e 2 ,(random (1+ depth)) ,(random (1+ depth)) ,(random (1+ depth)) #x0b))
                     ((= k 9) `(,@(test) #x04 #x40 ,@(value) #x0f #x0b))
                     ((= k 10) `(#x02 #x7e ,@(value) ,@(test) #x0d 0 #x1a ,@(statements n 0 loops) ,@(value) #x0b
                                 #x21 ,(random 6)))
                     ((= k 11) `(,@(value) #x10 1 #x21 ,(random 6) #x21 ,(random 6)))
                     ((= k 12) (let ((v (+ 8 (random 2)))) `(,@(value) #xb9 #x20 ,(+ 8 (random 2)) #xa0 #x21 ,v)))
                     (t `(,@(test) #x04 #x7e ,@(value) #x05 ,@(value) #x0b #x21 ,(random 6)))))))
    ;; A branch to a loop's label starts another pass: each loop has its own counter, which bounds them. Not every
    ;; local is read at the end: one that only a piece uses is that piece's own.
    `(,@(statements n 0 0) #x20 ,(random 6) #x20 ,(random 6) #x85 #x20 ,(+ 8 (random 2)) #xbd #x7c)))
(setf (fdefinition (func-name 1)) (lambda (x) (values (s64 (+ x 1)) (s64 (* x 3)))))
(let ((*random-state* (sb-ext:seed-random-state 2)) (bad '()) (unbound '()) (pieces 0))
  (dotimes (i 300)
    (let ((body (random-control 8)))
      (with-splitting ((+ 20 (random 200)) (1+ (random 60)) (if (evenp i) 0 (random 1000)))
        (multiple-value-bind (form ps) (split-form body)
          (when (some #'unbound (cons form ps)) (push i unbound)))
        (multiple-value-bind (split n) (split-compiled body)
          (incf pieces n)
          (let ((whole (let ((*split-bytes* nil)) (compiled body))))
            (loop repeat 8
                  do (let ((args (loop repeat 4 collect (s64 (random (expt 2 64))))))
                       (unless (= (apply whole args) (apply split args)) (pushnew i bad)))))))))
  (check (format nil "300 random programs with branches compute the same split (into ~d pieces)~@[ (not: ~a)~]" pieces bad)
         (and (null bad) (> pieces 300)))
  (check (format nil "and bind what they read~@[ (not: ~a)~]" unbound) (null unbound)))
(loop for (what v start) in '(("a local" 5 0) ("a parameter" 0 1000))
      do (check (format nil "~a only a piece uses keeps its value from one pass of a loop to the next" what)
                ;; loop { v += 7; if (v4 == 3) return v; v4++; again }
                (let ((body `(#x03 #x40 #x20 ,v #x42 7 #x7c #x21 ,v #x20 4 #x42 3 #x51 #x04 #x40 #x20 ,v #x0f #x0b
                              #x20 4 #x42 1 #x7c #x21 4 #x0c 0 #x0b #x42 0)))
                  (loop for size from 5 to 100 by 5
                        always (with-splitting (size) (= (+ start 28) (funcall (split-compiled body) start 0 0 0)))))))
(let ((body `(#x03 #x40 #x20 0 #x42 7 #x7c #x21 0 #x20 4 #x42 3 #x51 #x04 #x40 #x20 0 #x0f #x0b #x20 4 #x42 1 #x7c #x21 4 #x0c 0 #x0b #x42 0)))
  (labels ((calls-p (x names) (if (consp x) (loop for y = x then (cdr y) while (consp y) thereis (calls-p (car y) names)) (member x names)))
           (looping-calls-p (x names) ; does a loop call one of names?
             (and (consp x) (or (and (loop-p x) (calls-p x names))
                                (loop for y = x then (cdr y) while (consp y) thereis (looping-calls-p (car y) names)))))
           (cut-p (loop-size)
             (with-splitting (20 1 loop-size)
               (multiple-value-bind (form pieces) (split-form body)
                 (and pieces (looping-calls-p (cons form pieces) (mapcar #'second pieces)))))))
    (let ((size (loop for n from 0 to 1000 while (cut-p n) finally (return n))))
      (check (format nil "a loop is cut when it is larger than *loop-size*, and otherwise a piece as a whole (~d conses)" size)
             (and (< 20 size 1000)
                  (with-splitting (20 1 size) (and (plusp (length (nth-value 1 (split-form body)))) (= 1028 (funcall (split-compiled body) 1000 0 0 0))))
                  (loop for n from size to (+ size 100) never (cut-p n)))))))
;; loop { if (++v6 > 20) return -1; loop { v4 += 7; if (v4 > 50) return v4; if (++v5 & 1) again }; again }
(let ((body `(#x03 #x40 #x20 6 #x42 1 #x7c #x22 6 #x42 20 #x55 #x04 #x40 #x42 ,@(sleb -1) #x0f #x0b
              #x03 #x40 #x20 4 #x42 7 #x7c #x22 4 #x42 50 #x55 #x04 #x40 #x20 4 #x0f #x0b
              #x20 5 #x42 1 #x7c #x22 5 #x42 1 #x83 #xa7 #x0d 0 #x0b
              #x0c 0 #x0b #x42 0)))
  (check "a local only a whole inner loop uses keeps its value from one pass of the outer loop to the next"
         (loop for l from 0 to 200 by 5
               always (with-splitting (20 1 l) (= 56 (funcall (split-compiled body) 0 0 0 0))))))
(check "a large statement without a loop is cut whatever *loop-size* is"
       (let ((body `(#x02 #x40 ,@(loop repeat 20 append '(#x20 0 #x20 1 #x7c #x21 0)) #x0b #x20 0)))
         (flet ((pieces (loop-size) (with-splitting (50 1 loop-size) (length (nth-value 1 (split-form body))))))
           (< 1 (pieces 0) (1+ (pieces 10000))))))
(check "a function without results, left from a piece"
       ;; if (v0 == 0) { mem[512] = 1; return }; mem[512] = 2
       (let ((body `(#x20 0 #x50 #x04 #x40 #x41 ,@(sleb 512) #x42 1 #x37 3 0 #x0f #x0b #x41 ,@(sleb 512) #x42 2 #x37 3 0)))
         (loop for size from 5 to 100 by 5
               always (with-splitting (size)
                        (multiple-value-bind (f n) (split-compiled body :results '())
                          (and (plusp n)
                               (loop for (arg want) in '((0 1) (5 2))
                                     always (progn (funcall f arg 0 0 0)
                                                   (= want (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 512))))))))))
(check "one no larger than *split-bytes* is not split" (null (nth-value 1 (split-form '(#x20 0)))))

;;; ---- The state (cl-linux.kernel::k) ----
(setf (cl-linux.kernel::kernel-globals) (let ((v (make-array 16 :element-type '(signed-byte 64)))) (dotimes (i 16 v) (setf (aref v i) (- (* i 1000))))))
(check "globals by a number that is computed" (loop for i below 16 always (= (cl-linux.kernel::global-at i) (- (* i 1000)))))
(check "global.get, global.set" (and (= (run '(#x20 0 #x24 0 #x20 1 #xa7 #x24 1 #x23 0 #x23 1 #xac #x7c) -5 (+ (expt 2 32) 7)) 2)
                                     (= (cl-linux.kernel::global-at 0) -5) (= (cl-linux.kernel::global-at 1) 7) (= (cl-linux.kernel::global-at 2) -2000)))
(check "there is no 17th" (null (ignore-errors (setf (cl-linux.kernel::global-at 16) 1) t)))
(let* ((here cl-linux.kernel::*k*)
       (there (cl-linux.kernel::make-k :base (sb-sys:sap-int (sb-posix:mmap nil 65536 (logior sb-posix:prot-read sb-posix:prot-write)
                                                                            (logior sb-posix:map-private sb-posix:map-anon) -1 0))
                                       :mem-pages 1 :max-pages 3))
       ;; [512] = the first argument, 8 octets at 600 = the second's low one, [700] = [512]; the global 0 = the third; the memory's size
       (f (compiled '(#x41 #x80 4 #x20 0 #x37 3 0 #x41 #xd8 4 #x20 1 #xa7 #x41 8 #xfc 11 0 #x41 #xbc 5 #x41 #x80 4 #x41 8 #xfc 10 0 0
                      #x20 2 #x24 0 #x20 3 #xa7 #x40 0 #x1a #x3f 0 #xac))))
  (flet ((seen () (list (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 512) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 600)
                        (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 700) (cl-linux.kernel::global-at 0))))
    (funcall f 11 1 12 0)
    (let ((ours (seen)))
      (check "a function runs on the state of its thread" (equal ours (list 11 #x0101010101010101 11 12)))
      (let ((cl-linux.kernel::*k* there))
        (check "on another one" (= (funcall f 21 2 22 1) 2))
        (check "it finds and changes that one's memory and globals" (equal (seen) (list 21 #x0202020202020202 21 22))))
      (check "and nothing of the first one's" (and (eq cl-linux.kernel::*k* here) (equal (seen) ours) (= 16 cl-linux.kernel::**mem-pages**)))
      (check "nor does another thread, which has the first one"
             (equal ours (let ((cl-linux.kernel::*k* there)) (sb-thread:join-thread (sb-thread:make-thread #'seen))))))))
(let ((there (cl-linux.kernel::make-k :table (vector (constantly 5)) :types (coerce '(7) '(vector (unsigned-byte 32))) :imports (vector (constantly 6)) :stop 7))
      ;; What a call by the table, a call of the host's and the check in a loop read
      (f (compile nil (as-lambda (function-form 'f '() '() '() '((list (funcall (the function (cl-linux.kernel::table-function 0 7)))
                                                                           (cl-linux.kernel::host-call 0) cl-linux.kernel::**stop**))
                                                '() (lambda (body) `(progn ,@body)))))))
  (check "the function table, the host's functions and the end are a state's own"
         (equal (let ((cl-linux.kernel::*k* there)) (funcall f)) '(5 6 7))))
;;; call_indirect
(let ((seen (make-hash-table)) (n 0))
  (labels ((walk (params left)
             (dolist (results '(nil (:i32) (:i64) (:f32) (:f64)))
               (incf n)
               (setf (gethash (type-number (make-functype :params params :results results)) seen) t))
             (when (plusp left) (dolist (vt '(:i32 :i64 :f32 :f64)) (walk (cons vt params) (1- left))))))
    (walk '() 5))
  (check "each function type has a number of its own, and none is 0" (and (= n (hash-table-count seen)) (not (gethash 0 seen)))))
(check "one with 14 parameters has a number" (typep (type-number (make-functype :params (loop repeat 14 collect :f64) :results '(:f64))) '(unsigned-byte 32)))
(check "a type that can have none is an error"
       (loop for (params results) in '(((:v128) ()) ((:funcref) ()) (() (:externref)) (() (:i32 :i32)) ((:i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64 :i64) ()))
             always (handler-case (progn (type-number (make-functype :params params :results results)) nil) (error () t))))
(let* ((type (type-number (make-functype :params '(:i64 :i64) :results '(:i64))))
       (add (lambda (a b) (+ a (* 10 b))))
       ;; The words after the three are as if they were slots too: what the check of the range alone keeps out
       (types (make-array 4 :element-type '(unsigned-byte 32) :initial-contents (list type 0 (1+ type) type)))
       (there (cl-linux.kernel::make-k :table (vector add (constantly -1) (constantly -2) add)))
       ;; f calls the function in the slot that its first argument names, with the next two
       (f (compiled '(#x20 1 #x20 2 #x20 0 #xa7 #x11 2 0))))
  (setf (cl-linux.kernel::k-types there) (sb-kernel:%shrink-vector types 3))
  (flet ((result (slot)
           (let ((cl-linux.kernel::*k* there))
             (handler-case (funcall f slot 2 3 4) (cl-linux.kernel::wasm-trap (e) (cl-linux.kernel::trap-what e))))))
    (check "call_indirect calls the function in the slot" (eql 32 (result 0)))
    (check "an empty slot is a trap" (equal "call_indirect to an empty table slot (1)" (result 1)))
    (check "a function of another type is" (eql 0 (search "call_indirect to a function of another type (slot 2" (princ-to-string (result 2)))))
    (check "the slot after the last is, whatever is there" (equal "call_indirect past the table (3)" (result 3)))
    (check "a negative index is one past the table" (equal "call_indirect past the table (4294967295)" (result -1)))
    (check "only its low 32 bits count" (eql 32 (result (expt 2 32))))))
(check "an offset of 32 bits is taken" (form-of '(#x41 0 #x29 3 #xff #xff #xff #xff #x0f)))
(check "one of more is an error, of a load and of a store"
       (loop for body in '((#x41 0 #x29 3 #x80 #x80 #x80 #x80 #x10) (#x41 0 #x20 0 #x37 3 #x80 #x80 #x80 #x80 #x10 #x20 0))
             always (handler-case (progn (form-of body) nil) (error (e) (search "more than 32 bits" (princ-to-string e))))))

;;; ---- Functions that the compiler put into others (outline) ----
(defun framed-parts (m f)
  "The parts of function f that could be functions of their own, by how LLVM lays them out: each makes room on the stack of the kernel's C
   code (global 0) and gives it back, what is between has no branch to the outside or from there, and hands on one local at most. Of
   each: its start and end in the module's octets, the locals it needs from before, those it leaves that are needed later, and whether
   the word before it puts 0 into the first of those."
  (let ((r (make-rd (func-octets m f) (func-body-start f))) (ops '()) (open '()) (ends (make-hash-table)) (elses (make-hash-table)))
    (loop while (< (rd-pos r) (func-body-end f)) for i from 0
          do (let* ((at (rd-pos r)) (op (rd-u8 r))
                    (arg (case op
                           ((2 3 4) (rd-sleb r 33) (push i open) nil)
                           (5 (setf (gethash (first open) elses) i) nil)
                           (#x0b (when open (setf (gethash (pop open) ends) i)) nil)
                           ((#x0c #x0d #x20 #x21 #x22 #x23 #x24) (rd-uleb r))
                           (#x0e (loop repeat (1+ (rd-uleb r)) collect (rd-uleb r)))
                           (#x41 (rd-sleb r 32))
                           (#x42 (rd-sleb r 64))
                           (t (skip-immediates nil r op) nil))))
               (push (list at op arg) ops)))
    (let* ((ops (coerce (nreverse (cons (list (func-body-end f) nil nil) ops)) 'simple-vector)) (n (1- (length ops)))
           (next (make-array n :initial-element '())) (live (make-array (1+ n) :initial-element 0)) (depths (make-array (1+ n) :initial-element 0)) (parts '()))
      (flet ((op (i) (second (svref ops i))) (arg (i) (third (svref ops i))) (at (i) (first (svref ops i))))
        (setf open '())
        (dotimes (i n)
          (flet ((target (d) (let ((b (nth d open))) (cond ((null b) n) ((= (op b) 3) b) (t (1+ (gethash b ends)))))))
            (setf (svref depths i) (length open)
                  (svref next i)
                  (case (op i)
                    ((2 3) (push i open) (list (1+ i)))
                    (4 (push i open) (list (1+ i) (1+ (or (gethash i elses) (gethash i ends)))))
                    (5 (list (gethash (first open) ends)))
                    (#x0b (pop open) (list (1+ i)))
                    (#x0c (list (target (arg i))))
                    (#x0d (list (1+ i) (target (arg i))))
                    (#x0e (remove-duplicates (mapcar #'target (arg i))))
                    (#x0f (list n))
                    (0 '())
                    (t (list (1+ i)))))))
        (loop for changed = nil
              do (loop for i from (1- n) downto 0
                       do (let ((v (reduce #'logior (svref next i) :key (lambda (s) (svref live s)) :initial-value 0)))
                            (case (op i) ((#x21 #x22) (setf v (logandc2 v (ash 1 (arg i))))) (#x20 (setf v (logior v (ash 1 (arg i))))))
                            (unless (= v (svref live i)) (setf (svref live i) v changed t))))
              while changed)
        (loop for i from 1 below (- n 8)
              ;; global.get 0; i64.const SIZE; i64.sub; local.tee FRAME; global.set 0
              when (and (eql (op i) #x23) (eql (arg i) 0) (eql (op (+ i 1)) #x42) (eql (op (+ i 2)) #x7d) (eql (op (+ i 3)) #x22) (eql (op (+ i 4)) #x24))
                do (let* ((size (arg (+ i 1))) (frame (arg (+ i 3)))
                          ;; local.get FRAME; i64.const SIZE; i64.add; global.set 0
                          (end (loop for j from (+ i 5) below (- n 3)
                                     when (and (eql (op j) #x20) (eql (arg j) frame) (eql (arg (+ j 1)) size) (eql (op (+ j 2)) #x7c) (eql (op (+ j 3)) #x24)
                                               (= (svref depths j) (svref depths i)))
                                       return (+ j 4))))
                     (when (and end (loop for k below n for in = (< (1- i) k end)
                                          always (every (lambda (s) (if in (<= i s end) (not (< i s end)))) (svref next k))))
                       (let ((set 0) (read 0))
                         (loop for k from i below end
                               do (case (op k) ((#x21 #x22) (setf set (logior set (ash 1 (arg k))))) (#x20 (setf read (logior read (ash 1 (arg k)))))))
                         (flet ((locals (bits) (loop for l below (integer-length bits) when (logbitp l bits) collect l)))
                           (let* ((out (locals (logand set (svref live end)))) (in (locals (logand read (svref live i)))))
                             (push (list (at i) (at end) in out
                                         (and (eql (op (- i 1)) #x21) (equal out (list (arg (- i 1)))) (eql (op (- i 2)) #x41) (eql (arg (- i 2)) 0)))
                                   parts))))))))
      (nreverse parts))))

;; The function 1 is (i64) -> (i64 i64). In the function 0: a part that needs the locals 1 and 2, in another order, and leaves 4
(let* ((before '(#x20 0 #x42 1 #x7c #x21 0 #x42 0 #x21 4))                     ; v0 += 1; v4 = 0
       (part '(#x23 0 #x42 16 #x7d #x22 5 #x24 0                                ; a frame
               #x02 #x40 #x20 2 #x50 #x0d 0 #x20 1 #x20 2 #x7d #x21 4 #x0b      ; unless v2 = 0: v4 = v1 - v2
               #x20 5 #x42 16 #x7c #x24 0))
       (after '(#x20 0 #x20 4 #x7c))                                            ; v0 + v4
       (octets (wasm (append before part after)))
       (m (read-module-octets octets)) (f (aref (module-funcs m) 0))
       (start (+ (func-body-start f) (length before))) (end (+ start (length part)))
       (found (framed-parts m f)) (type (func-type-of m 1)) (copy (copy-seq octets)))
  (check "a part with a frame of its own is found, and what goes in and out" (equal found `((,start ,end (1 2) (4) nil))))
  (flet ((run-all (m f) (let ((form (translate-function m f))) (handler-bind ((warning #'muffle-warning)) (compile nil (as-lambda form))))))
    (setf (cl-linux.kernel::global-at 0) 1000)
    (let* ((whole (run-all m f)) (arguments '((1 2 3 4) (5 7 0 9) (-1 -2 -3 -4))) (expected (mapcar (lambda (a) (apply whole a)) arguments))
           (i (outline m f start end '(2 1) 4)))
      (check "it is the function after the last" (and (= i 2) (= 3 (length (module-funcs m))) (equalp (func-type-of m 1) type)
                                                      (equalp (func-type-of m 2) (make-functype :params '(:i64 :i64) :results '(:i64)))))
      (setf (fdefinition (func-name i)) (run-all m (aref (module-funcs m) i)))
      (check "called in its place, all is as before" (equal expected (mapcar (lambda (a) (apply (the function (run-all m f)) a)) arguments)))
      (check "its parameters are in the order asked for" (= 4 (funcall (fdefinition (func-name i)) 3 7)))
      (check "the function has it no more, and the module's octets are as they were" (and (null (framed-parts m f)) (equalp copy (module-bytes m))))
      (check "and the stack" (= 1000 (cl-linux.kernel::global-at 0))))))

;;; ---- Atomic instructions (a kernel for several processors) ----
;; Every read, write and change, of every width, against the same on Lisp's integers, with the octets around it. The address is b, which
;; has higher bits set; the offset 16
(let ((values (list 0 1 -1 #x80 #xff #x100 #x8000 #xffff #x7fffffff (ash 1 31) #xffffffff (ash 1 32) #x123456789abcdef0 (- (expt 2 63)) (1- (expt 2 63))))
      (kinds '(("i32" 32 32) ("i64" 64 64) ("i32" 32 8) ("i32" 32 16) ("i64" 64 8) ("i64" 64 16) ("i64" 64 32)))
      (mem cl-linux.kernel::**mem**) (around #x5aa55aa55aa55aa5))
  (labels ((log2 (bits) (1- (integer-length (floor bits 8))))
           (low (bits x) (ldb (byte bits 0) x))
           (bits-at (a bits) (loop for i below (floor bits 8) sum (ash (sb-sys:sap-ref-8 mem (+ a i)) (* 8 i))))
           (place (bits x) (loop for a in '(4096 4104 4112 4120 4128) do (setf (sb-sys:sap-ref-64 mem a) around))
             (loop for i below (floor bits 8) do (setf (sb-sys:sap-ref-8 mem (+ 4112 i)) (ldb (byte 8 (* 8 i)) x))))
           (rest-kept-p (bits) (and (= around (sb-sys:sap-ref-64 mem 4104) (sb-sys:sap-ref-64 mem 4120))
                                    (or (= bits 64) (= (ash around (- bits)) (ash (sb-sys:sap-ref-64 mem 4112) (- bits))))))
           ;; The local i as an operand, and a result as an i64
           (operand (i type) `(#x20 ,i ,@(when (= type 32) '(#xa7))))
           (code (sub type bits operands result)
             (compiled `(#x20 1 #xa7 ,@(loop for i in operands append (operand i type)) #xfe ,@(uleb sub) ,(log2 bits) 16
                         ,@(if result (when (= type 32) '(#xad)) '(#x42 0)))))
           (ok (name fn bits old arguments result new)
             (place bits old)
             (let ((got (apply fn (first arguments) (+ 4096 (ash 7 32)) (if (rest arguments) (list (second arguments) 0) (list 0 0)))))
               (or (and (= got (s64 result)) (= (bits-at 4112 bits) new) (rest-kept-p bits))
                   (progn (format t "~&~a of ~x with ~x: ~x, and ~x in memory~%" name old arguments got (bits-at 4112 bits)) nil)))))
    (loop for (type-name type bits) in kinds for k from 0
          for suffix = (if (= type bits) type-name (format nil "~a, ~d bits" type-name bits))
          do (let ((fn (code (+ #x10 k) type bits '() t)))
               (check (format nil "atomic load (~a)" suffix)
                      (loop for v in values always (ok "load" fn bits (low bits v) '(0) (low bits v) (low bits v)))))
             (let ((fn (code (+ #x17 k) type bits '(0) nil)))
               (check (format nil "atomic store (~a)" suffix)
                      (loop for v in values always (ok "store" fn bits 77 (list v) 0 (low bits v)))))
             (loop for (name first f) in `(("add" #x1e ,#'+) ("sub" #x25 ,#'-) ("and" #x2c ,#'logand) ("or" #x33 ,#'logior) ("xor" #x3a ,#'logxor)
                                           ("xchg" #x41 ,(lambda (old v) (declare (ignore old)) v)))
                   for fn = (code (+ first k) type bits '(0) t)
                   do (check (format nil "atomic ~a (~a)" name suffix)
                             (loop for old in values
                                   always (loop for v in values
                                                always (ok name fn bits (low bits old) (list v) (low bits old) (low bits (funcall f old v)))))))
             ;; What is expected counts with all its bits, also where the value in memory has fewer
             (let ((fn (code (+ #x48 k) type bits '(0 2) t)))
               (check (format nil "atomic cmpxchg (~a)" suffix)
                      (loop for old in values for o = (low bits old)
                            always (loop for expected in (list* o (- o (ash 1 bits)) values)
                                         always (ok "cmpxchg" fn bits o (list expected 12345) o
                                                    (if (= o (low type expected)) (low bits 12345) o)))))))
    (check "a fence, and what follows it" (= 5 (run '(#xfe 3 0 #x20 0) 5)))
    (check "an atomic load is made though nobody wants its value" (search "ATOMIC.LOAD" (prin1-to-string (form-of '(#x20 0 #xa7 #xfe #x11 3 0 #x1a #x42 0)))))))

(defun on-threads (n function)
  "Call function with 0 .. n-1, each on a thread of its own with the state. Returns the values."
  (let ((state (current-state)))
    (mapcar #'sb-thread:join-thread
            (loop for i below n collect (let ((i i)) (sb-thread:make-thread (lambda () (with-state (state) (funcall function i)))))))))

;; Several threads change one word: nothing is lost
(loop for (name first start expected) in `(("add" #x1e 0 80000) ("sub" #x25 0 ,(- 80000)))
      do (loop for (kind bits) in '((1 64) (6 32) (5 16) (4 8))
               do (let ((fn (compiled `(#x20 1 #xa7 #x20 0 #xfe ,(+ first kind) ,(1- (integer-length (floor bits 8))) 0))))
                    (declare (function fn))
                    (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 4096) start)
                    (on-threads 4 (lambda (i) (declare (ignore i)) (dotimes (j 20000) (funcall fn 1 4096 0 0))))
                    (check (format nil "four threads' ~a, ~d bits" name bits)
                           (= (ldb (byte bits 0) expected) (ldb (byte bits 0) (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 4096)))))))
;; Each thread has a bit of its own, which it alone sets and clears: it finds it as it left it
(let ((set (compiled '(#x20 1 #xa7 #x20 0 #xfe #x34 3 0))) (clear (compiled '(#x20 1 #xa7 #x20 0 #xfe #x2d 3 0))))
  (declare (function set clear))
  (setf (sb-sys:sap-ref-64 cl-linux.kernel::**mem** 4096) 0)
  (check "four threads' bits in one word"
         (equal '(t t t t)
                (on-threads 4 (lambda (i) (loop repeat 20000 always (and (not (logbitp i (funcall set (ash 1 i) 4096 0 0)))
                                                                         (logbitp i (funcall clear (lognot (ash 1 i)) 4096 0 0)))))))))

;; One order for all: two threads each store to a word of their own and then read the other's. One of them has to see the other's store.
;; With a plain store and load both find the old value now and then.
;; The last is the kernel's barrier between a plain store and load: an atomic store and load of some word of the thread's own
(loop for (name . body) in `(,@(loop for (name store load align) in '(("atomic, 64 bits" #x18 #x11 3) ("atomic, 32 bits" #x1d #x16 2)
                                                                      ("atomic, 16 bits" #x1c #x15 1) ("atomic, 8 bits" #x1b #x14 0))
                                     collect `(,name #x20 0 #xa7 #x42 1 #xfe ,store ,align 0 #x20 1 #xa7 #xfe ,load ,align 0))
                             ("with a barrier between them" #x20 0 #xa7 #x42 1 #x37 3 0 #x20 2 #xa7 #x41 0 #xfe #x17 2 0
                              #x20 2 #xa7 #xfe #x10 2 0 #x1a #x20 1 #xa7 #x29 3 0))
      do (let ((fn (compiled body)) (n 100000) (mem cl-linux.kernel::**mem**)
               (saw (list (make-array 100000 :element-type 'bit) (make-array 100000 :element-type 'bit))))
           (declare (function fn) (fixnum n) (type sb-sys:system-area-pointer mem))
           ;; A round's words are far apart; both start it together
           (flet ((ready (i) (+ 8192 (* 256 i))) (word (i round) (+ 65536 (* 131072 i) (* 64 (mod round 1024)))))
             (setf (sb-sys:sap-ref-64 mem (ready 0)) 0 (sb-sys:sap-ref-64 mem (ready 1)) 0)
             (dotimes (i 2) (dotimes (round 1024) (setf (sb-sys:sap-ref-64 mem (word i round)) 0)))
             (on-threads 2 (lambda (i)
                             (let ((mine (nth i saw)))
                               (loop for round of-type fixnum from 1 below n
                                     do (setf (sb-sys:sap-ref-64 mem (word i (+ round 512))) 0) ; long before its turn
                                        (sb-thread:barrier (:memory))
                                        (setf (sb-sys:sap-ref-64 mem (ready i)) round)
                                        (loop for n of-type fixnum from 1 until (>= (sb-sys:sap-ref-64 mem (ready (- 1 i))) round)
                                              ;; They may have to share a processor
                                              do (when (zerop (mod n 10000)) (sb-thread:thread-yield)))
                                        (setf (sbit mine round) (logand 1 (funcall fn (word i round) (word (- 1 i) round) (+ 12288 (* 256 i)) 0))))))))
           (check (format nil "a store and a load, ~a: one of two threads sees the other's" name)
                  (loop for round from 1 below n never (= 0 (sbit (first saw) round) (sbit (second saw) round))))))

;; Waiting for a word
(let ((wait32 (compiled '(#x20 0 #xa7 #x20 1 #xa7 #x20 2 #xfe 1 2 0 #xac))) (wait64 (compiled '(#x20 0 #xa7 #x20 1 #x20 2 #xfe 2 3 0 #xac)))
      (notify (compiled '(#x20 0 #xa7 #x20 1 #xa7 #xfe 0 2 0 #xac))) (mem cl-linux.kernel::**mem**) (state (current-state)))
  (labels ((waiting () (length *atomic-waiters*))
           (until-waiting (n) (loop repeat 5000 until (= (waiting) n) do (sleep 0.001) finally (return (= (waiting) n))))
           (waiter (fn address expected &optional (timeout -1))
             (sb-thread:make-thread (lambda () (with-state (state) (handler-case (funcall fn address expected timeout 0) (stack-dropped () :stopped))))))
           (end (thread) (sb-thread:join-thread thread :timeout 20 :default :hangs)))
    (setf (sb-sys:sap-ref-64 mem 4096) #xfffffffffffffffe (sb-sys:sap-ref-64 mem 4104) 0)
    (check "a wait for a word that has another value" (and (= 1 (funcall wait32 4096 5 -1 0)) (= 1 (funcall wait64 4096 #xfffffffe -1 0))))
    ;; 30 ms, by a clock that may be coarse
    (check "the time runs out" (let ((start (get-internal-real-time)))
                                 (and (= 2 (funcall wait32 4096 -2 30000000 0)) (= 2 (funcall wait64 4096 -2 0 0))
                                      (<= 0.02 (/ (- (get-internal-real-time) start) internal-time-units-per-second)) (= 0 (waiting)))))
    (check "nobody to notify" (= 0 (funcall notify 4096 -1 0 0)))
    (let ((first (waiter wait32 4096 -2)))
      (check "it waits" (until-waiting 1))
      (let* ((second (waiter wait64 4096 -2)) (two (until-waiting 2)) (other (waiter wait32 4104 0)))
        (check "and two more" (and two (until-waiting 3)))
        (check "a count of 0 ends no wait" (and (= 0 (funcall notify 4096 0 0 0)) (= 3 (waiting))))
        (check "the first to come is the first notified" (and (= 1 (funcall notify 4096 1 0 0)) (eql 0 (end first)) (sb-thread:thread-alive-p second)))
        (check "all of one address" (and (= 1 (funcall notify 4096 -1 0 0)) (eql 0 (end second)) (= 1 (waiting))))
        (check "and of the other" (and (= 1 (funcall notify 4104 5 0 0)) (eql 0 (end other))))))
    ;; No notification is lost between the look at the word and the sleep: each waits for the other 20,000 times
    (setf (sb-sys:sap-ref-64 mem 4096) 0)
    (let ((store (compiled '(#x20 0 #xa7 #x20 1 #xfe #x1d 2 0 #x42 0))))
      (check "two threads in turns, none is left asleep"
             (let ((threads (loop for me below 2
                                  collect (let ((me me))
                                            (sb-thread:make-thread
                                             (lambda ()
                                               (with-state (state)
                                                 (loop repeat 20000
                                                       do (loop until (= (sb-sys:sap-ref-32 mem 4096) me) do (funcall wait32 4096 (- 1 me) -1 0))
                                                          (funcall store 4096 (- 1 me) 0 0)
                                                          (funcall notify 4096 1 0 0))
                                                 :done)))))))
               (equal '(:done :done) (mapcar #'end threads)))))
    (check "nobody is left in the list" (= 0 (waiting)))
    ;; Notified or out of time, as who notifies counts: with times as short as the way there
    (let ((counted 0) (ended 0) (stop nil))
      (let ((thread (sb-thread:make-thread (lambda () (with-state (state) (loop until stop do (incf counted (funcall notify 4104 1 0 0))) counted)))))
        (loop for i below 5000 do (when (= 0 (funcall wait32 4104 0 (* 500 (mod i 40)) 0)) (incf ended)))
        (setf stop t)
        (check (format nil "~d of 5,000 short waits were notified, and as many counted" ended) (eql ended (end thread)))))
    ;; The machine's end
    (use-new-state)
    (setf cl-linux.kernel::**mem** mem cl-linux.kernel::**mem-pages** 16 state (current-state))
    (let ((threads (list (waiter wait32 4104 0) (waiter wait64 4104 0 100000000000))))
      (check "two wait" (until-waiting 2))
      (finish-kernel (list :stopped))
      (check "the machine's end ends the waits" (equal '(:stopped :stopped) (mapcar #'end threads)))
      (check "and there are none after it" (eq :stopped (end (waiter wait32 4104 0)))))
    (use-new-state)
    (setf cl-linux.kernel::**mem** mem cl-linux.kernel::**mem-pages** 16)))

;; A module's data that it copies itself
(let* ((octets (concatenate '(vector (unsigned-byte 8)) (wasm '(#x20 0 #xa7 #x20 1 #xa7 #x20 2 #xa7 #xfc 8 1 0 #xfc 9 1 #x42 0))
                            '(11 12 2 1 2 9 9 1 5 10 11 12 13 14)))
       (*m* (read-module-octets octets)) (mem cl-linux.kernel::**mem**)
       (fn (handler-bind ((warning #'muffle-warning)) (compile nil (as-lambda (translate-function *m* (aref (module-funcs *m*) 0)))))))
  (setf (sb-sys:sap-ref-64 mem 4096) 0)
  (funcall fn 4097 1 3 0)
  (check "memory.init copies a part of the segment named" (= (sb-sys:sap-ref-64 mem 4096) #x0d0c0b00))
  (flet ((traps (&rest arguments) (handler-case (progn (apply fn arguments) nil) (cl-linux.kernel::wasm-trap () t))))
    (check "nothing past the segment's end or the memory's" (and (traps 4096 3 3 0) (traps (- (* 16 65536) 2) 0 3 0) (not (traps (- (* 16 65536) 3) 0 3 0))))))

;;; ---- The kernel ----
(check "the check finds an unbound variable" (unbound `(defun f () (let ((,(intern "T1" :cl-linux.kernel) 0)) nil) ,(intern "T1" :cl-linux.kernel))))
(if (plusp (length (sb-ext:posix-getenv "UNKERNEL_WASM")))
    (let* ((m (progn (load-module (default-wasm)) *m*)) (bad '()) (moved '()) (head 0) (n 0))
      (loop for f across (module-funcs m)
            do (let ((form (translate-function m f)))
                 (incf n)
                 (when (unbound form) (push (func-index f) bad))
                 (unless (same-statements-p m f) (push (func-index f) moved))
                 (incf head (head-temporaries form))))
      (let ((large (remove-if (lambda (f) (<= (- (func-body-end f) (func-body-start f)) *split-bytes*)) (module-funcs m))))
        (check (format nil "the largest (~{~a~^, ~}) are split, and the pieces bind what they read"
                       (map 'list (lambda (f) (func-name (func-index f))) large))
               (and (plusp (length large))
                    (every (lambda (f) (let ((pieces (nth-value 2 (translate-function m f)))) (and pieces (notany #'unbound pieces)))) large))))
      ;; Should kwemu's interpreter outgrow *split-bytes* and its loop *loop-size*, the guest runs at half the speed
      (labels ((large-loop-p (x)
                 (and (consp x) (or (and (loop-p x) (> (cons-count x) *piece-size*))
                                    (loop for y = x then (cdr y) while (consp y) thereis (large-loop-p (car y))))))
               (whole-loop-p (name)
                 (multiple-value-bind (form unsupported pieces) (translate-function m (func-of (kernel-function-index name)))
                   (declare (ignore unsupported))
                   (some #'large-loop-p (or pieces (list form))))))
        (cond ((kernel-has-p "kw_run") (check "the interpreter's loop is whole" (whole-loop-p "kw_run")))
              ;; The kernel for several processors, which is translated without our JITs
              ((limits-shared (memory-limits)) (check "the interpreter's loop is whole, in user_mode_loop" (whole-loop-p "user_mode_loop")))
              (t (check (format nil "the kernel has kw_run as a function; *inlined* wants it, and in user_mode_loop these could be it:~{~%     ~s~}"
                                (framed-parts m (func-of (kernel-function-index "user_mode_loop"))))
                        nil))))
      ;; What is taken out of other functions, where the kernel needs that
      (let ((original (read-module (default-wasm))))
        (loop for (name in start end inputs output) in (cl-linux.kernel::inlined-functions (module-digest))
              for parts = (framed-parts original (aref (module-funcs original) (- (kernel-function-index in) (module-num-imported-funcs original))))
              do (check (format nil "~a is a part of ~a as the table says" name in)
                        (let ((part (find start parts :key #'first)))
                          (and (equal (list start end) (subseq part 0 2)) (equal (sort (cons output (copy-list inputs)) #'<) (third part))
                               (equal (list output) (fourth part)) (fifth part))))
                 (check "and a function" (not (gethash name (let ((names (make-hash-table :test 'equal)))
                                                              (loop for n being the hash-values of (function-names original) do (setf (gethash n names) t))
                                                              names))))))
      (let ((bad '()) (n 0))
        (loop for f across (module-funcs m)
              when (> (- (func-body-end f) (func-body-start f)) 4000)
                do (multiple-value-bind (form unsupported pieces) (with-splitting (3000) (translate-function m f))
                     (declare (ignore unsupported))
                     (incf n)
                     (when (or (null pieces) (some #'unbound (cons form pieces))) (push (func-index f) bad))))
        (check (format nil "split, the ~d functions of more than 4,000 bytes bind what they read~@[ (not: ~a)~]" n bad) (null bad)))
      ;; The fixes (fix.lisp): each finds its places, and binds what it reads
      (destructuring-bind (&optional layout &rest fixes) (cdr (assoc (module-digest) cl-linux.kernel::*fixes* :test #'equal))
        (if fixes
            (loop for (name) in fixes for i = (kernel-function-index name)
                  do (let ((form (translate-kernel-function i)))
                       (check (format nil "the fix of ~a" name)
                              (and (null (unbound form)) (not (equal form (translate-function m (func-of i))))))))
            (format t "~&skip the fixes: there are none for this kernel~%"))
        ;; What a fix puts in is right if the kernel's own functions use the same
        (labels ((has (part form) (or (equal part form) (and (consp form) (or (has part (car form)) (has part (cdr form))))))
                 (uses (name &rest parts)
                   (let ((form (translate-function m (func-of (kernel-function-index name)))))
                     (check (format nil "the layout agrees with ~a" name) (every (lambda (part) (has part form)) parts)))))
          (when fixes
            (destructuring-bind (&key shared inode position length i-size i-rwsem netfs-flags nrpages mapping start transferred &allow-other-keys)
                layout
              (flet ((at (base offset) `(cl-linux.kernel::i64.add ,base ,offset)))
                (uses "netfs_start_io_direct" (at 'cl-linux.kernel::v0 i-rwsem) (at 'cl-linux.kernel::v0 netfs-flags) (at 'cl-linux.kernel::v4 nrpages))
                (uses "netfs_end_io_read" (at 'cl-linux.kernel::v0 i-rwsem))
                (uses "v9fs_refresh_inode_dotl" (at 'cl-linux.kernel::v1 i-size))
                (uses "v9fs_stat2inode_dotl" (at 'cl-linux.kernel::v0 56)) ; the size in the server's answer
                (check "the layout says whether it is for several processors" (eq (and shared t) (and (limits-shared (memory-limits)) t)))
                (when shared
                  (uses "netfs_start_io_direct" ; the same flag is cleared
                        `(cl-linux.kernel::atomic.rmw logand 64 cl-linux.kernel::mem
                                                      (cl-linux.kernel::ea (cl-linux.kernel::w32 ,(at 'cl-linux.kernel::v0 netfs-flags)) 0) -2))
                  ;; What fix-sizes takes for itself is free, and it is the inode's lock that it looks after
                  (let* ((i (kernel-function-index "v9fs_stat2inode_dotl")) (form (translate-function m (func-of i)))
                         (asker (translate-function m (func-of (kernel-function-index "v9fs_refresh_inode_dotl"))))
                         (end (at 'cl-linux.kernel::v0 cl-linux.kernel::+told-size+)))
                    (check "nobody reads the end of the server's answer" (not (or (has end form) (has end asker))))
                    (check "the size is set in two places, and in each only if it is the one that was found"
                           (labels ((exchanges (form)
                                      (cond ((atom form) 0)
                                            ((and (eq (car form) 'cl-linux.kernel::atomic.cmpxchg) (has end form)) 1)
                                            (t (+ (exchanges (car form)) (exchanges (cdr form)))))))
                             (= 2 (exchanges (translate-kernel-function i)))))
                    (check "nobody reads the flag that says so" (not (has `(logand cl-linux.kernel::v2 ,cl-linux.kernel::+size-told+) form)))
                    (check "the lock it takes is the one the size is set under"
                           (has (at 'cl-linux.kernel::v1 128) form))
                    (uses "netfs_unbuffered_write" (at 'cl-linux.kernel::v1 128))))
                ;; It does the same for O_DIRECT writes. The whole of that, as the numbers alone are also those of other fields
                (check "the layout agrees with netfs_unbuffered_write"
                       (handler-case
                           (cl-linux.kernel::replaced
                            (translate-function m (func-of (kernel-function-index "netfs_unbuffered_write"))) 1
                            `(let ((?m ,(cl-linux.kernel::field 'cl-linux.kernel::v0 mapping))) ?d1 (setq cl-linux.kernel::v1 ?m2)
                               (let ((?n ,(cl-linux.kernel::field 'cl-linux.kernel::v1 nrpages))) ?d2
                                 (block ?b (if ?c (progn (let ((?s ,(cl-linux.kernel::field 'cl-linux.kernel::v0 start))) ?d3 (setq cl-linux.kernel::v2 ?s2)
                                                           (let ((?w ,(cl-linux.kernel::field 'cl-linux.kernel::v0 transferred))) ?d4 . ?use))) ?else)) . ?rest))
                            (constantly t))
                         (error () nil)))
                ;; The range of pages: the end is the position and the length, less one
                (uses "netfs_unbuffered_write_iter" (at inode i-size)
                      `(setq ,length (cl-linux.kernel::i64.sub (cl-linux.kernel::i64.add ,@(sort (list position length) #'string<)) 1)))))))
        (when fixes
          (let ((cl-linux.kernel::*fixes* '()) (i (kernel-function-index (first (first fixes)))))
            (check "another kernel's functions are left alone" (equal (translate-kernel-function i) (translate-function m (func-of i)))))))
      (check (format nil "their statements stay as they were, in order~@[ (not: ~a)~]" moved) (null moved))
      (check (format nil "all ~d functions of the kernel bind what they read~@[ (not: ~a)~]" n bad) (null bad))
      (format t "~&     temporaries left in the function-wide let: ~d~%" head))
    (format t "~&skip the kernel's functions: UNKERNEL_WASM is unset~%"))

(format t "~&translate: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
