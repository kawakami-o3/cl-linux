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
(setf cl-linux.kernel::**mem** (sb-posix:mmap nil (* 16 65536)
                                              (logior sb-posix:prot-read sb-posix:prot-write)
                                              (logior sb-posix:map-private sb-posix:map-anon) -1 0)
      cl-linux.kernel::**mem-pages** 16)

(defun sleb (n)
  (loop for b = (ldb (byte 7 0) n) do (setf n (ash n -7))
        if (or (and (= n 0) (not (logbitp 6 b))) (and (= n -1) (logbitp 6 b))) collect b and do (loop-finish)
        else collect (logior b #x80)))
(defun uleb (n) (loop for b = (ldb (byte 7 0) n) do (setf n (ash n -7)) collect (if (zerop n) b (logior b #x80)) until (zerop n)))

(defun wasm (body &optional (locals 4))
  "A module that imports a 32-bit memory and has one function (i64 i64 i64 i64) -> i64, with `locals' more i64 locals."
  (flet ((section (id bytes) `(,id ,@(uleb (length bytes)) ,@bytes)))
    (let ((code `(1 ,locals #x7e ,@body #x0b)))
      (coerce `(0 #x61 #x73 #x6d 1 0 0 0
                ,@(section 1 '(1 #x60 4 #x7e #x7e #x7e #x7e 1 #x7e))
                ,@(section 2 '(1 3 #x65 #x6e #x76 6 #x6d #x65 #x6d #x6f #x72 #x79 2 0 1))
                ,@(section 3 '(1 0))
                ,@(section 10 `(1 ,@(uleb (length code)) ,@code)))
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

;;; ---- The kernel ----
(check "the check finds an unbound variable" (unbound `(defun f () (let ((,(intern "T1" :cl-linux.kernel) 0)) nil) ,(intern "T1" :cl-linux.kernel))))
(if (plusp (length (sb-ext:posix-getenv "UNKERNEL_WASM")))
    (let* ((m (read-module (default-wasm))) (bad '()) (moved '()) (head 0) (n 0))
      (loop for f across (module-funcs m)
            do (let ((form (translate-function m f)))
                 (incf n)
                 (when (unbound form) (push (func-index f) bad))
                 (unless (same-statements-p m f) (push (func-index f) moved))
                 (incf head (head-temporaries form))))
      (check (format nil "their statements stay as they were, in order~@[ (not: ~a)~]" moved) (null moved))
      (check (format nil "all ~d functions of the kernel bind what they read~@[ (not: ~a)~]" n bad) (null bad))
      (format t "~&     temporaries left in the function-wide let: ~d~%" head))
    (format t "~&skip the kernel's functions: UNKERNEL_WASM is unset~%"))

(format t "~&translate: ~d/~d passed~%" (- *checks* *fails*) *checks*)
(sb-ext:exit :code (if (zerop *fails*) 0 1) :abort t)
