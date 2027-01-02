;;;; Translate a single wasm function into a Common Lisp defun form.
;;;;
;;;; Approach: simulate the wasm operand stack at translation time. Each instruction that pushes a value
;;;; setqs a fresh temporary (Tn) and pushes that variable's name onto the stack. At the end, a temporary is bound
;;;; where it is set (scope-temps); those that cannot be, and the variables set in several places, are declared
;;;; with types in a function-wide let (the same shape as the Go that wasm2go generates).
;;;;
;;;; Control structures:
;;;;   block -> (block Bn ...). br psetqs the result variables, then return-from.
;;;;   loop  -> (tagbody Ln ...). br psetqs the parameter variables, then go.
;;;;   if    -> (block Bn (if (/= c 0) (progn ...) (progn ...)))
;;;; Unreachable code after br and the like is skipped up to the matching else/end.

(in-package :cl-linux)

(defun wk-sym (fmt &rest args)
  (intern (apply #'format nil fmt args) :cl-linux.kernel))

(defun lisp-type (vt)
  (ecase vt
    (:i32 'cl-linux.kernel::i32) (:i64 'cl-linux.kernel::i64)
    (:f32 'single-float) (:f64 'double-float)
    ((:funcref :externref) t)))

(defun zero-of (vt)
  (ecase vt
    ((:i32 :i64) 0) (:f32 0f0) (:f64 0d0) ((:funcref :externref) nil)))

(defun func-name (index) (wk-sym "F~d" index))

;;; State during translation
(defstruct (label (:conc-name lb-))
  kind            ; :block :loop :if :function
  name            ; block name / tagbody tag
  height          ; stack height on entering the label (excluding params)
  params          ; param types
  results         ; result types
  result-vars     ; block/if: variables receiving the results
  param-vars      ; loop: variables receiving the params on br
  entry-params    ; if: params on the stack at entry, restored at else
  forms           ; outer output (continued from the output before entering this label)
  cond-var        ; if condition
  then-forms      ; if: output of the then branch (saved on entering else)
  (has-else nil))

(defstruct (fstate (:conc-name fs-))
  module
  (stack nil)         ; list with the top first; elements are variable symbols or constants
  (forms nil)         ; current output (reversed)
  (labels nil)        ; top first
  (vars nil)          ; (sym . valtype)
  (var-types (make-hash-table :test 'eq))
  (counter 0)
  (locals (make-hash-table :test 'eq)) ; symbols of the locals
  (unreachable 0)     ; 0 if reachable; >0 means skipping, value is nesting depth + 1
  (unsupported nil))

(defun new-var (fs vt &optional (prefix "T"))
  (let ((s (wk-sym "~a~d" prefix (incf (fs-counter fs)))))
    (push (cons s vt) (fs-vars fs))
    (setf (gethash s (fs-var-types fs)) vt)
    s))

(defun emit (fs form) (push form (fs-forms fs)))
(defun spush (fs x) (push x (fs-stack fs)))
(defun spop (fs) (pop (fs-stack fs)))
(defun spopn (fs n)
  "Pop the top n items and return them as a list in push order (bottom first)."
  (let ((xs (subseq (fs-stack fs) 0 n)))
    (setf (fs-stack fs) (nthcdr n (fs-stack fs)))
    (reverse xs)))
(defun speekn (fs n) (reverse (subseq (fs-stack fs) 0 n)))

(defun local-sym-p (fs x)
  (and (symbolp x) (gethash x (fs-locals fs))))

(defun materialize-if (fs pred &key (skip-top nil))
  "Replace each stack element satisfying pred with a temporary holding a copy of its current value."
  (let ((rest (if skip-top (rest (fs-stack fs)) (fs-stack fs))))
    (loop for cell on rest
          when (funcall pred (car cell))
            do (let ((v (new-var fs (gethash (car cell) (fs-var-types fs)))))
                 (emit fs `(setq ,v ,(car cell)))
                 (setf (car cell) v)))))

(defun materialize-locals (fs)
  "Copy every local and deferred expression on the stack into temporaries. Used at block entry
(so that the outer values do not change even if a local is reassigned inside the nested block)."
  (materialize-if fs (lambda (x) (or (consp x) (local-sym-p fs x)))))

(defun mentions-p (x v)
  "Whether x (a variable, constant or deferred expression) reads variable v."
  (if (consp x) (some (lambda (y) (mentions-p y v)) (rest x)) (eq x v)))

(defun form-size (x) (if (consp x) (reduce #'+ (rest x) :key #'form-size :initial-value 1) 1))

;;; Operations with no side effects and no traps are pushed as expressions instead of going into a temporary
;;; (they get inlined where used). Their leaves are only locals, temporaries and constants, so their values
;;; do not change across calls or stores. Before a local is reassigned and before block entry, they are
;;; copied into temporaries.
(defvar *fold-limit* 12 "Maximum size (number of nodes) of an expression pushed as is")

(defun push-pure (fs vt expr)
  (if (<= (form-size expr) *fold-limit*)
      (progn (setf (gethash expr (fs-var-types fs)) vt)
             (spush fs expr))
      (push-expr fs vt expr)))

(defun push-expr (fs vt expr)
  "Store the value of expr in a fresh temporary and push it."
  (let ((v (new-var fs vt)))
    (emit fs `(setq ,v ,expr))
    (spush fs v)))

(defun blocktype (fs r)
  "Return the block type as (params results)."
  (let ((b (aref (rd-bytes r) (rd-pos r))))
    (cond ((= b #x40) (rd-u8 r) (values nil nil))
          ((member b '(#x7f #x7e #x7d #x7c #x7b #x70 #x6f)) (rd-u8 r) (values nil (list (valtype b))))
          (t (let ((ft (aref (module-types (fs-module fs)) (rd-sleb r 33))))
               (values (functype-params ft) (functype-results ft)))))))

(defun label-at (fs depth) (nth depth (fs-labels fs)))

(defun branch-form (fs lb)
  "The branch form to label lb (does not modify the stack)."
  (ecase (lb-kind lb)
    (:loop
     (let ((vals (speekn fs (length (lb-param-vars lb)))))
       `(progn ,@(when vals `((psetq ,@(mapcan #'list (lb-param-vars lb) vals))))
               (cl-linux.kernel::loop-check)
               (go ,(lb-name lb)))))
    ((:block :if)
     (let ((vals (speekn fs (length (lb-result-vars lb)))))
       `(progn ,@(when vals `((psetq ,@(mapcan #'list (lb-result-vars lb) vals))))
               (return-from ,(lb-name lb) nil))))
    (:function
     (let ((vals (speekn fs (length (lb-results lb)))))
       `(return-from ,(lb-name lb) (values ,@vals))))))

(defun set-unreachable (fs) (setf (fs-unreachable fs) 1))

(defun enter-label (fs kind params results &optional cond-var)
  (materialize-locals fs)
  (let* ((n (fs-counter fs))
         (lb (make-label :kind kind
                         :name (wk-sym "~a~d" (if (eq kind :loop) "L" "B") (incf n))
                         :params params :results results
                         :forms (fs-forms fs)
                         :cond-var cond-var)))
    (setf (fs-counter fs) n)
    (case kind
      (:loop
       ;; Move the params into variables and push them again (br reassigns them).
       (let ((vals (spopn fs (length params))))
         (setf (lb-param-vars lb) (mapcar (lambda (vt) (new-var fs vt "P")) params))
         (setf (lb-height lb) (length (fs-stack fs)))
         (setf (fs-forms fs) nil)
         (when vals
           (push `(psetq ,@(mapcan #'list (lb-param-vars lb) vals)) (lb-forms lb)))
         (dolist (v (lb-param-vars lb)) (spush fs v))))
      (t
       (setf (lb-result-vars lb) (mapcar (lambda (vt) (new-var fs vt "R")) results))
       (setf (lb-entry-params lb) (speekn fs (length params)))
       (setf (lb-height lb) (- (length (fs-stack fs)) (length params)))
       (setf (fs-forms fs) nil)))
    (push lb (fs-labels fs))
    lb))

(defun fallthrough-results (fs lb)
  "On reaching end/else while reachable, emit the form assigning the result variables."
  (when (and (zerop (fs-unreachable fs)) (lb-result-vars lb))
    (let ((vals (speekn fs (length (lb-result-vars lb)))))
      (emit fs `(psetq ,@(mapcan #'list (lb-result-vars lb) vals))))))

(defun reset-stack (fs height)
  (setf (fs-stack fs) (last (fs-stack fs) height)))

(defun body-forms (forms)
  "The list of statements to put in a tagbody or progn. Atoms are removed so they are not taken as tags."
  (remove-if #'atom (reverse forms)))

(defun do-else (fs)
  (let ((lb (first (fs-labels fs))))
    (fallthrough-results fs lb)
    (setf (lb-then-forms lb) (fs-forms fs)
          (lb-has-else lb) t
          (fs-forms fs) nil
          (fs-unreachable fs) 0)
    (reset-stack fs (lb-height lb))
    (dolist (v (lb-entry-params lb)) (spush fs v))))

(defun do-end (fs)
  "Close a label. Return t if it is the end of the function body."
  (let ((lb (pop (fs-labels fs))))
    (when (eq (lb-kind lb) :function)
      (push lb (fs-labels fs))
      (return-from do-end t))
    (fallthrough-results fs lb)
    (let* ((inner (body-forms (fs-forms fs)))
           (form
             (ecase (lb-kind lb)
               (:block `(block ,(lb-name lb) ,@inner))
               (:loop `(tagbody ,(lb-name lb) ,@inner))
               (:if
                (let ((then (if (lb-has-else lb) (body-forms (lb-then-forms lb)) inner))
                      (else (if (lb-has-else lb) inner
                                ;; if without else: the params become the results as is
                                (when (lb-result-vars lb)
                                  `((psetq ,@(mapcan #'list (lb-result-vars lb) (lb-entry-params lb))))))))
                  `(block ,(lb-name lb)
                     (if (/= ,(lb-cond-var lb) 0)
                         (progn ,@then)
                         (progn ,@else))))))))
      (setf (fs-forms fs) (cons form (lb-forms lb))))
    (let ((loop-results (when (and (eq (lb-kind lb) :loop) (zerop (fs-unreachable fs)))
                          ;; the loop results are exactly the values on the stack at the end of the body
                          (speekn fs (length (lb-results lb))))))
      (setf (fs-unreachable fs) 0)
      (reset-stack fs (lb-height lb))
      (cond ((not (eq (lb-kind lb) :loop))
             (dolist (v (lb-result-vars lb)) (spush fs v)))
            (loop-results (dolist (v loop-results) (spush fs v)))
            (t ;; loop ending unreachable: what follows is unreachable too, so dummy values are fine
             (dolist (vt (lb-results lb)) (spush fs (new-var fs vt))))))
    nil))

;;; ---- Instruction tables ----

(defparameter *binops*
  ;; opcode -> (result-type form-builder)
  (let ((h (make-hash-table)))
    (flet ((def (op vt fn) (setf (gethash op h) (cons vt fn))))
      ;; i32 comparisons
      (def #x46 :i32 (lambda (a b) `(cl-linux.kernel::b (= ,a ,b))))
      (def #x47 :i32 (lambda (a b) `(cl-linux.kernel::b (/= ,a ,b))))
      (def #x48 :i32 (lambda (a b) `(cl-linux.kernel::b (< ,a ,b))))
      (def #x49 :i32 (lambda (a b) `(cl-linux.kernel::b (< (cl-linux.kernel::u32 ,a) (cl-linux.kernel::u32 ,b)))))
      (def #x4a :i32 (lambda (a b) `(cl-linux.kernel::b (> ,a ,b))))
      (def #x4b :i32 (lambda (a b) `(cl-linux.kernel::b (> (cl-linux.kernel::u32 ,a) (cl-linux.kernel::u32 ,b)))))
      (def #x4c :i32 (lambda (a b) `(cl-linux.kernel::b (<= ,a ,b))))
      (def #x4d :i32 (lambda (a b) `(cl-linux.kernel::b (<= (cl-linux.kernel::u32 ,a) (cl-linux.kernel::u32 ,b)))))
      (def #x4e :i32 (lambda (a b) `(cl-linux.kernel::b (>= ,a ,b))))
      (def #x4f :i32 (lambda (a b) `(cl-linux.kernel::b (>= (cl-linux.kernel::u32 ,a) (cl-linux.kernel::u32 ,b)))))
      ;; i64 comparisons
      (def #x51 :i32 (lambda (a b) `(cl-linux.kernel::b (= ,a ,b))))
      (def #x52 :i32 (lambda (a b) `(cl-linux.kernel::b (/= ,a ,b))))
      (def #x53 :i32 (lambda (a b) `(cl-linux.kernel::b (< ,a ,b))))
      (def #x54 :i32 (lambda (a b) `(cl-linux.kernel::b (< (cl-linux.kernel::u64 ,a) (cl-linux.kernel::u64 ,b)))))
      (def #x55 :i32 (lambda (a b) `(cl-linux.kernel::b (> ,a ,b))))
      (def #x56 :i32 (lambda (a b) `(cl-linux.kernel::b (> (cl-linux.kernel::u64 ,a) (cl-linux.kernel::u64 ,b)))))
      (def #x57 :i32 (lambda (a b) `(cl-linux.kernel::b (<= ,a ,b))))
      (def #x58 :i32 (lambda (a b) `(cl-linux.kernel::b (<= (cl-linux.kernel::u64 ,a) (cl-linux.kernel::u64 ,b)))))
      (def #x59 :i32 (lambda (a b) `(cl-linux.kernel::b (>= ,a ,b))))
      (def #x5a :i32 (lambda (a b) `(cl-linux.kernel::b (>= (cl-linux.kernel::u64 ,a) (cl-linux.kernel::u64 ,b)))))
      ;; f32/f64 comparisons (NaN handling not supported)
      (loop for (base) in '((#x5b) (#x61))
            do (def base :i32 (lambda (a b) `(cl-linux.kernel::b (= ,a ,b))))
               (def (+ base 1) :i32 (lambda (a b) `(cl-linux.kernel::b (/= ,a ,b))))
               (def (+ base 2) :i32 (lambda (a b) `(cl-linux.kernel::b (< ,a ,b))))
               (def (+ base 3) :i32 (lambda (a b) `(cl-linux.kernel::b (> ,a ,b))))
               (def (+ base 4) :i32 (lambda (a b) `(cl-linux.kernel::b (<= ,a ,b))))
               (def (+ base 5) :i32 (lambda (a b) `(cl-linux.kernel::b (>= ,a ,b)))))
      ;; i32 arithmetic
      (loop for (op m) in '((#x6a cl-linux.kernel::i32.add) (#x6b cl-linux.kernel::i32.sub) (#x6c cl-linux.kernel::i32.mul)
                            (#x6d cl-linux.kernel::i32.div_s) (#x6e cl-linux.kernel::i32.div_u) (#x6f cl-linux.kernel::i32.rem_s) (#x70 cl-linux.kernel::i32.rem_u)
                            (#x74 cl-linux.kernel::i32.shl) (#x75 cl-linux.kernel::i32.shr_s) (#x76 cl-linux.kernel::i32.shr_u)
                            (#x77 cl-linux.kernel::i32.rotl) (#x78 cl-linux.kernel::i32.rotr))
            do (let ((m m)) (def op :i32 (lambda (a b) `(,m ,a ,b)))))
      (def #x71 :i32 (lambda (a b) `(logand ,a ,b)))
      (def #x72 :i32 (lambda (a b) `(logior ,a ,b)))
      (def #x73 :i32 (lambda (a b) `(logxor ,a ,b)))
      ;; i64 arithmetic
      (loop for (op m) in '((#x7c cl-linux.kernel::i64.add) (#x7d cl-linux.kernel::i64.sub) (#x7e cl-linux.kernel::i64.mul)
                            (#x7f cl-linux.kernel::i64.div_s) (#x80 cl-linux.kernel::i64.div_u) (#x81 cl-linux.kernel::i64.rem_s) (#x82 cl-linux.kernel::i64.rem_u)
                            (#x86 cl-linux.kernel::i64.shl) (#x87 cl-linux.kernel::i64.shr_s) (#x88 cl-linux.kernel::i64.shr_u)
                            (#x89 cl-linux.kernel::i64.rotl) (#x8a cl-linux.kernel::i64.rotr))
            do (let ((m m)) (def op :i64 (lambda (a b) `(,m ,a ,b)))))
      (def #x83 :i64 (lambda (a b) `(logand ,a ,b)))
      (def #x84 :i64 (lambda (a b) `(logior ,a ,b)))
      (def #x85 :i64 (lambda (a b) `(logxor ,a ,b)))
      ;; f32/f64 arithmetic
      (loop for (base vt) in '((#x92 :f32) (#xa0 :f64))
            do (let ((vt vt))
                 (def base vt (lambda (a b) `(+ ,a ,b)))
                 (def (+ base 1) vt (lambda (a b) `(- ,a ,b)))
                 (def (+ base 2) vt (lambda (a b) `(* ,a ,b)))
                 (def (+ base 3) vt (lambda (a b) `(/ ,a ,b)))
                 (def (+ base 4) vt (lambda (a b) `(cl-linux.kernel::fmin ,a ,b)))
                 (def (+ base 5) vt (lambda (a b) `(cl-linux.kernel::fmax ,a ,b)))
                 (def (+ base 6) vt (lambda (a b) `(float-sign ,b (abs ,a)))))))
    h))

(defparameter *unops*
  (let ((h (make-hash-table)))
    (flet ((def (op vt fn) (setf (gethash op h) (cons vt fn))))
      (def #x45 :i32 (lambda (a) `(cl-linux.kernel::b (= ,a 0))))
      (def #x50 :i32 (lambda (a) `(cl-linux.kernel::b (= ,a 0))))
      (def #x67 :i32 (lambda (a) `(cl-linux.kernel::i32.clz ,a)))
      (def #x68 :i32 (lambda (a) `(cl-linux.kernel::i32.ctz ,a)))
      (def #x69 :i32 (lambda (a) `(cl-linux.kernel::i32.popcnt ,a)))
      (def #x79 :i64 (lambda (a) `(cl-linux.kernel::i64.clz ,a)))
      (def #x7a :i64 (lambda (a) `(cl-linux.kernel::i64.ctz ,a)))
      (def #x7b :i64 (lambda (a) `(cl-linux.kernel::i64.popcnt ,a)))
      (def #xa7 :i32 (lambda (a) `(cl-linux.kernel::w32 ,a)))            ; i32.wrap_i64
      (def #xac :i64 (lambda (a) a))                        ; i64.extend_i32_s
      (def #xad :i64 (lambda (a) `(cl-linux.kernel::u32 ,a)))            ; i64.extend_i32_u
      (def #xc0 :i32 (lambda (a) `(sb-c::mask-signed-field 8 ,a)))
      (def #xc1 :i32 (lambda (a) `(sb-c::mask-signed-field 16 ,a)))
      (def #xc2 :i64 (lambda (a) `(sb-c::mask-signed-field 8 ,a)))
      (def #xc3 :i64 (lambda (a) `(sb-c::mask-signed-field 16 ,a)))
      (def #xc4 :i64 (lambda (a) `(sb-c::mask-signed-field 32 ,a)))
      ;; float unary
      (loop for (base vt) in '((#x8b :f32) (#x99 :f64))
            do (let ((vt vt))
                 (def base vt (lambda (a) `(abs ,a)))
                 (def (+ base 1) vt (lambda (a) `(- ,a)))
                 (def (+ base 2) vt (lambda (a) `(fceiling ,a)))
                 (def (+ base 3) vt (lambda (a) `(ffloor ,a)))
                 (def (+ base 4) vt (lambda (a) `(ftruncate ,a)))
                 (def (+ base 5) vt (lambda (a) `(fround ,a)))
                 (def (+ base 6) vt (lambda (a) `(cl-linux.kernel::fsqrt ,a ,(if (eq vt :f64) 'double-float 'single-float))))))
      ;; conversions
      (loop for (op vt bits signed) in '((#xa8 :i32 32 t) (#xa9 :i32 32 nil) (#xaa :i32 32 t) (#xab :i32 32 nil)
                                         (#xae :i64 64 t) (#xaf :i64 64 nil) (#xb0 :i64 64 t) (#xb1 :i64 64 nil))
            do (let ((bits bits) (signed signed))
                 (def op vt (lambda (a) `(cl-linux.kernel::trunc-checked ,a ,bits ,signed)))))
      (def #xb2 :f32 (lambda (a) `(coerce ,a 'single-float)))
      (def #xb3 :f32 (lambda (a) `(coerce (cl-linux.kernel::u32 ,a) 'single-float)))
      (def #xb4 :f32 (lambda (a) `(coerce ,a 'single-float)))
      (def #xb5 :f32 (lambda (a) `(coerce (cl-linux.kernel::u64 ,a) 'single-float)))
      (def #xb6 :f32 (lambda (a) `(coerce ,a 'single-float)))
      (def #xb7 :f64 (lambda (a) `(coerce ,a 'double-float)))
      (def #xb8 :f64 (lambda (a) `(coerce (cl-linux.kernel::u32 ,a) 'double-float)))
      (def #xb9 :f64 (lambda (a) `(coerce ,a 'double-float)))
      (def #xba :f64 (lambda (a) `(coerce (cl-linux.kernel::u64 ,a) 'double-float)))
      (def #xbb :f64 (lambda (a) `(coerce ,a 'double-float)))
      (def #xbc :i32 (lambda (a) `(cl-linux.kernel::bits<-f32 ,a)))
      (def #xbd :i64 (lambda (a) `(cl-linux.kernel::bits<-f64 ,a)))
      (def #xbe :f32 (lambda (a) `(cl-linux.kernel::f32<-bits ,a)))
      (def #xbf :f64 (lambda (a) `(cl-linux.kernel::f64<-bits ,a))))
    h))

(defparameter *loads*
  ;; opcode -> (result-type accessor conversion)
  '((#x28 :i32 sb-sys:signed-sap-ref-32) (#x29 :i64 sb-sys:signed-sap-ref-64)
    (#x2a :f32 sb-sys:sap-ref-single) (#x2b :f64 sb-sys:sap-ref-double)
    (#x2c :i32 sb-sys:signed-sap-ref-8) (#x2d :i32 sb-sys:sap-ref-8)
    (#x2e :i32 sb-sys:signed-sap-ref-16) (#x2f :i32 sb-sys:sap-ref-16)
    (#x30 :i64 sb-sys:signed-sap-ref-8) (#x31 :i64 sb-sys:sap-ref-8)
    (#x32 :i64 sb-sys:signed-sap-ref-16) (#x33 :i64 sb-sys:sap-ref-16)
    (#x34 :i64 sb-sys:signed-sap-ref-32) (#x35 :i64 sb-sys:sap-ref-32)))

(defparameter *stores*
  ;; opcode -> (accessor value-conversion)
  '((#x36 sb-sys:signed-sap-ref-32 nil) (#x37 sb-sys:signed-sap-ref-64 nil)
    (#x38 sb-sys:sap-ref-single nil) (#x39 sb-sys:sap-ref-double nil)
    (#x3a sb-sys:sap-ref-8 8) (#x3b sb-sys:sap-ref-16 16)
    (#x3c sb-sys:sap-ref-8 8) (#x3d sb-sys:sap-ref-16 16) (#x3e sb-sys:sap-ref-32 32)))

(defparameter *atomic-types*
  ;; In the order of the instructions: each operation has one of every kind
  '((:i32 32) (:i64 64) (:i32 8) (:i32 16) (:i64 8) (:i64 16) (:i64 32))
  "The result's type and the width in memory")

(defun translate-atomic (fs r)
  "An instruction with the prefix 0xfe (atomic.lisp)."
  (let ((sub (rd-uleb r)))
    (when (= sub #x03)                                                   ; atomic.fence
      (rd-u8 r)
      (emit fs '(cl-linux.kernel::atomic.fence))
      (return-from translate-atomic))
    (unless (or (<= sub #x02) (<= #x10 sub #x4e)) (error "unsupported opcode #xfe #x~2,'0x" sub))
    (rd-uleb r)
    (let ((off (rd-offset r)))
      (flet ((address (a) `(cl-linux.kernel::ea ,a ,off))
             (push-value (vt bits form)
               (push-expr fs vt (cond ((and (eq vt :i32) (= bits 32)) `(cl-linux.kernel::w32 ,form))
                                      ((= bits 64) `(cl-linux.kernel::w64 ,form))
                                      (t form)))))
        (case sub
          (#x00 (let* ((count (spop fs)) (a (spop fs)))
                  (push-expr fs :i32 `(cl-linux.kernel::atomic-notify ,(address a) (cl-linux.kernel::u32 ,count)))))
          ((#x01 #x02) (let* ((timeout (spop fs)) (expected (spop fs)) (a (spop fs)))
                         (push-expr fs :i32 `(cl-linux.kernel::atomic-wait ,(if (= sub #x01) 32 64) ,(address a) ,expected ,timeout))))
          (t (multiple-value-bind (operation type) (floor (- sub #x10) 7)
               (destructuring-bind (vt bits) (nth type *atomic-types*)
                 (case operation
                   (0 (push-value vt bits `(cl-linux.kernel::atomic.load ,bits cl-linux.kernel::mem ,(address (spop fs)))))
                   (1 (let* ((v (spop fs)) (a (spop fs)))
                        (emit fs `(cl-linux.kernel::atomic.store ,bits cl-linux.kernel::mem ,(address a) ,v))))
                   (8 (let* ((new (spop fs)) (expected (spop fs)) (a (spop fs)))
                        (push-value vt bits `(cl-linux.kernel::atomic.cmpxchg ,bits ,(if (eq vt :i32) 32 64) cl-linux.kernel::mem
                                                                              ,(address a) ,expected ,new))))
                   (t (let* ((v (spop fs)) (a (spop fs)))
                        (push-value vt bits `(cl-linux.kernel::atomic.rmw ,(nth (- operation 2) '(+ - logand logior logxor :xchg))
                                                                          ,bits cl-linux.kernel::mem ,(address a) ,v)))))))))))))

(defun call-form (fs index args)
  (let ((nimp (module-num-imported-funcs (fs-module fs))))
    (if (< index nimp)
        `(cl-linux.kernel::host-call ,index ,@args)
        `(,(func-name index) ,@args))))

(defun push-call-results (fs results form)
  (case (length results)
    (0 (emit fs form))
    (1 (push-expr fs (first results) form))
    (t (let ((vs (mapcar (lambda (vt) (new-var fs vt)) results)))
         (emit fs `(multiple-value-setq ,vs ,form))
         (dolist (v vs) (spush fs v))))))

(defparameter *split-bytes* 65536
  "Functions of more bytes of wasm than this are split into several (split-body; nil: none).
   Calling a piece costs: the interpreter's loop is to stay whole, in a function of its own (43 KB) or as a piece (*loop-size*).")

(defun translate-function (m f)
  "Return function f (a func struct) as a defun form. The second value is the list of unsupported instructions, the
   third the defuns of the pieces it calls, when it is large enough to be split (*split-bytes*)."
  (let* ((ft (aref (module-types m) (func-type f)))
         (params (functype-params ft))
         (results (functype-results ft))
         (fs (make-fstate :module m))
         (r (make-rd (func-octets m f) (func-body-start f)))
         (end (func-body-end f))
         (local-types (append params
                              (loop for (n . vt) in (func-locals f)
                                    append (make-list n :initial-element vt))))
         (local-syms (loop for i from 0 below (length local-types) collect (wk-sym "V~d" i)))
         (locals (coerce local-syms 'vector))
         (ltypes (coerce local-types 'vector))
         (fname (wk-sym "FN")))
    (loop for s in local-syms for vt in local-types
          do (setf (gethash s (fs-locals fs)) t
                   (gethash s (fs-var-types fs)) vt))
    (push (make-label :kind :function :name fname :height 0 :results results) (fs-labels fs))
    (loop
      (when (>= (rd-pos r) end) (return))
      (let ((op (rd-u8 r)))
        ;; skipping unreachable code: only count the nesting; decode instructions and discard them
        (if (plusp (fs-unreachable fs))
            (progn
              (case op
                ((#x02 #x03 #x04) (blocktype fs r) (incf (fs-unreachable fs)))
                (#x05 (when (= (fs-unreachable fs) 1) (do-else fs)))
                (#x0b (if (= (fs-unreachable fs) 1)
                          (when (do-end fs) (return))
                          (decf (fs-unreachable fs))))
                (t (skip-immediates fs r op))))
            (translate-op fs r op locals ltypes))
        (when (and (= op #x0b) (null (rest (fs-labels fs))) (>= (rd-pos r) end))
          (return))))
    ;; end of the function body: return the values on the stack
    (let* ((ret (if (zerop (fs-unreachable fs))
                    `((values ,@(speekn fs (length results))))
                    nil))
           (body (body-forms (fs-forms fs)))
           (name (func-name (func-index f)))
           (typed-locals (mapcar #'cons local-syms local-types))
           (params (subseq typed-locals 0 (length params)))
           (locals (nthcdr (length params) typed-locals))
           (pieces '()))
      (when (and *split-bytes* (> (- end (func-body-start f)) *split-bytes*))
        (multiple-value-setq (body pieces) (split-body fs name fname body ret params locals results)))
      (values (function-form name params locals (reverse (fs-vars fs)) body ret
                             (lambda (body) `(block ,fname (tagbody ,@body) ,@ret)))
              (fs-unsupported fs)
              pieces))))

(defun function-form (name params locals temps body ret wrap)
  "The defun of a function: its params, locals and temps are lists of (symbol . valtype). wrap makes its
   last form from the list of statements body; ret are the forms after them, for what they read."
  (flet ((types (vars) (loop for (s . vt) in vars collect `(type ,(lisp-type vt) ,s))))
    (multiple-value-bind (body temps) (scope-temps body ret temps)
      `(defun ,name ,(mapcar #'car params)
         (declare (optimize (speed 1) (safety 0) (debug 0)) ,@(types params))
         (let* ((cl-linux.kernel::%k cl-linux.kernel::*k*) (cl-linux.kernel::mem cl-linux.kernel::**mem**))
           (declare (ignorable cl-linux.kernel::%k cl-linux.kernel::mem) (type sb-sys:system-area-pointer cl-linux.kernel::mem))
           ,(nest-bindings (append locals temps) (funcall wrap body)))))))

;;; ---- Splitting a huge function ----
;;; The heap SBCL's compiler needs grows with the function: 470 MB live for the largest one of the kernel (kwemu's
;;; emitOp, 200 KB of wasm), which the default heap (1 GB) cannot copy. The body of such a function is cut into
;;; pieces, functions of their own that it calls. A piece is a run of statements without a tag between them:
;;;   - The variables it shares with the rest are its arguments (and the function's parameters it uses, and in a loop
;;;     the locals); those it sets are returned, and set by the caller.
;;;   - A branch that leaves it returns a number, by which the caller branches (0: it ran to its end).
;;; A loop is a piece as a whole if it is not too large (*loop-size*), so that its passes make no calls.

(defparameter *piece-size* 40000 "How large a piece is at most, in conses of its statements (larger: a statement with none inside it, and a loop, see *loop-size*)")
(defparameter *piece-min* 2000 "Runs of statements smaller than this stay where they are: the call would be as large")

(defun cons-count (x)
  (loop while (consp x) sum (1+ (cons-count (pop x)))))

(defun map-symbols (function x)
  "Call function on every symbol in x, as often as it is there."
  (cond ((consp x) (loop for y = x then (cdr y) while (consp y) do (map-symbols function (car y))))
        ((and x (symbolp x)) (funcall function x))))

(defun map-assigned (function x)
  "Call function on every variable x sets."
  (when (consp x)
    (case (first x)
      ((setq psetq) (loop for (v nil) on (rest x) by #'cddr do (funcall function v)))
      (multiple-value-setq (mapc function (second x))))
    (loop for y = x then (cdr y) while (consp y) do (map-assigned function (car y)))))

(defparameter *loop-size* 80000
  "How large a loop is at most, in conses, to be a piece as a whole when it is larger than *piece-size*. Cut, it calls pieces at
   every pass: that of kwemu's interpreter (66,000 conses in Linux 7.4), when it was still a part of user_mode_loop (*inlined*), passed
   them up to 79 variables for each of the guest's instructions, and took more than twice the time.")

(defun loop-p (x) (and (eq (first x) 'tagbody) (some #'atom (rest x))))

(defun split-body (fs name fname body ret params locals results)
  "Cut pieces out of the statements body of function name (its block: fname), followed by the forms ret. Returns the
   body that calls them, and their defuns. params and locals are lists of (symbol . valtype)."
  (let ((code (new-var fs :i32 "R"))
        ;; what the function returns, when a piece returns from it
        (values (mapcar (lambda (vt) (new-var fs vt "R")) results))
        (types (make-hash-table :test 'eq))
        (total (make-hash-table :test 'eq))
        (pieces '()))
    (loop for (v . vt) in (append params locals (fs-vars fs)) do (setf (gethash v types) vt))
    (flet ((mention (v) (when (gethash v types) (incf (gethash v total 0)))))
      (map-symbols #'mention body)
      (map-symbols #'mention ret))
    (labels ((piece (statements in-loop)
               (let ((here (make-hash-table :test 'eq)) (set (make-hash-table :test 'eq)) (order '())
                     (labels (make-hash-table :test 'eq)) (exits '())
                     (block (wk-sym "PIECE")) (piece-name (wk-sym "~a/~d" name (1+ (length pieces)))))
                 (map-symbols (lambda (v)
                                (when (and (gethash v types) (= 1 (incf (gethash v here 0)))) (push v order)))
                              statements)
                 (map-assigned (lambda (v) (setf (gethash v set) t)) statements)
                 (labels ((find-labels (x)
                            (when (consp x)
                              (when (eq (first x) 'block) (setf (gethash (second x) labels) t))
                              (when (eq (first x) 'tagbody)
                                (dolist (s (rest x)) (when (atom s) (setf (gethash s labels) t))))
                              (loop for y = x then (cdr y) while (consp y) do (find-labels (car y)))))
                          (leave (form)
                            (let ((k (or (position form exits :test #'equal)
                                         (prog1 (length exits) (setf exits (append exits (list form)))))))
                              `(return-from ,block ,(1+ k))))
                          (rewrite (x)
                            (cond ((atom x) x)
                                  ((and (member (first x) '(go return-from)) (not (gethash (second x) labels)))
                                   (if (eq (second x) fname)
                                       `(progn ,@(when values
                                                   `((psetq ,@(mapcan #'list values (rest (third x))))))
                                               ,(leave `(return-from ,fname (values ,@values))))
                                       (leave x)))
                                  (t (mapcar #'rewrite x)))))
                   (find-labels statements)
                   (let* ((statements (mapcar #'rewrite statements))
                          (typed (lambda (v) (cons v (gethash v types))))
                          (outside (lambda (v) (> (gethash v total) (gethash v here))))
                          ;; In a loop, a local may hold what the last pass left in it. (A temporary is always set
                          ;; before it is read.)
                          (kept (lambda (v) (or (funcall outside v) (and in-loop (assoc v (append params locals))))))
                          (args (remove-if-not (lambda (v) (or (funcall kept v) (assoc v params))) (reverse order)))
                          (own (set-difference order args))
                          (outs (append (remove-if-not (lambda (v) (and (gethash v set) (funcall kept v))) args)
                                        (when (find fname exits :key #'second) values)))
                          (own (append own (intersection values outs))))
                     (push (function-form
                            piece-name (mapcar typed args)
                            (mapcar typed (remove-if-not (lambda (v) (assoc v locals)) own))
                            (mapcar typed (remove-if (lambda (v) (assoc v locals)) own))
                            statements outs
                            (lambda (body)
                              `(let ((,code (block ,block ,@body 0)))
                                 (declare (type ,(lisp-type :i32) ,code))
                                 (values ,code ,@outs))))
                           pieces)
                     `((multiple-value-setq (,code ,@outs) (,piece-name ,@args))
                       ,@(when exits
                           `((case ,code
                               ,@(loop for e in exits for k from 1 collect `(,k ,e))))))))))
             (run (statements in-loop)
               ;; statements: a run without tags
               (let ((out '()) (group '()) (size 0))
                 (flet ((flush ()
                          (setf out (if (< size *piece-min*)
                                        (append group out)
                                        (revappend (piece (reverse group) in-loop) out))
                                group '() size 0)))
                   (dolist (s statements)
                     (let ((n (cons-count s)))
                       (when (> (+ size n) *piece-size*) (flush))
                       (cond ((<= n *piece-size*) (push s group) (incf size n))
                             ((and (loop-p s) (<= n *loop-size*)) (setf out (revappend (piece (list s) in-loop) out)))
                             (t (push (inside s in-loop) out)))))
                   (flush))
                 (nreverse out)))
             (inside (s in-loop)
               (case (first s)
                 (progn `(progn ,@(run (rest s) in-loop)))
                 (block `(block ,(second s) ,@(run (cddr s) in-loop)))
                 (if `(if ,(second s) ,@(mapcar (lambda (arm) (inside arm in-loop)) (cddr s))))
                 (tagbody `(tagbody ,@(loop with rest = (rest s)
                                            while rest
                                            if (atom (first rest)) collect (pop rest)
                                              else append (let ((end (or (position-if #'atom rest) (length rest))))
                                                            (prog1 (run (subseq rest 0 end) t)
                                                              (setf rest (nthcdr end rest)))))))
                 (t s))))
      (let ((new (run body nil)))
        (values new (reverse pieces))))))

;;; ---- Binding temporaries where they are set ----
;;; A variable of the function-wide let starts as 0, and SBCL keeps those stores: hundreds of instructions at every
;;; call of a function that may do little else (a module of kwemu's JIT is called for a few guest instructions).
;;; A temporary set once is bound by a let at that place instead, when everything that reads it follows in the same
;;; run of statements: a list of statements of a progn, a block or a tagbody, up to a tag. Nothing can read it before
;;; then, and it is set at the same point as before.

(defparameter *scope-depth* 400
  "How deep the lets of scope-temps nest, at most; past it, temporaries stay in the function-wide let. The compiler
   recurses into them: 1,600 exhaust a 2 MB stack (a main thread's), and the kernel's functions want 349.")

(defstruct (temp-use (:conc-name tu-))
  (sets 0) set-at run-end           ; how often it is set; where, and where the run of that statement ends
  first-read last-read)

(defun setq-form-p (x) (and (consp x) (eq (first x) 'setq) (= (length x) 3)))

(defun map-runs (function form)
  "Call function on each run of statements directly in form (a statement)."
  (when (consp form)
    (flet ((runs (list)
             (loop with run = '()
                   for s in list
                   do (if (atom s)
                          (progn (when run (funcall function (nreverse run))) (setf run '()))
                          (push s run))
                   finally (when run (funcall function (nreverse run))))))
      (case (first form)
        ((progn tagbody) (runs (rest form)))
        (block (runs (cddr form)))))))

(defun temp-uses (body ret vars)
  "How the variables vars are used in the statements body and then in the forms ret: variable -> temp-use."
  (let ((uses (make-hash-table :test 'eq)) (pos 0))
    (dolist (v vars) (setf (gethash (car v) uses) (make-temp-use)))
    (labels ((note-set (v)
               (let ((u (gethash v uses)))
                 (when u (incf (tu-sets u)) (setf (tu-set-at u) (incf pos)))
                 u))
             (expr (x)
               (cond ((consp x)
                      (case (first x)
                        ((setq psetq)
                         (loop for (nil val) on (rest x) by #'cddr do (expr val))
                         (loop for (v nil) on (rest x) by #'cddr do (note-set v)))
                        (multiple-value-setq (expr (third x)) (mapc #'note-set (second x)))
                        (if (expr (second x)) (mapc #'statement (cddr x)))
                        ((progn block tagbody) (statement x))
                        (t (loop for y = x then (cdr y) while (consp y) do (expr (car y))))))
                     ((and x (symbolp x))
                      (let ((u (gethash x uses)))
                        (when u
                          (incf pos)
                          (unless (tu-first-read u) (setf (tu-first-read u) pos))
                          (setf (tu-last-read u) pos))))))
             (statement (x)
               (if (and (consp x) (member (first x) '(progn block tagbody)))
                   (map-runs #'run x)
                   (expr x)))
             (run (statements)
               (let ((set '()))
                 (dolist (s statements)
                   (statement s)
                   (when (setq-form-p s)
                     (let ((u (gethash (second s) uses))) (when u (push u set)))))
                 (dolist (u set) (setf (tu-run-end u) pos)))))
      (run body)
      (mapc #'expr ret))
    uses))

(defun scope-temps (body ret vars)
  "body (a list of statements, followed by the forms ret) with the temporaries among vars, a list of
   (symbol . valtype), that can be bound where they are set bound there. Also returns the vars left to declare."
  (let ((uses (temp-uses body ret vars))
        (types (make-hash-table :test 'eq))
        (bound (make-hash-table :test 'eq)))
    (loop for (v . vt) in vars do (setf (gethash v types) vt))
    (labels ((scoped-p (s)
               (and (setq-form-p s)
                    (let ((u (gethash (second s) uses)))
                      (and u (= (tu-sets u) 1) (tu-run-end u)
                           (or (null (tu-first-read u))
                               (and (> (tu-first-read u) (tu-set-at u))
                                    (<= (tu-last-read u) (tu-run-end u))))))))
             (run (statements depth)
               (loop with out = '()
                     for (s . more) on statements
                     do (if (and (< depth *scope-depth*) (scoped-p s))
                            (destructuring-bind (v val) (rest s)
                              (setf (gethash v bound) t)
                              (return (nreconc out `((let ((,v ,val))
                                                       (declare (type ,(lisp-type (gethash v types)) ,v) (ignorable ,v))
                                                       ,@(run more (1+ depth)))))))
                            (push (statement s depth) out))
                     finally (return (nreverse out))))
             (statement (x depth)
               (if (atom x)
                   x
                   (case (first x)
                     (progn `(progn ,@(run (rest x) depth)))
                     (block `(block ,(second x) ,@(run (cddr x) depth)))
                     (tagbody `(tagbody ,@(let ((out '()))
                                            (loop with rest = (rest x)
                                                  while rest
                                                  do (if (atom (first rest))
                                                         (push (pop rest) out)
                                                         (let ((end (position-if #'atom rest)))
                                                           (dolist (s (run (subseq rest 0 end) depth)) (push s out))
                                                           (setf rest (and end (nthcdr end rest))))))
                                            (nreverse out))))
                     (if `(if ,(second x) ,@(mapcar (lambda (y) (statement y depth)) (cddr x))))
                     (t x)))))
      (let ((new (run body 0)))
        (values new (remove-if (lambda (v) (gethash (car v) bound)) vars))))))

;;; With thousands of variables in a single let, SBCL's type propagation (which finds a variable's position
;;; with nth) slows down quadratically in the number of variables. Split them into nested lets of *let-chunk*
;;; each.
(defparameter *let-chunk* 50)

(defun nest-bindings (vars body)
  (if (null vars)
      body
      (let ((chunk (subseq vars 0 (min *let-chunk* (length vars))))
            (rest (nthcdr *let-chunk* vars)))
        `(let ,(loop for (s . vt) in chunk collect `(,s ,(zero-of vt)))
           (declare ,@(loop for (s . vt) in chunk collect `(type ,(lisp-type vt) ,s)))
           ,(nest-bindings rest body)))))

(defun skip-immediates (fs r op)
  "Skip the immediates of an instruction in unreachable code."
  (declare (ignore fs))
  (case op
    ((#x0c #x0d #x10 #x20 #x21 #x22 #x23 #x24 #x25 #x26 #xd2) (rd-uleb r))
    (#x0e (loop repeat (1+ (rd-uleb r)) do (rd-uleb r)))
    (#x11 (rd-uleb r) (rd-uleb r))
    (#x1c (loop repeat (rd-uleb r) do (rd-u8 r)))
    ((#x3f #x40) (rd-u8 r))
    (#x41 (rd-sleb r 32))
    (#x42 (rd-sleb r 64))
    (#x43 (rd-u32le r))
    (#x44 (rd-u64le r))
    (#xd0 (rd-u8 r))
    (#xfc (let ((sub (rd-uleb r)))
            (case sub
              (8 (rd-uleb r) (rd-u8 r))
              (9 (rd-uleb r))
              (10 (rd-u8 r) (rd-u8 r))
              (11 (rd-u8 r))
              ((12 14) (rd-uleb r) (rd-uleb r))
              ((13 15 16 17) (rd-uleb r)))))
    (#xfe (if (= (rd-uleb r) #x03) (rd-u8 r) (progn (rd-uleb r) (rd-uleb r))))
    (t (when (<= #x28 op #x3e) (rd-uleb r) (rd-uleb r)))))

(defun rd-offset (r)
  "The offset of a load or store. With one of more than 32 bits, the address might lie past what is reserved for the memory."
  (let ((off (rd-uleb r)))
    (unless (typep off '(unsigned-byte 32)) (error "an offset of more than 32 bits: ~d" off))
    off))

(defun translate-op (fs r op locals ltypes)
  (declare (ignorable ltypes))
  (let ((m (fs-module fs)))
    (cond
      ;; ---- control ----
      ((= op #x00) (emit fs '(cl-linux.kernel::trap "unreachable")) (set-unreachable fs))
      ((= op #x01))
      ((= op #x02) (multiple-value-bind (p rs) (blocktype fs r) (enter-label fs :block p rs)))
      ((= op #x03) (multiple-value-bind (p rs) (blocktype fs r) (enter-label fs :loop p rs)))
      ((= op #x04) (multiple-value-bind (p rs) (blocktype fs r)
                     (let ((c (spop fs))) (enter-label fs :if p rs c))))
      ((= op #x05) (do-else fs))
      ((= op #x0b) (do-end fs))
      ((= op #x0c) (emit fs (branch-form fs (label-at fs (rd-uleb r)))) (set-unreachable fs))
      ((= op #x0d) (let* ((lb (label-at fs (rd-uleb r))) (c (spop fs)))
                     (emit fs `(when (/= ,c 0) ,(branch-form fs lb)))))
      ((= op #x0e) (let* ((n (rd-uleb r))
                          (targets (loop repeat n collect (rd-uleb r)))
                          (default (rd-uleb r))
                          (i (spop fs)))
                     (emit fs `(case ,i
                                 ,@(loop for d in targets for k from 0
                                         collect `(,k ,(branch-form fs (label-at fs d))))
                                 (t ,(branch-form fs (label-at fs default)))))
                     (set-unreachable fs)))
      ((= op #x0f) (emit fs (branch-form fs (car (last (fs-labels fs))))) (set-unreachable fs))
      ((= op #x10) (let* ((idx (rd-uleb r))
                          (ft (func-type-of m idx))
                          (args (spopn fs (length (functype-params ft)))))
                     (push-call-results fs (functype-results ft) (call-form fs idx args))))
      ((= op #x11) (let* ((ft (aref (module-types m) (rd-uleb r)))
                          (_tab (rd-uleb r))
                          (i (spop fs))
                          (args (spopn fs (length (functype-params ft)))))
                     (declare (ignore _tab))
                     (push-call-results fs (functype-results ft)
                                        `(funcall (the function (cl-linux.kernel::table-function ,i ,(type-number ft))) ,@args))))
      ;; ---- parametric ----
      ((= op #x1a) (spop fs))
      ((or (= op #x1b) (= op #x1c))
       (when (= op #x1c) (loop repeat (rd-uleb r) do (rd-u8 r)))
       (let* ((c (spop fs)) (b (spop fs)) (a (spop fs))
              ;; a select between constants has no known type, so use i64 (it also holds i32 values)
              (vt (or (gethash a (fs-var-types fs)) (gethash b (fs-var-types fs)) :i64)))
         (push-expr fs vt `(if (/= ,c 0) ,a ,b))))
      ;; ---- variables ----
      ;; local.get pushes the variable itself. Before a reassignment (local.set/tee) or block entry, any
      ;; occurrence of the same variable still on the stack is copied into a temporary
      ((= op #x20) (spush fs (aref locals (rd-uleb r))))
      ((= op #x21) (let* ((v (aref locals (rd-uleb r))) (x (spop fs)))
                     (materialize-if fs (lambda (y) (mentions-p y v)))
                     (unless (eq x v) (emit fs `(setq ,v ,x)))))
      ((= op #x22) (let* ((v (aref locals (rd-uleb r))) (x (first (fs-stack fs))))
                     (materialize-if fs (lambda (y) (mentions-p y v)) :skip-top t)
                     (unless (eq x v) (emit fs `(setq ,v ,x)))
                     (setf (first (fs-stack fs)) v)))
      ((= op #x23) (let* ((i (rd-uleb r))
                          (vt (global-type (nth i (module-globals m)))))
                     (push-expr fs vt `(cl-linux.kernel::global ,i))))
      ((= op #x24) (emit fs `(setf (cl-linux.kernel::global ,(rd-uleb r)) ,(spop fs))))
      ;; ---- memory ----
      ((assoc op *loads*)
       (destructuring-bind (vt acc) (rest (assoc op *loads*))
         (rd-uleb r)
         (let ((off (rd-offset r)) (a (spop fs)))
           (push-expr fs vt `(,acc cl-linux.kernel::mem (cl-linux.kernel::ea ,a ,off))))))
      ((assoc op *stores*)
       (destructuring-bind (acc bits) (rest (assoc op *stores*))
         (rd-uleb r)
         (let* ((off (rd-offset r)) (v (spop fs)) (a (spop fs)))
           (emit fs `(setf (,acc cl-linux.kernel::mem (cl-linux.kernel::ea ,a ,off))
                           ,(if bits `(ldb (byte ,bits 0) ,v) v))))))
      ((= op #x3f) (rd-u8 r) (push-expr fs :i32 'cl-linux.kernel::**mem-pages**))
      ((= op #x40) (rd-u8 r) (push-expr fs :i32 `(cl-linux.kernel::memory-grow ,(spop fs))))
      ;; ---- constants ----
      ((= op #x41) (spush fs (rd-sleb r 32)))
      ((= op #x42) (spush fs (rd-sleb r 64)))
      ((= op #x43) (push-expr fs :f32 `(cl-linux.kernel::f32<-bits ,(rd-u32le r))))
      ((= op #x44) (push-expr fs :f64 `(cl-linux.kernel::f64<-bits ,(cl-linux.kernel::w64 (rd-u64le r)))))
      ;; ---- numeric ----
      ((gethash op *binops*)
       (destructuring-bind (vt . fn) (gethash op *binops*)
         (let* ((b (spop fs)) (a (spop fs)))
           (if (member op '(#x6d #x6e #x6f #x70 #x7f #x80 #x81 #x82)) ; division may trap
               (push-expr fs vt (funcall fn a b))
               (push-pure fs vt (funcall fn a b))))))
      ((gethash op *unops*)
       (destructuring-bind (vt . fn) (gethash op *unops*)
         (if (<= #xa8 op #xb1)                                   ; float-to-int may trap
             (push-expr fs vt (funcall fn (spop fs)))
             (push-pure fs vt (funcall fn (spop fs))))))
      ;; ---- 0xFC prefix ----
      ((= op #xfc)
       (let ((sub (rd-uleb r)))
         (case sub
           ((0 1 2 3) (push-expr fs :i32 `(cl-linux.kernel::trunc-sat ,(spop fs) 32 ,(evenp sub))))
           ((4 5 6 7) (push-expr fs :i64 `(cl-linux.kernel::trunc-sat ,(spop fs) 64 ,(evenp sub))))
           (8 (let ((segment (rd-uleb r)))
                (rd-u8 r)
                (let* ((n (spop fs)) (s (spop fs)) (d (spop fs)))
                  (emit fs `(cl-linux.kernel::memory-init ,segment ,d ,s ,n)))))
           ;; data.drop: the segment stays readable, in the module's octets
           (9 (rd-uleb r))
           (10 (rd-u8 r) (rd-u8 r)
            (let* ((n (spop fs)) (s (spop fs)) (d (spop fs)))
              (emit fs `(cl-linux.kernel::memory-copy ,d ,s ,n))))
           (11 (rd-u8 r)
            (let* ((n (spop fs)) (v (spop fs)) (d (spop fs)))
              (emit fs `(cl-linux.kernel::memory-fill ,d ,v ,n))))
           (t (pushnew (list :fc sub) (fs-unsupported fs) :test #'equal)
            (emit fs `(cl-linux.kernel::trap ,(format nil "unsupported 0xfc ~d" sub)))))))
      ((= op #xfe) (translate-atomic fs r))
      (t (pushnew op (fs-unsupported fs))
         (error "unsupported opcode #x~2,'0x at ~d" op (1- (rd-pos r)))))))
