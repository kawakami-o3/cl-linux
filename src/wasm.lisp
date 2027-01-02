;;;; WebAssembly binary parser.
;;;; Function bodies are recorded only as byte ranges; instructions are decoded at translation time
;;;; (translate.lisp).

(in-package :cl-linux)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct (rd (:constructor make-rd (bytes &optional (pos 0))))
  (bytes nil :type octets)
  (pos 0 :type fixnum))

(declaim (inline rd-u8))
(defun rd-u8 (r)
  (prog1 (aref (rd-bytes r) (rd-pos r))
    (incf (rd-pos r))))

(defun rd-uleb (r)
  (loop with result = 0
        for shift from 0 by 7
        for b = (rd-u8 r)
        do (setf result (logior result (ash (logand b #x7f) shift)))
        when (< b #x80) return result))

(defun rd-sleb (r bits)
  "Read a signed LEB128 and return it as a bits-wide signed integer."
  (loop with result = 0
        for shift from 0 by 7
        for b = (rd-u8 r)
        do (setf result (logior result (ash (logand b #x7f) shift)))
        when (< b #x80)
          do (when (logbitp 6 b)
               (setf result (- result (ash 1 (+ shift 7)))))
             (return (sb-c::mask-signed-field bits result))))

(defun rd-u32le (r)
  (let ((v 0))
    (dotimes (i 4 v)
      (setf v (logior v (ash (rd-u8 r) (* 8 i)))))))

(defun rd-u64le (r)
  (let ((v 0))
    (dotimes (i 8 v)
      (setf v (logior v (ash (rd-u8 r) (* 8 i)))))))

(defun rd-name (r)
  (let* ((n (rd-uleb r))
         (start (rd-pos r)))
    (setf (rd-pos r) (+ start n))
    (sb-ext:octets-to-string (rd-bytes r) :start start :end (+ start n) :external-format :utf-8)))

(defun rd-vec (r fn)
  (loop repeat (rd-uleb r) collect (funcall fn r)))

(defun valtype (b)
  (ecase b
    (#x7f :i32) (#x7e :i64) (#x7d :f32) (#x7c :f64) (#x7b :v128)
    (#x70 :funcref) (#x6f :externref)))

(defstruct functype params results)
(defun type-number (ft)
  "A number for a function's type: the same for the same type in any module, and never 0. Signals an error for a
   type that has none: one with several results, with vectors or references, or with too many parameters."
  (flet ((digit (vt) (or (position vt '(nil :i32 :i64 :f32 :f64)) (error "no number for a function type with ~a" vt))))
    (when (rest (functype-results ft)) (error "no number for a function type with several results"))
    ;; Digits from 1 to 4 in base 4: also lists of different lengths differ
    (let ((n (+ 1 (digit (first (functype-results ft)))
                (* 5 (reduce (lambda (n vt) (+ (* 4 n) (digit vt))) (functype-params ft) :initial-value 0)))))
      (unless (typep n '(unsigned-byte 32)) (error "no number for a function type with ~d parameters" (length (functype-params ft))))
      n)))
(defstruct import module name kind desc)
(defstruct global type mutable init)
(defstruct func index type locals body-start body-end
  code)                                 ; the octets its body is in; nil: the module's (only outline makes others)
(defstruct elem mode table offset funcs)
(defstruct data mode offset start end)
(defstruct limits min max shared mem64)

(defstruct module
  (bytes nil :type octets)
  types imports
  (num-imported-funcs 0)
  import-func-types
  funcs tables memories globals exports start elems datas customs)

(defun rd-limits (r)
  (let ((flag (rd-u8 r)))
    (make-limits :min (rd-uleb r)
                 :max (when (logbitp 0 flag) (rd-uleb r))
                 :shared (logbitp 1 flag)
                 :mem64 (logbitp 2 flag))))

(defun rd-const-expr (r)
  "Read a constant expression as a list of (op value), up to end (0x0b)."
  (loop for op = (rd-u8 r)
        until (= op #x0b)
        collect (ecase op
                  (#x41 (list :i32.const (rd-sleb r 32)))
                  (#x42 (list :i64.const (rd-sleb r 64)))
                  (#x43 (list :f32.const (rd-u32le r)))
                  (#x44 (list :f64.const (rd-u64le r)))
                  (#x23 (list :global.get (rd-uleb r)))
                  (#xd2 (list :ref.func (rd-uleb r)))
                  (#xd0 (list :ref.null (rd-u8 r))))))

(defun rd-functype (r)
  (assert (= (rd-u8 r) #x60))
  (make-functype :params (rd-vec r (lambda (r) (valtype (rd-u8 r))))
                 :results (rd-vec r (lambda (r) (valtype (rd-u8 r))))))

(defun rd-import (r)
  (let* ((mod (rd-name r)) (name (rd-name r)) (kind (rd-u8 r)))
    (make-import :module mod :name name
                 :kind (ecase kind (0 :func) (1 :table) (2 :memory) (3 :global))
                 :desc (ecase kind
                         (0 (rd-uleb r))
                         (1 (list (valtype (rd-u8 r)) (rd-limits r)))
                         (2 (rd-limits r))
                         (3 (list (valtype (rd-u8 r)) (rd-u8 r)))))))

(defun rd-elem (r)
  (let ((flags (rd-uleb r)))
    (flet ((funcidxs () (rd-vec r #'rd-uleb))
           (exprs () (rd-vec r #'rd-const-expr)))
      (ecase flags
        (0 (let ((off (rd-const-expr r)))
             (make-elem :mode :active :table 0 :offset off :funcs (funcidxs))))
        (1 (rd-u8 r) (make-elem :mode :passive :funcs (funcidxs)))
        (2 (let* ((tab (rd-uleb r)) (off (rd-const-expr r)))
             (rd-u8 r)
             (make-elem :mode :active :table tab :offset off :funcs (funcidxs))))
        (3 (rd-u8 r) (make-elem :mode :declarative :funcs (funcidxs)))
        (4 (let ((off (rd-const-expr r)))
             (make-elem :mode :active :table 0 :offset off :funcs (exprs))))
        (5 (rd-u8 r) (make-elem :mode :passive :funcs (exprs)))
        (6 (let* ((tab (rd-uleb r)) (off (rd-const-expr r)))
             (rd-u8 r)
             (make-elem :mode :active :table tab :offset off :funcs (exprs))))
        (7 (rd-u8 r) (make-elem :mode :declarative :funcs (exprs)))))))

(defun rd-data (r)
  (let* ((flags (rd-uleb r))
         (mode (if (= flags 1) :passive :active))
         (off (case flags
                (0 (rd-const-expr r))
                (2 (rd-uleb r) (rd-const-expr r))))
         (n (rd-uleb r))
         (start (rd-pos r)))
    (setf (rd-pos r) (+ start n))
    (make-data :mode mode :offset off :start start :end (+ start n))))

(defun read-file-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun read-module (path)
  (read-module-octets (read-file-octets path)))

(defun read-module-octets (bytes)
  "Parse a wasm module from a vector of octets."
  (let* ((r (make-rd bytes))
         (m (make-module :bytes bytes))
         (func-types nil))
    (assert (= (rd-u32le r) #x6d736100) () "not a wasm module")
    (assert (= (rd-u32le r) 1) () "unsupported wasm version")
    (loop while (< (rd-pos r) (length bytes))
          do (let* ((id (rd-u8 r))
                    (size (rd-uleb r))
                    (end (+ (rd-pos r) size)))
               (case id
                 (0 (let ((name (rd-name r)))
                      (push (list name (rd-pos r) end) (module-customs m))))
                 (1 (setf (module-types m) (coerce (rd-vec r #'rd-functype) 'vector)))
                 (2 (setf (module-imports m) (rd-vec r #'rd-import))
                  (let ((fimps (remove :func (module-imports m) :key #'import-kind :test-not #'eq)))
                    (setf (module-num-imported-funcs m) (length fimps)
                          (module-import-func-types m) (map 'vector #'import-desc fimps))))
                 (3 (setf func-types (rd-vec r #'rd-uleb)))
                 (4 (setf (module-tables m)
                          (rd-vec r (lambda (r) (list (valtype (rd-u8 r)) (rd-limits r))))))
                 (5 (setf (module-memories m) (rd-vec r #'rd-limits)))
                 (6 (setf (module-globals m)
                          (rd-vec r (lambda (r)
                                      (make-global :type (valtype (rd-u8 r))
                                                   :mutable (= 1 (rd-u8 r))
                                                   :init (rd-const-expr r))))))
                 (7 (setf (module-exports m)
                          (rd-vec r (lambda (r)
                                      (list (rd-name r)
                                            (ecase (rd-u8 r) (0 :func) (1 :table) (2 :memory) (3 :global))
                                            (rd-uleb r))))))
                 (8 (setf (module-start m) (rd-uleb r)))
                 (9 (setf (module-elems m) (rd-vec r #'rd-elem)))
                 (10 (let ((base (module-num-imported-funcs m)))
                       (setf (module-funcs m)
                             (coerce
                              (loop for i from 0
                                    for ti in func-types
                                    repeat (rd-uleb r)
                                    collect (let* ((sz (rd-uleb r))
                                                   (fend (+ (rd-pos r) sz))
                                                   (locals (rd-vec r (lambda (r)
                                                                       (cons (rd-uleb r) (valtype (rd-u8 r)))))))
                                              (prog1 (make-func :index (+ base i) :type ti :locals locals
                                                                :body-start (rd-pos r) :body-end fend)
                                                (setf (rd-pos r) fend))))
                              'vector))))
                 (11 (setf (module-datas m) (rd-vec r #'rd-data)))
                 (t nil))
               (setf (rd-pos r) end)))
    m))

(defun func-octets (m f) (or (func-code f) (module-bytes m)))

(defun uleb (n)
  "A non-negative integer as LEB128, a list of octets"
  (multiple-value-bind (rest low) (floor n 128) (if (zerop rest) (list low) (cons (logior low 128) (uleb rest)))))

(defun outline (m f start end inputs output)
  "Turn part of the body of function f of the module, what is between two places in the module's octets, into a function of its own, and
   answer its index. The compiler had put a function in the place of its only call; this takes it out again.
   The part has to be whole instructions that leave nothing on the stack and branch to nowhere outside. inputs: the locals it needs from
   before, the new function's parameters in this order; output: the one local that is needed after it, and holds 0 before. All three
   are for the caller to know."
  (let* ((bytes (module-bytes m)) (params (functype-params (aref (module-types m) (func-type f)))) (count (length inputs))
         (types (coerce (append params (loop for (n . vt) in (func-locals f) append (make-list n :initial-element vt))) 'vector))
         (type (make-functype :params (mapcar (lambda (i) (aref types i)) inputs) :results (list (aref types output))))
         (index (+ (module-num-imported-funcs m) (length (module-funcs m)))))
    (flet ((octets (&rest parts) (coerce (apply #'concatenate 'vector parts) 'octets))
           (get-local (i) (cons #x20 (uleb i)))
           (set-local (i) (cons #x21 (uleb i))))
      ;; The body is as it was, so its locals keep their numbers. The first now hold the parameters, which go to their places all at
      ;; once: one's place may be another's
      (assert (and (equalp (functype-params type) (coerce (subseq types 0 count) 'list)) (>= output count)))
      (let ((code (octets (loop for i below count append (get-local i))
                          (loop for i in (reverse inputs) append (set-local i))
                          (subseq bytes start end) (get-local output) '(#x0b)))
            (rest (octets (subseq bytes (func-body-start f) start)
                          (loop for i in inputs append (get-local i)) (cons #x10 (uleb index)) (set-local output)
                          (subseq bytes end (func-body-end f)))))
        (setf (module-funcs m) (concatenate 'vector (module-funcs m)
                                            (list (make-func :index index :type (length (module-types m))
                                                             :locals (loop for i from count below (length types) collect (cons 1 (aref types i)))
                                                             :code code :body-start 0 :body-end (length code))))
              (module-types m) (concatenate 'vector (module-types m) (list type))
              (func-code f) rest (func-body-start f) 0 (func-body-end f) (length rest))))
    index))

(defun func-type-of (m index)
  "Type of a function index (numbered sequentially, including imports)."
  (let ((n (module-num-imported-funcs m)))
    (aref (module-types m)
          (if (< index n)
              (aref (module-import-func-types m) index)
              (func-type (aref (module-funcs m) (- index n)))))))

(defun function-names (m)
  "Return the function names from the name section as a hash table of (index . name)."
  (let ((h (make-hash-table))
        (sec (find "name" (module-customs m) :key #'first :test #'string=)))
    (when sec
      (let ((r (make-rd (module-bytes m) (second sec))))
        (loop while (< (rd-pos r) (third sec))
              do (let* ((id (rd-u8 r)) (size (rd-uleb r)) (end (+ (rd-pos r) size)))
                   (when (= id 1)
                     (loop repeat (rd-uleb r)
                           do (let ((i (rd-uleb r))) (setf (gethash i h) (rd-name r)))))
                   (setf (rd-pos r) end)))))
    h))
