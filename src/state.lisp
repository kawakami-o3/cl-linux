;;;; The state of a kernel that its translated functions read. In a file of its own, whole: the cache's directory is named
;;;; after its layout.

(in-package :cl-linux.kernel)

;;; Functions in the cache read these slots without a check, at the places they had when they were compiled. What only the
;;; host's side reads does not belong here: a change of the slots compiles the kernel again.
(defstruct (k (:copier nil) (:predicate nil))
  ;; The address of linear memory. Memory is reserved at its maximum size and never moves (same as wasm2go). A word and
  ;; not a system area pointer, which would be an object of its own in the heap.
  (base 0 :type sb-ext:word)
  ;; The function table for call_indirect
  (table (vector) :type simple-vector)
  ;; The type of the function in each of its slots (type-number), 0 for an empty one. It has the table's
  ;; length and is never changed, as all machines share it: a slot gets other functions, but only of its type
  (types (make-array 0 :element-type '(unsigned-byte 32)) :type (simple-array (unsigned-byte 32) (*)))
  ;; True once the machine stops (loop-check)
  (stop nil)
  ;; Of 64 KiB
  (mem-pages 0 :type fixnum)
  (max-pages 0 :type fixnum)
  ;; The host's functions (host-call)
  (imports (make-array 128 :initial-element nil) :type simple-vector)
  ;; wasm's globals. All integer types are stored as i64, so they are not objects either.
  (g0 0 :type (signed-byte 64)) (g1 0 :type (signed-byte 64)) (g2 0 :type (signed-byte 64)) (g3 0 :type (signed-byte 64))
  (g4 0 :type (signed-byte 64)) (g5 0 :type (signed-byte 64)) (g6 0 :type (signed-byte 64)) (g7 0 :type (signed-byte 64))
  (g8 0 :type (signed-byte 64)) (g9 0 :type (signed-byte 64)) (g10 0 :type (signed-byte 64)) (g11 0 :type (signed-byte 64))
  (g12 0 :type (signed-byte 64)) (g13 0 :type (signed-byte 64)) (g14 0 :type (signed-byte 64)) (g15 0 :type (signed-byte 64)))

(defparameter *k-layout*
  ;; The same whatever the printer is set to (in .sbclrc, say), or the whole kernel would be compiled again for it
  (with-standard-io-syntax
    (let ((slots (loop for s in (sb-kernel:dd-slots (sb-kernel:find-defstruct-description 'k))
                       collect (list (symbol-name (sb-kernel:dsd-name s)) (sb-kernel:dsd-index s)
                                     (princ-to-string (sb-kernel:dsd-raw-type s))))))
      (subseq (format nil "~(~{~2,'0x~}~)" (coerce (sb-md5:md5sum-string (prin1-to-string slots)) 'list)) 0 8)))
  "Names where the slots of k are: compiled functions are only good for the layout they were compiled for.")
