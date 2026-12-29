;;;; Layers compressed with zstd, by the library zstd-pure. It is not in Quicklisp: hence a system of its own, cl-linux/oci-zstd.
;;;; It holds the whole layer in memory, several times over.
(in-package :cl-linux/oci)

(defun zstd-size (v)
  "How many octets the frames in v decompress to, if they say it, and otherwise the most that so many blocks may give. Contents that
   break the format's rules may take more."
  (declare (type octets v))
  (let ((at 0) (total 0))
    (labels ((take (n) (when (> (+ at n) (length v)) (error "zstd: it ends early"))
               (prog1 (loop for i below n sum (ash (aref v (+ at i)) (* 8 i))) (incf at n)))
             (blocks ()
               (loop with most = 0
                     do (let* ((header (take 3)) (size (ash header -3)))
                          (ecase (ldb (byte 2 1) header)
                            (0 (incf most size) (incf at size))
                            (1 (incf most size) (incf at 1))
                            (2 (incf most (* 128 1024)) (incf at size))
                            (3 (error "zstd: a block of no known type")))
                          (when (logbitp 0 header) (return most))))))
      (loop while (< at (length v))
            do (let ((magic (take 4)))
                 (if (= magic #xFD2FB528)
                     (let* ((descriptor (take 1)) (single (logbitp 5 descriptor)) (size-flag (ldb (byte 2 6) descriptor)))
                       (unless single (take 1))
                       (take (aref #(0 1 2 4) (ldb (byte 2 0) descriptor)))
                       (let* ((said (take (case size-flag (0 (if single 1 0)) (1 2) (2 4) (3 8)))) (most (blocks)))
                         (incf total (if (or single (plusp size-flag)) (min most (if (= size-flag 1) (+ said 256) said)) most)))
                       (when (logbitp 2 descriptor) (take 4)))
                     (progn (unless (= (logandc2 magic 15) #x184D2A50) (error "zstd: something follows its end"))
                            (let ((n (take 4))) (incf at n)))))))
    total))

(defun check-heap (octets)
  (flet ((left () (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage))))
    (when (> octets (left))
      (sb-ext:gc :full t)
      (when (> octets (left))
        (error "it takes about ~d MB of memory to decompress it, more than this Lisp has left: start sbcl with a larger --dynamic-space-size"
               (ceiling octets 1000000))))))

(defun zstd-source (stream size)
  (check-heap size)
  (let ((v (make-array size :element-type '(unsigned-byte 8))))
    (unless (= size (read-sequence v stream)) (error "it ends early"))
    ;; zstd-pure starts with an array of four times what it is given and doubles it as needed; then it makes two copies of the result
    (let ((n (zstd-size v))) (check-heap (+ (max (* 4 size) (* 2 n)) (* 2 n))))
    (cl-linux::octets-source (coerce (zstd-pure:decompress v) 'octets))))

(setf *zstd-decoder* #'zstd-source)
