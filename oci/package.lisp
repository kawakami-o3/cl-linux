;;;; cl-linux/oci makes containers' images (of registries, or what docker save writes) into files that cl-linux runs programs in. It is a system
;;;; of its own as it needs libraries: for gzip, SHA-256 and JSON.

(defpackage :cl-linux/oci
  (:use :cl)
  (:import-from :cl-linux #:linux-error #:open-image-file #:image-file-config #:image-config #:make-image-config #:parse-signal
                #:tar-entry #:te-name #:te-typeflag #:te-linkname #:te-size #:open-host-dir #:host-dir-close)
  ;; What it uses of cl-linux's own parts
  (:import-from :cl-linux #:lerror #:octets #:utf8 #:from-utf8 #:map-tar #:stream-source #:member-parts #:image-file-path #:image-file-start #:image-file-size
                #:octet-stream #:octet-source-read #:%pread #:sys #:close-fd #:p9-open #:p9-fail #:host-fail #:host-file-fd #:native-path #:host-dirs-p #:no-host-dirs
                #:write-image-file #:+erofs-super-at+ #:p9-readlink #:*image-magic*
                #:open-nameless-file #:random-hex #:with-new-file #:user-cache-directory #:without-users)
  (:export #:load-image #:convert-image #:pull-image #:ensure-image #:fetch-image #:save-image #:no-variant
           ;; The cache
           #:cached-image #:list-images #:remove-image #:not-cached
           #:cache-entry #:cache-entry-id #:cache-entry-names #:cache-entry-size #:cache-entry-converted))
