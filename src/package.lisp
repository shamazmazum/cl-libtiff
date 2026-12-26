(defpackage cl-libtiff
  (:use #:cl #:cffi)
  (:export #:with-open-tiff
           ;; Types
           #:tiff-handle
           #:open-mode
           #:planar-config
           #:photometric
           #:compression
           #:orientation
           ;; get/set-field equivalents
           #:width
           #:height
           #:bits-per-sample
           #+nil
           #:photometric
           #+nil
           #:compression
           #:image-description
           #:samples-per-pixel
           #:planar-config
           ;; Reading
           #:read-directory
           #:set-directory
           #:read-rgba-image
           #:read-rgba-image-oriented
           #:split-rgba
           #:scanline-size
           #:read-scanline
           ;; Writing
           #:write-directory
           #:write-scanline))
