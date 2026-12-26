(in-package :cl-libtiff)

(define-condition tiff-error (error)
  ((message :initarg :message
            :reader tiff-error-message))
  (:report (lambda (c s)
             (format s "Internal TIFF error: ~a"
                     (tiff-error-message c)))))

(defmacro defwrapper (name)
  `(serapeum:defconstructor ,name
     (obj t)))

(defcfun vsnprintf :int
  (str    :pointer)
  (size   :size)
  (format :string)
  (ap     :pointer))

(defconstant +error-buffer-size+ 4096)

;; typedef int (*TIFFErrorHandlerExtR)(TIFF *tif, void *user_data, const char *module, const char *fmt, va_list ap)
(defcallback error-handler :int
    ((tiff      :pointer)
     (user-data :pointer)
     (module    :string)
     (fmt       :string)
     (ap        :pointer))
  (declare (ignore tiff user-data module))
  (with-foreign-pointer (buf +error-buffer-size+)
    (let* ((bytes-written
             (vsnprintf buf +error-buffer-size+ fmt ap))
           (message (make-array bytes-written :element-type 'character)))
      (loop for i below bytes-written do
        (setf (aref message i)
              (code-char (mem-aref buf :uint8 i))))
      (error 'tiff-error :message message)))
  ;; Never reached anyway
  1)

(define-foreign-library libtiff
  (:unix (:or "libtiff.so.6" "libtiff.so"))
  (t (:default "libtiff")))
(use-foreign-library libtiff)

(defcfun (%tiff-open "TIFFOpenExt") :pointer
  (filename :string)
  (mode     :string)
  (options  :pointer))

(defcfun (%tiff-close "TIFFClose") :void
  (handle :pointer))

(defwrapper open-options)

(defcfun (%open-options-alloc "TIFFOpenOptionsAlloc") :pointer)
(defcfun (%open-options-free "TIFFOpenOptionsFree") :void
  (options :pointer))

(defcfun (%set-error-handler "TIFFOpenOptionsSetErrorHandlerExtR") :void
  (opts      :pointer)
  (handler   :pointer)
  (user-data :pointer))

(serapeum:-> set-error-handler (open-options)
             (values &optional))
(defun set-error-handler (options)
  (%set-error-handler
   (open-options-obj options)
   (callback error-handler)
   (null-pointer)))

(serapeum:-> open-options-alloc ()
             (values open-options &optional))
(defun open-options-alloc ()
  (open-options
   (%open-options-alloc)))

(serapeum:-> open-options-free (open-options)
             (values &optional))
(defun open-options-free (options)
  (%open-options-free
   (open-options-obj options)))

(defmacro with-open-options ((options) &body body)
  `(let ((,options (open-options-alloc)))
     (unwind-protect
          (progn ,@body)
       (open-options-free ,options))))

(defwrapper tiff-handle)

(serapeum:-> tiff-open ((or pathname string) open-mode)
             (values tiff-handle &optional))
(defun tiff-open (pathname mode)
  (with-open-options (options)
    (set-error-handler options)
    (let ((pointer (%tiff-open (uiop:native-namestring
                                (pathname pathname))
                               (open-mode-to-foreign mode)
                               (open-options-obj options))))
      (tiff-handle pointer))))

(serapeum:-> tiff-close (tiff-handle)
             (values &optional))
(defun tiff-close (handle)
  (%tiff-close (tiff-handle-obj handle))
  (values))

(defmacro with-open-tiff ((handle-var name mode) &body body)
  "Open an image and bound a handle to it to @c(handle-var). The
handle is automatically destroyed when control leaves @c(body)."
  `(let ((,handle-var (tiff-open ,name ,mode)))
     (unwind-protect
          (progn ,@body)
       (tiff-close ,handle-var))))

(defcfun (%read-directory "TIFFReadDirectory") :boolean
  (handle :pointer))

(serapeum:-> read-directory (tiff-handle)
             (values boolean &optional))
(defun read-directory (handle)
  "Set the current directory to the following directory in the
image. Return a boolean indicating success."
  (%read-directory
   (tiff-handle-obj handle)))

(defcfun (%%get-field "TIFFGetField") :boolean
  (handle :pointer)
  (tag    :uint32)
  &rest)

(declaim (inline %get-field/1))
(defun %get-field/1 (handle tag ptr)
  (%%get-field handle tag :pointer ptr))

(defconstant +TIFFTAG-IMAGEWIDTH+       256)
(defconstant +TIFFTAG-IMAGELENGTH+      257)
(defconstant +TIFFTAG-BITSPERSAMPLE+    258)
(defconstant +TIFFTAG-COMPRESSION+      259)
(defconstant +TIFFTAG-PHOTOMETRIC+      262)
(defconstant +TIFFTAG-IMAGEDESCRIPTION+ 270)
(defconstant +TIFFTAG-SAMPLESPERPIXEL+  277)
(defconstant +TIFFTAG-PLANARCONFIG+     284)

(serapeum:-> read-tag-u16 (tiff-handle (unsigned-byte 32))
             (values (or (unsigned-byte 16) null) &optional))
(defun read-tag-u16 (handle tag)
  (with-foreign-object (ptr :uint16)
    (let ((result (%get-field/1
                   (tiff-handle-obj handle)
                   tag ptr)))
      (if result (mem-ref ptr :uint16)))))

(serapeum:-> read-tag-u32 (tiff-handle (unsigned-byte 32))
             (values (or (unsigned-byte 32) null) &optional))
(defun read-tag-u32 (handle tag)
  (with-foreign-object (ptr :uint32)
    (let ((result (%get-field/1
                   (tiff-handle-obj handle)
                   tag ptr)))
      (if result (mem-ref ptr :uint32)))))

(serapeum:-> read-tag-string (tiff-handle (unsigned-byte 32))
             (values (or string null) &optional))
(defun read-tag-string (handle tag)
  (with-foreign-object (ptr '(:pointer :string))
    (let ((result (%get-field/1
                   (tiff-handle-obj handle)
                   tag ptr)))
      (if result
          (let ((str-ptr (mem-ref ptr :pointer)))
            (foreign-string-to-lisp str-ptr))))))

(serapeum:-> width (tiff-handle)
             (values (or (unsigned-byte 32) null) &optional))
(defun width (handle)
  "Get image width. Also comes with a setter."
  (read-tag-u32 handle +tifftag-imagewidth+))

(serapeum:-> height (tiff-handle)
             (values (or (unsigned-byte 32) null) &optional))
(defun height (handle)
  "Get image height (length). Also comes with a setter."
  (read-tag-u32 handle +tifftag-imagelength+))

(serapeum:-> bits-per-sample (tiff-handle)
             (values (or (unsigned-byte 16) null) &optional))
(defun bits-per-sample (handle)
  "Get image bits per sample. In planar representation an image may
have 8 bits per sample and 3 samples to encode a pixel. Also comes
with a setter."
  (read-tag-u16 handle +tifftag-bitspersample+))

(serapeum:-> photometric (tiff-handle)
             (values (or photometric null) &optional))
(defun photometric (handle)
  "Get photometric representation of image's color information. Also
comes with a setter."
  (let ((photometric (read-tag-u16 handle +tifftag-photometric+)))
    (if photometric (photometric-from-foreign photometric))))

(serapeum:-> compression (tiff-handle)
             (values (or compression null) &optional))
(defun compression (handle)
  "Get image compression. Also comes with a setter."
  (let ((compression (read-tag-u16 handle +tifftag-compression+)))
    (if compression (compression-from-foreign compression))))

(serapeum:-> image-description (tiff-handle)
             (values (or string null) &optional))
(defun image-description (handle)
  "Get image description. Also comes with a setter."
  (read-tag-string handle +tifftag-imagedescription+))

(serapeum:-> samples-per-pixel (tiff-handle)
             (values (or (unsigned-byte 16) null) &optional))
(defun samples-per-pixel (handle)
  "Get samples per pixel. Also comes with a setter. E.g. RGB image may
have 3 samples per pixel."
  (read-tag-u16 handle +tifftag-samplesperpixel+))

(serapeum:-> planar-config (tiff-handle)
             (values (or planar-config null) &optional))
(defun planar-config (handle)
  "Get planar config. An image is planar if this function returns
@c(:separate) or 'ordinary' (e.g. true color) is it returns
@c(:contig)."
  (let ((planar-config (read-tag-u16 handle +tifftag-planarconfig+)))
    (if planar-config (planar-config-from-foreign planar-config))))

(defcfun (%read-rgba-image "TIFFReadRGBAImage") :boolean
  (handle          :pointer)
  (width           :uint32)
  (height          :uint32)
  (raster          (:pointer :uint32))
  (stop-on-error-p :boolean))

(serapeum:-> read-rgba-image (tiff-handle
                              (unsigned-byte 32)
                              (unsigned-byte 32)
                              &optional boolean)
             (values (simple-array (unsigned-byte 32) (* *)) &optional))
(defun read-rgba-image (handle width height &optional (stop-on-error-p t))
  "Read a rectangle from the current directory in the image in 32 bit
RGBA format. This is a full equivalent of @c(TIFFReadRGBAImage)."
  (let ((image (make-array (list height width)
                           :element-type '(unsigned-byte 32))))
    (with-pointer-to-vector-data (ptr (sb-ext:array-storage-vector image))
      (let ((result (%read-rgba-image
                     (tiff-handle-obj handle)
                     width height ptr
                     stop-on-error-p)))
        (assert result)))
    image))

(defcfun (%read-rgba-image-oriented "TIFFReadRGBAImageOriented") :boolean
  (handle          :pointer)
  (width           :uint32)
  (height          :uint32)
  (raster          (:pointer :uint32))
  (orientation     :int)
  (stop-on-error-p :boolean))

(serapeum:-> read-rgba-image-oriented (tiff-handle
                                       (unsigned-byte 32)
                                       (unsigned-byte 32)
                                       orientation
                                       &optional boolean)
             (values (simple-array (unsigned-byte 32) (* *)) &optional))
(defun read-rgba-image-oriented (handle width height orientation
                                 &optional (stop-on-error-p t))
  "Read a rectangle from the current directory in the image in 32 bit
RGBA format possibly making orientation conversion. This is a full
equivalent of @c(TIFFReadRGBAImageOriented)."
  (let ((image (make-array (list height width)
                           :element-type '(unsigned-byte 32))))
    (with-pointer-to-vector-data (ptr (sb-ext:array-storage-vector image))
      (let ((result (%read-rgba-image-oriented
                     (tiff-handle-obj handle)
                     width height ptr
                     (orientation-to-foreign orientation)
                     stop-on-error-p)))
        (assert result)))
    image))

(serapeum:-> split-rgba ((unsigned-byte 32))
             (values (unsigned-byte 8)
                     (unsigned-byte 8)
                     (unsigned-byte 8)
                     (unsigned-byte 8)
                     &optional))
(declaim (inline split-rgba))
(defun split-rgba (color)
  "Return 4 values each for red, green, blue and alpha channels of a
pixel from an array returned by @c(read-rgba-image) or
@c(read-rgba-image-oriented)."
  (values (ldb (byte 8  0) color)
          (ldb (byte 8  8) color)
          (ldb (byte 8 16) color)
          (ldb (byte 8 24) color)))

(defcfun (%scanline-size "TIFFScanlineSize") #+64-bit :uint64 #-64-bit :uint32
  (handle :pointer))

(serapeum:-> scanline-size (tiff-handle)
             (values (unsigned-byte 64) &optional))
(defun scanline-size (handle)
  "Return size of a scanline in bytes."
  (%scanline-size
   (tiff-handle-obj handle)))

(defcfun (%read-scanline "TIFFReadScanline") :int
  (handle :pointer)
  (buf    :pointer)
  (row    :uint32)
  (sample :uint16))

(deftype scanline ()
  `(or (simple-array (unsigned-byte  8) (*))
       (simple-array (unsigned-byte 16) (*))
       (simple-array (unsigned-byte 32) (*))))

(serapeum:-> read-scanline (tiff-handle scanline (unsigned-byte 32) (unsigned-byte 16))
             (values &optional))
(defun read-scanline (handle vector row sample)
  "Read a scanline from the current directory. This is a full
equivalent of @c(TIFFReadScanline)."
  (when (< (length vector) (scanline-size handle))
    (error 'tiff-error :message "Vector is too short"))
  (with-pointer-to-vector-data (ptr vector)
    (let ((result (%read-scanline
                   (tiff-handle-obj handle) ptr
                   row sample)))
      (assert (= result 1))))
  (values))

;; I have a bunch of these, because the foreign function works with
;; variadic arguments.
(defcfun (%set-tag-u16 "TIFFSetField") :boolean
  (handle :pointer)
  (tag    :uint32)
  (val    :uint16))

(defcfun (%set-tag-u32 "TIFFSetField") :boolean
  (handle :pointer)
  (tag    :uint32)
  (val    :uint32))

(defcfun (%set-tag-string "TIFFSetField") :boolean
  (handle :pointer)
  (tag    :uint32)
  (val    :string))

(serapeum:-> (setf width) ((unsigned-byte 32) tiff-handle)
             (values (unsigned-byte 32) &optional))
(defun (setf width) (val handle)
  (%set-tag-u32 (tiff-handle-obj handle)
                +tifftag-imagewidth+ val)
  val)

(serapeum:-> (setf height) ((unsigned-byte 32) tiff-handle)
             (values (unsigned-byte 32) &optional))
(defun (setf height) (val handle)
  (%set-tag-u32 (tiff-handle-obj handle)
                +tifftag-imagelength+ val)
  val)

(serapeum:-> (setf bits-per-sample) ((unsigned-byte 16) tiff-handle)
             (values (unsigned-byte 16) &optional))
(defun (setf bits-per-sample) (val handle)
  (%set-tag-u16 (tiff-handle-obj handle)
                +tifftag-bitspersample+ val)
  val)

(serapeum:-> (setf photometric) (photometric tiff-handle)
             (values photometric &optional))
(defun (setf photometric) (val handle)
  (%set-tag-u16 (tiff-handle-obj handle)
                +tifftag-photometric+
                (photometric-to-foreign val))
  val)

(serapeum:-> (setf compression) (compression tiff-handle)
             (values compression &optional))
(defun (setf compression) (val handle)
  (%set-tag-u16 (tiff-handle-obj handle)
                +tifftag-compression+
                (compression-to-foreign val))
  val)

(serapeum:-> (setf image-description) (string tiff-handle)
             (values string &optional))
(defun (setf image-description) (val handle)
  (%set-tag-string (tiff-handle-obj handle)
                   +tifftag-imagedescription+
                   val)
  val)

(serapeum:-> (setf samples-per-pixel) ((unsigned-byte 16) tiff-handle)
             (values (unsigned-byte 16) &optional))
(defun (setf samples-per-pixel) (val handle)
  (%set-tag-u16 (tiff-handle-obj handle)
                +tifftag-samplesperpixel+
                val)
  val)

(serapeum:-> (setf planar-config) (planar-config tiff-handle)
             (values planar-config &optional))
(defun (setf planar-config) (val handle)
  (%set-tag-u16 (tiff-handle-obj handle)
                +tifftag-planarconfig+
                (planar-config-to-foreign val))
  val)

(defcfun (%write-scanline "TIFFWriteScanline") :int
  (handle :pointer)
  (buf    :pointer)
  (row    :uint32)
  (sample :uint16))

(serapeum:-> write-scanline (tiff-handle scanline (unsigned-byte 32) (unsigned-byte 16))
             (values &optional))
(defun write-scanline (handle vector row sample)
  "Write a scanline to the current directory. This is a full
equivalent of @c(TIFFWriteScanline)."
  (with-pointer-to-vector-data (ptr vector)
    (let ((result (%write-scanline
                   (tiff-handle-obj handle) ptr
                   row sample)))
      (assert (= result 1))))
  (values))

(defcfun (%write-directory "TIFFWriteDirectory") :boolean
  (tiff :pointer))

(serapeum:-> write-directory (tiff-handle)
             (values boolean &optional))
(defun write-directory (handle)
  "Write the current directory to the image. This function is
automatically called when the image is closed. All subsequent write
operations will begin with a new directory."
  (%write-directory
   (tiff-handle-obj handle)))

(defcfun (%set-directory "TIFFSetDirectory") :boolean
  (tiff :pointer)
  (dir  :uint32))

(serapeum:-> set-directory (tiff-handle (unsigned-byte 32))
             (values boolean &optional))
(defun set-directory (handle directory)
  "Set the current directory to @c(directory)."
  (%set-directory
   (tiff-handle-obj handle)
   directory))
