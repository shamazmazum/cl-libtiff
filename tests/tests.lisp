(in-package :cl-libtiff/tests)

(def-suite libtiff :description "Wrapper tests")

(defun run-tests ()
  (every #'identity
         (mapcar (lambda (suite)
                   (let ((status (run suite)))
                     (explain! status)
                     (results-status status)))
                 '(libtiff))))

(serapeum:-> make-noise ((unsigned-byte 32)
                         (unsigned-byte 32)
                         (unsigned-byte 32))
             (values (simple-array (unsigned-byte 8) (* *)) &optional))
(defun make-noise (h w seed)
  (let ((array (make-array (list h w)
                           :element-type '(unsigned-byte 8))))
    (loop for i below h do
      (loop for j below w do
        (setf (aref array i j)
              (floor
               (* (cl-value-noise:value-noise
                   (* 20.0 (/ i h))
                   (* 20.0 (/ j w))
                   0.0 :seed seed)
                  (1- (ash 1 8)))))))
    array))

(serapeum:-> write-rgb ((or pathname string)
                         (simple-array (unsigned-byte 8) (* *))
                         (simple-array (unsigned-byte 8) (* *))
                         (simple-array (unsigned-byte 8) (* *)))
             (values &optional))
(defun write-rgb (name r g b)
  (assert
   (and (equalp (array-dimensions r)
                (array-dimensions g))
        (equalp (array-dimensions r)
                (array-dimensions b))))
  (let ((height (array-dimension r 0))
        (width  (array-dimension r 1)))
    (cl-libtiff:with-open-tiff (tiff name :output)
      (setf (cl-libtiff:height tiff)            height
            (cl-libtiff:width tiff)             width
            (cl-libtiff:photometric tiff)       :rgb
            (cl-libtiff:bits-per-sample tiff)   8
            (cl-libtiff:samples-per-pixel tiff) 3
            (cl-libtiff:planar-config tiff)     :separate)
      (let ((row (make-array (cl-libtiff:scanline-size tiff)
                             :element-type '(unsigned-byte 8))))
        (loop for sample in (list r g b)
              for i from 0 by 1 do
                (loop for j below height do
                  (replace row (sb-ext:array-storage-vector sample)
                           :start2 (* width j)
                           :end2   (* width (1+ j)))
                  (cl-libtiff:write-scanline tiff row j i))))))
  (values))

(serapeum:-> write-monochrome ((or pathname string)
                               (simple-array (unsigned-byte 8) (* *)))
             (values &optional))
(defun write-monochrome (name color)
  (let ((height (array-dimension color 0))
        (width  (array-dimension color 1)))
    (cl-libtiff:with-open-tiff (tiff name :output)
      (setf (cl-libtiff:height tiff)            height
            (cl-libtiff:width tiff)             width
            (cl-libtiff:photometric tiff)       :min-is-black
            (cl-libtiff:bits-per-sample tiff)   8)
      (let ((row (make-array (cl-libtiff:scanline-size tiff)
                             :element-type '(unsigned-byte 8))))
        (loop for i below height do
          (replace row (sb-ext:array-storage-vector color)
                   :start2 (* width i)
                   :end2   (* width (1+ i)))
          (cl-libtiff:write-scanline tiff row i 0)))))
  (values))

(serapeum:-> read-rgba-simple ((or pathname string))
             (values (simple-array (unsigned-byte 32) (* *)) &optional))
(defun read-rgba-simple (name)
  (cl-libtiff:with-open-tiff (tiff name :input)
    (let ((h (cl-libtiff:height tiff))
          (w (cl-libtiff:width  tiff)))
      (cl-libtiff:read-rgba-image-oriented tiff w h :topleft))))

(serapeum:-> read-rgb-scanlines ((or pathname string))
             (values (simple-array (unsigned-byte 8) (* *))
                     (simple-array (unsigned-byte 8) (* *))
                     (simple-array (unsigned-byte 8) (* *))
                     &optional))
(defun read-rgb-scanlines (name)
  (cl-libtiff:with-open-tiff (tiff name :input)
    (let ((height        (cl-libtiff:height tiff))
          (width         (cl-libtiff:width  tiff))
          (planar-config (cl-libtiff:planar-config tiff))
          (bps           (cl-libtiff:bits-per-sample tiff))
          (samples       (cl-libtiff:samples-per-pixel tiff)))
      (assert (= samples 3))
      (assert (= bps 8))
      (assert (eq planar-config :separate))
      (flet ((make-output ()
               (make-array (list height width)
                           :element-type '(unsigned-byte 8))))
        (let ((r (make-output))
              (g (make-output))
              (b (make-output))
              (scanline (make-array (cl-libtiff:scanline-size tiff)
                                    :element-type '(unsigned-byte 8))))
          (loop for s from 0 by 1
                for o in (list r g b) do
                  (loop for row below height do
                    (cl-libtiff:read-scanline tiff scanline row s)
                    (replace (sb-ext:array-storage-vector o) scanline
                             :start1 (* (length scanline) row)
                             :end1   (* (length scanline) (1+ row)))))
          (values r g b))))))

(serapeum:-> read-monochrome-scanlines ((or pathname string))
             (values (simple-array (unsigned-byte 8) (* *)) &optional))
(defun read-monochrome-scanlines (name)
  (cl-libtiff:with-open-tiff (tiff name :input)
    (let ((height      (cl-libtiff:height tiff))
          (width       (cl-libtiff:width  tiff))
          (bps         (cl-libtiff:bits-per-sample tiff))
          (photometric (cl-libtiff:photometric tiff)))
      (assert (= bps 8))
      (assert (eq photometric :min-is-black))
        (let ((color (make-array (list height width)
                                 :element-type '(unsigned-byte 8)))
              (scanline (make-array (cl-libtiff:scanline-size tiff)
                                    :element-type '(unsigned-byte 8))))
          (loop for row below height do
            (cl-libtiff:read-scanline tiff scanline row 0)
            (replace (sb-ext:array-storage-vector color) scanline
                     :start1 (* (length scanline) row)
                     :end1   (* (length scanline) (1+ row))))
          color))))

(serapeum:-> split-into-planes ((simple-array (unsigned-byte 32) (* *)))
             (values (simple-array (unsigned-byte 8) (* *))
                     (simple-array (unsigned-byte 8) (* *))
                     (simple-array (unsigned-byte 8) (* *))
                     &optional))
(defun split-into-planes (array)
  (let ((r (make-array (array-dimensions array)
                       :element-type '(unsigned-byte 8)))
        (g (make-array (array-dimensions array)
                       :element-type '(unsigned-byte 8)))
        (b (make-array (array-dimensions array)
                       :element-type '(unsigned-byte 8))))
    (loop for i below (array-total-size array) do
      (multiple-value-bind (%r %g %b)
          (cl-libtiff:split-rgba (row-major-aref array i))
        (setf (row-major-aref r i) %r
              (row-major-aref g i) %g
              (row-major-aref b i) %b)))
    (values r g b)))

(defparameter *pathname*
  (asdf:system-relative-pathname
   :cl-libtiff
   "test.tiff"))

(in-suite libtiff)

(defun random-noise ()
  (make-noise (+ 100 (random 1000))
              (+ 100 (random 1000))
              (random 100000)))

(test test-rgb-simple-io
  (let* ((h (+ 100 (random 1000)))
         (w (+ 100 (random 1000)))
         (r (make-noise h w (random 10000)))
         (g (make-noise h w (random 10000)))
         (b (make-noise h w (random 10000))))
    (write-rgb *pathname* r g b)
    (let ((read (read-rgba-simple *pathname*)))
      (multiple-value-bind (%r %g %b)
          (split-into-planes read)
        (is (equalp r %r))
        (is (equalp g %g))
        (is (equalp b %b))))))

(test test-rgb-scanline-io
  (let* ((h (+ 100 (random 1000)))
         (w (+ 100 (random 1000)))
         (r (make-noise h w (random 10000)))
         (g (make-noise h w (random 10000)))
         (b (make-noise h w (random 10000))))
    (write-rgb *pathname* r g b)
    (multiple-value-bind (%r %g %b)
        (read-rgb-scanlines *pathname*)
      (is (equalp r %r))
      (is (equalp g %g))
      (is (equalp b %b)))))

(test test-monochrome-scanline-io
  (let* ((h (+ 100 (random 1000)))
         (w (+ 100 (random 1000)))
         (color (make-noise h w (random 10000))))
    (write-monochrome *pathname* color)
    (is (equalp
         (read-monochrome-scanlines *pathname*)
         color))))
