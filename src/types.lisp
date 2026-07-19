(in-package :cl-libtiff)

;; Open mode
(deftype open-mode ()
  "Open mode for a TIFF image used in @c(with-open-tiff). Can be
@c(:input) for input, @c(:output) and @c(:output-bigtiff) for
output. The latter is like @c(:output) but is used for creation of an
image in BigTIFF format."
  '(member :input :output :output-bigtiff))

(serapeum:-> open-mode-to-foreign (open-mode)
             (values string &optional))
(defun open-mode-to-foreign (mode)
  (declare (optimize (speed 3)))
  (case mode
    (:input          "r")
    (:output         "w")
    (:output-bigtiff "w8")))

;; Planar configuration: channels are encoded in one sample or in
;; different planes.
(deftype planar-config ()
  "Used with @c(planar-config) function to choose planar pixel data
arrangement (when each channel is stored in its own plane). This data
arrangement corresponds to @c(:separate) setting."
  '(member :contig :separate))

(serapeum:-> planar-config-to-foreign (planar-config)
             (values (unsigned-byte 16) &optional))
(defun planar-config-to-foreign (planar-config)
  (declare (optimize (speed 3)))
  (case planar-config
    (:contig   1)
    (:separate 2)))

(serapeum:-> planar-config-from-foreign ((integer 1 2))
             (values planar-config &optional))
(defun planar-config-from-foreign (x)
  (declare (optimize (speed 3)))
  (case x
    (1 :contig)
    (2 :separate)))

;; Photometric interpretation
(deftype photometric ()
  "Photometric interpretation of pixel data. The most common is
@c(:rgb) for colorful and @c(:min-is-black) for monochrome images."
  `(member :min-is-white
           :min-is-black
           :rgb
           :palette
           :mask
           :separated
           :ycbcr
           :cielab
           :icclab
           :itulab
           :cfa
           :logl
           :logluv))

(serapeum:-> photometric-to-foreign (photometric)
             (values (unsigned-byte 16) &optional))
(defun photometric-to-foreign (photometric)
  (declare (optimize (speed 3)))
  (case photometric
    (:min-is-white 0)
    (:min-is-black 1)
    (:rgb          2)
    (:palette      3)
    (:mask         4)
    (:separated    5)
    (:ycbcr        6)
    (:cielab       8)
    (:icclab       9)
    (:itulab      10)
    (:cfa      32803)
    (:logl     32844)
    (:logluv   32845)))

(serapeum:-> photometric-from-foreign ((unsigned-byte 16))
             (values photometric &optional))
(defun photometric-from-foreign (x)
  (ecase x
    (0     :min-is-white)
    (1     :min-is-black)
    (2     :rgb)
    (3     :palette)
    (4     :mask)
    (5     :separated)
    (6     :ycbcr)
    (8     :cielab)
    (9     :icclab)
    (10    :itulab)
    (32803 :cfa)
    (32844 :logl)
    (32845 :logluv)))

;; Orientation type for read-rgba-image-oriented
(deftype orientation ()
  "Orientation to be used with @c(read-rgba-image-oriented)."
  `(member
    :topleft
    :topright
    :botright
    :botleft
    :lefttop
    :righttop
    :rightbot
    :leftbot))

(serapeum:-> orientation-to-foreign (orientation)
             (values (integer 1 8) &optional))
(defun orientation-to-foreign (orientation)
  (declare (optimize (speed 3)))
  (case orientation
    (:topleft  1)
    (:topright 2)
    (:botright 3)
    (:botleft  4)
    (:lefttop  5)
    (:righttop 6)
    (:rightbot 7)
    (:leftbot  8)))

(serapeum:-> orientation-from-foreign ((integer 1 8))
             (values orientation &optional))
(defun orientation-from-foreign (x)
  (declare (optimize (speed 3)))
  (case x
    (1 :topleft)
    (2 :topright)
    (3 :botright)
    (4 :botleft)
    (5 :lefttop)
    (6 :righttop)
    (7 :rightbot)
    (8 :leftbot)))

;; Compression modes (quite a long list)
(deftype compression ()
  "Compression modes."
  `(member :none
           :ccittrle
           :ccittfax3
           :ccittfax4
           :lzw
           :ojpeg
           :jpeg
           :t85
           :t43
           :next
           :ccittrlew
           :packbits
           :thunderscan
           :it8ctpad
           :it8lw
           :it8mp
           :it8bl
           :pixarfilm
           :pixarlog
           :deflate
           :adobe-deflate
           :dcs
           :jbig
           :sgilog
           :sgilog24
           :jp2000
           :lerc
           :lzma
           :zstd
           :webp
           :jxl
           :jxl-dng-1-7))

(serapeum:-> compression-to-foreign (compression)
             (values (unsigned-byte 16) &optional))
(defun compression-to-foreign (compression)
  (declare (optimize (speed 3)))
  (case compression
    (:none          1)
    (:ccittrle      2)
    (:ccittfax3     3)
    (:ccittfax4     4)
    (:lzw           5)
    (:ojpeg         6)
    (:jpeg          7)
    (:t85           9)
    (:t43           10)
    (:next          32766)
    (:ccittrlew     32771)
    (:packbits      32773)
    (:thunderscan   32809)
    (:it8ctpad      32895)
    (:it8lw         32896)
    (:it8mp         32897)
    (:it8bl         32898)
    (:pixarfilm     32908)
    (:pixarlog      32909)
    (:deflate       32946)
    (:adobe-deflate 8)
    (:dcs           32947)
    (:jbig          34661)
    (:sgilog        34676)
    (:sgilog24      34677)
    (:jp2000        34712)
    (:lerc          34887)
    (:lzma          34925)
    (:zstd          50000)
    (:webp          50001)
    (:jxl           50002)
    (:jxl-dng-1-7   52546)))

(serapeum:-> compression-from-foreign ((unsigned-byte 16))
             (values compression &optional))
(defun compression-from-foreign (x)
  (declare (optimize (speed 3)))
  (ecase x
    (1     :none)
    (2     :ccittrle)
    (3     :ccittfax3)
    (4     :ccittfax4)
    (5     :lzw)
    (6     :ojpeg)
    (7     :jpeg)
    (9     :t85)
    (10    :t43)
    (32766 :next)
    (32771 :ccittrlew)
    (32773 :packbits)
    (32809 :thunderscan)
    (32895 :it8ctpad)
    (32896 :it8lw)
    (32897 :it8mp)
    (32898 :it8bl)
    (32908 :pixarfilm)
    (32909 :pixarlog)
    (32946 :deflate)
    (8     :adobe-deflate)
    (32947 :dcs)
    (34661 :jbig)
    (34676 :sgilog)
    (34677 :sgilog24)
    (34712 :jp2000)
    (34887 :lerc)
    (34925 :lzma)
    (50000 :zstd)
    (50001 :webp)
    (50002 :jxl)
    (52546 :jxl-dng-1-7)))
