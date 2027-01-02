;;;; format.lisp - Liverpool's colour target and texture formats as the core's texel formats (docs/texfmt.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCN's formats are a data format (bits per channel) and a number format
;;;; (unorm, snorm, float ...); CB_COLOR*_INFO's FORMAT and NUMBER_TYPE and
;;;; COMP_SWAP, a T#'s DATA_FORMAT and NUM_FORMAT [AMDCI] 8.2, Mesa's sid.h;
;;;; the numbering as shadPS4's src/video_core/amdgpu/pixel_format.h [SHADPS4].
;;;; Codes #x1B000 and up.
;;;;
;;;; A format's components X Y Z W (what a T#'s DST_SEL and the colour
;;;; buffer's COMP_SWAP select from) lie from bit 0 up: X in the lowest bits
;;;; of the little-endian word; the data format's name lists the widths from
;;;; W down (1_5_5_5: W is 1 bit at bit 15, X 5 bits at bit 0; 5_6_5: Z Y X).
;;;; That is the host-format correspondence shadPS4's swizzle.h
;;;; (HostChannelOrder) and liverpool_to_vk.cpp state [SHADPS4]. Here X Y Z W
;;;; are the fields r g b a, so the view's swizzle is the T#'s DST_SEL as it
;;;; is; the words are little-endian (:props (:endian :little), texfmt.lisp).
;;;; An sRGB number format is the unorm format with the texture's SRGB mask
;;;; (the view takes the host format's _SRGB sibling). BC1..7 are their
;;;; codecs, 4 x 4 blocks.
;;;;
;;;;   (gcn-texture-format dfmt nfmt) -> code, 0 for one not described
;;;;   (gcn-format-block-side code) -> 4 for the block formats, else 1
;;;;   (gcn-format-bytes code) -> the bytes of a block (a texel or a 4 x 4 block)

(in-package :isa.pm4)

(defmacro define-gcn-formats (&rest rows)
  "(name code dfmt (nfmt...) usage word... | :codec c :block b [:channels ch]): the formats and GCN-TEXTURE-FORMAT"
  `(progn
     ,@(mapcar (lambda (r)
                 (destructuring-bind (name code dfmt nfmts usage &rest spec) r
                   (declare (ignore dfmt nfmts))
                   (if (eq (car spec) :codec)
                       `(deftexfmt ,name (:code ,code :usage ,usage :codec ,(second spec) :block ,(fourth spec)
                                          :channels ,(or (getf spec :channels) '(r g b a))
                                          :props (:endian :little)))
                       `(deftexfmt ,name (:code ,code :usage ,usage :props (:endian :little)) ,@spec))))
               rows)
     (defun gcn-texture-format (dfmt nfmt)
       "the core format code of a T#'s DATA_FORMAT and NUM_FORMAT (sRGB as unorm), 0 when not described"
       (declare (type u32 dfmt nfmt))
       (let ((n (if (= nfmt 9) 0 nfmt)))
         (declare (type u32 n))
         (cond
           ,@(mapcar (lambda (r)
                       (destructuring-bind (name code dfmt nfmts &rest spec) r
                         (declare (ignore name spec))
                         `((and (= dfmt ,dfmt) (or ,@(mapcar (lambda (k) `(= n ,k)) nfmts))) ,code)))
                     rows)
           (t 0))))
     (defun gcn-format-bytes (code)
       "the bytes of a block (a texel, or a 4 x 4 block) of format CODE"
       (declare (type u32 code))
       (case code
         ,@(loop for r in rows
                 collect `(,(second r) ,(if (eq (nth 5 r) :codec)
                                            (third (getf (nthcdr 5 r) :block))
                                            (/ (reduce #'+ (mapcar #'first (nthcdr 5 r))) 8))))
         (otherwise 4)))
     (defun gcn-format-block-side (code)
       "texels along a side of a block of format CODE"
       (declare (type u32 code))
       (case code
         ,@(loop for r in rows
                 when (eq (nth 5 r) :codec) collect `(,(second r) 4))
         (otherwise 1)))))

;; name code DATA_FORMAT (NUM_FORMATs) usage words (msb first, little-endian)
(define-gcn-formats
  (gcn-8-8-8-8-unorm #x1B000 10 (0) (:color :texture) (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))
  (gcn-8-unorm #x1B001 1 (0) (:color :texture) (8 (r 8 unorm)))
  (gcn-8-8-unorm #x1B002 3 (0) (:color :texture) (16 (g 8 unorm) (r 8 unorm)))
  (gcn-16-unorm #x1B003 2 (0) (:texture) (16 (r 16 unorm)))
  (gcn-16-float #x1B004 2 (7) (:texture) (16 (r 16 sfloat)))
  (gcn-16-16-unorm #x1B005 5 (0) (:texture) (32 (g 16 unorm) (r 16 unorm)))
  (gcn-16-16-float #x1B006 5 (7) (:color :texture) (32 (g 16 sfloat) (r 16 sfloat)))
  (gcn-32-float #x1B007 4 (7) (:color :texture) (32 (r 32 sfloat)))
  (gcn-32-32-float #x1B008 11 (7) (:texture) (32 (r 32 sfloat)) (32 (g 32 sfloat)))
  (gcn-16-16-16-16-unorm #x1B009 12 (0) (:texture)
   (64 (a 16 unorm) (b 16 unorm) (g 16 unorm) (r 16 unorm)))
  (gcn-16-16-16-16-float #x1B00A 12 (7) (:color :texture)
   (64 (a 16 sfloat) (b 16 sfloat) (g 16 sfloat) (r 16 sfloat)))
  (gcn-32-32-32-32-float #x1B00B 14 (7) (:texture)
   (32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat)) (32 (a 32 sfloat)))
  (gcn-5-6-5-unorm #x1B00C 16 (0) (:color :texture) (16 (b 5 unorm) (g 6 unorm) (r 5 unorm)))
  (gcn-1-5-5-5-unorm #x1B00D 17 (0) (:texture) (16 (a 1 unorm) (b 5 unorm) (g 5 unorm) (r 5 unorm)))
  (gcn-5-5-5-1-unorm #x1B00E 18 (0) (:texture) (16 (a 5 unorm) (b 5 unorm) (g 5 unorm) (r 1 unorm)))
  (gcn-4-4-4-4-unorm #x1B00F 19 (0) (:texture) (16 (a 4 unorm) (b 4 unorm) (g 4 unorm) (r 4 unorm)))
  (gcn-2-10-10-10-unorm #x1B010 9 (0) (:color :texture) (32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm)))
  (gcn-10-11-11-float #x1B011 6 (7) (:color :texture) (32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat)))
  (gcn-bc1 #x1B012 35 (0) (:texture) :codec "BC1_RGBA" :block (4 4 8))
  (gcn-bc2 #x1B013 36 (0) (:texture) :codec "BC2" :block (4 4 16))
  (gcn-bc3 #x1B014 37 (0) (:texture) :codec "BC3" :block (4 4 16))
  (gcn-bc4 #x1B015 38 (0) (:texture) :codec "BC4" :block (4 4 8) :channels (r 0 0 1))
  (gcn-bc5 #x1B016 39 (0) (:texture) :codec "BC5" :block (4 4 16) :channels (r g 0 1))
  (gcn-bc7 #x1B017 41 (0) (:texture) :codec "BC7" :block (4 4 16))
  (gcn-bc4-snorm #x1B01D 38 (1) (:texture) :codec "BC4_SNORM" :block (4 4 8) :channels (r 0 0 1))
  (gcn-bc5-snorm #x1B01E 39 (1) (:texture) :codec "BC5_SNORM" :block (4 4 16) :channels (r g 0 1))
  (gcn-bc6h-uf16 #x1B01F 40 (0) (:texture) :codec "BC6H_UF16" :block (4 4 16) :channels (r g b 1))
  (gcn-bc6h-sf16 #x1B020 40 (1) (:texture) :codec "BC6H_SF16" :block (4 4 16) :channels (r g b 1))
  ;; colour buffers only: COMP_SWAP ALT of 8_8_8_8 (B in the lowest byte); depth buffers (DB_Z_INFO)
  (gcn-8-8-8-8-bgra-unorm #x1B018 255 (0) (:color :texture) (32 (a 8 unorm) (r 8 unorm) (g 8 unorm) (b 8 unorm)))
  (gcn-z16 #x1B019 255 (0) (:depth) (16 (d 16 unorm)))
  (gcn-z32-float #x1B01A 255 (0) (:depth) (32 (d 32 sfloat))))

(defun gcn-color-format (format number swap)
  "CB_COLOR*_INFO's FORMAT, NUMBER_TYPE and COMP_SWAP as a core format code, 0 for one not described
   (sRGB as unorm)"
  (declare (type u32 format number swap))
  (cond ((and (= format 10) (= swap 1)) (texfmt-code gcn-8-8-8-8-bgra-unorm))
        ((= number 6) (gcn-texture-format format 0))
        (t (gcn-texture-format format number))))

;; a depth buffer with a stencil buffer (DB_STENCIL_INFO FORMAT STENCIL_8): two surfaces in memory, one
;; depth/stencil image on the host (its stencil the s field, which the channels do not read: the plan
;; prefers a host format with stencil, isa/vk/format.lisp's :depth use)
(deftexfmt gcn-z16-s8 (:code #x1B01B :usage (:depth) :channels (d 0 0 1) :props (:endian :little))
  (16 (d 16 unorm)) (8 (s 8 uint)))
(deftexfmt gcn-z32-float-s8 (:code #x1B01C :usage (:depth) :channels (d 0 0 1) :props (:endian :little))
  (32 (d 32 sfloat)) (8 (s 8 uint)))

(defun gcn-depth-format (z &optional (s 0))
  "DB_Z_INFO's FORMAT (1 Z_16, 3 Z_32_FLOAT) and DB_STENCIL_INFO's (1 STENCIL_8) as a core format code,
   0 for none"
  (declare (type u32 z s))
  (if (= s 1)
      (case z (1 (texfmt-code gcn-z16-s8)) (3 (texfmt-code gcn-z32-float-s8)) (otherwise 0))
      (case z (1 (texfmt-code gcn-z16)) (3 (texfmt-code gcn-z32-float)) (otherwise 0))))
