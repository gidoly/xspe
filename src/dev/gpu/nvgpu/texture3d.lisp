;;;; texture3d.lisp - the textures and samplers of a graphics state as the headers that an NVIDIA card reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The way from a console's headers to the state is MX-TIC-TEXTURE and MX-TSC-SAMPLER (tic.lisp); this is the way back,
;;;; for a host. What the fields mean stands once for both, in headmap.lisp.
;;;;
;;;;   (define-mx-texture-key NAME)          the function (NAME code): how a card reads a texture of any machine's texel format
;;;;                                         CODE as it lies in memory. Bits 18:0 are the header's own (COMPONENTS and the
;;;;                                         four data types), bits 30:19 the X_SOURCE of the format's r, g, b and a, 3 bits
;;;;                                         each; 0: the card has no such format, and the texels have to be written anew.
;;;;                                         It knows the formats that are registered where it stands
;;;;   (mx-texture-refusal gfx u key va)     why the card cannot take unit U of GFX, its texels at the card's address VA: 0 it
;;;;                                         can. KEY is what NAME gives for the unit's format
;;;;   (mx-texture-head gfx u key va words)
;;;;                                         the texture header into the 8 words WORDS -> 0, or the reason,
;;;;                                         and then nothing is written
;;;;   (mx-sampler-refusal gfx u)  (mx-sampler-head gfx u words)
;;;;                                         the same for the sampler
;;;;   (mx-texture-refusal-name why)         the reason in words, of either
;;;;
;;;; What the state does not say is chosen here: the level of detail at its high quality, a border from the sampler's
;;;; colour, a cube filtered across its faces, and an sRGB texture always converted (the sampler has a switch for it too).
;;;; A linear texture is of the type without mipmaps: a card stops at rows of any other ("TEX LAYOUT", GTX 1050 and GTX 1060).
;;;; A one-dimensional texture is a row of a two-dimensional one, as the state has it.

(in-package :dev.gpu.nvgpu)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mx-texture-type-code (kind)
    "the data type that a component of KIND has in a header"
    (let ((name (second (find (symbol-name kind) '(("UNORM" num-unorm) ("SNORM" num-snorm) ("UINT" num-uint) ("SINT" num-sint)
                                                   ("SFLOAT" num-float) ("UFLOAT" num-float))
                              :key #'first :test #'string=))))
      (unless name (error "a texture's component of kind ~A" kind))
      (second (find (symbol-name name) (mx-tex-header-values 'r-data-type) :key (lambda (v) (symbol-name (first v))) :test #'string=))))

  (defun mx-texture-stencil-first-p (f)
    "does the stencil of F lie below its depth? A header's R is what lies lowest: then R is the stencil and G the depth"
    (let ((off 0) (depth nil) (stencil nil))
      (dolist (word (core::tf-words f))
        (let ((lo (+ off (first word))))
          (dolist (x (rest word))
            (decf lo (second x))
            (cond ((string= (symbol-name (first x)) "D") (setq depth lo))
                  ((string= (symbol-name (first x)) "S") (setq stencil lo)))))
        (incf off (first word)))
      (and depth stencil (< stencil depth))))

  (defun mx-texture-type-bits (f)
    "bits 18:7 of a header of format F: the data types of R, G, B and A. One that is not there has the first one's, beside a
     depth and a stencil UNORM"
    (let* ((codec (core::tf-codec f))
           (fields (if codec
                       (list (list 'r 0 (cond ((search "SNORM" codec) 'snorm)
                                              ((or (search "BC6H" codec) (search "E5B9G9R9" codec)) 'sfloat)
                                              (t 'unorm))))
                       (core::texfmt-fields f)))
           (used (remove-if-not (lambda (x) (member (symbol-name (first x)) '("R" "G" "B" "A" "D" "S") :test #'string=)) fields)))
      (flet ((of (&rest names) (find-if (lambda (x) (member (symbol-name (first x)) names :test #'string=)) used)))
        (loop for x in (append (if (mx-texture-stencil-first-p f) (list (of "S") (of "D")) (list (of "R" "D") (of "G" "S"))) (list (of "B") (of "A")))
              for lo from 7 by 3
              sum (ash (mx-texture-type-code (cond (x (third x)) ((and (of "D") (of "S")) 'unorm) (t (third (or (of "R" "D") (first used)))))) lo)))))

  (defun mx-texture-desktop-p (f)
    "has a graphics card the format F? ASTC and ETC2 are Tegra's alone"
    (let ((codec (core::tf-codec f)))
      (not (and codec (or (search "ASTC" codec) (search "ETC2" codec) (search "EAC" codec))))))

  (defun mx-texture-hosts ()
    "the texture formats as the formats of a host; CODE is bits 18:0 of the header"
    (loop for (name nil keys nil channels words codec block) in (mx-texture-formats)
          for f = (core::make-texfmt :name name :words words :codec codec :channels channels :host t
                                     :block (or block (list 1 1 (/ (reduce #'+ (mapcar #'first words)) 8))))
          do (setf (core::tf-code f) (logior (logand (first keys) #x7F) (mx-texture-type-bits f)))
          collect f))

  (defun mx-texture-sources (channels int)
    "the X_SOURCE values of the four CHANNELS, each one of :r :g :b :a :zero :one, 3 bits each"
    (loop for c in channels for lo from 0 by 3
          sum (ash (second (find (ecase c (:r "IN-R") (:g "IN-G") (:b "IN-B") (:a "IN-A") (:zero "IN-ZERO")
                                   (:one (if int "IN-ONE-INT" "IN-ONE-FLOAT")))
                                 (mx-tex-header-values 'x-source) :key (lambda (v) (symbol-name (first v))) :test #'string=))
                   lo)))

  (defun mx-texture-plans ()
    "((code . key) ...): each format of a texture or a target that a card reads as it lies in memory"
    (let* ((hosts (remove-if-not #'mx-texture-desktop-p (mx-texture-hosts)))
           ;; a card does not give a format's padding to a program, so that no channel of another format may lie there
           (whole (remove-if-not (lambda (h) (every (lambda (x) (member (symbol-name (first x)) '("R" "G" "B" "A" "D" "S") :test #'string=))
                                                    (core::texfmt-fields h)))
                                 hosts)))
      (loop for g in core::*texfmts*
            for own = (and (boundp '*mx-gfx-texfmts*) (not (core::tf-host g)) (find (core::tf-code g) *mx-gfx-texfmts* :key #'first))
            for plan = (cond ((core::tf-host g) nil)
                             ;; a console's own texture format is itself, and its channels are the header's own
                             ((and own (eq (second own) :texture))
                              (list :transform :copy :own t
                                    :host (find (symbol-name (core::tf-name g)) hosts :key #'core::tf-name :test #'string=)))
                             ((intersection '(:texture :color :depth) (core::tf-usage g))
                              (core::texfmt-select g (remove (core::texfmt-block-bytes g) whole :key #'core::texfmt-block-bytes :test #'/=))))
            for host = (getf plan :host)
            when (and host (eq (getf plan :transform) :copy))
              collect (cons (core::tf-code g)
                            (let ((bits (core::tf-code host)))
                              (logior bits
                                      (ash (mx-texture-sources (cond ((getf plan :own) '(:r :g :b :a))
                                                                     ((mx-texture-stencil-first-p host)
                                                                      (sublis '((:r . :g) (:g . :r)) (core::texfmt-swizzle g plan)))
                                                                     (t (core::texfmt-swizzle g plan)))
                                                               ;; a depth beside a stencil is no integer
                                                               (loop for lo in '(7 10)
                                                                     always (member (ldb (byte 3 lo) bits) (list (mx-texture-type-code 'uint)
                                                                                                                 (mx-texture-type-code 'sint)))))
                                           19))))))))

(defmacro define-mx-texture-key (name)
  (let ((by-key nil))
    (loop for (code . key) in (mx-texture-plans)
          do (let ((e (assoc key by-key))) (if e (push code (cdr e)) (push (list key code) by-key))))
    `(defun ,name (code)
       "how a card's texture header names the texel format CODE, 0 when it cannot"
       (declare (type (unsigned-byte 32) code))
       (case code
         ,@(loop for (key . codes) in (sort by-key #'< :key #'first) collect `(,(sort (copy-list codes) #'<) ,key))
         (otherwise 0)))))

(defmacro mx-tex-word (kind n &rest fields)
  "word N of a descriptor of KIND: each of FIELDS is (NAME form) or (NAME :value V), and the others are 0"
  `(logior ,@(loop for (name form v) in fields
                   collect (destructuring-bind (hi lo &rest more) (mx-tex-find kind name)
                             (declare (ignore more))
                             (unless (= (floor lo 32) (floor hi 32) n) (error "~A is not in word ~D of ~A" name n kind))
                             (if (eq form :value)
                                 (ash (macroexpand-1 `(mxtv ,kind ,name ,v)) (mod lo 32))
                                 `(ash (logand ,form ,(- (ash 1 (+ 1 (- hi lo))) 1)) ,(mod lo 32)))))))

(defun mx-texture-refusal-name (why)
  "MX-TEXTURE-REFUSAL's or MX-SAMPLER-REFUSAL's reason in words"
  (declare (type (unsigned-byte 32) why))
  (case why
    (0 "none")
    (1 "the texture's format is none of the card's")
    (2 "the card does not know the layout of the texels")
    (3 "the address or the pitch is no multiple that the card needs")
    (4 "the texture is too large, or has no texel")
    (5 "a linear texture with levels, layers or depth")
    (6 "a multisampled texture")
    (7 "sRGB for a part of the colours alone, or for a format that the card takes as it is")
    (8 "a border of the texture's own texels")
    (9 "the first layer is not the texture's")
    (10 "an address mode or a filter that the card has not")
    (11 "a border colour for an sRGB texture that is neither 0 nor 1")
    (t "no texture, or a buffer")))

(defun mx-texture-colour-kind (kind)
  "KIND without its comparison, which is the sampler's"
  (declare (type (unsigned-byte 32) kind))
  (macrolet ((table (&rest rows) `(cond ,@(loop for (a b) in rows collect `((= kind (gfx-code texture-kind ,a)) (gfx-code texture-kind ,b))) (t kind))))
    (table (d2-shadow d2) (d2-array-shadow d2-array) (cube-shadow cube) (cube-array-shadow cube-array))))

(defmacro mx-texture-unit ((gfx u) &body body)
  "BODY with the properties of unit U's texture that both functions below ask for"
  `(let* ((kind (gfx-ref ,gfx texture ,u kind))
          (linear (= (gfx-ref ,gfx texture ,u layout) (gfx-code texture-layout linear)))
          (cube (or (= kind (gfx-code texture-kind cube)) (= kind (gfx-code texture-kind cube-shadow))))
          (cubes (or (= kind (gfx-code texture-kind cube-array)) (= kind (gfx-code texture-kind cube-array-shadow))))
          (row (or (= kind (gfx-code texture-kind d2-array)) (= kind (gfx-code texture-kind d2-array-shadow))))
          (deep (= kind (gfx-code texture-kind d3)))
          (count (cond (deep (gfx-ref ,gfx texture ,u depth))
                       (cubes (floor (gfx-ref ,gfx texture ,u layers) 6))
                       (row (gfx-ref ,gfx texture ,u layers))
                       (t 1))))
     (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) count))
     ,@body))

(defun mx-texture-refusal (gfx u key va)
  "why the card cannot take texture U of GFX at its address VA, or 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u key) (type (unsigned-byte 64) va))
  (mx-texture-unit (gfx u)
    (let ((w (gfx-ref gfx texture u width)) (h (gfx-ref gfx texture u height)) (levels (gfx-ref gfx texture u levels))
          (layers (gfx-ref gfx texture u layers)) (pitch (gfx-ref gfx texture u pitch)) (tiles (gfx-ref gfx texture u tile-mode))
          (srgb (gfx-ref gfx texture u srgb)))
      (declare (type (unsigned-byte 32) w h levels layers pitch tiles srgb))
      (cond ((= key 0) 1)
            ((not (or deep cube cubes row (= kind (gfx-code texture-kind d2)) (= kind (gfx-code texture-kind d2-shadow)))) 12)
            ((not (or linear (= (gfx-ref gfx texture u layout) (gfx-code texture-layout block-linear)))) 2)
            ((and (not linear) (or (> (logand tiles 15) 5) (> (ash tiles -4) 5))) 2)
            ((if linear
                 (or (/= (logand va 31) 0) (/= (logand pitch 31) 0) (= pitch 0) (>= pitch #x200000))
                 ;; a tiled one's rows are as long as its width asks for, in GOBs of 64 bytes
                 (or (/= (logand va 511) 0)
                     (/= (ash (+ pitch 63) -6) (ash (+ (mx-tex-row-bytes (logand key #x7F) w) 63) -6))))
             3)
            ((or (>= va (ash 1 48)) (= w 0) (= h 0) (= count 0) (> count #x4000) (= levels 0) (> levels 16)
                 (>= (gfx-ref gfx texture u base-level) levels)
                 (and (or cube cubes) (or (/= w h) (/= (* 6 count) layers))))
             4)
            ((and linear (or (> levels 1) (> count 1) deep cube cubes row)) 5)
            ((> (gfx-ref gfx texture u samples) 1) 6)
            ((not (or (= srgb 0) (= srgb (mx-tic-srgb-mask (logand key #x7F) (ldb (byte 3 7) key))))) 7)
            ((/= (gfx-ref gfx texture u border) 0) 8)
            ((/= (gfx-ref gfx texture u base-layer) 0) 9)
            (t 0)))))

(defun mx-texture-source (key swizzle own)
  "the X_SOURCE of SWIZZLE, a component swizzle: one of the format's channels that KEY places, or a constant. OWN is the
   channel that the identity stands for, 0 to 3"
  (declare (type (unsigned-byte 32) key swizzle own))
  (cond ((= swizzle (gfx-code component-swizzle zero)) (mxtv :tic-bl x-source in-zero))
        ((= swizzle (gfx-code component-swizzle one))
         (if (and (mx-tic-int-p (ldb (byte 3 7) key)) (mx-tic-int-p (ldb (byte 3 10) key)))
             (mxtv :tic-bl x-source in-one-int)
             (mxtv :tic-bl x-source in-one-float)))
        (t (let ((c (if (= swizzle (gfx-code component-swizzle identity)) own (- swizzle (gfx-code component-swizzle r)))))
             (declare (type (unsigned-byte 32) c))
             (logand (ash key (- (+ 19 (* 3 (logand c 3))))) 7)))))

(defun mx-texture-head (gfx u key va words)
  "texture U of GFX, its texels at the card's address VA, as the header WORDS -> 0, or why not"
  (declare (type gfx gfx) (type (unsigned-byte 32) u key) (type (unsigned-byte 64) va) (type (simple-array (unsigned-byte 32) (8)) words))
  (let ((why (mx-texture-refusal gfx u key va)))
    (declare (type (unsigned-byte 32) why))
    (when (= why 0)
      (mx-texture-unit (gfx u)
        (let ((lo (wrap 32 va)) (hi (wrap 32 (ash va -32))) (tiles (gfx-ref gfx texture u tile-mode))
              (last (- (gfx-ref gfx texture u levels) 1)))
          (declare (type (unsigned-byte 32) lo hi tiles last))
          (macrolet ((source (field own) `(mx-texture-source key (gfx-ref gfx texture u ,field) ,own)))
            (setf (aref words 0) (logior (logand key #x7FFFF)
                                          (mx-tex-word :tic-bl 0 (x-source (source swizzle-r 0)) (y-source (source swizzle-g 1))
                                                       (z-source (source swizzle-b 2)) (w-source (source swizzle-a 3))))))
          ;; the low bits of the address are 0 (MX-TEXTURE-REFUSAL), so that either form's field is the whole word
          (setf (aref words 1) lo
                (aref words 2) (if linear
                                          (mx-tex-word :tic-pitch 2 (address-bits47to32 hi) (header-version :value select-pitch))
                                          (mx-tex-word :tic-bl 2 (address-bits47to32 hi) (header-version :value select-blocklinear)))
                (aref words 3) (logior (if linear
                                                  (mx-tex-word :tic-pitch 3 (pitch-bits20to5 (ash (gfx-ref gfx texture u pitch) -5)))
                                                  (mx-tex-word :tic-bl 3 (gobs-per-block-height tiles) (gobs-per-block-depth (ash tiles -4))))
                                              (mx-tex-word :tic-bl 3 (lod-aniso-quality :value lod-quality-high)
                                                           (lod-iso-quality :value lod-quality-high) (max-mip-level last)))
                (aref words 4) (logior (mx-tex-word :tic-bl 4 (s-r-g-b-conversion (if (= (gfx-ref gfx texture u srgb) 0) 0 1))
                                                           (border-size :value border-sampler-color))
                                              (if linear
                                                  (mx-tex-word :tic-bl 4 (texture-type :value two-d-no-mipmap))
                                                  (mx-tex-word :tic-bl 4 (texture-type (mx-named-value texture-kind (mx-texture-colour-kind kind))))))
                (aref words 5) (mx-tex-word :tic-bl 5 (depth-minus-one (- count 1))
                                                   (normalized-coords (- 1 (gfx-ref gfx texture u unnormalized))))
                (aref words 6) 0
                (aref words 7) (let* ((base-lvl (min (gfx-ref gfx texture u base-level) last))
                                      (raw-vl (gfx-ref gfx texture u view-levels))
                                      (max-lvl (if (= raw-vl 0) last (min last (+ base-lvl raw-vl -1)))))
                                 (declare (type (unsigned-byte 32) base-lvl raw-vl max-lvl))
                                 (mx-tex-word :tic-bl 7 (res-view-min-mip-level base-lvl)
                                              (res-view-max-mip-level max-lvl))))
          (mx-head-put texture-size gfx u words))))
    why))

;;; ---- the sampler ----------------------------------------------------------------------------------------------------

(defun mx-sampler-border-p (v)
  "does ADDRESS_U's value V read the border's colour?"
  (declare (type (unsigned-byte 32) v))
  (or (= v (mxtv :tsc address-u border)) (= v (mxtv :tsc address-u clamp-ogl)) (= v (mxtv :tsc address-u mirror-once-border))
      (= v (mxtv :tsc address-u mirror-once-clamp-ogl))))

(defun mx-sampler-refusal (gfx u)
  "why the card cannot take sampler U of GFX, or 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u))
  (let ((x (mx-named-value address-mode (gfx-ref gfx sampler u address-u))) (y (mx-named-value address-mode (gfx-ref gfx sampler u address-v)))
        (z (mx-named-value address-mode (gfx-ref gfx sampler u address-w))))
    (declare (type (unsigned-byte 32) x y z))
    (cond ((not (mx-head-known-p sampler gfx u)) 10)
          ;; the border of an sRGB texture is a colour of its own, 8 bits of sRGB each: 0 and 1 are the same in both
          ((and (/= (gfx-ref gfx texture u srgb) 0)
                (or (mx-sampler-border-p x) (mx-sampler-border-p y) (mx-sampler-border-p z))
                (macrolet ((between (&rest fields)
                             `(or ,@(loop for f in fields collect `(let ((v (gfx-ref gfx sampler u ,f)))
                                                                     (declare (type single-float v))
                                                                     (not (or (= v 0.0) (= v 1.0))))))))
                  (between border-r border-g border-b)))
           11)
          (t 0))))

(defun mx-sampler-head (gfx u words)
  "sampler U of GFX as the 8 words WORDS -> 0, or why not"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (simple-array (unsigned-byte 32) (8)) words))
  (let ((why (mx-sampler-refusal gfx u)))
    (declare (type (unsigned-byte 32) why))
    (when (= why 0)
      (dotimes (k 8) (setf (aref words k) 0))
      (mx-head-put sampler gfx u words)
      (let ((kind (gfx-ref gfx texture u kind)))
        (declare (type (unsigned-byte 8) kind))
        (macrolet ((also (n &rest fields) `(setf (aref words ,n) (logior (aref words ,n) (mx-tex-word :tsc ,n ,@fields))))
                   (byte-of (field) `(if (= (the single-float (gfx-ref gfx sampler u ,field)) 1.0) 255 0)))
          (also 0 (s-r-g-b-conversion 1))
          ;; with a ratio the filter of a picture made smaller has a value of its own, and MIN_LINEAR's bits are in it
          (when (and (/= (mxt :tsc words max-anisotropy) 0) (= (mxt :tsc words min-filter) (mxtv :tsc min-filter min-linear)))
            (also 1 (min-filter :value min-aniso)))
          (when (or (= kind (gfx-code texture-kind cube)) (= kind (gfx-code texture-kind cube-shadow))
                    (= kind (gfx-code texture-kind cube-array)) (= kind (gfx-code texture-kind cube-array-shadow)))
            (also 1 (cubemap-interface-filtering :value auto-span-seam)))
          (also 2 (s-r-g-b-border-color-r (byte-of border-r)))
          (also 3 (s-r-g-b-border-color-g (byte-of border-g)) (s-r-g-b-border-color-b (byte-of border-b))))))
    why))
