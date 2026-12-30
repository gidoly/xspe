;;;; headmap.lisp - the texture header's and the sampler's fields as places of the abstract graphics state, read both ways.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Clauses of DEFINE-MX-STATE (state3d.lisp), with a descriptor's kind in place of a method. They stand once: tic.lisp
;;;; reads them forward for the guest, texture3d.lisp backward for a card. What takes more than one field to say (a
;;;; texture's layout, its address, its number of levels) is in those files.
;;;;
;;;;   (mx-head-derive GROUP words gfx u)    the places of element U from the 8 words of a descriptor
;;;;   (mx-head-known-p GROUP gfx u)         has the descriptor a value for each name that these places hold?
;;;;   (mx-head-put GROUP gfx u words)       the fields into WORDS, whose bits for them are 0
;;;;   (mx-named-value KIND form)            the first number that DEFINE-MX-NAMES gives the canonical value FORM

(in-package :dev.gpu.nvgpu)

(define-mx-names component-swizzle (mx-tic-swizzle :tic-bl x-source nil zero)
  (zero in-zero) (one in-one-float in-one-int) (r in-r) (g in-g) (b in-b) (a in-a))
(define-mx-names texture-kind (mx-tic-kind :tic-bl texture-type nil d2)
  (d2 two-d one-d two-d-no-mipmap one-d-buffer) (d2-array two-d-array one-d-array) (d3 three-d) (cube cubemap) (cube-array cubemap-array))
(define-mx-names address-mode (mx-tsc-address :tsc address-u nil repeat)
  (repeat wrap) (mirrored-repeat mirror) (clamp-to-edge clamp-to-edge) (clamp-to-border border) (clamp clamp-ogl)
  (mirror-clamp-to-edge mirror-once-clamp-to-edge) (mirror-once-clamp-to-border mirror-once-border) (mirror-once-clamp mirror-once-clamp-ogl))
(define-mx-names (tsc-compare compare-op) (mx-tsc-compare :tsc depth-compare-func nil never)
  (never zc-never) (less zc-less) (equal zc-equal) (less-or-equal zc-lequal) (greater zc-greater) (not-equal zc-notequal)
  (greater-or-equal zc-gequal) (always zc-always))
(define-mx-names (tsc-mag filter) (mx-tsc-mag :tsc mag-filter nil linear) (nearest mag-point) (linear mag-linear))
(define-mx-names (tsc-min filter) (mx-tsc-min :tsc min-filter nil linear) (nearest min-point) (linear min-linear min-aniso))
(define-mx-names mipmap-mode (mx-tsc-mip :tsc mip-filter nil none) (none mip-none) (nearest mip-point) (linear mip-linear))
(define-mx-names reduction-mode (mx-tsc-reduction :tsc reduction-filter nil average) (average red-none) (min red-minimum) (max red-maximum))
(mx-names-function component-swizzle "a header's X_SOURCE (the same values for each component) as a component swizzle")
(mx-names-function texture-kind "a header's TEXTURE_TYPE as a kind of texture")
(mx-names-function address-mode "an ADDRESS_U (V, P: the same values) as an address mode")
(mx-names-function tsc-compare "a DEPTH_COMPARE_FUNC as a compare operation")
(mx-names-function tsc-mag "a MAG_FILTER as a filter")
(mx-names-function tsc-min "a MIN_FILTER as a filter")
(mx-names-function mipmap-mode "a MIP_FILTER as a mode")
(mx-names-function reduction-mode "a REDUCTION_FILTER as a mode")

(define-mx-state sampler
  (:tsc (u 32)
    ((sampler u address-u) (name address-mode address-u)) ((sampler u address-v) (name address-mode address-v))
    ((sampler u address-w) (name address-mode address-p))
    ((sampler u compare-enable) (field depth-compare)) ((sampler u compare) (name tsc-compare depth-compare-func))
    ((sampler u reduction) (name reduction-mode reduction-filter))
    ((sampler u mag-filter) (name tsc-mag mag-filter)) ((sampler u min-filter) (name tsc-min min-filter))
    ((sampler u mipmap-mode) (name mipmap-mode mip-filter))
    ((sampler u lod-bias) (signed mip-lod-bias)) ((sampler u min-lod) (fixed min-lod-clamp)) ((sampler u max-lod) (fixed max-lod-clamp))
    ((sampler u anisotropy) (steps max-anisotropy 1.0 2.0 4.0 6.0 8.0 10.0 12.0 16.0))
    ((sampler u border-r) (float border-color-r)) ((sampler u border-g) (float border-color-g))
    ((sampler u border-b) (float border-color-b)) ((sampler u border-a) (float border-color-a))))

;; the same bits in the header of either layout. A buffer's has its width in two parts
(define-mx-state texture-size
  (:tic-bl (u 32) ((texture u width) (less 1 width-minus-one)) ((texture u height) (less 1 height-minus-one))))
(define-mx-state texture-channels
  (:tic-bl (u 32)
    ((texture u swizzle-r) (name component-swizzle x-source)) ((texture u swizzle-g) (name component-swizzle y-source))
    ((texture u swizzle-b) (name component-swizzle z-source)) ((texture u swizzle-a) (name component-swizzle w-source))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mx-head-clauses (group)
    "GROUP's descriptor and its clauses"
    (mx-state-check :3d group)
    (let ((m (mx-state-group group)))
      (unless (and (= (length m) 1) (keywordp (first (first m)))) (error "~A is not one descriptor's" group))
      (values (first (first m)) (cddr (first m))))))

(defmacro mx-named-value (kind form)
  `(case ,form
     ,@(mapcar (lambda (r) (list (first r) (second r))) (mx-names-codes :3d kind))
     (otherwise ,(second (first (mx-names-codes :3d kind))))))

(defmacro mx-head-derive (group words gfx u)
  (multiple-value-bind (kind clauses) (mx-head-clauses group)
    `(setf ,@(loop for (place value) in clauses
                   append (list (mx-place-form gfx (mx-place-key place) u)
                                (mx-value-form value kind (lambda (f) `(mxt ,kind ,words ,f))))))))

(defmacro mx-head-known-p (group gfx u)
  (multiple-value-bind (kind clauses) (mx-head-clauses group)
    (declare (ignore kind))
    `(and ,@(loop for (place value) in clauses
                  when (mx-is-word (first value) "NAME")
                    collect `(case ,(mx-place-form gfx (mx-place-key place) u)
                               (,(mapcar #'first (mx-names-codes :3d (second value))) t)
                               (otherwise nil))))))

(defmacro mx-head-put (group gfx u words)
  (multiple-value-bind (kind clauses) (mx-head-clauses group)
    `(progn
       ,@(loop for (place value) in clauses
               append (loop for (f form) in (mx-field-forms :3d kind value (mx-place-form gfx (mx-place-key place) u))
                            for (nil lo) = (mx-tex-find kind f)
                            collect `(setf (aref ,words ,(floor lo 32))
                                           (logior (aref ,words ,(floor lo 32)) (wrap 32 (ash ,form ,(mod lo 32))))))))))

(defun mx-tic-canon-type (ty)
  "Canonicalize FORCE_FP16 data types to their plain SNORM/UNORM equivalents."
  (declare (type (unsigned-byte 32) ty))
  (cond ((= ty (mxtv :tic-bl r-data-type num-snorm-force-fp16)) (mxtv :tic-bl r-data-type num-snorm))
        ((= ty (mxtv :tic-bl r-data-type num-unorm-force-fp16)) (mxtv :tic-bl r-data-type num-unorm))
        (t ty)))

(defun mx-tic-int-p (ty)
  "is the data type TY one of the integers?"
  (declare (type (unsigned-byte 32) ty))
  (or (= ty (mxtv :tic-bl r-data-type num-uint)) (= ty (mxtv :tic-bl r-data-type num-sint))))

(defun mx-tic-srgb-mask (comps rt)
  "the channels (1 r, 2 g, 4 b) of COMPONENTS and R_DATA_TYPE that the texture unit turns from sRGB into linear light. It
   has the switch in every header, and it works for UNORM colours of 8 bits a channel at most, BC1 to BC3 and BC7: every
   other plain format, BC4 to BC6H and E5B9G9R9 stay as they are, and so does the second channel of G8R8 (seen on a GTX
   1050 and a GTX 1060, nvrm_nxcard3d_hw). ASTC and ETC2, which those cards lack, have sRGB forms of their own in NVN and
   deko3d"
  (declare (type (unsigned-byte 32) comps rt))
  (macrolet ((one-of (&rest names) `(or ,@(loop for n in names collect `(= comps (mxtv :tic-bl components ,n))))))
    (if (or (one-of sizes-dxt1 sizes-dxt23 sizes-dxt45 sizes-bc7u sizes-etc2-rgb sizes-etc2-rgb-pta sizes-etc2-rgba)
        (<= (mxtv :tic-bl components sizes-astc-2d-4x4) comps (mxtv :tic-bl components sizes-astc-2d-10x6))
        (and (= (mx-tic-canon-type rt) (mxtv :tic-bl r-data-type num-unorm))
             (one-of sizes-a8b8g8r8 sizes-x8b8g8r8 sizes-a4b4g4r4 sizes-a5b5g5r1 sizes-a1b5g5r5 sizes-b5g6r5 sizes-b6g5r5 sizes-g8r8 sizes-r8
                     sizes-g4r4)))
        (if (one-of sizes-g8r8) 1 7)
        0)))
