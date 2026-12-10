;;;; gpuvk.lisp - the Switch's GPU drawn through the presenter: the 3D engine's events bound to src/present.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors (render-target corner read in place, kept texture parts,
;;;;   and vertex-texture continuations, [SCARLETNX]).
;;;;
;;;; The 3D engine (src/isa/sm53/draw.lisp) derives the abstract graphics
;;;; state (src/core/gfx.lisp) at each draw and clear, and calls
;;;; (MX-EVENT CH KIND). On the Switch the presenter is its consumer, so
;;;; this file defines MX-EVENT again over the presenter's entry points, as
;;;; the PS3's src/sys/ps3/present.lisp does for the RSX. There is no pair
;;;; file between the Maxwell GPU and Vulkan: the state that reaches the
;;;; presenter is the abstract one, and the presenter's own code does the
;;;; rest, as for every GPU.
;;;;
;;;;   clear    PRESENT-CLEAR of the state: the rendering to its targets (one
;;;;            image for each address, size and format; the formats are
;;;;            src/isa/sm53/fmtgfx.lisp's DEFTEXFMTs, their Vulkan formats
;;;;            the build's plans), then vkCmdClearAttachments, or a draw of
;;;;            the rectangle for a clear of some colour channels only
;;;;   draw     the two programs translated (step 9f: MXSPV, below; slot 0,
;;;;            VertexA, as the vertex stage's prefix, its header joined
;;;;            with B's by MX-SPH-DUAL), cached by the program cache
;;;;            (src/present/progs.lisp), the data block of the constant
;;;;            banks bound, and the draw made by PRESENT-DRAW
;;;;            (src/present/pdraw.lisp). A draw whose program is not
;;;;            translated is refused: counted in *MX-VK-UNSHADED* by reason
;;;;            (*MX-VK-WHY*) and in the presenter's skipped draws (reason
;;;;            0), said once. A program whose control flow the translator
;;;;            refuses is refused (spvxlf.lisp); so is an integer vertex attribute or
;;;;            colour target (the modules read and write floats), and a
;;;;            draw with no pixel program
;;;;   launch   a compute launch is not run (counted by compute.lisp)
;;;;
;;;; The GPU engines' writes to memory (MX-WROTE, puller.lisp) go to the
;;;; presenter's texture cache (src/present/texcache.lisp) by GPU address,
;;;; the address a texture header names: a texture they write over is
;;;; uploaded again at its next use, and to the program cache through the
;;;; same page buckets. The CPU's stores are not sent yet: the program cache
;;;; checks a program's bytes at each use (progs.lisp).
;;;;
;;;; A draw's vertex buffers and constant buffers are named by GPU address
;;;; in the abstract state; the presenter's generic input (src/present/
;;;; input.lisp) stages their bytes through PRESENT-GUEST-PUT, which this
;;;; file defines over the GPU's address space: page by page through the
;;;; GMMU (the pages of a buffer need not be adjacent in guest memory), a
;;;; page not mapped read as zeros (counted by the puller's MX-UNMAPPED).
;;;; The bytes go a word at a time through HOST-VKP-PUT32 (TODO: one copy
;;;; of a page from the wide space, a host of the device layer, when the
;;;; open changes to src/present/hosts.lisp are in).
;;;;
;;;; A block linear texture is laid out in rows on the GPU by the detile
;;;; shader that src/present/detile.lisp writes from MX-BL-OFFSET itself
;;;; (MX-BL-DETILE, below): its four words are the row's bytes, the rows,
;;;; and the block's height and depth (log2 GOBs).
;;;;
;;;; A texture unit is made by a handle (MX-VK-TEXTURE: which handles a
;;;; draw reads is its programs' to say, a later step; a caller gives them).
;;;; A texture goes
;;;; through the presenter's generic cache: when it is new or written over,
;;;; level 0 is put into the upload space page by page, laid out by
;;;; MX-BL-DETILE (block linear) or as it is (pitch, one put a row), and
;;;; copied into its image. Not made yet (the unit off, counted in
;;;; *MX-VK-TEX-REFUSED*, said once): a format whose host bytes are not the
;;;; guest's (a repack: TODO, a compute shader as for the layout), a cube,
;;;; a level past 0 (said, level 0 made), a texture past the detile's 16 MiB,
;;;; a texture with no room in the frame's upload space (a block linear one
;;;; takes a whole 16 MiB window of binding 2: TODO, the window's range
;;;; made the texture's).
;;;;
;;;; The guest memory behind a target is not read or written, as for the RSX
;;;; (src/present/README.md, "Images"): a target the CPU draws or reads
;;;; shows the presenter's image only. NVN's QueuePresentTexture shows one
;;;; (MX-SHOW, below, through vi's VI-SHOW-GPU): the target at the window
;;;; texture's GPU address, of its size, as the frame's end. The binder's
;;;; frames (vi's buffer queue) are not shown yet.

(in-package :isa.sm53)

(declaim (type (unsigned-byte 64) *mx-vk-unshaded* *mx-vk-drawn*)
         (type (simple-array (unsigned-byte 64) (10)) *mx-vk-why*))
(defparameter *mx-vk-unshaded* 0)        ; draws not drawn: a program not translated (the reasons in *MX-VK-WHY*)
(defparameter *mx-vk-drawn* 0)           ; draws drawn
;; the programs refused, by reason: 0 the slot off, 1 the header (MX-SPH-IFACE), 2 the translator (its reason
;; said: flow, a word with no place in the interface, ...), 3 the module, 4 a vertex attribute of an integer type,
;; 5 the data block, 6 an integer colour target, 7 a texture unit not made (MX-VK-UNITS: the handle, the header, the
;; image, or a form the texture's kind or format cannot take), 8 an integer texture (the modules sample floats)
(defparameter *mx-vk-why* (make-array 10 :element-type '(unsigned-byte 64) :initial-element 0))

(defmacro +mx-corner-wrap+ () 0)
(defmacro +mx-corner-filter+ () 1)
(defmacro +mx-corner-aniso+ () 2)
(defmacro +mx-corner-reduction+ () 3)
(defmacro +mx-corner-compare+ () 4)
(defmacro +mx-corner-unnorm+ () 5)
(defmacro +mx-corner-target+ () 6)
(defmacro +mx-corner-ok+ () 7)
(declaim (type (unsigned-byte 64) *mx-vk-corner-in-place* *mx-vk-corner-copy*)
         (type (simple-array (unsigned-byte 64) (8)) *mx-vk-corner-why*)
         (type (unsigned-byte 32) *mx-vk-fs-corner* *mx-vk-data-at*))
(defparameter *mx-vk-corner-in-place* 0)
(defparameter *mx-vk-corner-copy* 0)
(defparameter *mx-vk-corner-why* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-vk-fs-corner* 0)
(defparameter *mx-vk-data-at* 0)

(defun mx-vk-unshaded (p why)
  "a draw whose programs are not translated, or whose data is not made: refused, counted, said once"
  (declare (type present:present p) (type (unsigned-byte 8) why))
  (setq *mx-vk-unshaded* (+ *mx-vk-unshaded* 1))
  (setf (aref *mx-vk-why* why) (+ (aref *mx-vk-why* why) 1))
  (present:present-skip p 0)
  (when (mx-say-once 46)
    (say 0 "maxwell: a draw is not drawn: a program of it is not translated to SPIR-V (counted by reason)"))
  nil)

;;; ---- the programs (step 9f) ----------------------------------------------------------------------------------
;;; The translator of the build (src/isel/spvxl.lisp) on SM53: the attribute spaces as the stage's interface
;;; (MX-SPH-IFACE fills it from the header), the constant banks through the draw's data block (set 1 binding 2:
;;; entry 18 g + b of its table the bank b of bind group g, at words 2 e and 2 e + 1 its first word and its
;;; size in words; a word past the size reads 0, a bank past 17 reads 0). LDC from a register reads a bank at an
;;; index read at run time (the array's tile, gpuxl.lisp): its module reads all 18 banks. The instructions are
;;; those step 9's tests cover (straight-line integer and float code, the attribute words); a program with
;;; another is refused with the translator's reason (a branch: flow, step 9d). The float policy is the build's mode's (step 9's Q4): mle's exact, hle's
;;; any NaN. Float control execution modes are gated on the build device's float32 properties so a shader
;;; never declares DenormFlushToZero or DenormPreserve where the device lacks it. Where the build's device has VK_KHR_shader_fma and shaderFmaFloat32, the hosts are the fused ones: FFMA
;;; is OpFmaKHR, one rounding as the guest's ([SPVFMA]). Without it, mle has no plan for FFMA, and hle takes it as the
;;; rounded product, then the rounded sum (spv.lisp, FLOAT-RELAX).

(defmacro mx-define-spv ()
  `(isel:define-spv-translator mxspv :isa isa.sm53::sm53 :combine isa.sm53::*sm53-modifier-sets*
     :hosts ,(let ((fma (and (isa.vk:vk-extension "VK_KHR_shader_fma") (isa.vk:vk-feature isa.vk::shader-fma-float32)))
                   (mle (eq (build-value :mode :hle) :mle)))
               (cond ((and fma mle) '(:spv-float-flush-fma :spv-float-fma))
                     (fma '(:spv-float-flush-any-fma :spv-float-any-fma))
                     (mle '(:spv-float-flush :spv-float))
                     (t '(:spv-float-flush-any :spv-float-any))))
     :device-modes ,(append (and (isa.vk:vk-limit isa.vk::shader-signed-zero-inf-nan-preserve-float32) '(:nan-preserve))
                            (and (isa.vk:vk-limit isa.vk::shader-denorm-preserve-float32) '(:denorm-preserve))
                            (and (isa.vk:vk-limit isa.vk::shader-denorm-flush-to-zero-float32) '(:denorm-flush))
                            (and (isa.vk:vk-extension "VK_KHR_shader_fma") (isa.vk:vk-feature isa.vk::shader-fma-float32)
                                 '(:fma)))
     :decode isa.sm53::sm53-decode :guard isa.sm53::sm53-guard :skip isa.sm53::sm53-sched-p
     :io (:in isa.sm53::ain :out isa.sm53::aout :handles isa.sm53::th)
     :arrays ((isa.sm53::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
     :names (isa.sm53::exit
             isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
             isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i isa.sm53::iadd3-r
             isa.sm53::lop-r isa.sm53::lop-c isa.sm53::lop32i
             isa.sm53::sel-r isa.sm53::sel-c
             isa.sm53::isetp-r isa.sm53::isetp-c isa.sm53::isetp-i isa.sm53::iset-r isa.sm53::imnmx-r
             isa.sm53::shl-i isa.sm53::shr-i isa.sm53::shl-r
             isa.sm53::iscadd-r isa.sm53::iscadd32i isa.sm53::popc-r
             isa.sm53::imul-r isa.sm53::imad-r isa.sm53::xmad-r isa.sm53::lea-lr isa.sm53::shf-lr
             isa.sm53::icmp-r isa.sm53::i2i-r
             isa.sm53::pset isa.sm53::psetp
             isa.sm53::bra
             isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fmul-r isa.sm53::ffma-r isa.sm53::fmnmx-r
             isa.sm53::fsetp-r isa.sm53::fset-r isa.sm53::fcmp-r isa.sm53::rro-r isa.sm53::fchk-r isa.sm53::mufu
             isa.sm53::ald isa.sm53::ast isa.sm53::ipa
             isa.sm53::texs isa.sm53::tlds isa.sm53::tld4s isa.sm53::tex isa.sm53::tld
             ;; FMUL and FSETP with a constant: refusals of step 9f's corpus that need no new feature (F2I and
             ;; ISCADD with a constant have no plan yet: no gain)
             isa.sm53::fmul-c isa.sm53::fsetp-c
             ;; the described instructions that a Switch game's 8248 programs use, and NOP and DEPBAR: with an
             ;; instruction outside this list, a program is refused at its first use (reason 2), so the corpus
             ;; test names the first instruction that has no plan, not the first that is not listed
             isa.sm53::ffma-cr isa.sm53::ffma-rc isa.sm53::ffma-i isa.sm53::fmul-i isa.sm53::fmul32i
             isa.sm53::fadd-i isa.sm53::fadd32i isa.sm53::fmnmx-c isa.sm53::fmnmx-i isa.sm53::fsetp-i
             isa.sm53::fset-i isa.sm53::fset-c isa.sm53::fcmp-cr isa.sm53::csetp
             isa.sm53::f2f-r isa.sm53::f2f-c isa.sm53::f2i-r isa.sm53::f2i-c isa.sm53::i2f-r isa.sm53::i2f-c
             isa.sm53::i2i-c isa.sm53::dmul-r isa.sm53::dfma-r isa.sm53::dadd-r
             isa.sm53::sel-i isa.sm53::lop-i isa.sm53::lop3-r isa.sm53::lop3-i isa.sm53::lop3-c
             isa.sm53::xmad-i isa.sm53::xmad-cr isa.sm53::xmad-rc isa.sm53::iscadd-i isa.sm53::iscadd-c
             isa.sm53::iadd3-i isa.sm53::imnmx-i isa.sm53::icmp-i isa.sm53::icmp-cr isa.sm53::lea-li isa.sm53::shf-rr
             isa.sm53::shr-r isa.sm53::shr-c isa.sm53::iset-i isa.sm53::iset-c
             isa.sm53::bfi-i isa.sm53::bfe-i isa.sm53::bfe-r isa.sm53::r2p-i isa.sm53::p2r-i isa.sm53::s2r
             isa.sm53::ldc isa.sm53::ldg isa.sm53::stg isa.sm53::ldl isa.sm53::stl
             isa.sm53::ssy isa.sm53::sync isa.sm53::pbk isa.sm53::brk isa.sm53::brx isa.sm53::kil
             isa.sm53::cal isa.sm53::jcal isa.sm53::pret isa.sm53::ret isa.sm53::pcnt isa.sm53::pexit isa.sm53::cont
             isa.sm53::bpt
             isa.sm53::shl-c isa.sm53::imul-c isa.sm53::imul-i isa.sm53::imul32i
             isa.sm53::imad-rc isa.sm53::imad-cr isa.sm53::imad-i isa.sm53::imad32i
             isa.sm53::iadd3-c isa.sm53::imnmx-c
             isa.sm53::popc-c isa.sm53::popc-i isa.sm53::flo-i
             isa.sm53::lea-lc isa.sm53::lea-hr isa.sm53::lea-hc isa.sm53::shf-li isa.sm53::shf-ri
             isa.sm53::icmp-rc isa.sm53::i2i-i isa.sm53::cset
             isa.sm53::ffma32i isa.sm53::f2f-i isa.sm53::f2i-i isa.sm53::i2f-i
             isa.sm53::rro-c isa.sm53::rro-i isa.sm53::fcmp-rc isa.sm53::fcmp-i isa.sm53::fchk-c isa.sm53::fchk-i
             isa.sm53::isberd isa.sm53::txq
             isa.sm53::nop isa.sm53::depbar)))
;; in ISEL's package, as the translator's own functions are: DEFSTRUCT interns its constructor and accessors in
;; the package of its expansion
(in-package :isel)
(isa.sm53::mx-define-spv)
(in-package :isa.sm53)

(declaim (type isel::mxspv-xl *mx-xl*) (type (simple-array (unsigned-byte 32) (20)) *mx-sph-a* *mx-sph-b* *mx-sph*)
         (type (simple-array (unsigned-byte 64) (2)) *mx-vk-mask*))
(defvar *mx-xl* (isel::make-mxspv-xl))
(defvar *mx-sph-a* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-sph-b* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-vk-mask* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)) ; this draw's banks
(declaim (type (simple-array (unsigned-byte 32) (2)) *mx-vk-entry*))
(defparameter *mx-vk-entry* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)) ; their cache entries

(defun mx-gpu-read32 (gva)
  "the word at GPU address GVA, 0 where no page is"
  (declare (type (unsigned-byte 64) gva))
  (let ((cpu (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) cpu))
    (if (= cpu 0) 0 (wmem-read 32 (ldb (byte 39 0) cpu)))))

(defun mx-sph-read (gva out)
  "OUT the program header at GPU address GVA"
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (20)) out))
  (dotimes (i 20) (setf (aref out i) (mx-gpu-read32 (+ gva (* 4 i)))))
  out)

(defun mx-code-hash (h gva words)
  "H with the WORDS 32-bit words at GPU address GVA (FNV-1a over the words)"
  (declare (type (unsigned-byte 64) h gva) (type (unsigned-byte 32) words))
  (dotimes (i words h)
    (setq h (wrap 64 (* (logxor h (mx-gpu-read32 (+ gva (* 4 i)))) #x100000001B3)))))

(defun mx-vk-hash (b wb a wa)
  "the hash of the WB words at B and (A not 0) the WA words at A: what a translation read"
  (declare (type (unsigned-byte 64) b a) (type (unsigned-byte 32) wb wa))
  (mx-code-hash (mx-code-hash #xCBF29CE484222325 b wb) a (if (= a 0) 0 wa)))

(defun mx-vk-key (ch stage &optional (corner 0))
  "the hash of what the translation of STAGE reads besides its words: corner slots on fragments, else 0"
  (declare (type (unsigned-byte 32) ch corner) (type (unsigned-byte 8) stage) (ignorable ch))
  (if (= stage (gfx-code shade-stage fragment)) (logand corner #xFFFF) 0))

(defun mx-vk-integer (ch)
  "1 when an active vertex attribute is an integer (SINT, UINT): the modules read floats (MX-SPH-IFACE)"
  (declare (type (unsigned-byte 32) ch))
  (dotimes (i 16 0)
    (let ((a (reg-3d ch set-vertex-attribute-a i)))
      (declare (type (unsigned-byte 32) a))
      (when (and (mx-is :3d set-vertex-attribute-a source active a)
                 (or (mx-is :3d set-vertex-attribute-a numerical-type num-sint a)
                     (mx-is :3d set-vertex-attribute-a numerical-type num-uint a)))
        (return-from mx-vk-integer 1)))))

(defmacro define-mx-integer (fn kind)
  "FN: 1 for the texel format of a KIND format (fmtgfx.lisp: :color, :texture) whose name says SINT or UINT"
  `(defun ,fn (c)
     (declare (type (unsigned-byte 32) c))
     (case c
       (,(or (loop for f in (mx-gfx-formats) for code from +mx-texfmt-first+
                   when (and (eq (second f) kind)
                             (or (search "SINT" (string-upcase (first f))) (search "UINT" (string-upcase (first f)))))
                     collect code)
             '(-1))
        1)
       (otherwise 0))))
(define-mx-integer mx-color-integer :color)
(define-mx-integer mx-texture-integer :texture)

(defun mx-vk-translate (p stage a b &optional (key 0))
  "the module of STAGE's program at GPU address B (A its VertexA, 0 for none), translated with KEY -> its cache
   entry, its handle 0 when it failed (*MX-XL*'s reason)"
  (declare (type present:present p) (type (unsigned-byte 8) stage) (type (unsigned-byte 64) a b key))
  (let* ((x *mx-xl*) (half (if (= a 0) 4096 2048)) (h 0))
    (declare (type (unsigned-byte 32) half) (type (unsigned-byte 64) h))
    (mx-sph-read b *mx-sph-b*)
    (if (= a 0)
        (dotimes (i 20) (setf (aref *mx-sph* i) (aref *mx-sph-b* i)))
        (mx-sph-dual (mx-sph-read a *mx-sph-a*) *mx-sph-b* *mx-sph*))
    ;; set 0's units: the fragment stage's 0 .. 15, the vertex stage's 16 .. 19 (docs/shade.md)
    (setf (isel::mxspv-stage x) stage (isel::mxspv-array-base x) (if (= stage (gfx-code shade-stage vertex)) 0 72)
          (isel::mxspv-unit-base x) (if (= stage (gfx-code shade-stage vertex)) 16 0)
          (isel::mxspv-unit-count x) (if (= stage (gfx-code shade-stage vertex)) 4 16)
          (isel::mxspv-corner-slots x) (if (= stage (gfx-code shade-stage fragment)) (logand key #xFFFF) 0))
    (if (= (mx-sph-iface *mx-sph* stage (isel::mxspv-iface x) (isel::mxspv-in-map x) (isel::mxspv-in-scale x) (isel::mxspv-out-word x)
                         (isel::mxspv-out-reg x))
           0)
        (setf (isel::mxspv-why x) 255)
        (let ((k 0))
          (declare (type (unsigned-byte 32) k))
          ;; the parts' words: VertexA's from word 0, the program's after it (or from word 0)
          (unless (= a 0)
            (dotimes (i half) (setf (aref (isel::mxspv-code x) i) (logior (mx-gpu-read32 (+ a 80 (* 8 i)))
                                                                    (ash (mx-gpu-read32 (+ a 84 (* 8 i))) 32))))
            (setf (aref (isel::mxspv-part-entry x) 0) 0 (aref (isel::mxspv-part-end x) 0) half)
            (setq k 1))
          (dotimes (i half) (setf (aref (isel::mxspv-code x) (+ (* k half) i))
                                  (logior (mx-gpu-read32 (+ b 80 (* 8 i))) (ash (mx-gpu-read32 (+ b 84 (* 8 i))) 32))))
          (setf (aref (isel::mxspv-part-entry x) k) (* k half) (aref (isel::mxspv-part-end x) k) (* (+ k 1) half)
                (isel::mxspv-parts x) (+ k 1))
          (let ((n (isel::mxspv-translate-parts x 0)))
            (declare (type (unsigned-byte 32) n))
            (unless (= n 0)
              (let* ((ar present::*present-arena*) (code (isa.vk:vk-alloc ar "uint32_t" n)))
                (if (= (isa.vk:vka-overflow ar) 1)
                    (isa.vk:vka-reset ar)
                    (progn
                      (dotimes (i n) (isa.vk:vk-set ar "uint32_t" (isa.vk:vk-elt "uint32_t" code i) (aref (isel::mxspv-words x) i)))
                      (setq h (isa.vk:vk-emit-shader-module ar (present:pr-device p) code (* 4 n)))
                      (isa.vk:vka-reset ar))))
              (when (= h 0) (setf (isel::mxspv-why x) 254))))))
    ;; the bytes it read: the headers and each part to its last word
    (let* ((wb (if (= (isel::mxspv-why x) 0) (+ 20 (* 2 (+ 1 (- (aref (isel::mxspv-part-last x) (- (isel::mxspv-parts x) 1))
                                                          (aref (isel::mxspv-part-entry x) (- (isel::mxspv-parts x) 1))))))
                   20))
           (wa (if (or (= a 0) (/= (isel::mxspv-why x) 0)) 20 (+ 20 (* 2 (+ 1 (aref (isel::mxspv-part-last x) 0))))))
           (hash (mx-vk-hash b wb a wa))
           (lo (if (= a 0) b (min a b))) (hi (if (= a 0) (+ b (* 4 wb)) (max (+ a (* 4 wa)) (+ b (* 4 wb))))))
      (declare (type (unsigned-byte 32) wb wa) (type (unsigned-byte 64) hash lo hi))
      (let ((i (present::progs-store b a stage key hash lo (- hi lo) h (if (= h 0) 0 (isel::mxspv-bank-mask x))
                                     (logior wb (ash wa 32)))))
        (declare (type (unsigned-byte 32) i))
        (unless (= present::*progs-evicted* 0)
          (isa.vk:host-vk-destroy-shader-module (present:pr-device p) present::*progs-evicted* 0))
        ;; the units the module samples: the handle word, the sample's flags and dimension (MX-VK-UNITS)
        (unless (= h 0)
          (when (= stage (gfx-code shade-stage fragment))
            (present::progs-set-corner i (isel::mxspv-tex-corner-mask x)))
          (let ((f (isel::mxspv-iface x)))
            (dotimes (k (isel::mxspv-unit-count x))
              (let ((w (aref (isel::mxspv-tex-word x) k)) (u (+ (isel::mxspv-unit-base x) k)))
                (declare (type (unsigned-byte 32) w u))
                (unless (= w #xFFFFFFFF)
                  (present::progs-set-unit i u (logior (logand w #xFFFF) (ash (aref (sif-sampler-flags f) u) 16)
                                                       (ash (aref (sif-sampler-dim f) u) 24))))))))
        ;; reason 255: the translator did not run, so its word is not said; the header's reason is (sph.lisp)
        (when (and (= h 0) (>= lib:*fmt-verbose* 1))
          (if (= (isel::mxspv-why x) 255)
              (let ((r *mx-sph-refused*))
                (declare (type (unsigned-byte 32) r))
                (say-on 0 "maxwell: the program at 0x" (hex b 10) " (stage " (udec stage) ") is not translated: reason 255, ")
                (case (ash r -12)
                  (1 (say 0 "the header's output word at 0x" (hex (logand r #xFFF) 3) " has no place"))
                  (2 (say 0 "the header's input word at 0x" (hex (logand r #xFFF) 3) " has no place"))
                  (3 (say 0 "two interpolations in the generic vector at 0x" (hex (logand r #xFFF) 3)))
                  (4 (say 0 "the header's type is not the stage's"))
                  (otherwise (say 0 "more than 32 slots"))))
              (say 0 "maxwell: the program at 0x" (hex b 10) " (stage " (udec stage) ") is not translated: reason "
                   (udec (isel::mxspv-why x)) " at word " (udec (isel::mxspv-fail-pc x)))))
        i))))

(defun mx-vk-program (p ch stage &optional (corner 0))
  "the module of channel CH's program of STAGE in *MX-GFX* -> its handle, 0 when refused (counted by reason); its
   banks in *MX-VK-MASK*"
  (declare (type present:present p) (type (unsigned-byte 32) ch corner) (type (unsigned-byte 8) stage))
  (let* ((gfx *mx-gfx*) (b (gs program stage identity)) (a (gs program stage prefix))
         (key (mx-vk-key ch stage corner)) (i (present::progs-find b a stage key)))
    (declare (type (unsigned-byte 64) b a key) (type (unsigned-byte 32) i))
    (when (= b 0) (mx-vk-unshaded p 0) (return-from mx-vk-program 0))
    ;; a hit: its bytes as they were
    (unless (or (= i (present::+progs-entries+))
                (= (present::progs-check i (mx-vk-hash b (ldb (byte 32 0) (present::progs-extra i))
                                                       a (ldb (byte 32 32) (present::progs-extra i))))
                   0))
      (setf (aref *mx-vk-mask* (if (= stage (gfx-code shade-stage vertex)) 0 1)) (present::progs-mask i)
            (aref *mx-vk-entry* (if (= stage (gfx-code shade-stage vertex)) 0 1)) i)
      (when (= (present::progs-handle i) 0) (mx-vk-unshaded p 2))
      (return-from mx-vk-program (present::progs-handle i)))
    (let ((j (mx-vk-translate p stage a b key)))
      (declare (type (unsigned-byte 32) j))
      (setf (aref *mx-vk-mask* (if (= stage (gfx-code shade-stage vertex)) 0 1)) (present::progs-mask j)
            (aref *mx-vk-entry* (if (= stage (gfx-code shade-stage vertex)) 0 1)) j)
      (when (= (present::progs-handle j) 0)
        (mx-vk-unshaded p (case (isel::mxspv-why *mx-xl*) (255 1) (254 3) (otherwise 2))))
      (present::progs-handle j))))

;; the upload space at AT := BYTES from GPU address GVA, a page at a time (the upload buffer zeroed where no page is)
(defun present::present-guest-put (at gva bytes)
  (declare (type (unsigned-byte 32) at bytes) (type (unsigned-byte 64) gva))
  (let ((done 0))
    (declare (type (unsigned-byte 32) done))
    (loop while (< done bytes)
          do (let* ((va (+ gva done)) (n (min (- bytes done) (- 4096 (logand va 4095)))) (cpu (gmmu-translate va)))
               (declare (type (unsigned-byte 64) va cpu) (type (unsigned-byte 32) n))
               (if (= cpu 0)
                   (progn (mx-unmapped va) (dotimes (k n) (present:host-vkp-put8 (+ at done k) 0)))
                   (let ((a (ldb (byte 39 0) cpu)) (k 0))
                     (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) k))
                     ;; words, then the bytes past the last whole word
                     (loop while (<= (+ k 4) n)
                           do (present:host-vkp-put32 (+ at done k) (wmem-read 32 (+ a k))) (setq k (+ k 4)))
                     (loop while (< k n)
                           do (present:host-vkp-put8 (+ at done k) (wmem-read 8 (+ a k))) (setq k (+ k 1)))))
               (setq done (+ done n)))))
  1)

;; *PRESENT-IDX-SCRATCH* at 0 := BYTES from GPU address GVA, page by page (zeroed where no page is)
(defun present::present-guest-get (gva bytes)
  (declare (type (unsigned-byte 32) bytes) (type (unsigned-byte 64) gva))
  (when (> bytes present::+present-input-most+)
    (return-from present::present-guest-get 0))
  (let ((done 0) (buf present::*present-idx-scratch*))
    (declare (type (unsigned-byte 32) done))
    (loop while (< done bytes)
          do (let* ((va (+ gva done)) (n (min (- bytes done) (- 4096 (logand va 4095)))) (cpu (gmmu-translate va)))
               (declare (type (unsigned-byte 64) va cpu) (type (unsigned-byte 32) n))
               (if (= cpu 0)
                   (progn (mx-unmapped va) (dotimes (k n) (setf (aref buf (+ done k)) 0)))
                   (let ((a (ldb (byte 39 0) cpu)) (k 0))
                     (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) k))
                     (loop while (<= (+ k 4) n)
                           do (let ((w (wmem-read 32 (+ a k))))
                                (declare (type (unsigned-byte 32) w))
                                (setf (aref buf (+ done k)) (logand w #xFF)
                                      (aref buf (+ done k 1)) (logand (ash w -8) #xFF)
                                      (aref buf (+ done k 2)) (logand (ash w -16) #xFF)
                                      (aref buf (+ done k 3)) (logand (ash w -24) #xFF)))
                              (setq k (+ k 4)))
                     (loop while (< k n)
                           do (setf (aref buf (+ done k)) (wmem-read 8 (+ a k))) (setq k (+ k 1)))))
               (setq done (+ done n)))))
  1)

;; the block linear layout's detile shader: (x y z) and the layout's words WB H BH BD
(present::define-detile mx-bl-detile mx-bl-offset 4)

(defun mx-wrote (gva bytes)
  "an engine's or CPU flush's write: invalidate textures and any cached render target over [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes))
  (present::texcache-wrote gva bytes)
  (let ((p present:*present*) (c *mx-vk-units*))
    (when (and (= (present:pr-open p) 1) (> (present:pr-target-count p) 0) (> bytes 0)
               (< gva (mvu-rt-max c)) (> (+ gva bytes) (mvu-rt-min c)))
      (let ((i 0) (changed 0))
        (declare (type (unsigned-byte 32) i) (type (unsigned-byte 8) changed))
        (loop while (< i (present:pr-target-count p))
              do (let* ((t-gva (aref (present:pr-target-address p) i))
                        (t-span (mx-vk-slot-span p i)))
                   (declare (type (unsigned-byte 64) t-gva t-span))
                   (if (and (/= t-gva 0) (> t-span 0) (< gva (+ t-gva t-span)) (< t-gva (+ gva bytes)))
                       (let ((img (aref (present:pr-target-image p) i)))
                         (declare (type (unsigned-byte 32) img))
                         (when (and (/= img 0) (< img (present:present-max-images)))
                           (mx-vk-views-drop p img)
                           (setf (aref (mvu-rt-write-gen c) img) 0 (aref (mvu-rt-read-gen c) img) 0))
                         (present:present-target-forget p t-gva)
                         (setq changed 1))
                       (setq i (+ i 1)))))
        (when (= changed 1) (mx-vk-refresh-bounds p)))))
  nil)

(defun mx-before-read (gva bytes)
  "flush any dirty render target overlapping [GVA, GVA + BYTES) back to guest memory"
  (declare (type (unsigned-byte 64) gva bytes))
  (let ((p present:*present*) (c *mx-vk-units*))
    (when (and (= (present:pr-open p) 1) (/= (mvu-rt-dirty c) 0) (> bytes 0)
               (< gva (mvu-rt-max c)) (> (+ gva bytes) (mvu-rt-min c)))
      (mx-vk-sync-targets p gva bytes)))
  nil)

(defun mx-flush-targets ()
  "flush all dirty render targets back to guest memory"
  (let ((p present:*present*) (c *mx-vk-units*))
    (when (and (= (present:pr-open p) 1) (/= (mvu-rt-dirty c) 0))
      (mx-vk-sync-targets p 0 0)))
  nil)

(declaim (type (unsigned-byte 64) *mx-vk-tex-refused* *mx-vk-tex-made*))
(defparameter *mx-vk-tex-refused* 0)    ; texture units the presenter could not make (the reasons above)
(defparameter *mx-vk-tex-made* 0)       ; images uploaded (new or written over)

(defun mx-vk-tex-refuse (gfx u why)
  "unit U not made: counted, its reason WHY said once (bits 56 to 59 of the puller's) -> 0"
  (declare (type gfx gfx) (type (unsigned-byte 32) u) (type (unsigned-byte 8) why))
  (setf (gs texture u enable) 0)
  (setq *mx-vk-tex-refused* (+ *mx-vk-tex-refused* 1))
  (when (mx-say-once (+ 56 why))
    (case why
      (0 (say 0 "maxwell: a texture whose host format needs a repack is not made yet (counted)"))
      (1 (say 0 "maxwell: a cube texture is not made yet (counted)"))
      (2 (say 0 "maxwell: a texture past 16 MiB of guest bytes, or its image, is not made (counted)"))
      (otherwise (say 0 "maxwell: a texture with no room in the frame's upload space is not made (counted)"))))
  0)

(defun mx-vk-texture-at (p ch u handle corner)
  "texture and sampler unit U of *MX-GFX* from HANDLE through channel CH's pools; when CORNER is 1, a sub-rect
   of a compatible active render target binds the target itself instead of cropping -> image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) ch u handle corner))
  (present:present-frame p)
  (let ((gfx *mx-gfx*))
    (when (= (mx-derive-texture ch u handle) 0) (return-from mx-vk-texture-at 0))
    (let* ((code (gs texture u format)) (vkf (isa.vk:vk-format-of code :texture))
           (dec-vkf (if (= vkf 0) (isa.vk:vk-decode-format-of code) 0))
           (host-vkf (if (/= vkf 0) vkf dec-vkf))
           (dec-kind (if (/= dec-vkf 0) (present:texdec-format-kind code) 0))
           (out-bpp (if (/= dec-kind 0) (isa.vk:vk-decode-bytes-of code) 0))
           (comps (logand (mx-texfmt-gpu code) #x7F))
           (w (gs texture u width)) (h (gs texture u height)) (d (gs texture u depth))
           (wb (mx-tex-row-bytes comps w)) (rows (mx-tex-block-rows comps h))
           (bl (= (gs texture u layout) (gfx-code texture-layout block-linear)))
           (tile (gs texture u tile-mode)) (bh (logand tile 15)) (bd (ash tile -4))
           (pitch (gs texture u pitch))
           (size (if bl (mx-bl-size wb rows d bh bd) (* pitch rows d)))
           (lin-bytes (* wb rows d))
           (dec-bytes (* w h d out-bpp))
           (srgb-astc (if (= dec-kind present:+texdec-astc+) (logand (gs texture u srgb) 1) 0)))
      (declare (type (unsigned-byte 32) code vkf dec-vkf host-vkf dec-kind out-bpp comps w h d wb rows tile bh bd pitch srgb-astc)
               (type (unsigned-byte 64) size lin-bytes dec-bytes))
      (cond ((or (= host-vkf 0)
                 (and (/= vkf 0) (/= (isa.vk:vk-format-transform code :texture) 0))
                 (and (= vkf 0) (= dec-kind 0))
                 (and (/= dec-kind 0) (> d 1) (/= (logand (* w h out-bpp) 3) 0)))
             (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 0)))
            ((= (gs texture u kind) (gfx-code texture-kind cube)) (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 1)))
            ((or (> size (- present::+detile-window+ 64))
                 (and (/= dec-kind 0) (> (+ (if bl size lin-bytes) (* 256 (+ d 1)) (* 4 (floor (+ lin-bytes 3) 4)) dec-bytes)
                                         present::+detile-window+)))
             (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 2))))
      (when (and (> (gs texture u levels) 1) (mx-say-once 60))
        (say 0 "maxwell: a texture's levels past 0 are not made yet: level 0 only"))
      (let ((target (mx-vk-target-at p (gs texture u address))))
        (declare (type (unsigned-byte 32) target))
        (unless (= target 0)
          (let* ((rt-image (aref (present:pr-target-image p) (- target 1)))
                 (rw (aref (present:pr-target-width p) (- target 1)))
                 (rh (aref (present:pr-target-height p) (- target 1)))
                 (tvkf (present:present-surface-vk-format (aref (present:pr-target-format p) (- target 1)))))
            (declare (type (unsigned-byte 32) rt-image rw rh tvkf))
            (when (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= d 1) (= (gs texture u levels) 1)
                       (/= tvkf 0) (= tvkf host-vkf) (<= w rw) (<= h rh))
              (when (and (or (and (= w rw) (= h rh)) (= corner 1))
                         (not (mx-vk-target-attached-p p rt-image)))
                (return-from mx-vk-texture-at rt-image))
              (return-from mx-vk-texture-at (mx-vk-target-crop p rt-image w h host-vkf comps))))))
      (let ((i (present::texcache-find (gs texture u address) code w h d (gs texture u levels) (gs texture u layout)
                                      (logior tile (ash srgb-astc 24)) pitch size)))
        (declare (type (unsigned-byte 32) i))
        (unless (= present::*texcache-evicted* 0)
          (mx-vk-views-drop p present::*texcache-evicted*)
          (present:host-vkp-image-free present::*texcache-evicted*))
        (when (= present::*texcache-fresh* 1)
          ;; the uploads and the image's moves are outside a rendering
          (present:present-end-pass p)
          (let* ((lin-words (logand (+ (floor (+ (wrap 32 lin-bytes) 3) 4) 3) (lognot 3)))
                 (hdr-bytes (if (/= dec-kind 0) (if bl (* 256 (+ 1 d)) (if (> d 1) (* 256 d) 64)) 64))
                 (at (cond ((/= dec-kind 0)
                            (if bl
                                (present::detile-reserve p (+ (wrap 32 size) (- hdr-bytes 64))
                                                         (wrap 32 (+ (* 4 lin-words) dec-bytes)))
                                (present::detile-reserve p (+ (wrap 32 lin-bytes) (- hdr-bytes 64))
                                                         (wrap 32 dec-bytes))))
                           (bl (present::detile-reserve p (wrap 32 size) (wrap 32 lin-bytes)))
                           (t (present::present-upload-block p (wrap 32 lin-bytes)))))
                 (dst 0) (image (present::texcache-image i)))
            (declare (type (unsigned-byte 32) lin-words hdr-bytes at dst image))
            (when (= at #xFFFFFFFF) (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 3)))
            (cond
              ((/= dec-kind 0)
               (let ((lin-base-w (floor hdr-bytes 4))
                     (dec-dst-w 0)
                     (slice-lin-w (floor (* wb rows) 4))
                     (slice-dec-w (floor (* w h out-bpp) 4))
                     (dec-flags (logior srgb-astc (if (= (isa.vk:vk-decode-float-p code) 1) 2 0)))
                     (bw (present:texdec-format-block-w code))
                     (fbh (present:texdec-format-block-h code)))
                 (declare (type (unsigned-byte 32) lin-base-w dec-dst-w slice-lin-w slice-dec-w dec-flags bw fbh))
                 (if bl
                     (let ((src-w (floor hdr-bytes 4))
                           (size-w (floor (+ (wrap 32 size) 3) 4)))
                       (declare (type (unsigned-byte 32) src-w size-w))
                       (setq lin-base-w present::*detile-dst*)
                       (setf present::*detile-out* (floor (+ (wrap 32 lin-bytes) 3) 4))
                       (present:host-vkp-put32 at present::*detile-out*)
                       (present:host-vkp-put32 (+ at 4) src-w)
                       (present:host-vkp-put32 (+ at 20) (- (+ src-w size-w) 1))
                       (present::present-guest-put (+ at hdr-bytes) (gs texture u address) (wrap 32 size))
                       (when (= (mx-bl-detile p at wb rows (if (= (logand wb 3) 0) 1 0) wb rows bh bd) #xFFFFFFFF)
                         (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 2)))
                       (setq dec-dst-w (+ lin-base-w lin-words)))
                     (progn
                       (setq dec-dst-w present::*detile-dst*)
                       (if (= pitch wb)
                           (present::present-guest-put (+ at hdr-bytes) (gs texture u address) (wrap 32 lin-bytes))
                           (dotimes (r (* rows d))
                             (present::present-guest-put (+ at hdr-bytes (* r wb)) (+ (gs texture u address) (* r pitch)) wb)))))
                 (dotimes (z d)
                   (let* ((slot-idx (if bl (+ 1 z) (if (> d 1) z 0)))
                          (atz (+ at (* 256 slot-idx)))
                          (off-w (* 64 slot-idx))
                          (sw (- (+ lin-base-w (* z slice-lin-w)) off-w))
                          (dw (- (+ dec-dst-w (* z slice-dec-w)) off-w)))
                     (declare (type (unsigned-byte 32) slot-idx atz off-w sw dw))
                     (present:host-vkp-put32 (+ atz 4) sw)
                     (present:host-vkp-put32 (+ atz 20) (- (+ sw slice-lin-w) 1))
                     (present:host-vkp-put32 (+ atz 8) dw)
                     (setf present::*detile-dst* dw)
                     (present:texdec-dispatch-block p dec-kind atz w h bw fbh dec-flags)))
                 (setq dst (+ at (* 4 dec-dst-w)))))
              (bl
               (present::present-guest-put (+ at 64) (gs texture u address) size)
               (setq dst (mx-bl-detile p at wb rows (if (= (logand wb 3) 0) 1 0) wb rows bh bd))
               (when (= dst #xFFFFFFFF) (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 2))))
              (t
               ;; pitch rows: as they are, or packed row by row
               (setq dst at)
               (if (= pitch wb)
                   (present::present-guest-put at (gs texture u address) size)
                   (dotimes (r (* rows d))
                     (present::present-guest-put (+ at (* r wb)) (+ (gs texture u address) (* r pitch)) wb)))))
            (when (= image 0)
              (setq image (present:host-vkp-texture w h d 1 1 host-vkf
                                                    (logior (if (> d 1) 2 0)
                                                            (if (and (/= dec-kind 0) (/= (isa.vk:vk-srgb-format host-vkf) 0)) 4 0))))
              (present::texcache-set-image i image))
            (when (= image 0) (return-from mx-vk-texture-at (mx-vk-tex-refuse gfx u 2)))
            (present:host-vkp-image-use image 3)
            (present:host-vkp-texture-copy image 0 0 w h d dst)
            (present:host-vkp-image-use image 1)
            (present::texcache-uploaded i)
            (setq *mx-vk-tex-made* (+ *mx-vk-tex-made* 1))))
        (present::texcache-image i)))))

(defun mx-vk-texture (p ch u handle)
  "texture and sampler unit U of *MX-GFX* from HANDLE through channel CH's pools -> image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) ch u handle))
  (mx-vk-texture-at p ch u handle 0))

;;; ---- the draw's texture units (step 9g) ----------------------------------------------------------------------
;;; A module names its units by the handle words it reads (the translator's TEX-WORD, kept by the program cache:
;;; PROGS-UNIT, the word | the sample's flags << 16 | its dimension << 24). At the draw a unit's handle is word W
;;; of the stage's constant bank SET_BINDLESS_TEXTURE selects ([SCARLETNX] the handle at c[bank][4 offset];
;;; the bank of the 3D engine's method 0x982), the texture and sampler derived from it (MX-DERIVE-TEXTURE through
;;; the TIC and TSC pools), and the image made or found (MX-VK-TEXTURE). The views and samplers are kept here,
;;; by image and by the sampler's eight TSC words. A unit that cannot be made refuses the draw (reason 7): the
;;; module reads it. So does a texture of an integer format (reason 8: the modules sample floats), a depth
;;; compare of a texture that is not a depth format, a 3D sample of a 2D texture (or the reverse), and an array
;;; (the TIC's array types are not derived yet).

(defmacro +mx-vk-views+ () 64)
(defmacro +mx-vk-samplers+ () 64)
(defmacro +mx-vk-crops+ () 16)
(defstruct (mx-vk-units (:conc-name mvu-))
  (view-image (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (64)))
  (view-key (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (64)))
  (view-handle (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (64)))
  (view-next 0 :type (unsigned-byte 32))
  (sampler-key (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (64)))
  (sampler-handle (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (64)))
  (sampler-next 0 :type (unsigned-byte 32))
  (crop-rt (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (crop-w (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (crop-h (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (crop-vkf (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (crop-rt-gen (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (16)))
  (crop-image (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (16)))
  (crop-next 0 :type (unsigned-byte 32))
  (rt-write-gen (make-array 2049 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (2049)))
  (rt-read-gen (make-array 2049 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (2049)))
  (rt-layout (make-array 2049 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (2049)))
  (rt-pitch (make-array 2049 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2049)))
  (rt-tile (make-array 2049 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (2049)))
  (rt-wb-px (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4)))
  (rt-dirty 0 :type (unsigned-byte 8))
  (rt-min #xFFFFFFFFFFFFFFFF :type (unsigned-byte 64))
  (rt-max 0 :type (unsigned-byte 64))
  ;; this draw's units: views, samplers, layouts (VK-TEXTURE-WRITES)
  (views (make-array 20 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (20)))
  (samplers (make-array 20 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (20)))
  (layouts (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (20))))
(declaim (type mx-vk-units *mx-vk-units*))
(defparameter *mx-vk-units* (make-mx-vk-units))

(defun mx-vk-views-drop (p image)
  "the views of IMAGE destroyed (its image is given back)"
  (declare (type present:present p) (type (unsigned-byte 32) image))
  (let ((c *mx-vk-units*))
    (dotimes (i (+mx-vk-views+))
      (when (and (= (aref (mvu-view-image c) i) image) (/= (aref (mvu-view-handle c) i) 0))
        (isa.vk:vk-destroy-image-view (present:pr-device p) (aref (mvu-view-handle c) i))
        (setf (aref (mvu-view-image c) i) 0 (aref (mvu-view-handle c) i) 0))))
  nil)

(defun mx-vk-view (p image format view-type swizzle aspect)
  "a view of IMAGE (level 0, layer 0), kept or made -> its handle, 0 on failure"
  (declare (type present:present p) (type (unsigned-byte 32) image format view-type swizzle aspect))
  (let ((c *mx-vk-units*) (key (present:present-mix (logior format (ash view-type 32) (ash aspect 40)) swizzle)))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i (+mx-vk-views+))
      (when (and (= (aref (mvu-view-image c) i) image) (/= (aref (mvu-view-handle c) i) 0)
                 (= (aref (mvu-view-key c) i) key))
        (return-from mx-vk-view (aref (mvu-view-handle c) i))))
    (let ((v (isa.vk:vk-emit-image-view present::*present-arena* (present:pr-device p)
                                        (present:host-vkp-image-handle image) format view-type swizzle aspect 1 1))
          (slot (mvu-view-next c)))
      (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) slot))
      (isa.vk:vka-reset present::*present-arena*)
      (unless (= v 0)
        ;; TODO: a view taken over may still be read by the frame being recorded (as the PS4's)
        (unless (= (aref (mvu-view-handle c) slot) 0)
          (isa.vk:vk-destroy-image-view (present:pr-device p) (aref (mvu-view-handle c) slot)))
        (setf (aref (mvu-view-image c) slot) image (aref (mvu-view-key c) slot) key (aref (mvu-view-handle c) slot) v
              (mvu-view-next c) (mod (+ slot 1) (+mx-vk-views+))))
      v)))

(defun mx-vk-sampler (p u)
  "the sampler of unit U of *MX-GFX* (derived from *MX-TSC*), kept by its TSC words or made -> its handle"
  (declare (type present:present p) (type (unsigned-byte 32) u))
  (let ((c *mx-vk-units*) (key #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) key))
    (dotimes (i 8) (setq key (present:present-mix key (aref *mx-tsc* i))))
    (dotimes (i (+mx-vk-samplers+))
      (when (and (= (aref (mvu-sampler-key c) i) key) (/= (aref (mvu-sampler-handle c) i) 0))
        (return-from mx-vk-sampler (aref (mvu-sampler-handle c) i))))
    (let ((s (isa.vk:vk-emit-sampler present::*present-arena* (present:pr-device p) *mx-gfx* u))
          (slot (mvu-sampler-next c)))
      (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) slot))
      (isa.vk:vka-reset present::*present-arena*)
      (unless (= s 0)
        ;; TODO: a sampler taken over may still be read by the frame being recorded (as the PS4's)
        (unless (= (aref (mvu-sampler-handle c) slot) 0)
          (isa.vk:vk-destroy-sampler (present:pr-device p) (aref (mvu-sampler-handle c) slot)))
        (setf (aref (mvu-sampler-key c) slot) key (aref (mvu-sampler-handle c) slot) s
              (mvu-sampler-next c) (mod (+ slot 1) (+mx-vk-samplers+))))
      s)))

(defun mx-vk-swizzle (code u)
  "the view's component mapping of unit U of *MX-GFX*: the header's sources over format CODE's channels"
  (declare (type (unsigned-byte 32) code u))
  (let ((gfx *mx-gfx*) (w 0))
    (declare (type (unsigned-byte 32) w))
    (dotimes (o 4)
      (let* ((s (case o (0 (gs texture u swizzle-r)) (1 (gs texture u swizzle-g)) (2 (gs texture u swizzle-b))
                  (otherwise (gs texture u swizzle-a))))
             (v (if (< s (gfx-code component-swizzle r))
                    s
                    (isa.vk:vk-texture-channel code (- s (gfx-code component-swizzle r))))))
        (declare (type (unsigned-byte 32) s v))
        (setq w (logior w (ash v (* 8 o))))))
    w))

(defun mx-vk-handle (ch stage w)
  "handle word W of STAGE's bound handles: word W of its constant bank SET_BINDLESS_TEXTURE selects, 0 past the
   bank's size (as the data block's reads, step 9f's Q6)"
  (declare (type (unsigned-byte 32) ch w) (type (unsigned-byte 8) stage))
  (let* ((gfx *mx-gfx*)
         (bank (mxf :3d set-bindless-texture constant-buffer-slot-select (reg-3d ch set-bindless-texture)))
         (e (+ (* 18 (if (= stage (gfx-code shade-stage vertex)) 0 4)) bank))
         (size (gs constant-buffer e size)) (address (gs constant-buffer e address)))
    (declare (type (unsigned-byte 32) bank e size) (type (unsigned-byte 64) address))
    (if (or (= address 0) (>= (* 4 w) size)) 0 (mx-gpu-read32 (+ address (* 4 w))))))

(defun mx-vk-target-at (p address)
  "the render target image slot + 1 at guest ADDRESS, 0 for none"
  (declare (type present:present p) (type (unsigned-byte 64) address))
  (unless (= address 0)
    (dotimes (i (present:pr-target-count p))
      (when (and (= (aref (present:pr-target-address p) i) address)
                 (/= (aref (present:pr-target-image p) i) 0))
        (return-from mx-vk-target-at (+ i 1)))))
  0)

(defun mx-vk-target-attached-p (p image)
  "true when IMAGE is an active colour or depth attachment of the current state in *MX-GFX*"
  (declare (type present:present p) (type (unsigned-byte 32) image))
  (let ((gfx *mx-gfx*))
    (dotimes (i (min 4 (gs color-target count)))
      (let ((addr (gs attachment i address)) (fmt (gs color-target i format)))
        (unless (or (= addr 0) (= fmt 0))
          (let ((ti (mx-vk-target-at p addr)))
            (when (and (/= ti 0) (= (aref (present:pr-target-image p) (- ti 1)) image))
              (return-from mx-vk-target-attached-p t))))))
    (let ((da (gs depth-attachment address)) (df (gs depth-target format)))
      (unless (or (= da 0) (= df 0))
        (let ((ti (mx-vk-target-at p da)))
          (when (and (/= ti 0) (= (aref (present:pr-target-image p) (- ti 1)) image))
            (return-from mx-vk-target-attached-p t))))))
  nil)

(defun mx-vk-clamp-edge-p (mode)
  (declare (type (unsigned-byte 8) mode))
  (or (= mode (gfx-code address-mode clamp-to-edge)) (= mode (gfx-code address-mode clamp))))

(defun mx-vk-corner-refusal (p u target)
  "why a corner of target TARGET (1-based) on unit U cannot be read in place -> +mx-corner-*+ ([SCARLETNX]
   src/nx/gpu/vk/texture.c)"
  (declare (type present:present p) (type (unsigned-byte 32) u target))
  (let* ((gfx *mx-gfx*)
         (rw (aref (present:pr-target-width p) (- target 1)))
         (rh (aref (present:pr-target-height p) (- target 1)))
         (tvkf (present:present-surface-vk-format (aref (present:pr-target-format p) (- target 1))))
         (vkf (isa.vk:vk-format-of (gs texture u format) :texture))
         (w (gs texture u width)) (h (gs texture u height)))
    (declare (type (unsigned-byte 32) rw rh tvkf vkf w h))
    (cond ((not (and (mx-vk-clamp-edge-p (gs sampler u address-u)) (mx-vk-clamp-edge-p (gs sampler u address-v))))
           (+mx-corner-wrap+))
          ((/= (gs sampler u mag-filter) (gs sampler u min-filter)) (+mx-corner-filter+))
          ((> (gs sampler u anisotropy) 1.0) (+mx-corner-aniso+))
          ((/= (mxt :tsc *mx-tsc* reduction-filter) (mxtv :tsc reduction-filter red-none)) (+mx-corner-reduction+))
          ((/= (gs sampler u compare-enable) 0) (+mx-corner-compare+))
          ((/= (gs texture u unnormalized) 0) (+mx-corner-unnorm+))
          ((not (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= (gs texture u depth) 1)
                     (= (gs texture u levels) 1) (/= tvkf 0) (= tvkf vkf) (<= w rw) (<= h rh)))
           (+mx-corner-target+))
          (t (+mx-corner-ok+)))))

(defun mx-vk-corner-share (n size)
  "bits of single-float N / SIZE"
  (declare (type (unsigned-byte 32) n size))
  (core:f32-bits (float (/ (float n 1d0) (float (max 1 size) 1d0)) 1.0)))

(defun mx-vk-corner-edge (n size)
  "bits of smallest single-float >= (N - 0.5) / SIZE"
  (declare (type (unsigned-byte 32) n size))
  (when (or (= n 0) (= size 0)) (return-from mx-vk-corner-edge 0))
  (let* ((centre (- (float n 1d0) 0.5d0))
         (dsize (float size 1d0))
         (edge (float (/ centre dsize) 1.0))
         (bits (core:f32-bits edge)))
    (declare (type double-float centre dsize) (type single-float edge) (type (unsigned-byte 32) bits))
    (if (< (* (float (core:bits-f32 bits) 1d0) dsize) centre) (+ bits 1) bits)))

(defmacro mx-vk-surface-bytes (code)
  "guest texel bytes of canonical surface format CODE, 0 for unknown"
  `(case ,code
     ,@(loop for f in *texfmts*
             for b = (texfmt-block-bytes f)
             when (and (> b 0) (not (tf-codec f)))
               collect `(,(tf-code f) ,b))
     (otherwise 0)))

(defun mx-vk-slot-span (p slot)
  "guest byte span of render target slot SLOT in P, or 0 if unsized"
  (declare (type present:present p) (type (unsigned-byte 32) slot))
  (let* ((c *mx-vk-units*)
         (img (aref (present:pr-target-image p) slot))
         (w (aref (present:pr-target-width p) slot))
         (h (aref (present:pr-target-height p) slot))
         (fmt (aref (present:pr-target-format p) slot))
         (bpp (mx-vk-surface-bytes fmt)))
    (declare (type (unsigned-byte 32) img w h fmt bpp))
    (when (or (= img 0) (>= img (present:present-max-images)) (= bpp 0) (= w 0) (= h 0))
      (return-from mx-vk-slot-span 0))
    (let ((layout (aref (mvu-rt-layout c) img))
          (pitch (aref (mvu-rt-pitch c) img))
          (tile (aref (mvu-rt-tile c) img)))
      (declare (type (unsigned-byte 8) layout tile) (type (unsigned-byte 32) pitch))
      (if (= layout (gfx-code texture-layout linear))
          (* (if (> pitch 0) pitch (* w bpp)) h)
          (mx-bl-size (if (> pitch 0) pitch (* w bpp)) h 1 (logand tile 15) (ash tile -4))))))

(defun mx-vk-refresh-bounds (p)
  "recompute dirty flag and address envelope across active render targets"
  (declare (type present:present p))
  (let ((c *mx-vk-units*) (dirty 0) (rmin #xFFFFFFFFFFFFFFFF) (rmax 0))
    (declare (type (unsigned-byte 8) dirty) (type (unsigned-byte 64) rmin rmax))
    (dotimes (i (present:pr-target-count p))
      (let ((img (aref (present:pr-target-image p) i))
            (gva (aref (present:pr-target-address p) i))
            (span (mx-vk-slot-span p i)))
        (declare (type (unsigned-byte 32) img) (type (unsigned-byte 64) gva span))
        (when (and (/= img 0) (/= gva 0) (> span 0))
          (when (< gva rmin) (setq rmin gva))
          (when (> (+ gva span) rmax) (setq rmax (+ gva span)))
          (when (and (< img (present:present-max-images))
                     (/= (aref (mvu-rt-write-gen c) img) (aref (mvu-rt-read-gen c) img)))
            (setq dirty 1)))))
    (setf (mvu-rt-dirty c) dirty (mvu-rt-min c) rmin (mvu-rt-max c) rmax))
  nil)

(defun mx-wb-write8 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 8) v))
  (pt-write gmmu 8 gva v)
  nil)

(defun mx-wb-write16 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 16) v))
  (if (= (logand gva 1) 0)
      (pt-write gmmu 16 gva v)
      (progn (pt-write gmmu 8 gva (logand v #xFF))
             (pt-write gmmu 8 (+ gva 1) (ash v -8))))
  nil)

(defun mx-wb-write32 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (if (= (logand gva 3) 0)
      (pt-write gmmu 32 gva v)
      (dotimes (k 4) (pt-write gmmu 8 (+ gva k) (logand (ash v (* -8 k)) #xFF))))
  nil)

(defun mx-wb-write64 (gva v)
  (declare (type (unsigned-byte 64) gva v))
  (mx-wb-write32 gva (ldb (byte 32 0) v))
  (mx-wb-write32 (+ gva 4) (ldb (byte 32 32) v))
  nil)

(defmacro mx-wb-hget (bits base off)
  (case bits
    (8 `(present:host-vkp-get (+ ,base ,off) 1))
    (16 `(present:host-vkp-get (+ ,base ,off) 2))
    (32 `(present:host-vkp-get (+ ,base ,off) 4))
    (64 `(logior (present:host-vkp-get (+ ,base ,off) 4)
                 (ash (present:host-vkp-get (+ ,base ,off 4) 4) 32)))))

(defmacro mx-wb-gput (bits base off val)
  (case bits
    (8 `(mx-wb-write8 (+ ,base ,off) ,val))
    (16 `(mx-wb-write16 (+ ,base ,off) ,val))
    (32 `(mx-wb-write32 (+ ,base ,off) ,val))
    (64 `(mx-wb-write64 (+ ,base ,off) ,val))))

(defun mx-vk-writeback-pixel (fmt src dst bpp host-bpp transform)
  "write one pixel from host write-back buffer offset SRC to guest VA DST"
  (declare (type (unsigned-byte 32) fmt src bpp host-bpp transform) (type (unsigned-byte 64) dst))
  (if (and (= transform 0) (= host-bpp bpp))
      (case bpp
        (1 (mx-wb-write8 dst (present:host-vkp-get src 1)))
        (2 (mx-wb-write16 dst (present:host-vkp-get src 2)))
        (4 (mx-wb-write32 dst (present:host-vkp-get src 4)))
        (otherwise (loop for k from 0 below bpp by 4
                         do (mx-wb-write32 (+ dst k) (present:host-vkp-get (+ src k) 4)))))
      (let ((px (mvu-rt-wb-px *mx-vk-units*)))
        (declare (ignorable px))
        (macrolet ((rd (bits off) `(mx-wb-hget ,bits src ,off))
                   (wr (bits off val) `(mx-wb-gput ,bits dst ,off ,val))
                   (put (k val) `(setf (aref px ,k) ,val))
                   (get (k) `(aref px ,k)))
          (isa.vk:vk-unpack fmt :color rd wr put get))))
  nil)

(defun mx-vk-writeback-slot (p slot)
  "copy target slot SLOT from Vulkan back into guest RAM (linear or block linear)"
  (declare (type present:present p) (type (unsigned-byte 32) slot))
  (let* ((c *mx-vk-units*)
         (img (aref (present:pr-target-image p) slot))
         (gva (aref (present:pr-target-address p) slot))
         (w (aref (present:pr-target-width p) slot))
         (h (aref (present:pr-target-height p) slot))
         (fmt (aref (present:pr-target-format p) slot))
         (depth-p (= (present:present-surface-depth-p fmt) 1))
         (bpp (mx-vk-surface-bytes fmt))
         (host-bpp (if depth-p (isa.vk:vk-format-host-bytes fmt :depth) (isa.vk:vk-format-host-bytes fmt :color)))
         (transform (if depth-p (isa.vk:vk-format-transform fmt :depth) (isa.vk:vk-format-transform fmt :color))))
    (declare (type (unsigned-byte 32) img w h fmt bpp host-bpp transform) (type (unsigned-byte 64) gva))
    (when (or (= img 0) (>= img (present:present-max-images)) (= gva 0) (= bpp 0) (= w 0) (= h 0))
      (return-from mx-vk-writeback-slot nil))
    (setf (aref (mvu-rt-read-gen c) img) (aref (mvu-rt-write-gen c) img))
    (when (or depth-p (= host-bpp 0) (> (* w h host-bpp) (* 16 1024 1024)))
      (unless (and depth-p (= transform 0) (= host-bpp bpp) (<= (* w h host-bpp) (* 16 1024 1024)))
        (return-from mx-vk-writeback-slot nil)))
    (present:present-frame p)
    (present:present-end-pass p)
    (when (= (present:host-vkp-read-image img w h 0 host-bpp) 0)
      (present:present-flush p)
      (present:host-vkp-wait)
      (let* ((layout (aref (mvu-rt-layout c) img))
             (pitch (aref (mvu-rt-pitch c) img))
             (tile (aref (mvu-rt-tile c) img))
             (wb (if (> pitch 0) pitch (* w bpp)))
             (bh (logand tile 15))
             (bd (ash tile -4))
             (linear (= layout (gfx-code texture-layout linear))))
        (declare (type (unsigned-byte 8) layout tile) (type (unsigned-byte 32) pitch wb bh bd))
        (dotimes (y h)
          (dotimes (x w)
            (let ((dst (if linear
                           (wrap 64 (+ gva (* y wb) (* x bpp)))
                           (wrap 64 (+ gva (mx-bl-offset (* x bpp) y 0 wb h bh bd)))))
                  (src (* host-bpp (+ x (* y w)))))
              (declare (type (unsigned-byte 64) dst) (type (unsigned-byte 32) src))
              (mx-vk-writeback-pixel fmt src dst bpp host-bpp transform))))
        (present::texcache-wrote gva (mx-vk-slot-span p slot)))))
  nil)

(defun mx-vk-sync-targets (p gva bytes)
  "write back dirty render targets overlapping [GVA, GVA + BYTES) (all if BYTES = 0)"
  (declare (type present:present p) (type (unsigned-byte 64) gva bytes))
  (let ((c *mx-vk-units*))
    (dotimes (i (present:pr-target-count p))
      (let ((img (aref (present:pr-target-image p) i))
            (t-gva (aref (present:pr-target-address p) i))
            (t-span (mx-vk-slot-span p i)))
        (declare (type (unsigned-byte 32) img) (type (unsigned-byte 64) t-gva t-span))
        (when (and (/= img 0) (< img (present:present-max-images)) (/= t-gva 0) (> t-span 0)
                   (/= (aref (mvu-rt-write-gen c) img) (aref (mvu-rt-read-gen c) img))
                   (or (= bytes 0) (and (< gva (+ t-gva t-span)) (< t-gva (+ gva bytes)))))
          (mx-vk-writeback-slot p i))))
    (mx-vk-refresh-bounds p))
  nil)

(defun mx-vk-note-target-writes (p)
  "bump write generation and record layout/envelope of every active attachment image in the current pass"
  (declare (type present:present p))
  (let* ((c *mx-vk-units*) (gfx *mx-gfx*) (n (min 4 (gs color-target count))))
    (dotimes (i n)
      (let ((img (aref (present:pr-pass-color p) i))
            (addr (gs attachment i address)))
        (declare (type (unsigned-byte 32) img) (type (unsigned-byte 64) addr))
        (when (and (/= img 0) (< img (present:present-max-images)))
          (setf (aref (mvu-rt-write-gen c) img) (+ (aref (mvu-rt-write-gen c) img) 1)
                (aref (mvu-rt-layout c) img) (gs attachment i layout)
                (aref (mvu-rt-pitch c) img) (gs attachment i pitch)
                (aref (mvu-rt-tile c) img) (gs attachment i tile-mode)
                (mvu-rt-dirty c) 1)
          (unless (= addr 0)
            (let* ((fmt (gs color-target i format))
                   (bpp (mx-vk-surface-bytes fmt))
                   (w (gs pass width)) (h (gs pass height))
                   (pitch (gs attachment i pitch))
                   (tile (gs attachment i tile-mode))
                   (wb (if (> pitch 0) pitch (* w bpp)))
                   (span (if (= (gs attachment i layout) (gfx-code texture-layout linear))
                             (* wb h)
                             (mx-bl-size wb h 1 (logand tile 15) (ash tile -4)))))
              (declare (type (unsigned-byte 32) fmt bpp w h pitch wb) (type (unsigned-byte 8) tile)
                       (type (unsigned-byte 64) span))
              (when (< addr (mvu-rt-min c)) (setf (mvu-rt-min c) addr))
              (when (> (+ addr span) (mvu-rt-max c)) (setf (mvu-rt-max c) (+ addr span))))))))
    (let ((d (present:pr-pass-depth p))
          (da (gs depth-attachment address)))
      (declare (type (unsigned-byte 32) d) (type (unsigned-byte 64) da))
      (when (and (/= d 0) (< d (present:present-max-images)))
        (setf (aref (mvu-rt-write-gen c) d) (+ (aref (mvu-rt-write-gen c) d) 1)
              (aref (mvu-rt-layout c) d) (gs depth-attachment layout)
              (aref (mvu-rt-pitch c) d) (gs depth-attachment pitch)
              (aref (mvu-rt-tile c) d) (gs depth-attachment tile-mode)
              (mvu-rt-dirty c) 1)
        (unless (= da 0)
          (let* ((pitch (gs depth-attachment pitch))
                 (tile (gs depth-attachment tile-mode))
                 (bpp (mx-vk-surface-bytes (gs depth-target format)))
                 (wb (if (> pitch 0) pitch (* (gs pass width) bpp)))
                 (span (mx-bl-size wb (gs pass height) 1 (logand tile 15) (ash tile -4))))
            (declare (type (unsigned-byte 32) pitch bpp wb) (type (unsigned-byte 8) tile)
                     (type (unsigned-byte 64) span))
            (when (< da (mvu-rt-min c)) (setf (mvu-rt-min c) da))
            (when (> (+ da span) (mvu-rt-max c)) (setf (mvu-rt-max c) (+ da span))))))))
  nil)

(defun mx-vk-target-crop (p rt-image w h vkf comps)
  "a W x H crop image of render target RT-IMAGE (refreshed if RT-IMAGE was written since) -> crop image, or 0"
  (declare (type present:present p) (type (unsigned-byte 32) rt-image w h vkf comps))
  (let ((c *mx-vk-units*) (slot (+mx-vk-crops+)) (gen (if (< rt-image (present:present-max-images))
                                                           (aref (mvu-rt-write-gen *mx-vk-units*) rt-image)
                                                           0)))
    (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) gen))
    (dotimes (i (+mx-vk-crops+))
      (when (and (= (aref (mvu-crop-rt c) i) rt-image) (= (aref (mvu-crop-w c) i) w)
                 (= (aref (mvu-crop-h c) i) h) (= (aref (mvu-crop-vkf c) i) vkf)
                 (/= (aref (mvu-crop-image c) i) 0))
        (setq slot i)))
    (when (and (< slot (+mx-vk-crops+)) (= (aref (mvu-crop-rt-gen c) slot) gen))
      (return-from mx-vk-target-crop (aref (mvu-crop-image c) slot)))
    (let ((tb (mx-tex-bytes comps)))
      (declare (type (unsigned-byte 32) tb))
      (when (= tb 0) (return-from mx-vk-target-crop 0))
      (when (= slot (+mx-vk-crops+))
        (let ((img (present:host-vkp-texture w h 1 1 1 vkf 0)))
          (declare (type (unsigned-byte 32) img))
          (when (= img 0) (return-from mx-vk-target-crop 0))
          (setq slot (mvu-crop-next c))
          (unless (= (aref (mvu-crop-image c) slot) 0)
            (mx-vk-views-drop p (aref (mvu-crop-image c) slot))
            (present:host-vkp-image-free (aref (mvu-crop-image c) slot)))
          (setf (aref (mvu-crop-rt c) slot) rt-image (aref (mvu-crop-w c) slot) w (aref (mvu-crop-h c) slot) h
                (aref (mvu-crop-vkf c) slot) vkf (aref (mvu-crop-image c) slot) img
                (mvu-crop-next c) (mod (+ slot 1) (+mx-vk-crops+)))))
      (let ((crop (aref (mvu-crop-image c) slot)) (bytes (* w h tb)))
        (declare (type (unsigned-byte 32) crop) (type (unsigned-byte 64) bytes))
        (present:present-end-pass p)
        (when (= (present:host-vkp-read-image rt-image w h 0 tb) 0)
          (present:present-flush p)
          (present:host-vkp-wait)
          (present:present-frame p)
          (let ((at (present::present-upload-block p (wrap 32 bytes))) (k 0))
            (declare (type (unsigned-byte 32) at k))
            (unless (= at #xFFFFFFFF)
              (loop while (<= (+ k 4) bytes)
                    do (present:host-vkp-put32 (+ at k) (present:host-vkp-get k 4)) (setq k (+ k 4)))
              (loop while (< k bytes)
                    do (present:host-vkp-put8 (+ at k) (present:host-vkp-get k 1)) (setq k (+ k 1)))
              (present:host-vkp-image-use crop 3)
              (present:host-vkp-texture-copy crop 0 0 w h 1 at)
              (present:host-vkp-image-use crop 1))))
        (setf (aref (mvu-crop-rt-gen c) slot) gen)
        crop))))

(defun mx-vk-prepare-draw (p ch e0 capable)
  "before mx-vk-data: determine eligible FS corner slots -> mask, and refresh any needed target crop copies"
  (declare (type present:present p) (type (unsigned-byte 32) ch e0 capable))
  (let ((mask 0) (gfx *mx-gfx*))
    (declare (type (unsigned-byte 32) mask))
    (dotimes (u 16)
      (let ((word (present::progs-unit e0 u)))
        (declare (type (unsigned-byte 32) word))
        (when (and (/= word #xFFFFFFFF) (= (mx-derive-texture ch u (mx-vk-handle ch (gfx-code shade-stage fragment)
                                                                                (logand word #xFFFF))) 1))
          (let ((target (mx-vk-target-at p (gs texture u address))))
            (declare (type (unsigned-byte 32) target))
            (unless (= target 0)
              (let* ((rt-image (aref (present:pr-target-image p) (- target 1)))
                     (rw (aref (present:pr-target-width p) (- target 1)))
                     (rh (aref (present:pr-target-height p) (- target 1)))
                     (w (gs texture u width)) (h (gs texture u height))
                     (code (gs texture u format))
                     (comps (logand (mx-texfmt-gpu code) #x7F))
                     (vkf (isa.vk:vk-format-of code :texture))
                     (tvkf (present:present-surface-vk-format (aref (present:pr-target-format p) (- target 1))))
                     (tok (and (= (gs texture u kind) (gfx-code texture-kind d2)) (= (gs texture u depth) 1)
                               (= (gs texture u levels) 1) (/= tvkf 0) (= tvkf vkf) (<= w rw) (<= h rh)))
                     (sub (and tok (or (/= w rw) (/= h rh))))
                     (fb (mx-vk-target-attached-p p rt-image)))
                (declare (type (unsigned-byte 32) rt-image rw rh w h code comps vkf tvkf))
                (when tok
                  (if (and (logbitp u capable) sub (not fb) (= (mx-vk-corner-refusal p u target) (+mx-corner-ok+)))
                      (setq mask (logior mask (ash 1 u)))
                      (when (or sub fb)
                        (mx-vk-target-crop p rt-image w h vkf comps))))))))))
    mask))

(defun mx-vk-unit (p ch stage u word)
  "unit U for the module's WORD (PROGS-UNIT's) of STAGE: its view, sampler and layout in *MX-VK-UNITS* -> 0, or
   the draw's reason (7, 8)"
  (declare (type present:present p) (type (unsigned-byte 32) ch u word) (type (unsigned-byte 8) stage))
  (let* ((c *mx-vk-units*) (gfx *mx-gfx*) (flags (ldb (byte 8 16) word)) (dim (ldb (byte 8 24) word))
         (shadow (logtest flags +shade-sample-shadow+))
         (corner (if (and (= stage (gfx-code shade-stage fragment)) (< u 16) (logbitp u *mx-vk-fs-corner*)) 1 0))
         (image (if (logtest flags +shade-sample-array+) 0
                    (mx-vk-texture-at p ch u (mx-vk-handle ch stage (logand word #xFFFF)) corner))))
    (declare (type (unsigned-byte 32) flags dim corner image))
    (when (= image 0) (return-from mx-vk-unit 7))
    (let* ((code (gs texture u format)) (vkf0 (isa.vk:vk-format-of code :texture))
           (vkf1 (if (/= vkf0 0) vkf0 (isa.vk:vk-decode-format-of code)))
           (srgb (if (and (= vkf0 0) (/= (gs texture u srgb) 0)) (isa.vk:vk-srgb-format vkf1) 0))
           (vkf (if (/= srgb 0) srgb vkf1))
           (depth (isa.vk:vk-depth-format-p vkf)) (d3 (= (gs texture u kind) (gfx-code texture-kind d3))))
      (declare (type (unsigned-byte 32) code vkf0 vkf1 srgb vkf))
      (cond ((= (mx-texture-integer code) 1) 8)
            ((or (and shadow (not depth)) (not (eq d3 (= dim (gfx-code shade-dim dim-3d))))) 7)
            (t
             (let ((target (mx-vk-target-at p (gs texture u address))))
               (declare (type (unsigned-byte 32) target))
               (unless (= target 0)
                 (let ((rt-image (aref (present:pr-target-image p) (- target 1)))
                       (rw (aref (present:pr-target-width p) (- target 1)))
                       (rh (aref (present:pr-target-height p) (- target 1)))
                       (w (gs texture u width)) (h (gs texture u height)))
                   (declare (type (unsigned-byte 32) rt-image rw rh w h))
                   (cond
                     ((= image rt-image)
                      (when (and (< rt-image (present:present-max-images)) (= (aref (present:pr-sampled p) rt-image) 0))
                        (present:present-end-pass p)
                        (present:host-vkp-image-use rt-image 1)
                        (setf (aref (present:pr-sampled p) rt-image) 1))
                      (when (= corner 1)
                        (let ((base (+ *mx-vk-data-at* (* 4 (+ 180 (* 8 u))))))
                          (declare (type (unsigned-byte 32) base))
                          (present:host-vkp-put32 base (mx-vk-corner-share w rw))
                          (present:host-vkp-put32 (+ base 4) (mx-vk-corner-share h rh))
                          (present:host-vkp-put32 (+ base 8) (mx-vk-corner-edge w rw))
                          (present:host-vkp-put32 (+ base 12) (mx-vk-corner-edge h rh))
                          (present:host-vkp-put32 (+ base 16) w)
                          (present:host-vkp-put32 (+ base 20) h))
                        (setq *mx-vk-corner-in-place* (+ *mx-vk-corner-in-place* 1))))
                     ((and (<= w rw) (<= h rh) (or (/= w rw) (/= h rh)))
                      (setq *mx-vk-corner-copy* (+ *mx-vk-corner-copy* 1))
                      (let ((capable (present::progs-corner (aref *mx-vk-entry* 1))))
                        (when (and (= stage (gfx-code shade-stage fragment)) (< u 16) (logbitp u capable)
                                   (not (mx-vk-target-attached-p p rt-image)))
                          (let ((why (mx-vk-corner-refusal p u target)))
                            (setf (aref *mx-vk-corner-why* why) (+ (aref *mx-vk-corner-why* why) 1))))))))))
             (let ((view (mx-vk-view p image vkf
                                     (if d3 (isa.vk:vk-value VK_IMAGE_VIEW_TYPE_3D) (isa.vk:vk-value VK_IMAGE_VIEW_TYPE_2D))
                                     (mx-vk-swizzle code u)
                                     (if depth (isa.vk:vk-value VK_IMAGE_ASPECT_DEPTH_BIT)
                                         (isa.vk:vk-value VK_IMAGE_ASPECT_COLOR_BIT))))
                   (sampler (mx-vk-sampler p u)))
               (declare (type (unsigned-byte 64) view sampler))
               (if (or (= view 0) (= sampler 0))
                   7
                   (progn
                     (setf (aref (mvu-views c) u) view (aref (mvu-samplers c) u) sampler
                           (aref (mvu-layouts c) u) (isa.vk:vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
                     0))))))))

(declaim (type (unsigned-byte 64) *mx-vk-tex-part-hits* *mx-vk-tex-part-misses*
               *mx-vk-cont-vtex-kept* *mx-vk-cont-vtex-miss*)
         (type (simple-array (unsigned-byte 64) (5)) *mx-vk-tex-part-why*))
(defparameter *mx-vk-tex-part-hits* 0)
(defparameter *mx-vk-tex-part-misses* 0)
(defparameter *mx-vk-tex-part-why* (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-vk-cont-vtex-kept* 0)
(defparameter *mx-vk-cont-vtex-miss* 0)

(defstruct (mx-vk-tex-part (:conc-name mvtp-))
  (valid 0 :type (unsigned-byte 8))
  (device 0 :type (unsigned-byte 64))
  (cb 0 :type (unsigned-byte 64))
  (pass-key 0 :type (unsigned-byte 64))
  (target-count 0 :type (unsigned-byte 32))
  (tcx-now 0 :type (unsigned-byte 64))
  (tcx-evicts 0 :type (unsigned-byte 32))
  (progs-gen 0 :type (unsigned-byte 64))
  (stage-entry (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2)))
  (stage-key (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2)))
  (stage-mask (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2))))
(declaim (type mx-vk-tex-part *mx-vk-tex-part*))
(defparameter *mx-vk-tex-part* (make-mx-vk-tex-part))

(defun mx-vk-stage-unit-key (p ch stage entry)
  "key of STAGE's active texture units for program cache ENTRY ([SCARLETNX] PR #3173 TexPart / cont_vtex):
   0 when uncacheable, 1 when STAGE reads no unit, else >= 2"
  (declare (type present:present p) (type (unsigned-byte 32) ch entry) (type (unsigned-byte 8) stage))
  (when (and (= stage (gfx-code shade-stage fragment)) (/= *mx-vk-fs-corner* 0))
    (return-from mx-vk-stage-unit-key 0))
  (let* ((gfx *mx-gfx*)
         (sbind (reg-3d ch set-sampler-binding))
         (via-hdr (mx-is :3d set-sampler-binding v via-header-binding sbind))
         (tic-pool (mx-addr (reg-3d ch set-tex-header-pool-a) (reg-3d ch set-tex-header-pool-b)))
         (tsc-pool (mx-addr (reg-3d ch set-tex-sampler-pool-a) (reg-3d ch set-tex-sampler-pool-b)))
         (tic-max (mxf :3d set-tex-header-pool-c maximum-index (reg-3d ch set-tex-header-pool-c)))
         (tsc-max (mxf :3d set-tex-sampler-pool-c maximum-index (reg-3d ch set-tex-sampler-pool-c)))
         (h (present:present-mix #xCBF29CE484222325 entry))
         (nu 0))
    (declare (type (unsigned-byte 32) sbind tic-max tsc-max nu)
             (type (unsigned-byte 64) tic-pool tsc-pool h))
    (setq h (present:present-mix h (logior (if via-hdr 1 0) (ash (reg-3d ch set-bindless-texture) 1))))
    (setq h (present:present-mix h tic-pool))
    (setq h (present:present-mix h tsc-pool))
    (dotimes (u 20)
      (let ((word (present::progs-unit entry u)))
        (declare (type (unsigned-byte 32) word))
        (unless (= word #xFFFFFFFF)
          (when (logtest (ldb (byte 8 16) word) +shade-sample-array+)
            (return-from mx-vk-stage-unit-key 0))
          (let* ((handle (mx-vk-handle ch stage (logand word #xFFFF)))
                 (tic (logand handle #xFFFFF))
                 (tsc (if via-hdr tic (ash handle -20))))
            (declare (type (unsigned-byte 32) handle tic tsc))
            (when (or (> tic tic-max) (> tsc tsc-max))
              (return-from mx-vk-stage-unit-key 0))
            (mx-pool-read *mx-tic* tic-pool tic)
            (let* ((hv (mxt :tic-bl *mx-tic* header-version))
                   (bl (= hv (mxtv :tic-bl header-version select-blocklinear)))
                   (taddr (if bl
                              (logior (ash (mxt :tic-bl *mx-tic* address-bits47to32) 32)
                                      (ash (mxt :tic-bl *mx-tic* address-bits31to9) 9))
                              (logior (ash (mxt :tic-pitch *mx-tic* address-bits47to32) 32)
                                      (ash (mxt :tic-pitch *mx-tic* address-bits31to5) 5)))))
              (declare (type (unsigned-byte 32) hv) (type (unsigned-byte 64) taddr))
              (when (/= (mx-vk-target-at p taddr) 0)
                (return-from mx-vk-stage-unit-key 0)))
            (mx-pool-read *mx-tsc* tsc-pool tsc)
            (setq h (present:present-mix h (logior (ash u 48) (ash word 16))))
            (setq h (present:present-mix h handle))
            (dotimes (k 8)
              (setq h (present:present-mix h (logior (aref *mx-tic* k) (ash (aref *mx-tsc* k) 32)))))
            (setq nu (+ nu 1))))))
    (if (= nu 0) 1 (logior h 2))))

(defun mx-vk-pass-targets-key (p)
  "key of the current *MX-GFX* render target addresses, formats, dimensions and presenter target count"
  (declare (type present:present p))
  (let* ((gfx *mx-gfx*)
         (n (min 4 (gs color-target count)))
         (h (present:present-mix #xCBF29CE484222325 (logior (ash n 48) (ash (gs pass width) 24) (gs pass height)))))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) h))
    (setq h (present:present-mix h (logior (present:pr-target-count p) (ash (present::pr-target-next p) 32))))
    (dotimes (i n)
      (setq h (present:present-mix h (gs attachment i address)))
      (setq h (present:present-mix h (gs color-target i format))))
    (setq h (present:present-mix h (gs depth-attachment address)))
    (present:present-mix h (gs depth-target format))))

(defun mx-vk-units (p ch)
  "the units the draw's two modules sample (*MX-VK-ENTRY*'s), made and bound at set 0 -> 0, or the draw's reason"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (let* ((c *mx-vk-units*) (tp *mx-vk-tex-part*)
         (e0 (aref *mx-vk-entry* 0)) (e1 (aref *mx-vk-entry* 1))
         (k0 (mx-vk-stage-unit-key p ch (gfx-code shade-stage vertex) e0))
         (k1 (mx-vk-stage-unit-key p ch (gfx-code shade-stage fragment) e1))
         (cb (present:pr-cb p))
         (dev (present:pr-device p))
         (pk (mx-vk-pass-targets-key p))
         (tnow (present::tcx-now present::*texcache*))
         (tev (present::tcx-evicted present::*texcache*))
         (pgen (present::progs-gen))
         (env-ok (if (and (= (mvtp-valid tp) 1) (= (mvtp-device tp) dev) (= (mvtp-cb tp) cb) (/= cb 0)
                          (= (mvtp-pass-key tp) pk) (= (mvtp-tcx-now tp) tnow)
                          (= (mvtp-tcx-evicts tp) tev) (= (mvtp-progs-gen tp) pgen))
                     1 0))
         (s0-held (if (and (= env-ok 1) (/= k0 0) (= (aref (mvtp-stage-entry tp) 0) e0)
                           (= (aref (mvtp-stage-key tp) 0) k0))
                      1 0))
         (s1-held (if (and (= env-ok 1) (/= k1 0) (= (aref (mvtp-stage-entry tp) 1) e1)
                           (= (aref (mvtp-stage-key tp) 1) k1))
                      1 0))
         (mask0 0) (mask1 0) (mask 0))
    (declare (type (unsigned-byte 32) e0 e1 tev env-ok s0-held s1-held mask0 mask1 mask)
             (type (unsigned-byte 64) k0 k1 cb dev pk tnow pgen))
    (when (> k0 1)
      (if (= s0-held 1)
          (setq *mx-vk-cont-vtex-kept* (+ *mx-vk-cont-vtex-kept* 1))
          (setq *mx-vk-cont-vtex-miss* (+ *mx-vk-cont-vtex-miss* 1))))
    (when (and (= s0-held 1) (= s1-held 1))
      (when (or (> k0 1) (> k1 1))
        (setq *mx-vk-tex-part-hits* (+ *mx-vk-tex-part-hits* 1)))
      (return-from mx-vk-units 0))
    (when (or (> k0 1) (> k1 1))
      (setq *mx-vk-tex-part-misses* (+ *mx-vk-tex-part-misses* 1))
      (let ((why (cond ((or (/= (mvtp-valid tp) 1) (/= (mvtp-device tp) dev) (/= (mvtp-cb tp) cb) (= cb 0)) 0)
                       ((/= (mvtp-pass-key tp) pk) 1)
                       ((or (/= (mvtp-progs-gen tp) pgen) (/= (aref (mvtp-stage-entry tp) 0) e0)
                            (/= (aref (mvtp-stage-entry tp) 1) e1)) 2)
                       ((or (/= (mvtp-tcx-now tp) tnow) (/= (mvtp-tcx-evicts tp) tev)) 3)
                       (t 4))))
        (setf (aref *mx-vk-tex-part-why* why) (+ (aref *mx-vk-tex-part-why* why) 1))))
    (if (= s0-held 1)
        (setq mask0 (aref (mvtp-stage-mask tp) 0))
        (dotimes (u 20)
          (let ((word (present::progs-unit e0 u)))
            (declare (type (unsigned-byte 32) word))
            (unless (= word #xFFFFFFFF)
              (let ((why (mx-vk-unit p ch (gfx-code shade-stage vertex) u word)))
                (declare (type (unsigned-byte 32) why))
                (unless (= why 0)
                  (setf (mvtp-valid tp) 0)
                  (return-from mx-vk-units why))
                (setq mask0 (logior mask0 (ash 1 u))))))))
    (if (= s1-held 1)
        (setq mask1 (aref (mvtp-stage-mask tp) 1))
        (dotimes (u 20)
          (let ((word (present::progs-unit e1 u)))
            (declare (type (unsigned-byte 32) word))
            (unless (= word #xFFFFFFFF)
              (let ((why (mx-vk-unit p ch (gfx-code shade-stage fragment) u word)))
                (declare (type (unsigned-byte 32) why))
                (unless (= why 0)
                  (setf (mvtp-valid tp) 0)
                  (return-from mx-vk-units why))
                (setq mask1 (logior mask1 (ash 1 u))))))))
    ;; if stage 1 triggered a texcache eviction while stage 0 was kept, re-resolve stage 0 cleanly
    (when (and (= s0-held 1) (/= (present::tcx-evicted present::*texcache*) tev))
      (setq mask0 0)
      (dotimes (u 20)
        (let ((word (present::progs-unit e0 u)))
          (declare (type (unsigned-byte 32) word))
          (unless (= word #xFFFFFFFF)
            (let ((why (mx-vk-unit p ch (gfx-code shade-stage vertex) u word)))
              (declare (type (unsigned-byte 32) why))
              (unless (= why 0)
                (setf (mvtp-valid tp) 0)
                (return-from mx-vk-units why))
              (setq mask0 (logior mask0 (ash 1 u))))))))
    (setq mask (logior mask0 mask1))
    (unless (= mask 0)
      (let* ((a present::*present-arena*)
             (writes (isa.vk:vk-texture-writes a mask (mvu-views c) (mvu-samplers c) (mvu-layouts c) 0)))
        (declare (type (unsigned-byte 64) writes))
        (unless (= writes 0)
          (isa.vk:vk-emit-descriptors a (present:pr-cb p) (present:pr-layout p) (present:pr-device p)
                                      (present:host-vkp-texture-pool) (present:host-vkp-texture-set-layout)
                                      (logcount mask) writes))
        (isa.vk:vka-reset a)))
    (setf (mvtp-valid tp) (if (and (/= k0 0) (/= k1 0) (/= (present:pr-cb p) 0)) 1 0)
          (mvtp-device tp) (present:pr-device p) (mvtp-cb tp) (present:pr-cb p)
          (mvtp-pass-key tp) (mx-vk-pass-targets-key p)
          (mvtp-tcx-now tp) (present::tcx-now present::*texcache*)
          (mvtp-tcx-evicts tp) (present::tcx-evicted present::*texcache*)
          (mvtp-progs-gen tp) (present::progs-gen)
          (aref (mvtp-stage-entry tp) 0) e0 (aref (mvtp-stage-entry tp) 1) e1
          (aref (mvtp-stage-key tp) 0) k0 (aref (mvtp-stage-key tp) 1) k1
          (aref (mvtp-stage-mask tp) 0) mask0 (aref (mvtp-stage-mask tp) 1) mask1)
    0))

(defun mx-vk-data (p)
  "the draw's data block: the table of the constant banks of *MX-GFX* (90 entries) and the banks the programs read
   (*MX-VK-MASK*: the vertex stage's group 0, the fragment stage's group 4), staged and bound -> 1, 0 when there is
   no room"
  (declare (type present:present p))
  (let ((gfx *mx-gfx*) (bytes (* 16 1024 1024)))
    (declare (type (unsigned-byte 32) bytes))
    ;; the binding's range (present.c's GCN_DATA_BYTES, 16 MiB) lies in the chunk
    (present::present-upload-room p (+ 256 bytes))
    (let ((at (logand (+ (present:pr-upload p) 255) (lognot 255)))
          (next (if (= *mx-vk-fs-corner* 0) 180 308)))
      (declare (type (unsigned-byte 32) at next))
      (when (> (+ at bytes) (present:pr-upload-size p)) (return-from mx-vk-data 0))
      (setq *mx-vk-data-at* at)
      (dotimes (e 90)
        (let* ((group (floor e 18)) (bank (mod e 18))
               (mask (case group (0 (aref *mx-vk-mask* 0)) (4 (aref *mx-vk-mask* 1)) (otherwise 0)))
               (size (min (gs constant-buffer e size) #x10000)) (address (gs constant-buffer e address)))
          (declare (type (unsigned-byte 32) group bank size) (type (unsigned-byte 64) mask address))
          (if (or (= (logand (ash mask (- bank)) 1) 0) (= size 0) (= address 0)
                  (> (* 4 (+ next (ash size -2))) bytes))
              (progn (present:host-vkp-put32 (+ at (* 8 e)) 0) (present:host-vkp-put32 (+ at (* 8 e) 4) 0))
              (progn
                (present::present-guest-put (+ at (* 4 next)) address size)
                (present:host-vkp-put32 (+ at (* 8 e)) next)
                (present:host-vkp-put32 (+ at (* 8 e) 4) (ash size -2))
                (setq next (+ next (ash (+ size 3) -2)))))))
      (setf (present:pr-upload p) (+ at (* 4 next)))
      (present:host-vkp-bind-gcn at)
      1)))

(defun mx-vk-sync-draw-inputs (p)
  "flush any dirty render target overlapping guest buffers read by the current draw before upload allocation"
  (declare (type present:present p))
  (declare (ignore p))
  (let ((gfx *mx-gfx*) (c *mx-vk-units*))
    (when (/= (mvu-rt-dirty c) 0)
      (dotimes (i 16)
        (let ((addr (gs vertex-buffer i address)) (sz (gs vertex-buffer i size)))
          (when (and (/= addr 0) (> sz 0))
            (mx-before-read addr sz))))
      (let ((kind (gs draw kind)))
        (when (and (or (= kind (gfx-code draw-kind indexed))
                       (= kind (gfx-code draw-kind indexed-indirect)))
                   (/= (gs index address) 0))
          (let ((isz (gs index size)))
            (mx-before-read (gs index address) (if (> isz 0) isz (* (max 1 (gs draw count)) 4))))))
      (dotimes (e 90)
        (let ((addr (gs constant-buffer e address)) (sz (gs constant-buffer e size)))
          (when (and (/= addr 0) (> sz 0))
            (mx-before-read addr (min sz #x10000)))))))
  nil)

(defun mx-vk-draw (p ch)
  "the draw of *MX-GFX*: its two programs, its data block, then the presenter's draw (src/present/pdraw.lisp)"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (mx-vk-sync-draw-inputs p)
  (present:present-frame p)
  (setf (aref *mx-vk-mask* 0) 0 (aref *mx-vk-mask* 1) 0)
  (when (= (mx-vk-integer ch) 1) (return-from mx-vk-draw (mx-vk-unshaded p 4)))
  (let ((gfx *mx-gfx*))
    (dotimes (i (min 4 (gs color-target count)))
      (when (= (mx-color-integer (gs color-target i format)) 1) (return-from mx-vk-draw (mx-vk-unshaded p 6)))))
  (let ((vs (mx-vk-program p ch (gfx-code shade-stage vertex) 0)))
    (declare (type (unsigned-byte 64) vs))
    (when (= vs 0) (return-from mx-vk-draw nil))
    (let ((fs (mx-vk-program p ch (gfx-code shade-stage fragment) 0)))
      (declare (type (unsigned-byte 64) fs))
      (when (= fs 0) (return-from mx-vk-draw nil))
      (let* ((e0 (aref *mx-vk-entry* 1))
             (corner (mx-vk-prepare-draw p ch e0 (present::progs-corner e0))))
        (declare (type (unsigned-byte 32) e0 corner))
        (unless (= corner 0)
          (setq fs (mx-vk-program p ch (gfx-code shade-stage fragment) corner))
          (when (= fs 0) (return-from mx-vk-draw nil)))
        (setq *mx-vk-fs-corner* corner)
        ;; the data block first: its window takes 16 MiB of a chunk, the textures' uploads less
        (when (= (mx-vk-data p) 0) (return-from mx-vk-draw (mx-vk-unshaded p 5)))
        (let ((why (mx-vk-units p ch)))
          (declare (type (unsigned-byte 32) why))
          (unless (= why 0) (return-from mx-vk-draw (mx-vk-unshaded p why))))
        (when (= (present::present-draw p *mx-gfx* vs fs) 1)
          (setq *mx-vk-drawn* (+ *mx-vk-drawn* 1))
          (mx-vk-note-target-writes p)))))
  nil)

(defun present::present-gpu-open (p)
  "the program cache starts empty"
  (declare (type present:present p) (ignorable p))
  (present::progs-reset)
  (setq *mx-vk-corner-in-place* 0 *mx-vk-corner-copy* 0 *mx-vk-fs-corner* 0 *mx-vk-data-at* 0)
  (dotimes (i 8) (setf (aref *mx-vk-corner-why* i) 0))
  (let ((c *mx-vk-units*))
    (dotimes (i (present:present-max-images))
      (setf (aref (mvu-rt-write-gen c) i) 0 (aref (mvu-rt-read-gen c) i) 0
            (aref (mvu-rt-layout c) i) 0 (aref (mvu-rt-pitch c) i) 0 (aref (mvu-rt-tile c) i) 0))
    (setf (mvu-rt-dirty c) 0 (mvu-rt-min c) #xFFFFFFFFFFFFFFFF (mvu-rt-max c) 0))
  nil)

(defun mx-vk-units-close (p)
  "the kept views and samplers destroyed"
  (declare (type present:present p))
  (let ((c *mx-vk-units*))
    (dotimes (i (+mx-vk-views+))
      (unless (= (aref (mvu-view-handle c) i) 0)
        (isa.vk:vk-destroy-image-view (present:pr-device p) (aref (mvu-view-handle c) i)))
      (setf (aref (mvu-view-handle c) i) 0 (aref (mvu-view-image c) i) 0))
    (dotimes (i (+mx-vk-samplers+))
      (unless (= (aref (mvu-sampler-handle c) i) 0)
        (isa.vk:vk-destroy-sampler (present:pr-device p) (aref (mvu-sampler-handle c) i)))
      (setf (aref (mvu-sampler-handle c) i) 0 (aref (mvu-sampler-key c) i) 0))
    (dotimes (i (+mx-vk-crops+))
      (unless (= (aref (mvu-crop-image c) i) 0)
        (present:host-vkp-image-free (aref (mvu-crop-image c) i)))
      (setf (aref (mvu-crop-image c) i) 0 (aref (mvu-crop-rt c) i) 0 (aref (mvu-crop-rt-gen c) i) 0))
    (setf (mvu-view-next c) 0 (mvu-sampler-next c) 0 (mvu-crop-next c) 0))
  nil)

(defun present::present-gpu-close (p)
  "the program cache's modules destroyed, and the units' views and samplers"
  (declare (type present:present p))
  (mx-vk-units-close p)
  (mx-bl-detile-close p)
  (present:texdec-close p)
  (dotimes (i (present::+progs-entries+))
    (unless (= (present::progs-handle i) 0)
      (isa.vk:host-vk-destroy-shader-module (present:pr-device p) (present::progs-handle i) 0)))
  (present::progs-reset)
  nil)

(defun mx-event (ch kind)
  "the 3D engine's events while the presenter is open: a clear and a draw are recorded into the frame"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (when (= (present:pr-open p) 1)
      (cond ((= kind +mx-event-clear+)
             (present:present-clear p *mx-gfx*)
             (mx-vk-note-target-writes p))
            ((= kind +mx-event-draw+) (mx-vk-draw p ch)))))
  nil)

(defun mx-show (gva width height)
  "the display shows the presenter's image of the colour target the GPU drew at GVA, WIDTH x HEIGHT (vi's
   VI-SHOW-GPU, for NVN's QueuePresentTexture), the frame ended there -> 1; black when there is no such target
   (GVA 0, or one the GPU did not draw: a copy or the CPU wrote it) -> 0"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height))
  (let ((p present:*present*) (image 0))
    (declare (type (unsigned-byte 32) image))
    (when (= (present:pr-open p) 0) (return-from mx-show 0))
    (unless (= gva 0)
      (dotimes (i (present:pr-target-count p))
        (when (and (= image 0) (= (aref (present:pr-target-address p) i) gva)
                   (= (aref (present:pr-target-width p) i) width) (= (aref (present:pr-target-height p) i) height))
          (setq image (aref (present:pr-target-image p) i)))))
    (present:present-frame-end p image)
    (if (= image 0) 0 1)))

(defun mx-vk-target-for-cpu (p cpu-addr width height)
  "a colour target of P whose GMMU address maps to CPU-ADDR, preferring WIDTH x HEIGHT and the highest
   write generation -> its presenter image, or 0 (ported from ScarletNX's vk_rt_for_cpu, [SCARLETNX])"
  (declare (type present:present p) (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height))
  (let ((exact-img 0) (exact-gen 0) (any-img 0) (any-gen 0))
    (declare (type (unsigned-byte 32) exact-img exact-gen any-img any-gen))
    (dotimes (i (present:pr-target-count p))
      (let ((img (aref (present:pr-target-image p) i))
            (fmt (aref (present:pr-target-format p) i)))
        (declare (type (unsigned-byte 32) img fmt))
        (when (and (/= img 0) (= (present:present-surface-depth-p fmt) 0))
          (let* ((gva (aref (present:pr-target-address p) i))
                 (tc (if (= gva 0) 0 (gmmu-translate gva))))
            (declare (type (unsigned-byte 64) gva tc))
            (when (and (/= tc 0) (= (ldb (byte 39 0) tc) cpu-addr))
              (let ((gen (aref (mvu-rt-write-gen *mx-vk-units*) img)))
                (declare (type (unsigned-byte 32) gen))
                (when (and (= (aref (present:pr-target-width p) i) width)
                           (= (aref (present:pr-target-height p) i) height)
                           (or (= exact-img 0) (>= gen exact-gen)))
                  (setq exact-img img exact-gen gen))
                (when (or (= any-img 0) (>= gen any-gen))
                  (setq any-img img any-gen gen))))))))
    (if (/= exact-img 0) exact-img any-img)))

(defun mx-show-cpu-pixel (fmt v)
  "pixel value V in NvColorFormat FMT (1 RGBA8888, 2 RGBX8888, 4 RGB565, 5 BGRA8888, 6 RGBA5551, 7 RGBA4444)
   -> packed RGBA8888 with R in the low byte (ported from ScarletNX's texconv.glsl, [SCARLETNX])"
  (declare (type (unsigned-byte 32) fmt v))
  (case fmt
    (1 (wrap 32 v))
    (2 (wrap 32 (logior v #xFF000000)))
    (4 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 6 5) v)) (b (ldb (byte 5 0) v)))
         (declare (type (unsigned-byte 32) r g b))
         (logior (logior (ash r 3) (ash r -2))
                 (ash (logior (ash g 2) (ash g -4)) 8)
                 (ash (logior (ash b 3) (ash b -2)) 16)
                 #xFF000000)))
    (5 (logior (logand v #xFF00FF00) (ash (logand v #xFF) 16) (ldb (byte 8 16) v)))
    (6 (let ((r (ldb (byte 5 11) v)) (g (ldb (byte 5 6) v)) (b (ldb (byte 5 1) v))
             (a (if (/= (logand v 1) 0) #xFF000000 0)))
         (declare (type (unsigned-byte 32) r g b a))
         (logior (logior (ash r 3) (ash r -2))
                 (ash (logior (ash g 3) (ash g -2)) 8)
                 (ash (logior (ash b 3) (ash b -2)) 16)
                 a)))
    (7 (let ((r (* (ldb (byte 4 12) v) 17)) (g (* (ldb (byte 4 8) v) 17))
             (b (* (ldb (byte 4 4) v) 17)) (a (* (ldb (byte 4 0) v) 17)))
         (declare (type (unsigned-byte 32) r g b a))
         (logior r (ash g 8) (ash b 16) (ash a 24))))
    (otherwise 0)))

(defun mx-show-cpu-read (addr bpp)
  "read a BPP-byte pixel (2 or 4) at guest address ADDR"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) bpp))
  (if (= bpp 2)
      (if (= (logand addr 1) 0)
          (wmem-read 16 addr)
          (logior (wmem-read 8 addr) (ash (wmem-read 8 (+ addr 1)) 8)))
      (if (= (logand addr 3) 0)
          (wmem-read 32 addr)
          (logior (wmem-read 8 addr) (ash (wmem-read 8 (+ addr 1)) 8)
                  (ash (wmem-read 8 (+ addr 2)) 16) (ash (wmem-read 8 (+ addr 3)) 24)))))

(defun mx-show-cpu-buffer (cpu-addr width height pitch layout block-height-log2 format
                           crop-l crop-t crop-r crop-b transform cpu-bytes)
  "show a CPU-written guest surface at CPU-ADDR via PRESENT-PICTURE -> 1 when shown, else 0"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (unless (or (= format 1) (= format 2) (= format 4) (= format 5) (= format 6) (= format 7))
    (return-from mx-show-cpu-buffer 0))
  (when (or (= width 0) (= height 0) (= pitch 0) (= cpu-bytes 0))
    (return-from mx-show-cpu-buffer 0))
  (let* ((bpp (if (or (= format 4) (= format 6) (= format 7)) 2 4))
         (bh (min block-height-log2 5))
         (wb (max pitch (* width bpp)))
         (w64 width) (h64 height) (p64 pitch) (b64 bpp)
         (need (if (= layout 3)
                   (mx-bl-size wb height 1 bh 0)
                   (+ (* (- h64 1) p64) (* w64 b64)))))
    (declare (type (unsigned-byte 32) bpp bh wb) (type (unsigned-byte 64) w64 h64 p64 b64 need))
    (when (or (= need 0) (> need cpu-bytes))
      (return-from mx-show-cpu-buffer 0))
    (let* ((has-crop (and (> crop-r crop-l) (<= crop-r width) (> crop-b crop-t) (<= crop-b height)))
           (x0 (if has-crop crop-l 0))
           (y0 (if has-crop crop-t 0))
           (sw (if has-crop (- crop-r crop-l) width))
           (sh (if has-crop (- crop-b crop-t) height))
           (rot90 (/= (logand transform 4) 0))
           (dw (if rot90 sh sw))
           (dh (if rot90 sw sh)))
      (declare (type (unsigned-byte 32) x0 y0 sw sh dw dh))
      (when (= (present:present-picture dw dh) 0)
        (return-from mx-show-cpu-buffer 0))
      (dotimes (dy dh)
        (dotimes (dx dw)
          (let ((px (if rot90 dy dx))
                (py (if rot90 (- (- sh 1) dx) dy)))
            (declare (type (unsigned-byte 32) px py))
            (when (/= (logand transform 1) 0) (setq px (- (- sw 1) px)))
            (when (/= (logand transform 2) 0) (setq py (- (- sh 1) py)))
            (let* ((sx (+ x0 px))
                   (sy (+ y0 py))
                   (sx64 sx)
                   (sy64 sy)
                   (off (if (= layout 3)
                            (mx-bl-offset (* sx bpp) sy 0 wb height bh 0)
                            (+ (* sy64 p64) (* sx64 b64))))
                   (raw (if (<= (+ off b64) cpu-bytes)
                            (mx-show-cpu-read (+ cpu-addr off) bpp)
                            0)))
              (declare (type (unsigned-byte 32) sx sy raw) (type (unsigned-byte 64) sx64 sy64 off))
              (present:present-picture-put (+ (* dy dw) dx) (mx-show-cpu-pixel format raw))))))
      (present:present-show)
      1)))

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "the display shows the frame buffer at CPU-ADDR (vi's VI-SHOW-SLOT): a colour target this GPU drew whose
   GMMU address translates to CPU-ADDR (preferring WIDTH x HEIGHT and the latest write generation), else the
   CPU guest surface at CPU-ADDR -> 1 when shown, 0 when black or unavailable (ported from ScarletNX's
   vkr_present_buffer, vk_rt_for_cpu and cpu_frame, [SCARLETNX])"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (let ((p present:*present*))
    (when (or (= (present:pr-open p) 0) (= cpu-addr 0))
      (return-from mx-show-buffer 0))
    (let ((image (mx-vk-target-for-cpu p cpu-addr width height)))
      (declare (type (unsigned-byte 32) image))
      (when (/= image 0)
        (present:present-frame-end p image)
        (return-from mx-show-buffer 1)))
    (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                        crop-l crop-t crop-r crop-b transform cpu-bytes)))
