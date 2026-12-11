;;;; gpudx12.lisp - Maxwell (Switch) to DXIL + Direct3D 12 presenter: DXBC/DXIL shaders, CBVs, draws, clears, display.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wires isel:define-dxil-translator (mxdxil) into the Switch's 3D engine
;;;; events (MX-EVENT, MX-SHOW, MX-SHOW-BUFFER, MX-WROTE, MX-BEFORE-READ,
;;;; MX-FLUSH-TARGETS) over src/present/dx12*.lisp. Uses a dedicated Maxwell
;;;; D3D12 root signature separating vertex (slots 0..14 -> b0..b14) and pixel
;;;; (slots 15..29 -> b0..b14) root CBVs plus t0..t19 / s0..s19 descriptor tables.

(in-package :isel)

(define-dxil-translator mxdxil :isa isa.sm53::sm53
  :hosts (:dxil-float-flush-any :dxil-float-any)
  :decode isa.sm53::sm53-decode
  :guard isa.sm53::sm53-guard
  :skip isa.sm53::sm53-sched-p
  :combine isa.sm53::*sm53-modifier-sets*
  :io (:in isa.sm53::ain :out isa.sm53::aout)
  :arrays ((isa.sm53::*sm53-cb* :bank-words 16384))
  :names (isa.sm53::exit isa.sm53::nop isa.sm53::depbar
          isa.sm53::mov-r isa.sm53::mov-c isa.sm53::mov-i isa.sm53::mov32i
          isa.sm53::iadd-r isa.sm53::iadd-c isa.sm53::iadd-i isa.sm53::iadd32i isa.sm53::iadd3-r
          isa.sm53::iscadd-r isa.sm53::iscadd32i
          isa.sm53::lop-r isa.sm53::lop-c isa.sm53::lop-i isa.sm53::lop32i isa.sm53::lop3-c
          isa.sm53::sel-r isa.sm53::sel-c isa.sm53::sel-i
          isa.sm53::iset-r isa.sm53::iset-c isa.sm53::iset-i
          isa.sm53::isetp-r isa.sm53::isetp-c isa.sm53::isetp-i
          isa.sm53::imnmx-r isa.sm53::imnmx-c isa.sm53::imnmx-i
          isa.sm53::shl-r isa.sm53::shl-c isa.sm53::shl-i
          isa.sm53::shr-r isa.sm53::shr-c isa.sm53::shr-i
          isa.sm53::shf-li isa.sm53::shf-ri isa.sm53::popc-r
          isa.sm53::imul-r isa.sm53::imad-r isa.sm53::icmp-r isa.sm53::i2i-r isa.sm53::i2f-r isa.sm53::i2f-c
          isa.sm53::pset isa.sm53::psetp isa.sm53::cset isa.sm53::csetp isa.sm53::r2p-i
          isa.sm53::bra isa.sm53::brx isa.sm53::ssy isa.sm53::sync
          isa.sm53::pbk isa.sm53::brk isa.sm53::cal isa.sm53::ret isa.sm53::kil
          isa.sm53::fadd-r isa.sm53::fadd-c isa.sm53::fadd-i isa.sm53::fadd32i
          isa.sm53::fmul-r isa.sm53::fmul-c isa.sm53::fmul-i isa.sm53::fmul32i
          isa.sm53::ffma-r isa.sm53::ffma-rc isa.sm53::ffma-cr isa.sm53::ffma-i isa.sm53::ffma32i
          isa.sm53::fmnmx-r isa.sm53::fmnmx-c isa.sm53::fmnmx-i
          isa.sm53::fset-r isa.sm53::fset-c isa.sm53::fset-i
          isa.sm53::fsetp-r isa.sm53::fsetp-c isa.sm53::fsetp-i
          isa.sm53::fcmp-r isa.sm53::fcmp-cr isa.sm53::rro-r isa.sm53::mufu
          isa.sm53::f2f-r isa.sm53::f2f-c isa.sm53::f2i-r isa.sm53::f2i-c
          isa.sm53::ald isa.sm53::ast isa.sm53::ipa isa.sm53::isberd))

(in-package :isa.sm53)

;;; ---- diagnostics and translator state -----------------------------------------------------------------------

(defmacro +mx-dx12-targets+ () 128)
(defmacro +mx-dx12-cb-banks+ () 15)

(declaim (type (unsigned-byte 64) *mx-dx12-root-sig* *mx-dx12-saved-root-sig*
               *mx-dx12-unshaded* *mx-dx12-drawn* *mx-dx12-say-mask* *mx-dx12-zero-serial*)
         (type (simple-array (unsigned-byte 64) (10)) *mx-dx12-why*)
         (type (simple-array (unsigned-byte 64) (2)) *mx-dx12-mask*)
         (type (unsigned-byte 32) *mx-dx12-zero-cbv* *mx-dx12-last-image*)
         (type gfx *mx-dx12-gfx*))

(defparameter *mx-dx12-root-sig* 0)
(defparameter *mx-dx12-saved-root-sig* 0)
(defparameter *mx-dx12-unshaded* 0)
(defparameter *mx-dx12-drawn* 0)
(defparameter *mx-dx12-say-mask* 0)
(defparameter *mx-dx12-zero-serial* #xFFFFFFFFFFFFFFFF)
(defparameter *mx-dx12-zero-cbv* 0)
(defparameter *mx-dx12-last-image* 0)
;; 0=missing stage, 1=header/SPH, 2=translator/bank-range/target-format, 3=dx12pso/pass, 4=vertex/index, 5=cbv/upload
(defparameter *mx-dx12-why* (make-array 10 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-dx12-mask* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))

(defvar *mx-dx12-xl* (isel::make-mxdxil-xl))
(defvar *mx-dx12-sph-a* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-sph-b* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-sph* (make-array 20 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *mx-dx12-gfx* (make-gfx))

(defstruct (mx-dx12-target-cache (:conc-name mxdtc-))
  (address (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (128)))
  (width (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (height (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (dxgifmt (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (mxfmt (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (image (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))
  (next 0 :type (unsigned-byte 32)))
(declaim (type mx-dx12-target-cache *mx-dx12-tcache*))
(defparameter *mx-dx12-tcache* (make-mx-dx12-target-cache))

(defun mx-dx12-say-once (bit)
  "true once per diagnostic bit across this run"
  (declare (type (unsigned-byte 32) bit))
  (when (< bit 64)
    (unless (logbitp bit *mx-dx12-say-mask*)
      (setq *mx-dx12-say-mask* (logior *mx-dx12-say-mask* (ash 1 bit)))
      t)))

(defun mx-dx12-unshaded (why)
  "record a refused DX12 draw by reason WHY"
  (declare (type (unsigned-byte 8) why))
  (setq *mx-dx12-unshaded* (+ *mx-dx12-unshaded* 1))
  (when (< why 10)
    (setf (aref *mx-dx12-why* why) (+ (aref *mx-dx12-why* why) 1)))
  (when (mx-dx12-say-once 0)
    (say 0 "maxwell dx12: a draw was refused (reason " (dec why) ")"))
  nil)

;;; ---- dedicated Maxwell D3D12 root signature (b0..b14 VS, b0..b14 PS, t0..t19, s0..s19) -----------------------

(defun mx-dx12-build-root-signature (device ar)
  "allocate and build a 32-parameter D3D12 root signature with independent VS/PS CBV banks b0..b14"
  (declare (type (unsigned-byte 64) device) (type isa.dx12:dx12-arena ar))
  (isa.dx12:dx12a-reset ar)
  (let ((params (isa.dx12:dx12-alloc ar "Dx12RootParamDesc" 32))
        (srv-range (isa.dx12:dx12-alloc ar "Dx12DescriptorRangeDesc"))
        (smp-range (isa.dx12:dx12-alloc ar "Dx12DescriptorRangeDesc"))
        (desc (isa.dx12:dx12-alloc ar "Dx12RootSignatureDesc")))
    (declare (type (unsigned-byte 64) params srv-range smp-range desc))
    (when (/= (isa.dx12:dx12a-overflow ar) 0)
      (isa.dx12:dx12a-reset ar)
      (return-from mx-dx12-build-root-signature 0))
    ;; Vertex CBVs b0..b14 at root slots 0..14 (30 DWORDs)
    (dotimes (i (+mx-dx12-cb-banks+))
      (let ((pdesc (isa.dx12:dx12-elt "Dx12RootParamDesc" params i)))
        (declare (type (unsigned-byte 64) pdesc))
        (isa.dx12:dx12-set ar "Dx12RootParamDesc" pdesc
                           :parameter-type 2
                           :shader-visibility 1
                           :ranges 0
                           :num-ranges 0
                           :shader-register i
                           :register-space 0
                           :num-32bit-values 0)))
    ;; Pixel CBVs b0..b14 at root slots 15..29 (30 DWORDs)
    (dotimes (i (+mx-dx12-cb-banks+))
      (let ((pdesc (isa.dx12:dx12-elt "Dx12RootParamDesc" params (+ 15 i))))
        (declare (type (unsigned-byte 64) pdesc))
        (isa.dx12:dx12-set ar "Dx12RootParamDesc" pdesc
                           :parameter-type 2
                           :shader-visibility 5
                           :ranges 0
                           :num-ranges 0
                           :shader-register i
                           :register-space 0
                           :num-32bit-values 0)))
    ;; SRV descriptor table t0..t19 at root slot 30 (1 DWORD)
    (isa.dx12:dx12-set ar "Dx12DescriptorRangeDesc" srv-range
                       :range-type 0
                       :num-descriptors 20
                       :base-shader-register 0
                       :register-space 0
                       :offset-from-table-start 0)
    (isa.dx12:dx12-set ar "Dx12RootParamDesc" (isa.dx12:dx12-elt "Dx12RootParamDesc" params 30)
                       :parameter-type 0
                       :shader-visibility 0
                       :ranges srv-range
                       :num-ranges 1
                       :shader-register 0
                       :register-space 0
                       :num-32bit-values 0)
    ;; Sampler descriptor table s0..s19 at root slot 31 (1 DWORD)
    (isa.dx12:dx12-set ar "Dx12DescriptorRangeDesc" smp-range
                       :range-type 3
                       :num-descriptors 20
                       :base-shader-register 0
                       :register-space 0
                       :offset-from-table-start 0)
    (isa.dx12:dx12-set ar "Dx12RootParamDesc" (isa.dx12:dx12-elt "Dx12RootParamDesc" params 31)
                       :parameter-type 0
                       :shader-visibility 0
                       :ranges smp-range
                       :num-ranges 1
                       :shader-register 0
                       :register-space 0
                       :num-32bit-values 0)
    (isa.dx12:dx12-set ar "Dx12RootSignatureDesc" desc
                       :parameters params
                       :num-parameters 32
                       :static-samplers 0
                       :num-static-samplers 0
                       :flags 1)
    (let ((rs (isa.dx12:host-dx12-create-root-signature device desc)))
      (declare (type (unsigned-byte 64) rs))
      (isa.dx12:dx12a-reset ar)
      rs)))

(defun mx-dx12-targets-reset ()
  "forget cached DX12 render targets (after close)"
  (let ((tc *mx-dx12-tcache*))
    (dotimes (i (+mx-dx12-targets+))
      (setf (aref (mxdtc-address tc) i) 0
            (aref (mxdtc-width tc) i) 0
            (aref (mxdtc-height tc) i) 0
            (aref (mxdtc-dxgifmt tc) i) 0
            (aref (mxdtc-mxfmt tc) i) 0
            (aref (mxdtc-image tc) i) 0))
    (setf (mxdtc-next tc) 0)
    (setq *mx-dx12-last-image* 0))
  nil)

(defun mx-dx12-gpu-open (p)
  "install the Maxwell root signature on DX12 presenter P"
  (declare (type present:present p))
  (setq *mx-dx12-saved-root-sig* (present:pr-root-sig p)
        *mx-dx12-zero-serial* #xFFFFFFFFFFFFFFFF
        *mx-dx12-zero-cbv* 0
        *mx-dx12-last-image* 0)
  (let ((rs (mx-dx12-build-root-signature (present:pr-device p) (present:pr-arena p))))
    (declare (type (unsigned-byte 64) rs))
    (unless (= rs 0)
      (setq *mx-dx12-root-sig* rs)
      (setf (present:pr-root-sig p) rs)))
  nil)

(defun mx-dx12-gpu-close (p)
  "release Maxwell DX12 shader cache, cached targets, and root signature"
  (declare (type present:present p))
  (dotimes (i (present::+progs-entries+))
    (let ((h (present::progs-handle i)))
      (declare (type (unsigned-byte 64) h))
      (when (/= h 0) (present:host-dx12p-shader-free h))))
  (present::progs-reset)
  (let ((tc *mx-dx12-tcache*))
    (dotimes (i (+mx-dx12-targets+))
      (let ((img (aref (mxdtc-image tc) i)))
        (declare (type (unsigned-byte 32) img))
        (when (/= img 0) (present:present-target-free img)))))
  (mx-dx12-targets-reset)
  (unless (= *mx-dx12-root-sig* 0)
    (setf (present:pr-root-sig p) *mx-dx12-saved-root-sig*)
    (isa.dx12:host-dx12-release *mx-dx12-root-sig*)
    (setq *mx-dx12-root-sig* 0
          *mx-dx12-saved-root-sig* 0))
  nil)

(defun present::present-gpu-open (p)
  (declare (type present:present p))
  (mx-dx12-gpu-open p))

(defun present::present-gpu-close (p)
  (declare (type present:present p))
  (mx-dx12-gpu-close p))

;;; ---- guest GMMU readers and upload staging --------------------------------------------------------------------

(defun mx-gpu-read32 (gva)
  "32-bit word at GPU virtual address GVA, 0 when unmapped"
  (declare (type (unsigned-byte 64) gva))
  (let ((cpu (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) cpu))
    (if (= cpu 0) 0 (wmem-read 32 (ldb (byte 39 0) cpu)))))

(defun mx-gpu-read8 (gva)
  "byte at GPU virtual address GVA, 0 when unmapped"
  (declare (type (unsigned-byte 64) gva))
  (let ((cpu (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) cpu))
    (if (= cpu 0) 0 (wmem-read 8 (ldb (byte 39 0) cpu)))))

(defun mx-dx12-guest-put (off gva bytes)
  "copy BYTES from guest GPU VA GVA into DX12 upload ring offset OFF, zeroing unmapped pages"
  (declare (type (unsigned-byte 32) off bytes) (type (unsigned-byte 64) gva))
  (let ((done 0) (cur-off off) (cur-gva gva))
    (declare (type (unsigned-byte 32) done cur-off) (type (unsigned-byte 64) cur-gva))
    (loop while (< done bytes) do
      (let* ((page-rem (- #x1000 (logand cur-gva #xFFF)))
             (chunk (min (- bytes done) page-rem))
             (cpu (gmmu-translate cur-gva))
             (pos 0))
        (declare (type (unsigned-byte 32) page-rem chunk pos) (type (unsigned-byte 64) cpu))
        (if (= cpu 0)
            (progn
              (loop while (<= (+ pos 4) chunk) do
                (present:present-put32 (wrap 32 (+ cur-off pos)) 0)
                (setq pos (+ pos 4)))
              (loop while (< pos chunk) do
                (present:present-put8 (wrap 32 (+ cur-off pos)) 0)
                (setq pos (+ pos 1))))
            (let ((pa (ldb (byte 39 0) cpu)))
              (declare (type (unsigned-byte 64) pa))
              (loop while (and (< pos chunk) (/= (logand (+ pa pos) 3) 0)) do
                (present:present-put8 (wrap 32 (+ cur-off pos)) (wmem-read 8 (+ pa pos)))
                (setq pos (+ pos 1)))
              (loop while (<= (+ pos 4) chunk) do
                (present:present-put32 (wrap 32 (+ cur-off pos)) (wmem-read 32 (+ pa pos)))
                (setq pos (+ pos 4)))
              (loop while (< pos chunk) do
                (present:present-put8 (wrap 32 (+ cur-off pos)) (wmem-read 8 (+ pa pos)))
                (setq pos (+ pos 1)))))
        (setq done (+ done chunk)
              cur-off (wrap 32 (+ cur-off chunk))
              cur-gva (wrap 64 (+ cur-gva chunk))))))
  nil)

;;; ---- SM53 -> DXIL translation & program cache -----------------------------------------------------------------

(defun mx-dx12-sph-read (gva out)
  "read the 20-dword Maxwell SPH header at GPU address GVA into OUT"
  (declare (type (unsigned-byte 64) gva) (type (simple-array (unsigned-byte 32) (20)) out))
  (dotimes (i 20) (setf (aref out i) (mx-gpu-read32 (wrap 64 (+ gva (* 4 i))))))
  out)

(defun mx-dx12-code-hash (h gva words)
  "FNV-1a hash of WORDS 32-bit guest words at GPU VA GVA"
  (declare (type (unsigned-byte 64) h gva) (type (unsigned-byte 32) words))
  (dotimes (i words h)
    (setq h (wrap 64 (* (logxor h (mx-gpu-read32 (wrap 64 (+ gva (* 4 i))))) #x100000001B3)))))

(defun mx-dx12-hash (b wb a wa)
  "hash WB 32-bit words at B plus WA words at A when A /= 0"
  (declare (type (unsigned-byte 64) b a) (type (unsigned-byte 32) wb wa))
  (mx-dx12-code-hash (mx-dx12-code-hash #xCBF29CE484222325 b wb) a (if (= a 0) 0 wa)))

(defun mx-dx12-integer-attr-p (ch)
  "1 when an enabled vertex attribute is SINT/UINT (unsupported in float vertex interface)"
  (declare (type (unsigned-byte 32) ch))
  (dotimes (i 16 0)
    (let ((a (reg-3d ch set-vertex-attribute-a i)))
      (declare (type (unsigned-byte 32) a))
      (when (and (mx-is :3d set-vertex-attribute-a source active a)
                 (or (mx-is :3d set-vertex-attribute-a numerical-type num-sint a)
                     (mx-is :3d set-vertex-attribute-a numerical-type num-uint a)))
        (return-from mx-dx12-integer-attr-p 1)))))

(defun mx-dx12-translate (stage a b)
  "translate Maxwell program of STAGE at GPU VA B (plus optional VertexA A) into *PROGS* -> entry index"
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 64) a b))
  (let* ((x *mx-dx12-xl*)
         (half (if (= a 0) 4096 2048))
         (h 0))
    (declare (type (unsigned-byte 32) half) (type (unsigned-byte 64) h))
    (mx-dx12-sph-read b *mx-dx12-sph-b*)
    (if (= a 0)
        (dotimes (i 20) (setf (aref *mx-dx12-sph* i) (aref *mx-dx12-sph-b* i)))
        (mx-sph-dual (mx-dx12-sph-read a *mx-dx12-sph-a*) *mx-dx12-sph-b* *mx-dx12-sph*))
    (setf (isel::mxdxil-stage x) stage)
    (if (= (mx-sph-iface *mx-dx12-sph* stage (isel::mxdxil-iface x)
                         (isel::mxdxil-in-map x) (isel::mxdxil-in-scale x)
                         (isel::mxdxil-out-word x) (isel::mxdxil-out-reg x))
           0)
        (progn
          (setf (isel::mxdxil-why x) 255)
          (setq h 0))
        (let ((k 0))
          (declare (type (unsigned-byte 32) k))
          (unless (= a 0)
            (dotimes (i half)
              (setf (aref (isel::mxdxil-code x) i)
                    (logior (mx-gpu-read32 (wrap 64 (+ a 80 (* 8 i))))
                            (ash (mx-gpu-read32 (wrap 64 (+ a 84 (* 8 i)))) 32))))
            (setf (aref (isel::mxdxil-part-entry x) 0) 0
                  (aref (isel::mxdxil-part-end x) 0) half)
            (setq k 1))
          (dotimes (i half)
            (setf (aref (isel::mxdxil-code x) (+ (* k half) i))
                  (logior (mx-gpu-read32 (wrap 64 (+ b 80 (* 8 i))))
                          (ash (mx-gpu-read32 (wrap 64 (+ b 84 (* 8 i)))) 32))))
          (setf (aref (isel::mxdxil-part-entry x) k) (* k half)
                (aref (isel::mxdxil-part-end x) k) (+ (* k half) half)
                (isel::mxdxil-parts x) (+ k 1))
          (let ((len (isel::mxdxil-translate-parts x 0)))
            (declare (type (unsigned-byte 32) len))
            (when (> len 0)
              (if (/= (logand (isel::mxdxil-bank-mask x) #xFFFF8000) 0)
                  (setf (isel::mxdxil-why x) 253)
                  (progn
                    (setq h (present:host-dx12p-shader-make (isel::mxdxil-words x) len))
                    (when (= h 0)
                      (setf (isel::mxdxil-why x) 254))
                    (unless (= h 0)
                      (present:present-register-shader h len))))))))
    (let* ((k (if (= a 0) 0 1))
           (wa (if (= a 0) 0 (+ 20 (* 2 (- (aref (isel::mxdxil-part-last x) 0) -1)))))
           (wb (if (= (isel::mxdxil-why x) 255)
                   20
                   (+ 20 (* 2 (- (aref (isel::mxdxil-part-last x) k) (aref (isel::mxdxil-part-entry x) k) -1)))))
           (idx (present::progs-store b a stage 0 (mx-dx12-hash b wb a wa)
                                      0 0 h (ldb (byte 32 0) (isel::mxdxil-bank-mask x))
                                      (logior wb (ash wa 32)))))
      (declare (type (unsigned-byte 32) k wa wb idx))
      (when (and (/= present::*progs-evicted* 0) (/= present::*progs-evicted* h))
        (present:host-dx12p-shader-free present::*progs-evicted*))
      idx)))

(defun mx-dx12-program (stage)
  "cached or newly translated DX12 shader handle for STAGE of *MX-GFX*, 0 on failure"
  (declare (type (unsigned-byte 8) stage))
  (let* ((gfx *mx-gfx*)
         (b (gs program stage identity))
         (a (gs program stage prefix))
         (slot (if (= stage (gfx-code shade-stage vertex)) 0 1))
         (i (present::progs-find b a stage 0)))
    (declare (type (unsigned-byte 64) b a) (type (unsigned-byte 32) slot i))
    (when (= b 0)
      (mx-dx12-unshaded 0)
      (return-from mx-dx12-program 0))
    (unless (or (= i (present::+progs-entries+))
                (= (present::progs-check i (mx-dx12-hash b (ldb (byte 32 0) (present::progs-extra i))
                                                         a (ldb (byte 32 32) (present::progs-extra i))))
                   0))
      (setf (aref *mx-dx12-mask* slot) (present::progs-mask i))
      (when (= (present::progs-handle i) 0)
        (mx-dx12-unshaded 2))
      (return-from mx-dx12-program (present::progs-handle i)))
    (let ((j (mx-dx12-translate stage a b)))
      (declare (type (unsigned-byte 32) j))
      (setf (aref *mx-dx12-mask* slot) (present::progs-mask j))
      (when (= (present::progs-handle j) 0)
        (mx-dx12-unshaded (case (isel::mxdxil-why *mx-dx12-xl*) (255 1) (254 3) (otherwise 2))))
      (present::progs-handle j))))

;;; ---- render targets and clears --------------------------------------------------------------------------------

(defun mx-dx12-target (address width height mxfmt depth-p)
  "find or allocate a DX12 presenter target for (ADDRESS WIDTH HEIGHT MXFMT DEPTH-P) -> image id, 0 on refusal"
  (declare (type (unsigned-byte 64) address) (type (unsigned-byte 32) width height mxfmt))
  (when (or (= address 0) (= width 0) (= height 0) (= mxfmt 0))
    (return-from mx-dx12-target 0))
  (let* ((dxgifmt (if depth-p
                      (isa.dx12:dx12-format-of mxfmt :depth)
                      (isa.dx12:dx12-format-of mxfmt :color)))
         (xform (if depth-p
                    (isa.dx12:dx12-format-transform mxfmt :depth)
                    (isa.dx12:dx12-format-transform mxfmt :color)))
         (tc *mx-dx12-tcache*))
    (declare (type (unsigned-byte 32) dxgifmt xform))
    (when (or (= dxgifmt 0) (/= xform 0))
      (return-from mx-dx12-target 0))
    (dotimes (i (+mx-dx12-targets+))
      (when (and (/= (aref (mxdtc-image tc) i) 0)
                 (= (aref (mxdtc-address tc) i) address)
                 (= (aref (mxdtc-width tc) i) width)
                 (= (aref (mxdtc-height tc) i) height)
                 (= (aref (mxdtc-dxgifmt tc) i) dxgifmt))
        (return-from mx-dx12-target (aref (mxdtc-image tc) i))))
    (let ((img (present:present-target width height dxgifmt)))
      (declare (type (unsigned-byte 32) img))
      (when (= img 0)
        (return-from mx-dx12-target 0))
      ;; reuse any stale entry with the same guest address first
      (let ((slot (mxdtc-next tc)))
        (declare (type (unsigned-byte 32) slot))
        (dotimes (i (+mx-dx12-targets+))
          (when (= (aref (mxdtc-address tc) i) address)
            (setq slot i)
            (return)))
        (when (= slot (mxdtc-next tc))
          (dotimes (i (+mx-dx12-targets+))
            (when (= (aref (mxdtc-image tc) i) 0)
              (setq slot i)
              (return)))
          (when (= (aref (mxdtc-image tc) slot) 0)
            nil)
          (when (and (= (aref (mxdtc-image tc) slot) (aref (mxdtc-image tc) (mxdtc-next tc)))
                     (/= (aref (mxdtc-image tc) slot) 0))
            (setf (mxdtc-next tc) (mod (+ slot 1) (+mx-dx12-targets+)))))
        (unless (= (aref (mxdtc-image tc) slot) 0)
          (present:present-target-free (aref (mxdtc-image tc) slot)))
        (setf (aref (mxdtc-address tc) slot) address
              (aref (mxdtc-width tc) slot) width
              (aref (mxdtc-height tc) slot) height
              (aref (mxdtc-dxgifmt tc) slot) dxgifmt
              (aref (mxdtc-mxfmt tc) slot) mxfmt
              (aref (mxdtc-image tc) slot) img)
        img))))

(defun mx-dx12-target-at (address)
  "most recent DX12 image matching guest GPU address ADDRESS -> image id or 0"
  (declare (type (unsigned-byte 64) address))
  (unless (= address 0)
    (let ((tc *mx-dx12-tcache*))
      (dotimes (i (+mx-dx12-targets+))
        (when (and (= (aref (mxdtc-address tc) i) address)
                   (/= (aref (mxdtc-image tc) i) 0))
          (return-from mx-dx12-target-at (aref (mxdtc-image tc) i))))))
  0)

(defun mx-dx12-clear (p ch)
  "execute a Maxwell 3D clear event on the DX12 presenter"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (mx-derive-targets ch *mx-gfx*)
  (let* ((gfx *mx-gfx*)
         (aspects (gs clear aspects))
         (pw (max 1 (gs pass width)))
         (ph (max 1 (gs pass height)))
         (x0 (max 0 (gs clear x)))
         (y0 (max 0 (gs clear y)))
         (cw (min (gs clear width) (if (> pw x0) (- pw x0) 0)))
         (ch-px (min (gs clear height) (if (> ph y0) (- ph y0) 0)))
         (att (gs clear attachment))
         (cimg 0)
         (dimg 0))
    (declare (type (unsigned-byte 32) pw ph cw ch-px att cimg dimg)
             (type (unsigned-byte 8) aspects)
             (type (signed-byte 32) x0 y0))
    (when (or (= cw 0) (= ch-px 0) (= aspects 0))
      (return-from mx-dx12-clear nil))
    (present:present-frame p)
    (when (and (/= (logand aspects 1) 0) (< att (min 8 (gs color-target count))))
      (let ((ca (gs attachment att address))
            (cf (gs color-target att format)))
        (declare (type (unsigned-byte 64) ca) (type (unsigned-byte 32) cf))
        (setq cimg (mx-dx12-target ca pw ph cf nil))
        (unless (= cimg 0)
          (present:present-target-use cimg 0)
          (setq *mx-dx12-last-image* cimg))))
    (when (/= (logand aspects 6) 0)
      (let ((da (gs depth-attachment address))
            (df (gs depth-target format)))
        (declare (type (unsigned-byte 64) da) (type (unsigned-byte 32) df))
        (setq dimg (mx-dx12-target da pw ph df t))
        (unless (= dimg 0)
          (present:present-target-use dimg 0))))
    (let ((dx-aspects (logior (if (/= cimg 0) 1 0)
                              (if (/= dimg 0) (logand aspects 6) 0))))
      (declare (type (unsigned-byte 8) dx-aspects))
      (when (/= dx-aspects 0)
        (present:present-clear cimg dimg
                               (gs clear r) (gs clear g) (gs clear b) (gs clear a)
                               (gs clear depth) (gs clear stencil)
                               x0 y0 cw ch-px dx-aspects))))
  nil)

;;; ---- constant buffers, vertex/index inputs, and draw ----------------------------------------------------------

(defun mx-dx12-zero-cbv (p)
  "allocate once per frame a 256-byte zeroed CBV in the DX12 upload ring -> ring offset, or #xFFFFFFFF"
  (declare (type present:present p))
  (let ((serial (present:pr-frames p)))
    (declare (type (unsigned-byte 64) serial))
    (when (/= *mx-dx12-zero-serial* serial)
      (let ((off (present:present-upload 256 256)))
        (declare (type (unsigned-byte 32) off))
        (when (= off #xFFFFFFFF)
          (return-from mx-dx12-zero-cbv #xFFFFFFFF))
        (dotimes (k 64)
          (present:present-put32 (wrap 32 (+ off (* 4 k))) 0))
        (setq *mx-dx12-zero-cbv* off
              *mx-dx12-zero-serial* serial)))
    *mx-dx12-zero-cbv*))

(defun mx-dx12-bind-stage-cbvs (p mask group root-base)
  "upload and bind active CBV banks (0..14) for Maxwell bind group GROUP onto D3D12 root slots ROOT-BASE + b"
  (declare (type present:present p) (type (unsigned-byte 64) mask) (type (unsigned-byte 32) group root-base))
  (let ((gfx *mx-gfx*))
    (dotimes (b (+mx-dx12-cb-banks+) 1)
      (when (logbitp b mask)
        (let* ((e (+ (* 18 group) b))
               (addr (gs constant-buffer e address))
               (sz (gs constant-buffer e size)))
          (declare (type (unsigned-byte 32) e sz) (type (unsigned-byte 64) addr))
          (if (and (/= addr 0) (> sz 0))
              (let* ((csz (min sz #x10000))
                     (asz (logand (+ csz 255) (lognot 255)))
                     (off (present:present-upload asz 256)))
                (declare (type (unsigned-byte 32) csz asz off))
                (when (= off #xFFFFFFFF)
                  (return-from mx-dx12-bind-stage-cbvs 0))
                (mx-dx12-guest-put off addr csz)
                (loop for k from (logand csz (lognot 3)) below asz by 4
                      do (present:present-put32 (wrap 32 (+ off k)) 0))
                (present:present-bind-cbv (+ root-base b) off))
              (let ((zoff (mx-dx12-zero-cbv p)))
                (declare (type (unsigned-byte 32) zoff))
                (when (= zoff #xFFFFFFFF)
                  (return-from mx-dx12-bind-stage-cbvs 0))
                (present:present-bind-cbv (+ root-base b) zoff))))))))

(defun mx-dx12-data (p)
  "upload and bind active VS (slots 0..14) and PS (slots 15..29) constant buffers -> 1 on ok, 0 on failure"
  (declare (type present:present p))
  (if (and (= (mx-dx12-bind-stage-cbvs p (aref *mx-dx12-mask* 0) 0 0) 1)
           (= (mx-dx12-bind-stage-cbvs p (aref *mx-dx12-mask* 1) 4 15) 1))
      1
      0))

(defun mx-dx12-index-bytes (itype)
  (declare (type (unsigned-byte 8) itype))
  (cond ((= itype (gfx-code index-type uint8)) 1)
        ((= itype (gfx-code index-type uint16)) 2)
        (t 4)))

(defun mx-dx12-max-vertex (gfx)
  "upper bound on referenced vertex index (+ 1) from *MX-GFX* direct/indexed draw state"
  (declare (type gfx gfx))
  (if (/= (gs draw kind) (gfx-code draw-kind indexed))
      (+ (gs draw first) (max 1 (gs draw count)))
      (let* ((itype (gs index type))
             (elem (mx-dx12-index-bytes itype))
             (base (wrap 64 (+ (gs index address) (* (gs draw first) elem))))
             (icnt (gs draw count))
             (mx 0))
        (declare (type (unsigned-byte 8) itype) (type (unsigned-byte 32) elem icnt mx)
                 (type (unsigned-byte 64) base))
        (when (> icnt 65536)
          (return-from mx-dx12-max-vertex 65536))
        (dotimes (k icnt)
          (let* ((a (wrap 64 (+ base (* k elem))))
                 (idx (cond ((= itype (gfx-code index-type uint8)) (mx-gpu-read8 a))
                            ((= itype (gfx-code index-type uint16))
                             (let ((w32 (mx-gpu-read32 (logand a (lognot 3)))))
                               (declare (type (unsigned-byte 32) w32))
                               (if (= (logand a 2) 0) (logand w32 #xFFFF) (ash w32 -16))))
                            (t (mx-gpu-read32 a)))))
            (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) idx))
            (when (> idx mx) (setq mx idx))))
        (+ (max 0 (gs draw vertex-offset)) mx 1))))

(defun mx-dx12-prepare-inputs (gfx pg)
  "translate vertex attribute formats and stage vertex/index buffers into DX12 upload ring -> 1 or 0"
  (declare (type gfx gfx pg))
  (let ((vb-mask 0)
        (max-v (mx-dx12-max-vertex gfx)))
    (declare (type (unsigned-byte 32) vb-mask max-v))
    (dotimes (i 16)
      (when (/= (gs vertex-attribute i enable) 0)
        (let* ((code (gs vertex-attribute i format))
               (dxf (isa.dx12:dx12-format-of code :vertex))
               (xfm (isa.dx12:dx12-format-transform code :vertex))
               (slot (gs vertex-attribute i binding)))
          (declare (type (unsigned-byte 32) code dxf xfm slot))
          (when (or (= dxf 0) (/= xfm 0) (>= slot 16))
            (return-from mx-dx12-prepare-inputs 0))
          (setf (gfx-ref pg vertex-attribute i format) dxf
                vb-mask (logior vb-mask (ash 1 slot))))))
    (dotimes (b 16)
      (when (logbitp b vb-mask)
        (let* ((addr (gfx-ref gfx vertex-buffer b address))
               (sz (gfx-ref gfx vertex-buffer b size))
               (stride (gfx-ref gfx vertex-binding b stride))
               (need (max 16 (* (max 16 stride) max-v)))
               (bytes (min #x100000 (if (and (> sz 0) (<= sz #x100000)) sz need))))
          (declare (type (unsigned-byte 64) addr sz) (type (unsigned-byte 32) stride need bytes))
          (if (= addr 0)
              (return-from mx-dx12-prepare-inputs 0)
              (let ((off (present:present-upload bytes 16)))
                (declare (type (unsigned-byte 32) off))
                (when (= off #xFFFFFFFF)
                  (return-from mx-dx12-prepare-inputs 0))
                (mx-dx12-guest-put off addr bytes)
                (setf (gfx-ref pg vertex-buffer b address) (present:present-upload-gpu-va off)
                      (gfx-ref pg vertex-buffer b size) bytes))))))
    (when (= (gs draw kind) (gfx-code draw-kind indexed))
      (let* ((itype (gs index type))
             (elem (mx-dx12-index-bytes itype))
             (icnt (gs draw count))
             (first-idx (gs draw first))
             (iaddr (wrap 64 (+ (gs index address) (* first-idx elem)))))
        (declare (type (unsigned-byte 8) itype)
                 (type (unsigned-byte 32) elem icnt first-idx)
                 (type (unsigned-byte 64) iaddr))
        (when (or (= (gs index address) 0) (= icnt 0))
          (return-from mx-dx12-prepare-inputs 0))
        (if (= itype (gfx-code index-type uint8))
            (let* ((bytes (* icnt 2))
                   (off (present:present-upload bytes 4)))
              (declare (type (unsigned-byte 32) bytes off))
              (when (= off #xFFFFFFFF) (return-from mx-dx12-prepare-inputs 0))
              (dotimes (k icnt)
                (present:present-put16 (wrap 32 (+ off (* 2 k)))
                                       (mx-gpu-read8 (wrap 64 (+ iaddr k)))))
              (setf (gfx-ref pg index type) (gfx-code index-type uint16)
                    (gfx-ref pg index address) (present:present-upload-gpu-va off)
                    (gfx-ref pg index size) bytes
                    (gfx-ref pg draw first) 0))
            (let* ((bytes (* icnt elem))
                   (off (present:present-upload bytes 4)))
              (declare (type (unsigned-byte 32) bytes off))
              (when (= off #xFFFFFFFF) (return-from mx-dx12-prepare-inputs 0))
              (mx-dx12-guest-put off iaddr bytes)
              (setf (gfx-ref pg index address) (present:present-upload-gpu-va off)
                    (gfx-ref pg index size) bytes
                    (gfx-ref pg draw first) 0))))))
  1)

(defun mx-dx12-prepare-targets (gfx pg)
  "allocate/transition active DX12 color and depth targets for PG -> 1 or refusal reason (> 1)"
  (declare (type gfx gfx pg))
  (let ((w (max 1 (gs pass width)))
        (h (max 1 (gs pass height)))
        (nrt (min 8 (gs color-target count))))
    (declare (type (unsigned-byte 32) w h nrt))
    (setf (gfx-ref pg color-target count) nrt
          (gfx-ref pg blend count) nrt)
    (dotimes (c 8)
      (if (< c nrt)
          (let ((addr (gfx-ref gfx attachment c address))
                (mxfmt (gfx-ref gfx color-target c format)))
            (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) mxfmt))
            (if (or (= addr 0) (= mxfmt 0))
                (setf (gfx-ref pg color-target c format) 0
                      (gfx-ref pg attachment c view) 0)
                (let ((dxf (isa.dx12:dx12-format-of mxfmt :color))
                      (xfm (isa.dx12:dx12-format-transform mxfmt :color)))
                  (declare (type (unsigned-byte 32) dxf xfm))
                  (when (or (= dxf 0) (/= xfm 0))
                    (return-from mx-dx12-prepare-targets 2))
                  (let ((img (mx-dx12-target addr w h mxfmt nil)))
                    (declare (type (unsigned-byte 32) img))
                    (when (= img 0)
                      (return-from mx-dx12-prepare-targets 6))
                    (present:present-target-use img 0)
                    (when (= c 0) (setq *mx-dx12-last-image* img))
                    (setf (gfx-ref pg color-target c format) dxf
                          (gfx-ref pg attachment c view) (present:present-target-view img))))))
          (setf (gfx-ref pg color-target c format) 0
                (gfx-ref pg attachment c view) 0)))
    (let ((da (gfx-ref gfx depth-attachment address))
          (dfmt (gfx-ref gfx depth-target format)))
      (declare (type (unsigned-byte 64) da) (type (unsigned-byte 32) dfmt))
      (if (and (/= da 0) (/= dfmt 0)
               (or (/= (gfx-ref gfx depth test) 0)
                   (/= (gfx-ref gfx depth write) 0)
                   (/= (gfx-ref gfx stencil test) 0)))
          (let ((dxf (isa.dx12:dx12-format-of dfmt :depth))
                (xfm (isa.dx12:dx12-format-transform dfmt :depth)))
            (declare (type (unsigned-byte 32) dxf xfm))
            (when (or (= dxf 0) (/= xfm 0))
              (return-from mx-dx12-prepare-targets 2))
            (let ((dimg (mx-dx12-target da w h dfmt t)))
              (declare (type (unsigned-byte 32) dimg))
              (when (= dimg 0)
                (return-from mx-dx12-prepare-targets 3))
              (present:present-target-use dimg 0)
              (setf (gfx-ref pg depth-target format) dxf
                    (gfx-ref pg depth-target stencil-format) (if (isa.dx12:dx12-depth-format-p dxf) dxf 0)
                    (gfx-ref pg depth-attachment view) (present:present-target-view dimg))))
          (setf (gfx-ref pg depth-target format) 0
                (gfx-ref pg depth-target stencil-format) 0
                (gfx-ref pg depth-attachment view) 0))))
  1)

(defun mx-dx12-draw (p ch)
  "execute a Maxwell 3D draw event through the DX12 presenter"
  (declare (type present:present p) (type (unsigned-byte 32) ch))
  (present:present-frame p)
  (when (/= (mx-dx12-integer-attr-p ch) 0)
    (mx-dx12-unshaded 4)
    (return-from mx-dx12-draw nil))
  (let ((vs (mx-dx12-program (gfx-code shade-stage vertex)))
        (ps (mx-dx12-program (gfx-code shade-stage fragment))))
    (declare (type (unsigned-byte 64) vs ps))
    (when (or (= vs 0) (= ps 0))
      (return-from mx-dx12-draw nil))
    (let ((gfx *mx-gfx*)
          (pg *mx-dx12-gfx*))
      (present::present-copy-gfx pg gfx)
      (setf (gfx-ref pg program 0 identity) vs
            (gfx-ref pg program 1 identity) ps)
      (let ((t-rc (mx-dx12-prepare-targets gfx pg)))
        (declare (type (unsigned-byte 32) t-rc))
        (unless (= t-rc 1)
          (mx-dx12-unshaded t-rc)
          (return-from mx-dx12-draw nil)))
      (when (= (mx-dx12-prepare-inputs gfx pg) 0)
        (mx-dx12-unshaded 4)
        (return-from mx-dx12-draw nil))
      (present:present-pass pg)
      (when (= (present:present-pipeline pg) 0)
        (mx-dx12-unshaded 3)
        (return-from mx-dx12-draw nil))
      (when (= (mx-dx12-data p) 0)
        (mx-dx12-unshaded 5)
        (return-from mx-dx12-draw nil))
      (let* ((indexed (if (= (gfx-ref pg draw kind) (gfx-code draw-kind indexed)) 1 0))
             (cnt (gfx-ref pg draw count))
             (first (gfx-ref pg draw first))
             (ok (present:present-draw pg
                                       cnt
                                       (max 1 (gfx-ref pg draw instances))
                                       first
                                       (gfx-ref pg draw first-instance)
                                       indexed
                                       cnt
                                       first
                                       (gfx-ref pg draw vertex-offset))))
        (declare (type (unsigned-byte 32) indexed cnt first ok))
        (if (= ok 0)
            (mx-dx12-unshaded 7)
            (setq *mx-dx12-drawn* (+ *mx-dx12-drawn* 1))))))
  nil)

;;; ---- engine and Horizon hooks --------------------------------------------------------------------------------

(defun mx-wrote (gva bytes)
  "guest GPU memory write notification (texture cache invalidation)"
  (declare (type (unsigned-byte 64) gva bytes))
  (present::texcache-wrote gva bytes)
  nil)

(defun mx-before-read (gva bytes)
  "hook before GPU reads guest memory at [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes) (ignorable gva bytes))
  nil)

(defun mx-flush-targets ()
  "flush pending DX12 presenter work"
  (let ((p present:*present*))
    (when (and p (/= (present:pr-open p) 0))
      (present:present-flush p)))
  nil)

(defun mx-event (ch kind)
  "handle Maxwell clear/draw/compute events from puller/draw.lisp on the DX12 presenter"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) kind))
  (let ((p present:*present*))
    (unless (or (null p) (= (present:pr-open p) 0))
      (cond ((= kind +mx-event-clear+) (mx-dx12-clear p ch))
            ((= kind +mx-event-draw+) (mx-dx12-draw p ch)))))
  nil)

(defun mx-show (gva width height)
  "present the DX12 color target at guest VA GVA (or show black when GVA = 0)"
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) width height) (ignorable width height))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0))
      (return-from mx-show 0))
    (if (= gva 0)
        (progn (present:present-show-black) 0)
        (let ((img (mx-dx12-target-at gva)))
          (declare (type (unsigned-byte 32) img))
          (if (/= img 0)
              (progn (present:present-frame-end p img) 1)
              (if (/= *mx-dx12-last-image* 0)
                  (progn (present:present-frame-end p *mx-dx12-last-image*) 1)
                  (progn (present:present-show-black) 0)))))))

(defun mx-show-cpu-pixel (fmt v)
  "decode guest framebuffer pixel V of NvColorFormat FMT into presenter ABGR"
  (declare (type (unsigned-byte 32) fmt v))
  (case fmt
    ((1 2) v)
    (3 (logior (ash (logand v #xFF) 16) (logand v #xFF00)
               (ash (logand v #xFF0000) -16) (logand v #xFF000000)))
    (4 (let ((b (logand v #x1F))
             (g (logand (ash v -5) #x3F))
             (r (logand (ash v -11) #x1F)))
         (declare (type (unsigned-byte 32) r g b))
         (logior #xFF000000 (logior (ash r 3) (ash r -2))
                 (ash (logior (ash g 2) (ash g -4)) 8)
                 (ash (logior (ash b 3) (ash b -2)) 16))))
    (otherwise 0)))

(defun mx-show-cpu-buffer (cpu-addr width height pitch layout block-height-log2 format
                           crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present a CPU-mapped guest framebuffer on DX12"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes)
           (ignorable transform))
  (let* ((bpp (if (= format 4) 2 4))
         (cl (min crop-l width)) (ct (min crop-t height))
         (cr (if (= crop-r 0) width (min crop-r width)))
         (cb (if (= crop-b 0) height (min crop-b height)))
         (cw (if (> cr cl) (- cr cl) 0))
         (ch (if (> cb ct) (- cb ct) 0))
         (wb (if (> pitch 0) (* pitch bpp) (* width bpp)))
         (span (if (= layout 3) (mx-bl-size wb height 1 block-height-log2 0) (* wb height))))
    (declare (type (unsigned-byte 32) bpp cl ct cr cb cw ch wb span))
    (when (or (= width 0) (= height 0) (= cw 0) (= ch 0) (> span cpu-bytes))
      (present:present-show-black)
      (return-from mx-show-cpu-buffer 0))
    (present:present-picture cw ch)
    (let ((pa (ldb (byte 39 0) cpu-addr)))
      (declare (type (unsigned-byte 64) pa))
      (dotimes (dy ch)
        (dotimes (dx cw)
          (let* ((sx (+ cl dx)) (sy (+ ct dy))
                 (off (if (= layout 3)
                          (mx-bl-offset (* sx bpp) sy 0 wb height block-height-log2 0)
                          (+ (* sy wb) (* sx bpp))))
                 (raw (if (< (+ off bpp) cpu-bytes)
                          (if (= bpp 2) (wmem-read 16 (+ pa off)) (wmem-read 32 (+ pa off)))
                          0)))
            (declare (type (unsigned-byte 32) sx sy off raw))
            (present:present-picture-put (+ (* dy cw) dx) (mx-show-cpu-pixel format raw))))))
    (present:present-show)
    1))

(defun mx-show-buffer (cpu-addr width height pitch layout block-height-log2 format
                       crop-l crop-t crop-r crop-b transform cpu-bytes)
  "present GPU render target or CPU guest framebuffer through DX12"
  (declare (type (unsigned-byte 64) cpu-addr)
           (type (unsigned-byte 32) width height pitch layout block-height-log2 format
                 crop-l crop-t crop-r crop-b transform cpu-bytes))
  (let ((p present:*present*))
    (when (or (null p) (= (present:pr-open p) 0))
      (return-from mx-show-buffer 0))
    (cond ((and (/= *mx-show-addr* 0) (= (mx-show *mx-show-addr* width height) 1)) 1)
          ((= cpu-addr 0) (present:present-show-black) 0)
          (t (mx-show-cpu-buffer cpu-addr width height pitch layout block-height-log2 format
                                 crop-l crop-t crop-r crop-b transform cpu-bytes)))))
