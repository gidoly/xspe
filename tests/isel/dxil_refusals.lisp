;;;; dxil_refusals.lisp - regression tests for DX12 shader refusal fixes (why=5, why=11, why=15).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun dxr-check (label cond)
  (unless cond (error "isel_dxil_refusals: FAILED ~A" label)))

(defun dxr-dxbc-p (buf len)
  (and (>= len 32) (= (aref buf 0) 68) (= (aref buf 1) 88) (= (aref buf 2) 66) (= (aref buf 3) 67)))

(defun dxr-features (buf)
  "the container's feature word (part SFI0): #x0800 a typed UAV load of additional formats, #x0004 a UAV before the pixel stage"
  (let ((at (+ 8 (loop for k below 4 sum (ash (aref buf (+ 32 k)) (* 8 k))))))
    (loop for k below 4 sum (ash (aref buf (+ at k)) (* 8 k)))))

(defun dxr-psv0-word (buf word-idx)
  "return uint32 word WORD-IDX of PSVRuntimeInfo0 (part PSV0, chunk index 3)"
  (let* ((psv-off (loop for k below 4 sum (ash (aref buf (+ 44 k)) (* 8 k))))
         (at (+ psv-off 12 (* 4 word-idx))))
    (loop for k below 4 sum (ash (aref buf (+ at k)) (* 8 k)))))

;; 1. core:grv grvxl-tex-invalid-p allows gradient sampling (what=4) for DXIL (full-p=0)
(dxr-check "txd-2d-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 0 1 0 0) 0))
(dxr-check "txd-3d-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-3d) 0 0 1 0 0) 0))
(dxr-check "txd-cube-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-cube) 0 0 1 0 0) 0))
(dxr-check "txd-2d-array-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-array+ 1 0 0) 0))
(dxr-check "txd-shadow-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-shadow+ 1 0 0) 1))
(dxr-check "txd-project-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-project+ 1 0 0) 1))
(dxr-check "txd-3d-array-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-3d) 0 +shade-sample-array+ 1 0 0) 1))
(dxr-check "tex-cube-array-shadow-refused"
           (= (grvxl-tex-invalid-p 0 (gfx-code shade-dim dim-cube) 0
                                   (logior +shade-sample-array+ +shade-sample-shadow+) 1 0 0)
              1))

;; 2. isa.dxil capacity: >48 resources and 32x32 viewIdState (514 words > 256)
(let ((m (isa.dxil:make-dxil-module)))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-ps+)
  (dotimes (i 18) (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-cbv+ i i 0 65536))
  (dotimes (i 20) (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-srv+ i i isa.dxil:+dxil-shape-tex2d+ 0))
  (dotimes (i 20) (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-smp+ i i 0 0))
  (dotimes (i 2)  (isa.dxil:dxil-add-res m isa.dxil:+dxil-res-uav+ i i 12 0))
  (dxr-check "dxil-60-res-no-overflow" (and (= (isa.dxil:dxm-overflow m) 0) (= (isa.dxil::dxm-res-n m) 60)))
  (isa.dxil:dxil-set-viewid-arr m 128 128 512)
  (dxr-check "dxil-viewid-514" (= (isa.dxil::dxm-viewid-n m) 514)))

;; 3. grvdxil graphics lowering with >48 resources (16 cbanks + 18 textures/samplers = 52)
(progn
  (grv-reset)
  (let* ((s (grv "state0" :imm 0))
         (u (grv "input" :imm 4))
         (v (grv "input" :imm 5))
         (z (grv "const" :imm 0))
         (acc z))
    (dotimes (b 16)
      (setq acc (grv "fadd" acc (grv "cbank" z :imm b))))
    (dotimes (tunit 18)
      (grv-stage 0 u) (grv-stage 1 v) (grv-stage 2 z) (grv-stage 3 z)
      (let ((smp (grv-sample tunit 1 0 0 4)))
        (setq acc (grv "fadd" acc (grv-out smp 0 +grv-u32+)))))
    (setq s (grv "output" s acc :imm 0))
    (grv-root s)
    (let ((n (grvdxil-compile-ps)))
      (dxr-check "grvdxil-ps-52-res" (and (> n 0) (= *grvdxil-why* 0) (dxr-dxbc-p (isa.dxil:dxm-out *gd-m*) n))))))

;; 4. grvdxil VS with 24 inputs x 18 outputs (96 * 3 = 288 viewIdState words > old 256 limit)
(progn
  (grv-reset)
  (let ((s (grv "state0" :imm 0))
        (acc (grv "const" :imm 0)))
    (dotimes (i 24)
      (setq acc (grv "fadd" acc (grv "input" :imm (ash i 2)))))
    (dotimes (o 18)
      (setq s (grv "output" s acc :imm (ash o 2))))
    (grv-root s)
    (let ((n (grvdxil-compile-vs)))
      (dxr-check "grvdxil-vs-288-viewid" (and (> n 0) (= *grvdxil-why* 0) (dxr-dxbc-p (isa.dxil:dxm-out *gd-m*) n))))))

;; 4b. grvdxil theta with dead loop arg and live post-loop out (prevents gdwhy=5 gdk=40)
(progn
  (grv-reset)
  (let* ((s (grv "state0" :imm 0))
         (z (grv "const" :imm 0))
         (c1 (grv "const" :imm 1))
         (c4 (grv "const" :imm 4))
         (in0 (grv "input" :imm 0))
         (r (grv-theta-open 2)))
    (let* ((i (grv-arg r 0 +grv-u32+))
           (next-i (grv "add" i c1))
           (written (grv "add" in0 next-i))
           (cont (grv "ult" next-i c4)))
      (grv-stage 0 next-i)
      (grv-stage 1 written)
      (grv-stage 2 cont)
      (grv-region-close r 3)
      (grv-stage 0 z)
      (grv-stage 1 z)
      (let* ((th (grv-theta r 2))
             (o1 (grv-out th 1 +grv-u32+)))
        (setq s (grv "output" s o1 :imm 0))
        (grv-root s)
        (let ((n (grvdxil-compile-ps)))
          (dxr-check "grvdxil-theta-dead-arg-live-out"
                     (and (> n 0) (= *grvdxil-why* 0) (dxr-dxbc-p (isa.dxil:dxm-out *gd-m*) n))))))))

;; 4c. one UAV register is a buffer or an image: a program with both on it is refused, whichever comes first
(flet ((compiles (label image-first slot ok)
         (grv-reset)
         (let* ((s (grv "state0" :imm 0)) (z (grv "const" :imm 0)) (a 0) (b 0))
           (flet ((image () (setq a (grv-out (grv-node (grv-kind "image-load4") +grv-tuple+ (logior slot (ash 4 8)) s z z 3)
                                             3 +grv-u32+)))
                  (buffer () (setq b (grv "load" s z :imm 1))))
             (if image-first (progn (image) (buffer)) (progn (buffer) (image)))
             (grv-root (grv "store" s z (grv "add" a b) :imm 2))
             (let ((n (grvdxil-compile-ps)))
               (dxr-check label (if ok (and (> n 0) (= *grvdxil-why* 0)) (and (= n 0) (= *grvdxil-why* 3)))))))))
  (compiles "grvdxil-image-beside-buffer" t 0 t)
  (compiles "grvdxil-image-then-buffer" t 1 nil)
  (compiles "grvdxil-buffer-then-image" nil 1 nil))

;; 4d. a compute shader that loads the four components of an image names the feature too, in a container of its own
(flet ((features (image)
         (grv-reset)
         (let* ((s (grv "state0" :imm 0)) (z (grv "const" :imm 0)) (v z)
                (ld (if image (grv-node (grv-kind "image-load4") +grv-tuple+ (ash 4 8) s z z 3) 0)))
           (when image (dotimes (c 4) (setq v (grv "xor" v (grv-out ld c +grv-u32+)))))
           (grv-root (grv "store" s z v :imm 2))
           (let ((n (grvdxil-compile)))
             (dxr-check "grvdxil-cs-image" (and (> n 0) (= *grvdxil-why* 0)))
             (dxr-features (isa.dxil:dxm-out *gd-m*))))))
  (dxr-check "grvdxil-cs-image-feature" (= (features t) #x0800))
  (dxr-check "grvdxil-cs-no-image-feature" (= (features nil) 0)))

;; 5. SM53 -> DXIL translator: LDG.E (why=5), STG.E (why=5), and TXD (why=11)
(define-handle-tracker sm53-dxr-htrack :isa isa.nvsass::sm53
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :code-words 4096 :arrays ((isa.nvsass::*sm53-cb* 16384)))

(define-dxil-translator sm53dxr :isa isa.nvsass::sm53
  :hosts (:dxil-float-flush-any :dxil-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :track-handle sm53-dxr-htrack
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::fadd-r isa.nvsass::f2i-r
          isa.nvsass::ldg isa.nvsass::stg isa.nvsass::stl isa.nvsass::ldl isa.nvsass::suld isa.nvsass::tex isa.nvsass::txd isa.nvsass::ast
          isa.nvsass::s2r isa.nvsass::shr-i isa.nvsass::iadd3-r isa.nvsass::vmnmx isa.nvsass::tld4
          isa.nvsass::shfl isa.nvsass::fswzadd isa.nvsass::lds isa.nvsass::sts isa.nvsass::bar isa.nvsass::texs isa.nvsass::ipa isa.nvsass::f2f-r isa.nvsass::pixld))

(let ((x (make-sm53dxr-xl)))
  (labels ((sm53-load (insns)
             (let ((words (isa.nvsass::sm53-program
                           (mapcar (lambda (it)
                                     (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                                   insns))))
               (dotimes (i (length words) (length words)) (setf (aref (sm53dxr-code x) i) (aref words i)))))
           (run-sm53 (label stage insns expect-win)
             (let ((n (sm53-load insns)))
               (setf (sm53dxr-stage x) stage
                     (sm53dxr-unit-base x) 0
                     (sm53dxr-unit-count x) 16)
               (let ((nb (sm53dxr-translate x n 0 0)))
                 (dxr-check label
                            (and (> nb 0)
                                 (= (sm53dxr-why x) 0)
                                 (dxr-dxbc-p (sm53dxr-words x) nb)
                                 (= (sm53dxr-win-written x)
                                    (if (some (lambda (it) (and (consp it) (eq (car it) 'stg))) insns) 1 0))
                                 (if expect-win (= (sm53dxr-win-used x) 1) t)))))))
    (run-sm53 "sm53-dxil-vs-ldg64" (gfx-code shade-stage vertex)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-ldg64" (gfx-code shade-stage fragment)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-stg64" (gfx-code shade-stage fragment)
              '((stg :rd 4 :ra 12 :offset 0 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-vs-stg-e-u8" (gfx-code shade-stage vertex)
              '((stg :rd 4 :ra 12 :offset 3 :size 0 :e 1) (exit)) t)
    (let ((or-idx nil) (and-idx nil) (has-store nil))
      (dotimes (i core:*grv-n*)
        (when (core:grv-live-p i)
          (let ((k (aref core:*grv-kind* i)))
            (when (and (= k (core:grv-kind "atomic-or")) (not or-idx)) (setq or-idx i))
            (when (= k (core:grv-kind "atomic-and")) (setq and-idx i))
            (when (and (= k (core:grv-kind "store")) (= (core:grv-imm-of i) 1)) (setq has-store t)))))
      (dxr-check "sm53-dxil-vs-stg-e-u8-atomic" (and or-idx and-idx (< or-idx and-idx) (not has-store))))
    (run-sm53 "sm53-dxil-vs-stg-e-u16" (gfx-code shade-stage vertex)
              '((stg :rd 17 :ra 4 :offset 0 :size 2 :e 1) (exit)) t)
    (let ((or-idx nil) (and-idx nil) (has-store nil))
      (dotimes (i core:*grv-n*)
        (when (core:grv-live-p i)
          (let ((k (aref core:*grv-kind* i)))
            (when (and (= k (core:grv-kind "atomic-or")) (not or-idx)) (setq or-idx i))
            (when (= k (core:grv-kind "atomic-and")) (setq and-idx i))
            (when (and (= k (core:grv-kind "store")) (= (core:grv-imm-of i) 1)) (setq has-store t)))))
      (dxr-check "sm53-dxil-vs-stg-e-u16-atomic" (and or-idx and-idx (< or-idx and-idx) (not has-store))))
    ;; Verify atomic-or + atomic-and sub-word writes preserve all neighbor bytes under every interleaving
    (let* ((bytes '(#x11 #x22 #x33 #x44))
           (ops (loop for b from 0 below 4 for v in bytes
                      for sh = (* b 8) for m = (ash #xFF sh) for ins = (logand (ash v sh) m)
                      collect (cons (list :or ins) (list :and (logior ins (logxor m #xFFFFFFFF))))))
           (ok t))
      (labels ((check (word next)
                 (if (every (lambda (p) (eq p :done)) next)
                     (unless (= word #x44332211) (setq ok nil))
                     (dotimes (i 4)
                       (let ((st (nth i next)))
                         (cond ((eq st :done) nil)
                               ((consp (car st))
                                (let ((n2 (copy-list next)))
                                  (setf (nth i n2) (cdr st))
                                  (check (logior word (second (car st))) n2)))
                               (t (let ((n2 (copy-list next)))
                                    (setf (nth i n2) :done)
                                    (check (logand word (second st)) n2)))))))))
        (check #xFFFFFFFF ops)
        (check #x00000000 ops))
      (dxr-check "subword-atomic-neighbor-bytes-interleaving" ok))
    (run-sm53 "sm53-dxil-ps-stl64-ldl64" (gfx-code shade-stage fragment)
              '((stl :rd 4 :ra 255 :offset 8 :size 5) (ldl :rd 6 :ra 255 :offset 8 :size 5) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-stl-32-rz" (gfx-code shade-stage fragment)
              '((stl :rd 4 :ra 255 :offset 8 :size 4) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-ldl-u16" (gfx-code shade-stage fragment)
              '((ldl :rd 6 :ra 255 :offset 2 :size 2) (exit)) nil)
    ;; SULD: a storage image where the caller binds one on the slot, one read for the four components
    (flet ((refused (label insns why)
             (let ((n (sm53-load insns)))
               (dxr-check label (and (= (sm53dxr-translate x n 0 0) 0) (= (sm53dxr-why x) why)))))
           (reads ()
             (loop for i below core:*grv-n*
                   count (and (core:grv-live-p i) (= (aref core:*grv-kind* i) (core:grv-kind "image-load4"))))))
      (let ((fmt '((suld :rd 16 :ra 18 :mask 15 :dim 3 :bound 1 :raw 0 :offset 8) (mov32i :rd 0 :imm 0) (exit)))
            (raw '((suld :rd 16 :ra 18 :mask 4 :dim 3 :bound 1 :raw 1 :offset 8) (exit)))
            (both '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (suld :rd 16 :ra 18 :mask 15 :dim 3 :bound 1 :raw 0 :offset 8)
                    (stg :rd 16 :ra 12 :offset 0 :size 6 :e 1) (exit)))) ; all four components are read
        (refused "sm53-dxil-ps-suld-2d-no-image" fmt +gpuxl-why-texture+)
        (setf (sm53dxr-surf-formats x) 4)
        (run-sm53 "sm53-dxil-ps-suld-2d-fmt" (gfx-code shade-stage fragment) fmt nil)
        (run-sm53 "sm53-dxil-ps-suld-2d-stg" (gfx-code shade-stage fragment) both t)
        (dxr-check "sm53-dxil-ps-suld-2d-one-read" (= (reads) 1))
        (dxr-check "sm53-dxil-ps-suld-2d-feature" (= (dxr-features (sm53dxr-words x)) #x0800))
        (run-sm53 "sm53-dxil-vs-suld-2d-stg" (gfx-code shade-stage vertex) both t)
        (dxr-check "sm53-dxil-vs-suld-2d-feature" (= (dxr-features (sm53dxr-words x)) #x0804))
        (setf (sm53dxr-stage x) (gfx-code shade-stage fragment))
        (refused "sm53-dxil-ps-suld-2d-raw" raw +gpuxl-why-plan+)
        ;; the image on the register of the guest memory's buffer
        (setf (sm53dxr-unit-base x) 1 (sm53dxr-surf-formats x) #x40)
        (refused "sm53-dxil-ps-suld-2d-on-buffer" both +gpuxl-why-range+)
        (setf (sm53dxr-unit-base x) 0)
        (setf (sm53dxr-surf-formats x) 0)))
    (run-sm53 "sm53-dxil-ps-txd-2d" (gfx-code shade-stage fragment)
              '((txd :rd 4 :ra 0 :rb 2 :offset 1 :mask 15 :ttype 1 :array 0) (exit)) nil)
    (setf (aref (sm53dxr-code x) 0) #x5CB0038000071602
          (aref (sm53dxr-code x) 1) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (sm53dxr-unit-base x) 0
          (sm53dxr-unit-count x) 16)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-f2i-half-signed" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    ;; TEXS.F16 (fp32=0): half-float texture sample feeds :u32 texture tile into f2h
    (setf (aref (sm53dxr-code x) 0) #xD032008051270706
          (aref (sm53dxr-code x) 1) #xE30000000007000F)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-texs-f16" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    (setf (aref (sm53dxr-code x) 0) (logior (logand #xD032008051270706 (lognot (ash #xFF 28))) (ash 255 28))
          (aref (sm53dxr-code x) 1) #xE30000000007000F)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-texs-f16-rd2-rz" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    ;; STG.E.128 [R12], RZ (e=1, size=6, rd=255) and F2F.F16.F16.FLOOR.H1 (int-rnd=1, half=1)
    (setf (aref (sm53dxr-code x) 0) #xEEDE200000070CFF
          (aref (sm53dxr-code x) 1) #xE30000000007000F)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-stg-e-128-rz" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    (setf (aref (sm53dxr-code x) 0) #x5CA8068000070506
          (aref (sm53dxr-code x) 1) #xE30000000007000F)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-f2f-f16-floor-h1" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    ;; Verify unwritten SV_Position.w defaults to 1.0f (#x3F800000) on both DXIL and SPIR-V
    (let* ((words (isa.nvsass::sm53-program
                   '((isa.nvsass::mov32i :rd 0 :imm32 #x3F000000)
                     (isa.nvsass::ast :rd 0 :ra 255 :rc 255 :offset #x70 :size 0)
                     (isa.nvsass::ast :rd 0 :ra 255 :rc 255 :offset #x74 :size 0)
                     (isa.nvsass::ast :rd 0 :ra 255 :rc 255 :offset #x78 :size 0)
                     (isa.nvsass::exit))))
           (n (length words))
           (pos-w-is-one-p (lambda ()
                             (let ((ok nil))
                               (dotimes (i core:*grv-n* ok)
                                 (when (and (= (aref core:*grv-kind* i) (core:grv-kind "output"))
                                            (= (core:grv-imm-of i) 3))
                                   (let ((v (core:grv-arg-of i 1)))
                                     (when (and (= (aref core:*grv-kind* v) (core:grv-kind "const"))
                                                (= (core:grv-imm-of v) #x3F800000))
                                       (setq ok t)))))))))
      (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
      (setf (sm53dxr-stage x) (gfx-code shade-stage vertex)
            (aref (core:sif-out-kind (sm53dxr-iface x)) 0) (gfx-code shade-slot position))
      (dotimes (c 4) (setf (aref (sm53dxr-out-word x) c) (+ 1 (ash #x70 -2) c)))
      (let ((nb (sm53dxr-translate x n 0 0)))
        (dxr-check "sm53-dxil-vs-unwritten-pos-w-one"
                   (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb)
                        (funcall pos-w-is-one-p)))))
    ;; SHR-I with w=1, signed=1 (0x3829008000171313); code[0] is scheduler word
    (setf (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #x3829008000171313
          (aref (sm53dxr-code x) 2) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment))
    (let ((nb (sm53dxr-translate x 3 0 0)))
      (dxr-check "sm53-dxil-ps-shr-i-w-signed" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
    ;; Verify VMNMX (imm-sign b50) and TLD4 (aoffi=2 PTP)
    (setf (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (sm53dxr-unit-base x) 0
          (sm53dxr-unit-count x) 16)
    (dolist (spec '(("sm53-dxil-ps-vmnmx-imm-sign" #x3B34186061F71A26)
                    ("sm53-dxil-ps-tld4-aoffi2-ptp" #xC8B800E7A0470204)
                    ("sm53-dxil-ps-stl-rz-1" #xEF5400000007FF1B)
                    ("sm53-dxil-ps-stl-rz-2" #xEF5400000007FF10)))
      (destructuring-bind (label word) spec
        (setf (aref (sm53dxr-code x) 0) 0
              (aref (sm53dxr-code x) 1) word
              (aref (sm53dxr-code x) 2) #xE30000000007000F)
        (let ((nb (sm53dxr-translate x 3 0 0)))
          (dxr-check label (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))))
    ;; Non-DCE'd SM53 cube-array TEX (#xC1BA0087F0970400, writes R0..R3) -> DXIL TextureCubeArray SRV + non-undef c3
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage fragment))
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot color) 0)
    (dotimes (c 4) (setf (aref (sm53dxr-out-reg x) c) (+ c 1)))
    (setf (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #xC1BA0087F0970400
          (aref (sm53dxr-code x) 2) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (sm53dxr-unit-base x) 0
          (sm53dxr-unit-count x) 16)
    (let* ((nb (sm53dxr-translate x 3 0 0))
           (m *gd-m*)
           (has-cube-arr-srv nil)
           (has-non-undef-c3 nil)
           (undef-f32 (isa.dxil::dxil-const-undef m isa.dxil:+ty-f32+)))
      (dotimes (r (isa.dxil::dxm-res-n m))
        (when (and (= (aref (isa.dxil::dxm-res-kind m) r) isa.dxil:+dxil-res-srv+)
                   (= (aref (isa.dxil::dxm-res-shape m) r) isa.dxil:+dxil-shape-texcubearray+))
          (setq has-cube-arr-srv t)))
      (dotimes (i (isa.dxil::dxm-ins-n m))
        (when (and (= (aref (isa.dxil::dxm-ins-kind m) i) isa.dxil::+ins-call+)
                   (member (aref (isa.dxil::dxm-ins-op m) i)
                           (list isa.dxil::+dfn-sample+ isa.dxil::+dfn-sample-bias+ isa.dxil::+dfn-sample-level+)))
          (let ((c3 (aref (isa.dxil::dxm-ins-args m) (+ (* i isa.dxil::+dxil-arg-stride+) 6))))
            (when (/= c3 undef-f32)
              (setq has-non-undef-c3 t)))))
      (dxr-check "sm53-dxil-ps-tex-cube-array"
                 (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb)
                      has-cube-arr-srv has-non-undef-c3)))
    ;; Negative test: mixing TEX CUBE (array=0) and TEX CUBE_ARRAY (array=1) on unit 0 must refuse (why=11)
    (let* ((wmix (isa.nvsass::sm53-program
                  '((isa.nvsass::tex :rd 0 :ra 4 :rb 0 :offset 1 :mask 15 :ttype 3 :array 1)
                    (isa.nvsass::tex :rd 0 :ra 4 :rb 0 :offset 1 :mask 15 :ttype 3 :array 0)
                    (isa.nvsass::exit))))
           (nmix (length wmix)))
      (dotimes (i nmix) (setf (aref (sm53dxr-code x) i) (aref wmix i)))
      (let ((nb-mix (sm53dxr-translate x nmix 0 0)))
        (dxr-check "sm53-dxil-ps-tex-cube-array-conflict"
                   (and (= nb-mix 0) (= (sm53dxr-why x) +gpuxl-why-texture+)))))
    (setf (aref (sm53dxr-out-reg x) 1) 0
          (aref (sm53dxr-out-reg x) 2) 0
          (aref (sm53dxr-out-reg x) 3) 0)
    ;; S2R R2, SR_Y_DIRECTION (#x12) with origin-bottom 0 and 1; route R2 (1-based 3) to color output 0
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage fragment))
    (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot y-direction) 0 0)
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot color) 0)
    (setf (aref (sm53dxr-in-map x) (ash #x3f8 -2)) 1
          (aref (sm53dxr-out-reg x) 0) 3
          (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #xF0C8000001270002
          (aref (sm53dxr-code x) 2) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (sm53dxr-origin-bottom x) 0)
    (let* ((nb0 (sm53dxr-translate x 3 0 0))
           (b0 (subseq (sm53dxr-words x) 0 nb0)))
      (dxr-check "sm53-dxil-ps-s2r-ydir-top" (and (> nb0 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p b0 nb0)))
      (setf (sm53dxr-origin-bottom x) 1)
      (let* ((nb1 (sm53dxr-translate x 3 0 0))
             (b1 (subseq (sm53dxr-words x) 0 nb1)))
        (dxr-check "sm53-dxil-ps-s2r-ydir-bottom" (and (> nb1 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p b1 nb1)))
        (dxr-check "sm53-dxil-ps-s2r-ydir-differs" (not (equalp b0 b1)))))
    ;; S2R R2, SR_WSCALEFACTOR_XY (#x1e) and S2R R3, SR_WSCALEFACTOR_Z (#x1f) in vertex stage -> 1.0f (#x3f800000)
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage vertex))
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot position) 0)
    (setf (aref (sm53dxr-out-reg x) 0) 0)
    (dotimes (c 4) (setf (aref (sm53dxr-out-word x) c) (+ 1 (ash #x70 -2) c)))
    (setf (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #xF0C8000001E70002
          (aref (sm53dxr-code x) 2) #xF0C8000001F70003
          (aref (sm53dxr-code x) 3) (isa.nvsass::sm53-assemble 'isa.nvsass::ast :rd 2 :ra 255 :rc 255 :offset #x70 :size 0)
          (aref (sm53dxr-code x) 4) (isa.nvsass::sm53-assemble 'isa.nvsass::ast :rd 3 :ra 255 :rc 255 :offset #x74 :size 0)
          (aref (sm53dxr-code x) 5) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage vertex))
    (let ((nb-ws (sm53dxr-translate x 6 0 0)))
      (dxr-check "sm53-dxil-vs-s2r-wscale"
                 (and (> nb-ws 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb-ws))))
    ;; IPA.OFFSET R7, a[0x7c], R4 (sample=2, 0xE0238207CFF7FF07) -> reads AIN in fragment stage
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage fragment))
    (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot frag-coord) 0 0)
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot color) 0)
    (setf (aref (sm53dxr-in-map x) (ash #x7c -2)) 4
          (aref (sm53dxr-out-reg x) 0) 8
          (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #xE0238207CFF7FF07
          (aref (sm53dxr-code x) 2) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment))
    (let ((nb-ipa (sm53dxr-translate x 3 0 0)))
      (dxr-check "sm53-dxil-ps-ipa-offset"
                 (and (> nb-ipa 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb-ipa))))
    ;; PIXLD.MY_INDEX R2, RZ (mode=5, 0xEFE8E0028007FF02) -> sample-id in fragment stage (dx.op.sampleIndex.i32)
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage fragment))
    (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot sample-id) 0 0)
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot color) 0)
    (setf (aref (sm53dxr-in-map x) (ash #x3f4 -2)) 1
          (aref (sm53dxr-out-reg x) 0) 3
          (aref (sm53dxr-code x) 0) 0
          (aref (sm53dxr-code x) 1) #xEFE8E0028007FF02
          (aref (sm53dxr-code x) 2) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment))
    (let ((nb-sid (sm53dxr-translate x 3 0 0)))
      (dxr-check "sm53-dxil-ps-pixld-sample-id"
                 (and (> nb-sid 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb-sid)
                      (= (logand (ash (dxr-psv0-word (sm53dxr-words x) 0) -8) #xFF) 1))))
    ;; sample-id refused outside fragment stage
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage vertex))
    (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot sample-id) 0 0)
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot position) 0)
    (setf (sm53dxr-stage x) (gfx-code shade-stage vertex))
    (let ((nb-sid-vs (sm53dxr-translate x 3 0 0)))
      (dxr-check "sm53-dxil-vs-pixld-sample-id-refused"
                 (and (= nb-sid-vs 0) (= (sm53dxr-why x) +gpuxl-why-plan+))))))

;; 6. grvdxil y-direction implicit fragment input (no ISG1 slot, origin-bottom=0 -> +1.0f, 1 -> -1.0f)
(let ((f (make-shade-iface))
      (outs nil))
  (shade-iface-reset f (gfx-code shade-stage fragment))
  (shade-iface-input f 0 (gfx-code shade-slot y-direction) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot color) 0)
  (dolist (ob '(0 1))
    (grv-reset)
    (let* ((s (grv "state0" :imm 0))
           (yd (grv "input" :imm 0)))
      (setq s (grv "output" s yd :imm 0))
      (grv-root s)
      (let ((n (grvdxil-compile-iface isa.dxil:+dxil-stage-ps+ f 0 0 0 0 65536 0 ob)))
        (dxr-check (if (= ob 0) "grvdxil-ydir-top" "grvdxil-ydir-bottom")
                   (and (> n 0) (= *grvdxil-why* 0) (dxr-dxbc-p (isa.dxil:dxm-out *gd-m*) n)))
        (push (subseq (isa.dxil:dxm-out *gd-m*) 0 n) outs))))
  (dxr-check "grvdxil-ydir-differs" (not (equalp (first outs) (second outs))))
  ;; the module is the one that the constant itself gives: +1.0 for the upper-left origin, -1.0 for the lower-left one
  (dolist (c (list (cons (second outs) #x3F800000) (cons (first outs) #xBF800000)))
    (grv-reset)
    (let ((s (grv "state0" :imm 0)))
      (setq s (grv "output" s (grv "const" :imm (cdr c)) :imm 0))
      (grv-root s)
      (let ((n (grvdxil-compile-iface isa.dxil:+dxil-stage-ps+ f 0 0 0 0 65536 0 0)))
        (dxr-check "grvdxil-ydir-value" (equalp (car c) (subseq (isa.dxil:dxm-out *gd-m*) 0 n)))))))

;; 7. isa.dxil instruction & byte-buffer caps (131072 insns, 1 MiB buf) + distinct overflow codes
(let ((m (isa.dxil:make-dxil-module)))
  (dxr-check "dxil-max-ins-131k" (>= isa.dxil::+dxil-max-ins+ 131072))
  (dxr-check "dxil-buf-cap-1m" (>= isa.dxil::+dxil-buf-cap+ 1048576))
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-cs+)
  (let* ((c (isa.dxil:dxil-const-i32 m 1)) (acc c))
    (dotimes (i 66000)
      (setq acc (isa.dxil:dxil-emit-binop m 0 isa.dxil:+ty-i32+ acc c)))
    (isa.dxil:dxil-emit-ret-void m)
    (let ((nb (isa.dxil:dxil-finish m)))
      (dxr-check "dxil-66k-ins-finish-ok"
                 (and (> nb 262144) (= (isa.dxil:dxm-overflow m) 0)
                      (dxr-dxbc-p (isa.dxil:dxm-out m) nb)))))
  ;; Table overflow reports code 2 (distinct from byte-buffer overflow code 1)
  (isa.dxil:dxil-init-stage m isa.dxil:+dxil-stage-cs+)
  (dotimes (i (+ isa.dxil::+dxil-max-cst+ 2))
    (isa.dxil:dxil-const-i32 m i))
  (dxr-check "dxil-table-overflow-code-2" (= (isa.dxil:dxm-overflow m) 2)))

;; 8. grvdxil depth-negative-one VS SV_Position.z = 0.5 * (z + w) exact IR & constant guard
(let ((f (make-shade-iface)) (b-dneg0 nil) (b-dneg1 nil))
  (shade-iface-reset f (gfx-code shade-stage vertex))
  (shade-iface-input f 0 (gfx-code shade-slot varying) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot position) 0)
  (flet ((compile-vs (dneg1 emit-w)
           (grv-reset)
           (let* ((s (grv "state0" :imm 0))
                  (x (grv "input" :imm 0)) (y (grv "input" :imm 1))
                  (z (grv "input" :imm 2)) (w (grv "input" :imm 3)))
             (setq s (grv "output" s x :imm 0)
                   s (grv "output" s y :imm 1)
                   s (grv "output" s z :imm 2))
             (when emit-w (setq s (grv "output" s w :imm 3)))
             (grv-root s)
             (let ((n (grvdxil-compile-iface isa.dxil:+dxil-stage-vs+ f 0 0 0 0 65536 0 0 dneg1)))
               (dxr-check "grvdxil-dneg1-valid" (and (> n 0) (= *grvdxil-why* 0) (dxr-dxbc-p (isa.dxil:dxm-out *gd-m*) n)))
               (subseq (isa.dxil:dxm-out *gd-m*) 0 n))))
         (check-tail-half-z-plus-w (want-const-w)
           (let* ((m *gd-m*) (n (isa.dxil::dxm-ins-n m))
                  (i-store (if want-const-w (- n 3) (- n 2)))
                  (i-mul (- i-store 1)) (i-add (- i-store 2))
                  (op-fadd (gd-inst-code "fadd")) (op-fmul (gd-inst-code "fmul"))
                  (st-val (aref (isa.dxil::dxm-ins-args m) (+ (* i-store isa.dxil::+dxil-arg-stride+) 4)))
                  (mul-a  (aref (isa.dxil::dxm-ins-args m) (+ (* i-mul   isa.dxil::+dxil-arg-stride+) 0)))
                  (mul-b  (aref (isa.dxil::dxm-ins-args m) (+ (* i-mul   isa.dxil::+dxil-arg-stride+) 1)))
                  (add-b  (aref (isa.dxil::dxm-ins-args m) (+ (* i-add   isa.dxil::+dxil-arg-stride+) 1))))
             (dxr-check "grvdxil-dneg1-tail-fadd" (= (aref (isa.dxil::dxm-ins-op m) i-add) op-fadd))
             (dxr-check "grvdxil-dneg1-tail-fmul" (= (aref (isa.dxil::dxm-ins-op m) i-mul) op-fmul))
             (dxr-check "grvdxil-dneg1-chain"
                        (and (= mul-a (logior isa.dxil::+vref-ins-bit+ i-add))
                             (= st-val (logior isa.dxil::+vref-ins-bit+ i-mul))))
             (dxr-check "grvdxil-dneg1-half-const"
                        (and (= (logand mul-b isa.dxil::+vref-ins-bit+) 0)
                             (= (aref (isa.dxil::dxm-cst-val m) mul-b) #x3F000000)))
             (when want-const-w
               (dxr-check "grvdxil-dneg1-default-w-one"
                          (and (= (logand add-b isa.dxil::+vref-ins-bit+) 0)
                               (= (aref (isa.dxil::dxm-cst-val m) add-b) #x3F800000)))))))
    (setq b-dneg0 (compile-vs 0 t)
          b-dneg1 (compile-vs 1 t))
    (dxr-check "grvdxil-dneg1-differs-from-0" (not (equalp b-dneg1 b-dneg0)))
    (check-tail-half-z-plus-w nil)
    (compile-vs 1 nil)
    (check-tail-half-z-plus-w t)))

;; 9. SM 6.0 quad/wave ops: SHFL.BFLY 1/2 0x1C03 + FSWZADD + SFI0 WaveOps (#x4000)
(let ((x (make-sm53dxr-xl)))
  (labels ((sfi0-flags (buf n)
             (let ((chunks (logior (aref buf 28) (ash (aref buf 29) 8)
                                   (ash (aref buf 30) 16) (ash (aref buf 31) 24))))
               (dotimes (i chunks 0)
                 (let* ((p (+ 32 (* i 4)))
                        (off (logior (aref buf p) (ash (aref buf (+ p 1)) 8)
                                     (ash (aref buf (+ p 2)) 16) (ash (aref buf (+ p 3)) 24))))
                   (when (and (<= (+ off 16) n)
                              (= (aref buf off) 83) (= (aref buf (+ off 1)) 70)
                              (= (aref buf (+ off 2)) 73) (= (aref buf (+ off 3)) 48))
                     (return (logior (aref buf (+ off 8)) (ash (aref buf (+ off 9)) 8)
                                     (ash (aref buf (+ off 10)) 16) (ash (aref buf (+ off 11)) 24)))))))))
    (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage fragment))
    (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot varying) 0 0)
    (shade-iface-output (sm53dxr-iface x) 0 (gfx-code shade-slot color) 0)
    (setf (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (aref (sm53dxr-in-map x) (ash #x80 -2)) 1
          (aref (sm53dxr-out-reg x) 0) 22)
    (dolist (spec '(("sm53-dxil-ps-shfl-bfly1" #xEF17700CF0170815)
                    ("sm53-dxil-ps-shfl-bfly2" #xEF17700CF0270815)
                    ("sm53-dxil-ps-fswzadd-99" #x50F8000990871515)))
      (destructuring-bind (label word) spec
        (setf (aref (sm53dxr-code x) 0) 0
              (aref (sm53dxr-code x) 1) word
              (aref (sm53dxr-code x) 2) #xE30000000007000F)
        (let* ((nb (sm53dxr-translate x 3 0 0))
               (buf (sm53dxr-words x)))
          (dxr-check label (and (> nb 0) (= (sm53dxr-why x) 0)
                                (dxr-dxbc-p buf nb)
                                (/= (logand (sfi0-flags buf nb) #x4000) 0))))))))

;; 10. grvdxil refuses quad-bcast and quad-swap outside pixel/compute stages (reason 2)
(let ((f (make-shade-iface)))
  (shade-iface-reset f (gfx-code shade-stage vertex))
  (shade-iface-input f 0 (gfx-code shade-slot varying) 0 0)
  (shade-iface-output f 0 (gfx-code shade-slot position) 0)
  (grv-reset)
  (let* ((s (grv "state0" :imm 0))
         (v (grv "input" :imm 0))
         (q (grv "quad-bcast" v :imm 0)))
    (setq s (grv "output" s q :imm 0))
    (grv-root s)
    (let ((n (grvdxil-compile-iface isa.dxil:+dxil-stage-vs+ f 0 0 0 0 65536 0 0)))
      (dxr-check "grvdxil-vs-quad-bcast-refused" (and (= n 0) (= *grvdxil-why* 2)))))
  (grv-reset)
  (let* ((s (grv "state0" :imm 0))
         (v (grv "input" :imm 0))
         (q (grv "quad-swap" v :imm 0)))
    (setq s (grv "output" s q :imm 0))
    (grv-root s)
    (let ((n (grvdxil-compile-iface isa.dxil:+dxil-stage-vs+ f 0 0 0 0 65536 0 0)))
      (dxr-check "grvdxil-vs-quad-swap-refused" (and (= n 0) (= *grvdxil-why* 2))))))

;; 11. SM53 compute shader: S2R (tid.x, ctaid.x) + STS + BAR.SYNC 0 + LDS + STG.E -> DXIL cs_6_0 with LDS
(let ((x (make-sm53dxr-xl)))
  (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage compute))
  (dotimes (i 256) (setf (aref (sm53dxr-in-map x) i) 0 (aref (sm53dxr-in-scale x) i) 0))
  (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot local-id) 0 0)
  (shade-iface-input (sm53dxr-iface x) 1 (gfx-code shade-slot group-id) 0 0)
  (setf (aref (sm53dxr-in-map x) #x21) 1 (aref (sm53dxr-in-map x) #x25) 5
        (sm53dxr-cs-x x) 8 (sm53dxr-cs-y x) 4 (sm53dxr-cs-z x) 1 (sm53dxr-cs-lds x) 64
        (sm53dxr-stage x) (gfx-code shade-stage compute))
  (let* ((words (isa.nvsass::sm53-program
                 '((isa.nvsass::s2r :rd 0 :sr #x21) (isa.nvsass::s2r :rd 1 :sr #x25)
                   (isa.nvsass::sts :rd 0 :ra 255 :offset 0 :size 4)
                   (isa.nvsass::bar :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                   (isa.nvsass::lds :rd 2 :ra 255 :offset 0 :size 4)
                   (isa.nvsass::stg :rd 2 :ra 12 :offset 0 :size 4 :e 1)
                   (isa.nvsass::exit))))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
    (let ((nb (sm53dxr-translate x n 0 0)))
      (dxr-check "sm53-dxil-cs-s2r-lds-bar-stg"
                 (and (> nb 0) (= (sm53dxr-why x) 0) (= (sm53dxr-win-written x) 1)
                      (dxr-dxbc-p (sm53dxr-words x) nb)))))
  ;; A conditional rendezvous must not become an unconditional barrier.
  (dolist (op '((isa.nvsass::bar :pred 0 :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                (isa.nvsass::sts :rd 0 :ra 255 :offset 1 :size 0)
                (isa.nvsass::sts :rd 0 :ra 255 :offset 2 :size 2)))
    (let* ((words (isa.nvsass::sm53-program (list op '(isa.nvsass::exit))))
           (n (length words)))
      (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
      (dxr-check (format nil "sm53-dxil-cs-refuse ~S" op)
                 (and (= (sm53dxr-translate x n 0 0) 0) (/= (sm53dxr-why x) 0)))))
  ;; 12. SM53 compute shader: S2R + STS + BAR.SYNC 0 + LDS + SHFL.BFLY + STG.E -> DXIL cs_6_0
  (shade-iface-reset (sm53dxr-iface x) (gfx-code shade-stage compute))
  (dotimes (i 256) (setf (aref (sm53dxr-in-map x) i) 0 (aref (sm53dxr-in-scale x) i) 0))
  (shade-iface-input (sm53dxr-iface x) 0 (gfx-code shade-slot local-id) 0 0)
  (shade-iface-input (sm53dxr-iface x) 1 (gfx-code shade-slot group-id) 0 0)
  (setf (aref (sm53dxr-in-map x) #x21) 1 (aref (sm53dxr-in-map x) #x25) 5
        (sm53dxr-cs-x x) 8 (sm53dxr-cs-y x) 4 (sm53dxr-cs-z x) 1 (sm53dxr-cs-lds x) 64
        (sm53dxr-stage x) (gfx-code shade-stage compute))
  (let* ((words (isa.nvsass::sm53-program
                 '((isa.nvsass::s2r :rd 0 :sr #x21) (isa.nvsass::s2r :rd 1 :sr #x25)
                   (isa.nvsass::sts :rd 0 :ra 255 :offset 0 :size 4)
                   (isa.nvsass::bar :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                   (isa.nvsass::lds :rd 2 :ra 255 :offset 0 :size 4)
                   (isa.nvsass::shfl :rd 3 :ra 2 :rb 1 :b28 1 :b29 1 :f30w2 3 :f34w13 #x1F :f48w3 0)
                   (isa.nvsass::stg :rd 3 :ra 12 :offset 0 :size 4 :e 1)
                   (isa.nvsass::exit))))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
    (let ((nb (sm53dxr-translate x n 0 0)))
      (dxr-check "sm53-dxil-cs-s2r-lds-bar-shfl-stg"
                 (and (> nb 0) (= (sm53dxr-why x) 0) (= (sm53dxr-win-written x) 1)
                      (dxr-dxbc-p (sm53dxr-words x) nb)))))
  ;; 13. Synthetic compute shader: reg-index SHFL.BFLY + SHR.W (signed+wrap) + IADD3 (neg-a+neg-c) + BAR.SYNC 0
  (let* ((words (isa.nvsass::sm53-program
                 '((isa.nvsass::shfl :rd 7 :ra 2 :rb 4 :b28 0 :b29 1 :f30w2 3 :f34w13 #x1F :f48w3 7)
                   (isa.nvsass::shr-i :rd 5 :ra 5 :imm 1 :signed 1 :w 1)
                   (isa.nvsass::iadd3-r :rd 0 :ra 5 :rb 2 :rc 0 :neg-a 1 :neg-c 1)
                   (isa.nvsass::bar :mode #x80 :ra 255 :bar-imm 0 :count 255 :count-imm 0)
                   (isa.nvsass::exit))))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
    (setf (sm53dxr-stage x) (gfx-code shade-stage compute))
    (let ((nb (sm53dxr-translate x n 0 0)))
      (dxr-check "sm53-dxil-cs-shfl-shr-iadd3-bar"
                 (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb)))))
  ;; Predicated SHFL must be refused cleanly with +gpuxl-why-guard+
  (let* ((words (isa.nvsass::sm53-program
                 '((isa.nvsass::shfl :pred 0 :rd 3 :ra 2 :rb 1 :b28 1 :b29 1 :f30w2 3 :f34w13 #x1F :f48w3 0)
                   (isa.nvsass::exit))))
         (n (length words)))
    (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
    (dxr-check "sm53-dxil-cs-pred-shfl-refused"
               (and (= (sm53dxr-translate x n 0 0) 0) (= (sm53dxr-why x) +gpuxl-why-guard+)))))

;; 14. Symmetric DXIL BRX jump-table resolution (IMNMX, LOP.AND, ISETP+BRA, plus negative guards)
(declaim (type (simple-array (unsigned-byte 32) (64)) *dxbrx-cb*))
(defparameter *dxbrx-cb* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defun dxbrx-const-word (stage bank word-off)
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) bank word-off) (ignore stage))
  (if (and (= bank 1) (< word-off 64)) (aref *dxbrx-cb* word-off) #xFFFFFFFFFFFFFFFF))

(define-dxil-translator sm53dxbrx :isa isa.nvsass::sm53
  :hosts (:dxil-float-flush-any :dxil-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 18))
  :const-read isel::dxbrx-const-word
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::mov-r isa.nvsass::iadd-r
          isa.nvsass::imnmx-i isa.nvsass::lop-i isa.nvsass::shl-i isa.nvsass::isetp-i
          isa.nvsass::ldc isa.nvsass::ssy isa.nvsass::sync isa.nvsass::bra isa.nvsass::brx))

(let ((x (make-sm53dxbrx-xl)))
  (flet ((run-dxbrx (label items fill-cb expect-ok)
           (dotimes (k 64) (setf (aref *dxbrx-cb* k) 0))
           (multiple-value-bind (words labels) (isa.nvsass:sm53-program items)
             (funcall fill-cb labels)
             (let ((n (length words)))
               (dotimes (i n) (setf (aref (sm53dxbrx-code x) i) (aref words i)))
               (setf (sm53dxbrx-stage x) (gfx-code shade-stage compute))
               (let ((nb (sm53dxbrx-translate x n 0 0)))
                 (dxr-check label
                            (if expect-ok
                                (and (> nb 0) (= (sm53dxbrx-why x) 0) (dxr-dxbc-p (sm53dxbrx-words x) nb))
                                (and (= nb 0) (= (sm53dxbrx-why x) +gpuxl-why-brx+)))))))))
    (run-dxbrx "sm53-dxil-brx-imnmx"
               '(:base
                 (imnmx-i :rd 12 :ra 0 :imm 1 :signed 0 :pred-s 7 :pred-s-not 0)
                 (shl-i :rd 12 :ra 12 :imm 2)
                 (ldc :rd 12 :ra 12 :bank 1 :offset #x40 :size 4 :dyn 0)
                 (brx :ra 12 :target (:to :base))
                 :c0 (mov32i :rd 1 :imm32 10) (bra :target (:to :done))
                 :c1 (mov32i :rd 1 :imm32 20)
                 :done (exit))
               (lambda (labels)
                 (let ((base (cdr (assoc :base labels))))
                   (setf (aref *dxbrx-cb* 16) (- (cdr (assoc :c0 labels)) base)
                         (aref *dxbrx-cb* 17) (- (cdr (assoc :c1 labels)) base))))
               t)
    (run-dxbrx "sm53-dxil-brx-lop-and"
               '(:base
                 (lop-i :rd 4 :ra 0 :imm 1 :op 0 :pred-d 7)
                 (shl-i :rd 4 :ra 4 :imm 2)
                 (ldc :rd 5 :ra 4 :bank 1 :offset #x40 :size 4 :dyn 0)
                 (brx :ra 5 :target (:to :base))
                 :c0 (mov32i :rd 1 :imm32 11) (bra :target (:to :done))
                 :c1 (mov32i :rd 1 :imm32 22)
                 :done (exit))
               (lambda (labels)
                 (let ((base (cdr (assoc :base labels))))
                   (setf (aref *dxbrx-cb* 16) (- (cdr (assoc :c0 labels)) base)
                         (aref *dxbrx-cb* 17) (- (cdr (assoc :c1 labels)) base))))
               t)
    (run-dxbrx "sm53-dxil-brx-isetp-gt"
               '(:base
                 (isetp-i :pred-d 0 :pred-dn 7 :ra 0 :imm 2 :cmp 4 :signed 0 :bop 0 :x 0 :pred-s 7 :pred-s-not 0)
                 (bra :pred 0 :pred-not 0 :target (:to :done))
                 (shl-i :rd 12 :ra 0 :imm 2)
                 (ldc :rd 12 :ra 12 :bank 1 :offset #xC0 :size 4 :dyn 0)
                 (brx :ra 12 :target (:to :base))
                 :c0 (mov32i :rd 1 :imm32 10) (bra :target (:to :done))
                 :c1 (mov32i :rd 1 :imm32 20) (bra :target (:to :done))
                 :c2 (mov32i :rd 1 :imm32 30)
                 :done (exit))
               (lambda (labels)
                 (let ((base (cdr (assoc :base labels))))
                   (setf (aref *dxbrx-cb* 48) (- (cdr (assoc :c0 labels)) base)
                         (aref *dxbrx-cb* 49) (- (cdr (assoc :c1 labels)) base)
                         (aref *dxbrx-cb* 50) (- (cdr (assoc :c2 labels)) base))))
               t)
    (run-dxbrx "sm53-dxil-brx-isetp-signed-refused"
               '(:base
                 (isetp-i :pred-d 0 :pred-dn 7 :ra 0 :imm 2 :cmp 4 :signed 1 :bop 0 :x 0 :pred-s 7 :pred-s-not 0)
                 (bra :pred 0 :pred-not 0 :target (:to :done))
                 (shl-i :rd 12 :ra 0 :imm 2)
                 (ldc :rd 12 :ra 12 :bank 1 :offset #xC0 :size 4 :dyn 0)
                 (brx :ra 12 :target (:to :base))
                 :c0 (mov32i :rd 1 :imm32 10)
                 :done (exit))
               (lambda (labels)
                 (let ((base (cdr (assoc :base labels))))
                   (setf (aref *dxbrx-cb* 48) (- (cdr (assoc :c0 labels)) base))))
               nil)))

(format t "isel_dxil_refusals: ok~%")
