;;;; dxil_refusals.lisp - regression tests for DX12 shader refusal fixes (why=5, why=11, why=15).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun dxr-check (label cond)
  (unless cond (error "isel_dxil_refusals: FAILED ~A" label)))

(defun dxr-dxbc-p (buf len)
  (and (>= len 32) (= (aref buf 0) 68) (= (aref buf 1) 88) (= (aref buf 2) 66) (= (aref buf 3) 67)))

;; 1. core:grv grvxl-tex-invalid-p allows gradient sampling (what=4) for DXIL (full-p=0)
(dxr-check "txd-2d-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 0 1 0 0) 0))
(dxr-check "txd-3d-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-3d) 0 0 1 0 0) 0))
(dxr-check "txd-cube-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-cube) 0 0 1 0 0) 0))
(dxr-check "txd-2d-array-dxil" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-array+ 1 0 0) 0))
(dxr-check "txd-shadow-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-shadow+ 1 0 0) 1))
(dxr-check "txd-project-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-2d) 0 +shade-sample-project+ 1 0 0) 1))
(dxr-check "txd-3d-array-refused" (= (grvxl-tex-invalid-p 4 (gfx-code shade-dim dim-3d) 0 +shade-sample-array+ 1 0 0) 1))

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

;; 5. SM53 -> DXIL translator: LDG.E (why=5), STG.E (why=5), and TXD (why=11)
(define-handle-tracker sm53-dxr-htrack :isa isa.nvsass::sm53
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :code-words 4096 :arrays ((isa.nvsass::*sm53-cb* 16384)))

(define-dxil-translator sm53dxr :isa isa.nvsass::sm53
  :hosts (:dxil-float-flush-any :dxil-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
  :track-handle sm53-dxr-htrack
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::fadd-r isa.nvsass::f2i-r
          isa.nvsass::ldg isa.nvsass::stg isa.nvsass::txd isa.nvsass::ast
          isa.nvsass::shfl-bfly-q1 isa.nvsass::shfl-bfly-q2))

(let ((x (make-sm53dxr-xl)))
  (flet ((run-sm53 (label stage insns expect-win)
           (let* ((words (isa.nvsass::sm53-program
                          (mapcar (lambda (it)
                                    (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                                  insns)))
                  (n (length words)))
             (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
             (setf (sm53dxr-stage x) stage
                   (sm53dxr-unit-base x) 0
                   (sm53dxr-unit-count x) 16)
             (let ((nb (sm53dxr-translate x n 0 0)))
               (dxr-check label
                          (and (> nb 0)
                               (= (sm53dxr-why x) 0)
                               (dxr-dxbc-p (sm53dxr-words x) nb)
                               (if expect-win (= (sm53dxr-win-used x) 1) t)))))))
    (run-sm53 "sm53-dxil-vs-ldg64" (gfx-code shade-stage vertex)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-ldg64" (gfx-code shade-stage fragment)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-stg64" (gfx-code shade-stage fragment)
              '((stg :rd 4 :ra 12 :offset 0 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-txd-2d" (gfx-code shade-stage fragment)
              '((txd :rd 4 :ra 0 :rb 2 :offset 1 :mask 15 :ttype 1 :array 0) (exit)) nil)
    (setf (aref (sm53dxr-code x) 0) #x5CB0038000071602
          (aref (sm53dxr-code x) 1) #xE30000000007000F
          (sm53dxr-stage x) (gfx-code shade-stage fragment)
          (sm53dxr-unit-base x) 0
          (sm53dxr-unit-count x) 16)
    (let ((nb (sm53dxr-translate x 2 0 0)))
      (dxr-check "sm53-dxil-ps-f2i-half-signed" (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb))))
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
    ;; Verify SM53 SHFL.BFLY 1/2, 0x1C03 lowers via core:grv ddx/ddy + FragCoord.xy parity to valid DXIL
    (flet ((has-grv-kind-p (kind)
             (dotimes (i core:*grv-n* nil)
               (when (= (aref core:*grv-kind* i) kind) (return t)))))
      (dotimes (c 4) (setf (aref (sm53dxr-out-word x) c) 0 (aref (sm53dxr-out-reg x) c) 0))
      (setf (sm53dxr-stage x) (gfx-code shade-stage fragment)
            (aref (core:sif-in-kind (sm53dxr-iface x)) 0) (gfx-code shade-slot frag-coord)
            (aref (core:sif-out-kind (sm53dxr-iface x)) 0) (gfx-code shade-slot color)
            (aref (sm53dxr-in-map x) (ash #x70 -2)) 1
            (aref (sm53dxr-in-map x) (ash #x74 -2)) 2)
      (dolist (spec `(("sm53-dxil-ps-shfl-bfly-1" #xEF17700CF0170815 22 ,(core:grv-kind "ddx"))
                      ("sm53-dxil-ps-shfl-bfly-2" #xEF17700CF0270805 6 ,(core:grv-kind "ddy"))))
        (destructuring-bind (label word oreg kind) spec
          (setf (aref (sm53dxr-code x) 0) 0
                (aref (sm53dxr-code x) 1) word
                (aref (sm53dxr-code x) 2) #xE30000000007000F
                (aref (sm53dxr-out-reg x) 0) oreg)
          (let* ((nb (sm53dxr-translate x 3 0 0))
                 (has-k (has-grv-kind-p kind)))
            (dxr-check label (and (> nb 0) (= (sm53dxr-why x) 0)
                                  (dxr-dxbc-p (sm53dxr-words x) nb)
                                  has-k))))))))

(format t "isel_dxil_refusals: ok~%")
