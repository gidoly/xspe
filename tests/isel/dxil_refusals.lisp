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
  :names (isa.nvsass::exit isa.nvsass::mov32i isa.nvsass::fadd-r
          isa.nvsass::ldg isa.nvsass::stg isa.nvsass::ldl isa.nvsass::stl
          isa.nvsass::red isa.nvsass::vote isa.nvsass::txd isa.nvsass::texs))

(let ((x (make-sm53dxr-xl)) (fails 0))
  (flet ((run-sm53 (label stage insns expect-win)
           (let* ((words (isa.nvsass::sm53-program
                          (mapcar (lambda (it)
                                    (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                                  insns)))
                  (n (length words)))
             (dotimes (i n) (setf (aref (sm53dxr-code x) i) (aref words i)))
             (setf (sm53dxr-stage x) stage
                   (sm53dxr-unit-base x) 0
                   (sm53dxr-unit-count x) 28)
             (let ((nb (sm53dxr-translate x n 0 0)))
               (unless (and (> nb 0) (= (sm53dxr-why x) 0) (dxr-dxbc-p (sm53dxr-words x) nb)
                            (if expect-win (= (sm53dxr-win-used x) 1) t))
                 (format t "FAIL ~A: nb=~D why=~D win=~D fail-pc=~D~%" label nb (sm53dxr-why x) (sm53dxr-win-used x) (sm53dxr-fail-pc x))
                 (incf fails))))))
    (run-sm53 "sm53-dxil-vs-ldg64" (gfx-code shade-stage vertex)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-ldg64" (gfx-code shade-stage fragment)
              '((ldg :rd 4 :ra 12 :offset 16 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-stg64" (gfx-code shade-stage fragment)
              '((stg :rd 4 :ra 12 :offset 0 :size 4 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-stg-e-64" (gfx-code shade-stage fragment)
              '((stg :rd 28 :ra 30 :offset 320 :size 5 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-vs-stg-e-128" (gfx-code shade-stage vertex)
              '((stg :rd 4 :ra 0 :offset 0 :size 6 :e 1) (exit)) t)
    (run-sm53 "sm53-dxil-ps-stl-ldl-64" (gfx-code shade-stage fragment)
              '((stl :rd 12 :ra 15 :offset 0 :size 5)
                (ldl :rd 16 :ra 15 :offset 0 :size 5) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-red-max-u32" (gfx-code shade-stage fragment)
              '((red :rd 6 :ra 8 :offset 0 :e 1 :f23w3 2 :f20w3 0) (exit)) t)
    (run-sm53 "sm53-dxil-ps-red-min-u32" (gfx-code shade-stage fragment)
              '((red :rd 6 :ra 8 :offset 0 :e 1 :f23w3 1 :f20w3 0) (exit)) t)
    (run-sm53 "sm53-dxil-ps-vote-all" (gfx-code shade-stage fragment)
              '((vote :rd 14 :f48w2 0 :f45w3 7 :b42 0 :f39w3 7) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-vote-any" (gfx-code shade-stage fragment)
              '((vote :rd 2 :f48w2 1 :f45w3 1 :b42 1 :f39w3 0) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-txd-2d" (gfx-code shade-stage fragment)
              '((txd :rd 4 :ra 0 :rb 2 :offset 1 :mask 15 :ttype 1 :array 0) (exit)) nil)
    (run-sm53 "sm53-dxil-ps-20-texs" (gfx-code shade-stage fragment)
              (append (loop for u from 0 below 20
                            collect `(texs :rd 4 :rd2 255 :ra 0 :rb 2 :offset ,(+ 1 u) :fp32 1 :ttype 1 :swz 0))
                      '((exit)))
              nil)
    (dxr-check "all-sm53" (= fails 0))))

(format t "isel_dxil_refusals: ok~%")
