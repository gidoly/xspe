;;;; sm53ldg.lisp - SM53 LDG/STG global-memory and TMML/TMML.B LOD-query tiling, SAT proof, and SPIR-V translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that SM53 LDG/STG (32-bit and 64-bit .E) and TMML/TMML.B prove against :grv-gpu-spv
;;;; via SAT and translate via DEFINE-SPV-TRANSLATOR with WIN-USED=1 when global memory is used.

(in-package :isel)

;; 1. SAT proof of SM53 LDG, STG, TMML, and TXD variants onto :grv-gpu-spv
(let* ((isa 'isa.nvsass::sm53)
       (host (isel-host :grv-gpu-spv))
       (tilings (guest-search isa host
                              :names '(isa.nvsass::ldg isa.nvsass::stg isa.nvsass::tmml isa.nvsass::tmml-b
                                       isa.nvsass::txd isa.nvsass::txd-b)
                              :combine isa.nvsass::*sm53-modifier-sets*))
       (rows (prove-guest-tilings isa host tilings)))
  (dolist (row rows)
    (format t "prove ~A: ~A~%" (first row) (car (second row)))))

(define-handle-tracker sm53-ldg-htrack :isa isa.nvsass::sm53
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard
  :skip isa.nvsass::sm53-sched-p :arrays ((isa.nvsass::*sm53-cb* 16384)))

(define-spv-translator sm53ldg :isa isa.nvsass::sm53 :hosts (:spv-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th)
  :track-handle sm53-ldg-htrack
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::bra
          isa.nvsass::mov32i isa.nvsass::mov-r isa.nvsass::mov-c isa.nvsass::s2r
          isa.nvsass::fadd-r isa.nvsass::ffma-r
          isa.nvsass::tex isa.nvsass::tex-b
          isa.nvsass::ldg isa.nvsass::stg isa.nvsass::tmml isa.nvsass::tmml-b
          isa.nvsass::txd isa.nvsass::txd-b
          isa.nvsass::hadd2-r isa.nvsass::hmul2-r isa.nvsass::hfma2-r
          isa.nvsass::vadd isa.nvsass::vmnmx isa.nvsass::vmad
          isa.nvsass::vshl isa.nvsass::vshr))

(let ((x (make-sm53ldg-xl)))
  (flet ((run-case (name items &optional (stage 0) (harness 1))
           (multiple-value-bind (words labels) (isa.nvsass:sm53-program items)
             (declare (ignore labels))
             (let ((n (length words)))
               (dotimes (i n) (setf (aref (sm53ldg-code x) i) (aref words i)))
               (setf (sm53ldg-stage x) stage)
               (let ((m (sm53ldg-translate x n 0 harness)))
                 (format t "~A: ok=~D why=~D win=~D words>0=~D~%"
                         name (if (and (= (sm53ldg-why x) 0) (> m 0)) 1 0)
                         (sm53ldg-why x) (sm53ldg-win-used x) (if (> m 0) 1 0)))))))
    (run-case "ldg-e-32"
              '((ldg :rd 13 :ra 12 :offset 12 :size 4 :e 1)
                (exit)))
    (run-case "ldg-e-64"
              '((ldg :rd 14 :ra 12 :offset 16 :size 5 :e 1)
                (exit)))
    (run-case "ldg-e-128"
              '((ldg :rd 4 :ra 12 :offset -16 :size 6 :e 1)
                (exit)))
    (run-case "ldg-e-u8"
              '((ldg :rd 5 :ra 12 :offset 3 :size 0 :e 1)
                (exit)))
    (run-case "ldg-e-s8"
              '((ldg :rd 5 :ra 12 :offset 3 :size 1 :e 1)
                (exit)))
    (run-case "ldg-e-u16"
              '((ldg :rd 5 :ra 12 :offset 2 :size 2 :e 1)
                (exit)))
    (run-case "ldg-e-s16"
              '((ldg :rd 5 :ra 12 :offset 2 :size 3 :e 1)
                (exit)))
    (run-case "ldg-32"
              '((ldg :rd 6 :ra 12 :offset 8 :size 4 :e 0)
                (exit)))
    (run-case "ldg-ra-rz"
              '((ldg :rd 7 :ra 255 :offset 16 :size 4 :e 0)
                (exit)))
    (run-case "ldg-rd-rz"
              '((ldg :rd 255 :ra 12 :offset 0 :size 4 :e 1)
                (exit)))
    (run-case "no-ldg"
              '((mov32i :rd 1 :imm32 42)
                (exit)))
    (run-case "stg-e-32"
              '((stg :rd 4 :ra 12 :offset 0 :size 4 :e 1)
                (exit)))
    (run-case "stg-32"
              '((stg :rd 4 :ra 12 :offset 8 :size 4 :e 0)
                (exit)))
    (run-case "stg-frag-e-32"
              '((stg :rd 4 :ra 12 :offset 0 :size 4 :e 1)
                (exit))
              1 0)
    (run-case "tmml-2d"
              '((tmml :rd 4 :ra 0 :rb 0 :offset 1 :mask 3 :ttype 1 :array 0)
                (exit))
              1 0)
    (run-case "txd-2d"
              '((txd :rd 4 :ra 0 :rb 2 :offset 1 :mask 15 :ttype 1 :array 0)
                (exit))
              1 0)
    (run-case "hadd2-r"
              '((hadd2-r :rd 4 :ra 1 :rb 2)
                (exit))
              1 0)
    (run-case "hmul2-r"
              '((hmul2-r :rd 4 :ra 1 :rb 2)
                (exit))
              1 0)
    (run-case "hfma2-r"
              '((hfma2-r :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "vadd"
              '((vadd :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "vmnmx"
              '((vmnmx :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "vmad"
              '((vmad :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "vshl"
              '((vshl :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "vshr"
              '((vshr :rd 4 :ra 1 :rb 2 :rc 3)
                (exit))
              1 0)
    (run-case "s2r-srz"
              '((s2r :rd 4 :sr #xff)
                (exit))
              1 0)
    (run-case "ffma-negbc-ftz"
              '((ffma-r :rd 4 :ra 1 :rb 2 :rc 3 :neg-b 1 :neg-c 1 :ftz 1)
                (exit))
              1 0)
    (run-case "fadd-absab-sat"
              '((fadd-r :rd 4 :ra 1 :rb 2 :abs-a 1 :abs-b 1 :sat 1)
                (exit))
              1 0)
    (run-case "vs-tex-bias"
              '((tex :rd 4 :ra 0 :rb 2 :offset 1 :mask 15 :ttype 1 :lod 2)
                (exit))
              0 0)
    (run-case "loop-tex-b"
              '((mov-c :rd 8 :cbuf-bank 0 :cbuf-offset 4 :mask 15)
                :loop
                (tex-b :rd 4 :ra 0 :rb 8 :mask 15 :ttype 1 :lod 1)
                (bra :pred 0 :target (:to :loop))
                (exit))
              1 0)))
