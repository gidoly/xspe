;;;; sm53texb.lisp - SM53 TEX.B with dc/aoffi/array lowering through core:grv -> SPIR-V and DXIL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(define-handle-tracker sm53-texb-htrack :isa isa.nvsass::sm53
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard
  :skip isa.nvsass::sm53-sched-p :arrays ((isa.nvsass::*sm53-cb* 16384)))

(define-spv-translator sm53texbspv :isa isa.nvsass::sm53 :hosts (:spv-float-any)
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :track-handle sm53-texb-htrack
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :set 1 :storage 2 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov-c isa.nvsass::mov-r isa.nvsass::ast
          isa.nvsass::tex isa.nvsass::tex-b))

(define-grv-translator sm53texbdx :isa isa.nvsass::sm53 :hosts (:dxil-float-flush-any :dxil-float-any)
  :backend :dxil :uniform-range 65536
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :combine isa.nvsass::*sm53-modifier-sets*
  :io (:in isa.nvsass::ain :out isa.nvsass::aout :handles isa.nvsass::th :sv isa.nvsass::sv)
  :track-handle sm53-texb-htrack
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384 :banks 18))
  :names (isa.nvsass::exit isa.nvsass::mov-c isa.nvsass::mov-r isa.nvsass::ast
          isa.nvsass::tex isa.nvsass::tex-b))

(let ((xs (make-sm53texbspv-xl))
      (xd (make-sm53texbdx-xl))
      (ok-count 0))
  (labels ((setup-spv-iface (stage)
           (let ((f (sm53texbspv-iface xs)))
             (core:shade-iface-reset f stage)
             (dotimes (i 128) (setf (aref (sm53texbspv-out-word xs) i) 0 (aref (sm53texbspv-out-reg xs) i) 0))
             (setf (sm53texbspv-stage xs) stage (sm53texbspv-unit-count xs) 16)
             (if (= stage (gfx-code shade-stage vertex))
                 (progn
                   (setf (aref (core:sif-out-kind f) 0) (gfx-code shade-slot position))
                   (dotimes (c 4) (setf (aref (sm53texbspv-out-word xs) c) (+ 1 (ash #x70 -2) c))))
                 (setf (aref (core:sif-out-kind f) 0) (gfx-code shade-slot color)
                       (aref (sm53texbspv-out-reg xs) 0) 1))))
         (setup-dx-iface (stage)
           (let ((f (sm53texbdx-iface xd)))
             (core:shade-iface-reset f stage)
             (dotimes (i 128) (setf (aref (sm53texbdx-out-word xd) i) 0 (aref (sm53texbdx-out-reg xd) i) 0))
             (setf (sm53texbdx-stage xd) stage (sm53texbdx-unit-count xd) 16)
             (if (= stage (gfx-code shade-stage vertex))
                 (progn
                   (setf (aref (core:sif-out-kind f) 0) (gfx-code shade-slot position))
                   (dotimes (c 4) (setf (aref (sm53texbdx-out-word xd) c) (+ 1 (ash #x70 -2) c))))
                 (setf (aref (core:sif-out-kind f) 0) (gfx-code shade-slot color)
                       (aref (sm53texbdx-out-reg xd) 0) 1))))
         (check-case (name stage words)
           (let ((n (length words)))
             (setup-spv-iface stage)
             (dotimes (i n) (setf (aref (sm53texbspv-code xs) i) (aref words i)))
             (let ((nw (sm53texbspv-translate xs n 0 0)))
               (unless (and (> nw 0) (= (sm53texbspv-why xs) 0)
                            (= (aref (sm53texbspv-words xs) 0) #x07230203)
                            (= (sm53texbspv-tex-used xs) 1))
                 (error "sm53texb SPV FAIL ~A: nw=~D why=~D tex=~X"
                        name nw (sm53texbspv-why xs) (sm53texbspv-tex-used xs))))
             (setup-dx-iface stage)
             (dotimes (i n) (setf (aref (sm53texbdx-code xd) i) (aref words i)))
             (let ((nb (sm53texbdx-translate xd n 0 0)))
               (unless (and (> nb 4) (= (sm53texbdx-why xd) 0)
                            (= (aref (sm53texbdx-words xd) 0) (char-code #\D))
                            (= (aref (sm53texbdx-words xd) 1) (char-code #\X))
                            (= (aref (sm53texbdx-words xd) 2) (char-code #\B))
                            (= (aref (sm53texbdx-words xd) 3) (char-code #\C))
                            (= (sm53texbdx-tex-used xd) 1))
                 (error "sm53texb DXIL FAIL ~A: nb=~D why=~D tex=~X"
                        name nb (sm53texbdx-why xd) (sm53texbdx-tex-used xd))))
             (incf ok-count)
             (format t "~A: spv=ok dxil=ok~%" name))))
    ;; 1. Exact opcode word 0xDEBE0010B1070811 (tex-b dc=1 aoffi=1 array=1 ttype=1 lod=0 mask=1 rb=16 ra=8 rd=17)
    ;;    in both vertex stage (stage 0 -> explicit LOD 0.0) and fragment stage (stage 1 -> implicit LOD)
    (let* ((vs-tpl (isa.nvsass:sm53-program
                    '((mov-c :rd 16 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                      (ast :rd 17 :ra 255 :rc 255 :offset #x70 :size 0)
                      (exit))))
           (vs-raw (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0)))
      (setf (aref vs-raw 0) (aref vs-tpl 0) (aref vs-raw 1) (aref vs-tpl 1)
            (aref vs-raw 2) #xDEBE0010B1070811 (aref vs-raw 3) (aref vs-tpl 2)
            (aref vs-raw 4) 0 (aref vs-raw 5) (aref vs-tpl 3))
      (check-case "raw-0xDEBE0010B1070811-vs" (gfx-code shade-stage vertex) vs-raw))
    (let* ((fs-tpl (isa.nvsass:sm53-program
                    '((mov-c :rd 16 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                      (mov-r :rd 0 :rb 17)
                      (exit))))
           (fs-raw (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0)))
      (setf (aref fs-raw 0) (aref fs-tpl 0) (aref fs-raw 1) (aref fs-tpl 1)
            (aref fs-raw 2) #xDEBE0010B1070811 (aref fs-raw 3) (aref fs-tpl 2)
            (aref fs-raw 4) 0 (aref fs-raw 5) (aref fs-tpl 3))
      (check-case "raw-0xDEBE0010B1070811-fs" (gfx-code shade-stage fragment) fs-raw))
    ;; 2. Back-to-back 0xDEBE0010B1070811 (handle in r16 preserved across rd=17 mask=1)
    (let* ((fs-tpl (isa.nvsass:sm53-program
                    '((mov-c :rd 16 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                      (mov-r :rd 0 :rb 17)
                      (exit))))
           (fs-pair (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)))
      (setf (aref fs-pair 0) (aref fs-tpl 0) (aref fs-pair 1) (aref fs-tpl 1)
            (aref fs-pair 2) #xDEBE0010B1070811 (aref fs-pair 3) #xDEBE0010B1070811
            (aref fs-pair 4) 0 (aref fs-pair 5) (aref fs-tpl 2)
            (aref fs-pair 6) (aref fs-tpl 3) (aref fs-pair 7) 0)
      (check-case "raw-0xDEBE0010B1070811-pair-fs" (gfx-code shade-stage fragment) fs-pair))
    ;; 3. Systematic dc / aoffi / array / lod combinations on 2D and 1D-array
    (dolist (spec '(("texb-2d-dc"               1 0 1 0 0)
                    ("texb-2d-array"            1 1 0 0 0)
                    ("texb-2d-aoffi"            1 0 0 1 0)
                    ("texb-2d-dc-array"         1 1 1 0 0)
                    ("texb-2d-dc-aoffi"         1 0 1 1 0)
                    ("texb-2d-aoffi-array"      1 1 0 1 0)
                    ("texb-2d-dc-aoffi-arr-l0"  1 1 1 1 0)
                    ("texb-2d-dc-aoffi-arr-l1"  1 1 1 1 1)
                    ("texb-2d-dc-aoffi-arr-l2"  1 1 1 1 2)
                    ("texb-2d-dc-aoffi-arr-l3"  1 1 1 1 3)
                    ("texb-1d-dc-aoffi-arr-l0"  0 1 1 1 0)))
      (destructuring-bind (label tt ar dc ao ld) spec
        (let ((words (isa.nvsass:sm53-program
                      `((mov-c :rd 16 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
                        (tex-b :rd 17 :ra 8 :rb 16 :ttype ,tt :array ,ar :dc ,dc :aoffi ,ao :lod ,ld :mask 1)
                        (mov-r :rd 0 :rb 17)
                        (exit)))))
          (check-case label (gfx-code shade-stage fragment) words))))
    (format t "isel_sm53texb: all ~D cases passed~%" ok-count)))
