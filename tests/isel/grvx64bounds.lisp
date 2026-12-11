;;;; grvx64bounds.lisp - regression checks for grvx64 capacity limits (fixups, callouts).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun gxb-fail (msg)
  (host-write-string "FAIL: ")
  (host-write-string msg)
  (host-newline)
  (host-exit 1))

;; 1. Direct guard check on gx-jump / gx-land when *gx-nfix* is at +gx-fix-max+.
(setq *gx-mode* 1 *gx-pc* 0 *gx-why* 0 *gx-nfix* +gx-fix-max+)
(let ((k (gx-jump (gx-f isa.x86::jmp.rel32))))
  (declare (type u32 k))
  (unless (= k +grv-none+) (gxb-fail "gx-jump did not return +grv-none+ at +gx-fix-max+"))
  (unless (= *gx-why* 3) (gxb-fail "gx-jump did not refuse with reason 3"))
  (gx-land k))
(host-write-string "jump-land-limit ok")
(host-newline)

;; 2. End-to-end compile with >= +gx-fix-max+ fixups followed by a callout (the pattern hit by random flow shaders).
(grv-reset)
(let ((s (grv "state0")) (acc (grv "input" :imm 0)))
  (declare (type u32 s acc))
  ;; 1040 distinct constants loaded via gx-load each allocate one fixup in *gx-fix-to* (< 16 KiB code).
  (dotimes (i 1040)
    (setq acc (grv "xor" acc (grv "const" :imm (+ #x10000001 i)))))
  ;; Followed by a non-plain gamma (calls gx-jump / gx-land) and a callout (calls gx-jump + writes *gx-fix-to*).
  (let ((then (grv-region-open)) (else 0))
    (declare (type u32 then else))
    (grv-stage 0 (grv "clz" acc))
    (grv-region-close then 1)
    (setq else (grv-region-open))
    (grv-stage 0 (grv "popcnt" acc))
    (grv-region-close else 1)
    (let ((gv (grv-out (grv-gamma (grv "eq" acc (grv "const" :imm 0)) then else) 0 +grv-u32+)))
      (declare (type u32 gv))
      (grv-root (grv "output" s (grv "clz" gv) :imm 0)))))
(let ((entry (grvx64-compile)))
  (declare (type u32 entry))
  (unless (= entry +grv-none+) (gxb-fail "fixup-overflow graph unexpectedly compiled"))
  (unless (= *grvx64-why* 3) (gxb-fail "fixup-overflow graph did not refuse with reason 3"))
  (unless (= *gx-nfix* +gx-fix-max+) (gxb-fail "fixup-overflow graph did not saturate *gx-nfix*")))
(host-write-string "compile-fixup-limit ok")
(host-newline)

;; 3. End-to-end compile with > +gx-calls-max+ callouts (must not trap reading *gx-resume* in gx-walk).
(grv-reset)
(let ((s (grv "state0")) (cur (grv "input" :imm 0)))
  (declare (type u32 s cur))
  (dotimes (i 260)
    (declare (ignorable i))
    (setq cur (grv "clz" cur)))
  (grv-root (grv "output" s cur :imm 0)))
(let ((entry (grvx64-compile)))
  (declare (type u32 entry))
  (unless (= entry +grv-none+) (gxb-fail "callout-overflow graph unexpectedly compiled"))
  (unless (or (= *grvx64-why* 3) (= *grvx64-why* 6)) (gxb-fail "callout-overflow graph gave unexpected reason"))
  (unless (> *gx-ncall* +gx-calls-max+) (gxb-fail "callout-overflow graph did not exceed +gx-calls-max+")))
(host-write-string "compile-callout-limit ok")
(host-newline)
