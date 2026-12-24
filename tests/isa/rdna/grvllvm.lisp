;;;; grvllvm.lisp - emit grvrdna.lisp compiled kernels (grvk1/2/4/5 + all PS2 GS shaders) as hex byte lines for llvm-mc -mcpu=gfx1036 disassembly check.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun dump-rdna-bytes (tag ndw)
  (format t "# ~A (~D dwords)~%" tag ndw)
  (let ((pc 0))
    (loop while (< pc ndw)
          do (let* ((lo (aref isel::*rd-code* pc))
                    (hi (if (< (+ pc 1) ndw) (aref isel::*rd-code* (+ pc 1)) 0))
                    (total (max 1 (isa.rdna:rdna-insn-dwords lo hi))))
               (format t "BYTES|")
               (dotimes (j total)
                 (let ((w (aref isel::*rd-code* (+ pc j))))
                   (format t "~:[ ~;~]0x~2,'0x 0x~2,'0x 0x~2,'0x 0x~2,'0x"
                           (= j 0)
                           (ldb (byte 8 0) w) (ldb (byte 8 8) w)
                           (ldb (byte 8 16) w) (ldb (byte 8 24) w))))
               (terpri)
               (incf pc total)))))

(setq isel::*grv-group-log2* 5)
(dolist (spec `(("grvk1" ,#'grvk-build1) ("grvk2" ,#'grvk-build2) ("grvk4" ,#'grvk-build4) ("grvk5" ,#'grvk-build5)
                ("gs-xfer" ,#'gsvk:gsvk-xfer-shader)
                ("gs-clut" ,#'gsvk:gsvk-clut-shader)
                ("gs-picture" ,#'gsvk:gsvk-picture-shader)
                ("gs-copy" ,#'gsvk:gsvk-copy-shader)
                ("gs-batch" ,#'gsvk:gs-batch-shader)
                ("gs-batch-walk" ,#'gsvk:gs-batch-walk-shader)))
  (funcall (second spec))
  (let ((n (isel::grvrdna-compile)))
    (when (= n 0) (error "grvllvm: ~A refused (why ~D)" (first spec) isel::*grvrdna-why*))
    (dump-rdna-bytes (first spec) n)))
