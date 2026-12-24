;;;; aotehx.lisp - the unwind tables of the x86-64 stubs: the frame stub's call and a thunk (aoteh.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Their frames are the x86-64 recompiler's (emitx86.lisp): only its translator has this file.

(in-package :rec)

(defun aot-eh-stubs (at)
  "the FDE of the frame stub's call (.text's AT the stubs' start): above it the pc pushed, the enter stub's room
   and the host's callee-saved registers"
  (declare (type u32 at))
  (let* ((cfa (+ 8 (rec-stack-pad) 32 (* 8 *rec-npush*) 8))
         (fde (eh-fde-begin (+ at *rec-aot-stub-frame*) (- *rec-aot-stub-frame-end* *rec-aot-stub-frame*) 0)))
    (declare (type u32 cfa fde))
    (eh-cfa-rsp cfa)
    (eh-ra-saved)
    (dotimes (i *rec-npush*)
      (let* ((r (aref *rec-push* i))
             ;; the DWARF number of x86 register R [X86PSABI]
             (d (cond ((= r 1) 2) ((= r 2) 1) ((= r 5) 6) ((= r 6) 4) ((= r 7) 5) (t r))))
        (declare (type u8 r d))
        (eh-byte (logior #x80 d))
        ;; pushed i-th, below the return address: CFA - 16 - 8i
        (eh-uleb (+ 2 i))))
    (eh-close fde))
  nil)

(defun aot-eh-thunk (at len)
  "the FDE of the thunk of LEN bytes at .text's AT"
  (declare (type u32 at len))
  (let ((fde (eh-fde-begin at len 0)))
    (declare (type u32 fde))
    (eh-ra-saved)
    (eh-advance 0 *rec-aot-thunk-sub*)
    (eh-byte #x0E) (eh-uleb 128)                ; DW_CFA_def_cfa_offset
    (eh-advance *rec-aot-thunk-sub* *rec-aot-thunk-add*)
    (eh-byte #x0E) (eh-uleb 8)
    (eh-close fde))
  nil)
