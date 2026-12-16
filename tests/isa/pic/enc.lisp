;;;; enc.lisp - Encoding/decoding round-trip checks across all 46 Microchip PIC instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(let ((ok 0) (shadowed 0) (seed 13))
  (flet ((rnd (bits)
           (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648))
           (ldb (byte bits 0) (ash seed -3))))
    (pic-want "insn-count" (length (isa-insn-list 'pic)) 46)
    (dolist (i (isa-insn-list 'pic))
      (dotimes (k 20)
        (let* ((plist (loop for (f pos w) in (insn-fields i)
                            append (list (intern (symbol-name f) :keyword) (rnd w))))
               (word (apply #'isa-encode 'pic (insn-name i) plist))
               (j (find (pic-decode word) (isa-insn-list 'pic) :key #'insn-index)))
          (cond ((and (eq j i) (equal (isa-fields-of 'pic (insn-name i) word) plist))
                 (incf ok))
                ((and j (= (logand word (insn-mask j)) (insn-match j))
                      (> (logcount (insn-mask j)) (logcount (insn-mask i))))
                 (incf shadowed))
                (t
                 (incf *pic-fails*)
                 (format t "ROUNDTRIP FAIL ~(~A~) ~S -> ~4,'0X~%"
                         (insn-name i) plist word))))))
    (pic-want "roundtrip-shadowed" shadowed 0)
    (pic-want "roundtrip-ok" ok (* 46 20)))
  (pic-finish "pic_enc"))
