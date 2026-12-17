;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM89 assembler and scheduling control-code bitfields (bits 105-125).
(in-package :isa.nvsass)

(let ((fails 0) (checks 0))
  (labels ((chk (label got want)
             (incf checks)
             (unless (eql got want)
               (incf fails)
               (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    ;; Assemble with scheduling control-code fields
    (let ((w (sm89-assemble 'iadd3-rr :rd 3 :ra 1 :rb 2 :rc 255
                            :stall 6 :yield 1 :wr-bar 2 :rd-bar 7 :wait-mask #x05 :reuse #x3)))
      (chk "ctrl-stall" (sm89-ctrl-stall w) 6)
      (chk "ctrl-yield" (sm89-ctrl-yield w) 1)
      (chk "ctrl-wr-bar" (sm89-ctrl-wr-bar w) 2)
      (chk "ctrl-rd-bar" (sm89-ctrl-rd-bar w) 7)
      (chk "ctrl-wait-mask" (sm89-ctrl-wait-mask w) #x05)
      (chk "ctrl-reuse" (sm89-ctrl-reuse w) #x3)
      (chk "decode-iadd3" (insn-name (nth (sm89-decode w) (isa-insn-list 'sm89))) 'iadd3-rr))

    ;; Uniform ALU bit 91 set
    (let ((uw (sm89-assemble 'uiadd3-rr :rd 1 :ra 2 :rb 3 :rc 63)))
      (chk "ualu-bit91" (bit-at uw 91) 1))

    ;; Program layout and label addresses
    (multiple-value-bind (words labels)
        (sm89-program '((umov-ir :rd 1 :imm 5) loop (uiadd3-ri :rd 1 :ra 1 :imm 1 :rb 63)) :code #x200)
      (chk "prog-len" (length words) 2)
      (chk "prog-label" (cdr (assoc 'loop labels)) #x210)))
  (format t "sm89_asm: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
