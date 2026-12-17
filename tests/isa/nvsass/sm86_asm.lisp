;; SPDX-License-Identifier: GPL-3.0-or-later
;; The SM86 assembler (src/isa/nvsass/sm86-asm.lisp): single words against the places of NAK's SM70 encoder
;; ([NAK] sm70_encode.rs: set_opcode puts the opcode at 0-8, encode_alu the form at 9-11, set_pred the guard at
;; 12-15, set_dst Rd at 16, a at 24, b at 32 (a register, an immediate of 32 bits, a uniform register with bit 91)
;; or 64, c at 64 or 32; set_pred_dst PT where nothing is written, set_pred_src !PT for a carry in; encode_ualu_base
;; bit 91), a program's layout and labels, each word listed back by the disassembler, and a field that the encoding
;; does not have
(in-package :isa.nvsass)

(defvar *fails* 0)

(defun want-word (what got expected)
  (format t "~32A ~32,'0X~:[  WRONG, want ~32,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

;; the places, each a term: (at value bit)
(defun at (v bit) (ash v bit))
(defconstant +pt-guard+ (ash 7 12))
;; IADD3's predicates when nothing is written and no carry is read: p and q PT (81, 84), the carries in !PT (77
;; and 87 with 80 and 90)
(defparameter *iadd3-preds* (logior (at 7 77) (at 1 80) (at 7 81) (at 7 84) (at 7 87) (at 1 90)))

(want-word "iadd3 r1, r2, r3, r4"
           (sm86-assemble 'iadd3-rr :rd 1 :ra 2 :rb 3 :rc 4)
           (logior #x010 (at 1 9) +pt-guard+ (at 1 16) (at 2 24) (at 3 32) (at 4 64) *iadd3-preds*))
(want-word "@!P2 iadd3 r1, -r2, r3, ~r4"
           (sm86-assemble 'iadd3-rr :rd 1 :ra 2 :rb 3 :rc 4 :a-neg 1 :c-neg 1 :pred 2 :pred-not 1)
           (logior #x010 (at 1 9) (at 2 12) (at 1 15) (at 1 16) (at 2 24) (at 3 32) (at 4 64) (at 1 72) (at 1 75)
                   *iadd3-preds*))
(want-word "iadd3 r1, r2, c[3][0x10], r4"
           (sm86-assemble 'iadd3-cr :rd 1 :ra 2 :cbuf-bank 3 :cbuf-offset #x10 :rc 4)
           (logior #x010 (at 5 9) +pt-guard+ (at 1 16) (at 2 24) (at #x10 38) (at 3 54) (at 4 64) *iadd3-preds*))
(want-word "iadd3 r1, r2, ur5, r4 (bit 91)"
           (sm86-assemble 'iadd3-ur :rd 1 :ra 2 :ub 5 :rc 4)
           (logior #x010 (at 6 9) +pt-guard+ (at 1 16) (at 2 24) (at 5 32) (at 4 64) *iadd3-preds* (at 1 91)))
(want-word "uiadd3 ur1, ur2, ur63, 0x10"
           (sm86-assemble 'uiadd3-ri :rd 1 :ra 2 :rb 63 :imm #x10)
           (logior #x090 (at 2 9) +pt-guard+ (at 1 16) (at 2 24) (at #x10 32) (at 63 64) *iadd3-preds* (at 1 91)))
(want-word "mov r5, 0x1234 (lanes 0xF)"
           (sm86-assemble 'mov-ir :rd 5 :imm #x1234)
           (logior #x002 (at 4 9) +pt-guard+ (at 5 16) (at #x1234 32) (at #xF 72)))
;; UMOV: set_opcode(0xc82), then its form (4 an immediate) at 9-11 over the opcode's
(want-word "umov ur5, 7"
           (sm86-assemble 'umov-ir :rd 5 :imm 7)
           (logior #x082 (at 4 9) +pt-guard+ (at 5 16) (at 7 32)))
(want-word "lop3 r1, r2, r3, r4, 0x96"
           (sm86-assemble 'lop3-rr :rd 1 :ra 2 :rb 3 :rc 4 :lut #x96)
           (logior #x012 (at 1 9) +pt-guard+ (at 1 16) (at 2 24) (at 3 32) (at 4 64) (at #x96 72) (at 7 81)
                   (at #xF 87)))
(want-word "isetp.lt.s32.and p0, pt, r1, r2, pt"
           (sm86-assemble 'isetp-rr :ra 1 :rb 2 :cmp 1 :signed 1 :pred-d 0)
           (logior #x00C (at 1 9) +pt-guard+ (at 1 24) (at 2 32) (at 7 68) (at 1 73) (at 1 76) (at 0 81) (at 7 84)
                   (at 7 87)))
(want-word "s2r r3, sr_tid.x"
           (sm86-assemble 's2r :rd 3 :sr #x21)
           (logior #x919 +pt-guard+ (at 3 16) (at #x21 72)))
(want-word "ald r4, a[0x80] x4"
           (sm86-assemble 'ald :rd 4 :ra 255 :vtx 255 :addr #x80 :size 3)
           (logior #x321 +pt-guard+ (at 4 16) (at 255 24) (at 255 32) (at #x80 40) (at 3 74)))
(want-word "ipa r4, a[0x80]"
           (sm86-assemble 'ipa :rd 4 :roff 255 :attr #x20)
           (logior #x326 +pt-guard+ (at 4 16) (at 255 32) (at #x20 64) (at 7 81)))
(want-word "uldc.64 ur4, c[2][0x8]"
           (sm86-assemble 'uldc :urd 4 :bank 2 :offset 8 :type 5)
           (logior #xAB9 +pt-guard+ (at 4 16) (at 8 38) (at 2 54) (at 5 73)))

;; a program at #x1000: each instruction 16 bytes, the labels' addresses
(multiple-value-bind (words labels)
    (sm86-program '(top (umov-ir :rd 1 :imm 5) (uiadd3-ri :rd 1 :ra 1 :imm 1 :rb 63) mid (mov-ur :rd 2 :ub 1)
                    (s2r :rd 3 :sr 0))
                  :code #x1000)
  (format t "words ~D~%" (length words))
  (dolist (l labels) (format t "label ~(~A~) ~X~%" (car l) (cdr l)))
  (dotimes (i (length words)) (format t "~A~%" (sm86-disassemble (aref words i)))))

;; a field that the encoding does not have: SM86-ASSEMBLE stops on it (SM86-UNKNOWN-FIELDS), where ISA-ENCODE
;; would give a word without it
(format t "iadd3-rr's unknown fields in (:rd 1 :lut 1): ~S~%" (sm86-unknown-fields 'iadd3-rr '(:rd 1 :lut 1)))

(format t "~:[FAIL~;PASS~]~%" (= *fails* 0))
