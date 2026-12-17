;; SPDX-License-Identifier: GPL-3.0-or-later
;; Synthetic unit test for src/isa/nvsass/sidl.lisp (runs with zero external DocumentSASS tables):
;; empty-table safety, idempotent registration, longest-mask tie-breaking, and contiguous,
;; multi-range, and 64-bit-straddling field extraction.
(in-package :isa.nvsass)

(let ((fails 0) (checks 0))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label))))

    ;; 1. Empty-table safety on unpopulated arch
    (chk "arch-sm86" (eq (nvsass-sidl-arch) :sm86))
    (chk "unpop-count-0" (= (nvsass-sidl-count :sm99) 0))
    (chk "unpop-entries-nil" (null (nvsass-sidl-entries :sm99)))
    (chk "unpop-by-class-nil" (null (nvsass-sidl-by-class "none" :sm99)))
    (chk "unpop-by-mnem-nil" (null (nvsass-sidl-by-mnemonic "IADD3" :sm99)))
    (chk "unpop-decode-nil" (null (nvsass-sidl-decode #x210 0 :sm99)))
    (chk "nil-field" (null (nvsass-sidl-field nil 'rd 0 0)))
    (chk "nil-extract" (null (nvsass-sidl-extract nil 0 0)))

    ;; 2. Synthetic registration, reload idempotency, and longest-mask decoding
    (defnvsass-sidl :sm99 "synth_generic" "SYNTH" #x210 #xFFF #x0 #x210 #x0
      ((pg 14 12) (rd 23 16) (imm 81 34)))
    (defnvsass-sidl :sm99 "synth_strict" "SYNTH_X" #x210 #xFFF #x400 #x210 #x400
      ((pg 14 12) (rd 23 16) (hi 75 74) (split 91 91 11 0)))
    (defnvsass-sidl :sm99 "synth_other" "OTHER" #x918 #xFFF #x8000000 #x918 #x0
      ((rd 23 16)))
    ;; Re-register synth_other to verify count stays 3 (idempotent reload)
    (defnvsass-sidl :sm99 "synth_other" "OTHER" #x918 #xFFF #x8000000 #x918 #x0
      ((rd 23 16)))

    (chk "reg-count-3" (= (nvsass-sidl-count :sm99) 3))
    (chk "by-class" (string= (sidl-mnemonic (nvsass-sidl-by-class "synth_strict" :sm99)) "SYNTH_X"))
    (chk "by-mnem" (= (length (nvsass-sidl-by-mnemonic 'synth :sm99)) 1))

    ;; Word with bit 74 = 1 (#x400 in hi) matches both synth_generic (12 bits) and synth_strict (13 bits)
    (let* ((lo #x002A5210) ; rd = #x2A (42) at [23:16], pg = 5 at [14:12], opcode = #x210 at [11:0]
           (hi #x00000C00) ; bit 74 = 1, bit 75 = 1 (#b11 at [75:74]), bit 91 = 0
           (all (nvsass-sidl-decode-all lo hi :sm99))
           (best (nvsass-sidl-decode lo hi :sm99)))
      (chk "decode-all-2" (= (length all) 2))
      (chk "decode-best-strict" (and best (string= (sidl-class-name best) "synth_strict")))
      (chk "fld-rd" (eql (nvsass-sidl-field best 'rd lo hi) #x2A))
      (chk "fld-pg" (eql (nvsass-sidl-field best 'pg lo hi) 5))
      (chk "fld-hi" (eql (nvsass-sidl-field best 'hi lo hi) 3))
      (chk "fld-split-0" (eql (nvsass-sidl-field best 'split lo hi) #x210))
      (chk "fld-missing-nil" (null (nvsass-sidl-field best 'missing lo hi)))
      (chk "extract-count" (= (length (nvsass-sidl-extract best lo hi)) 4)))

    ;; Straddling bit 64: (imm 81 34) with bit 91 = 1 split check
    (let* ((lo (ash #x12345 34))
           (hi (logior (ash #xAB 0) (ash 1 (- 91 64))))
           (gen (nvsass-sidl-by-class "synth_generic" :sm99))
           (strict (nvsass-sidl-by-class "synth_strict" :sm99)))
      ;; bits 81..64 = 18 bits of hi (#xAB), bits 63..34 = 30 bits of lo (#x12345)
      (chk "straddle-imm" (eql (nvsass-sidl-field gen 'imm lo hi) (logior (ash #xAB 30) #x12345)))
      (chk "fld-split-1" (eql (nvsass-sidl-field strict 'split (logior lo #x210) hi) #x1210))))

  (format t "nvsass_sidl_api: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
