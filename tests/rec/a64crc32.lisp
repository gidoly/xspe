;;;; a64crc32.lisp - A64 CRC32 / CRC32C native x86-64 SSE4.2 lowering, bit-exactness, and feature-gating test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. A64 CRC32CB/H/W/X (Castagnoli #x82F63B78) emit native x86-64 SSE4.2 CRC32 opcodes
;;;;      (F2 [66] [REX] 0F 38 F0/F1) with zero interpreter fallbacks for all widths (8/16/32/64-bit);
;;;;   2. Bit-exact match against a64-step across RFC 3720 ("123456789" -> #xE3069283), IEEE 802.3
;;;;      ("123456789" -> #xCBF43926), high-bit truncation, WZR/XZR (rd=31, rn=31, rm=31, rn=rm=31),
;;;;      aliased operands (rd=rn, rd=rm, rd=rn=rm), and all register indices 0..15 (byte-REX 4..7);
;;;;   3. Runtime SSE4.2 feature gating: clearing the :sse4-2 bit in *REC-HOST-FEATURES* disables
;;;;      native SSE4.2 CRC32 emission (zero 0F 38 F0/F1 bytes, clean interpreter fallback) while
;;;;      preserving bit-exact architectural results; restoring it re-enables native SSE4.2 emission.

(in-package :rec)

(defconstant +org+ #x8000000)
(defconstant +brk-0+ #xD4200000)
(defconstant +sse42-bit+ (ash 1 (rec-x86-feature-bit :sse4-2)))

(declaim (type a64 *a* *b*))
(defvar *a* (make-a64))
(defvar *b* (make-a64))

(defun enc-crc32 (sf c sz rd rn rm)
  "Encode A64 CRC32{B,H,W,X} (c=0) or CRC32C{B,H,W,X} (c=1)."
  (declare (type u32 sf c sz rd rn rm))
  (logior #x1AC04000
          (ash sf 31)
          (ash rm 16)
          (ash c 12)
          (ash sz 10)
          (ash rn 5)
          rd))

(defun load-insn (off word)
  (declare (type u32 off word))
  (wmem-write 32 (+ +org+ off) word)
  nil)

(defun init-cpu (cpu)
  (declare (type a64 cpu))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (a64-nzcv cpu) 0
        (a64-pc cpu) +org+
        (a64-npc cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun code-has-x86-crc32-p (from to want-op)
  "Scan *REC-CODE*[FROM..TO) for x86 SSE4.2 CRC32 sequence: 0F 38 WANT-OP (F0 or F1)
   preceded within 3 bytes by F2 (allowing optional 66 and/or REX 40..4F)."
  (declare (type u32 from to want-op))
  (let ((found 0))
    (declare (type u32 found))
    (loop for i from from below (if (> to 2) (- to 2) 0) do
      (when (and (= (aref *rec-code* i) #x0F)
                 (= (aref *rec-code* (+ i 1)) #x38)
                 (= (aref *rec-code* (+ i 2)) want-op))
        (when (or (and (>= i 1) (= (aref *rec-code* (- i 1)) #xF2))
                  (and (>= i 2) (= (aref *rec-code* (- i 2)) #xF2))
                  (and (>= i 3) (= (aref *rec-code* (- i 3)) #xF2)))
          (setq found 1))))
    (= found 1)))

(defun regs-same-p ()
  (let ((ok (and (= (a64-pc *a*) (a64-pc *b*))
                 (= (a64-exc *a*) (a64-exc *b*)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x *a*) i) (aref (a64-x *b*) i))
        (setq ok nil)))
    ok))

(defun run-one-crc (word rn-val rm-val rn rm)
  "Run single instruction WORD + BRK #0 in both interpreter and JIT; return 1 if identical."
  (declare (type u32 word rn rm) (type u64 rn-val rm-val))
  (rec-reset)
  (load-insn 0 word)
  (load-insn 4 +brk-0+)
  (init-cpu *a*)
  (init-cpu *b*)
  (when (< rn 31)
    (setf (aref (a64-x *a*) rn) rn-val
          (aref (a64-x *b*) rn) rn-val))
  (when (< rm 31)
    (setf (aref (a64-x *a*) rm) rm-val
          (aref (a64-x *b*) rm) rm-val))
  (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 10)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    (if (regs-same-p) 1 0)))

(defun check-str-crc (c sz)
  "Compute CRC-32 (c=0) or CRC-32C (c=1) of \"123456789\" using width SZ (0=B,1=H,2=W,3=X) + tail bytes in JIT."
  (declare (type u32 c sz))
  (rec-reset)
  (init-cpu *a*)
  (init-cpu *b*)
  ;; x0 = initial CRC #xFFFFFFFF (with junk upper 32 bits #xDEADBEEF to verify 32-bit truncation)
  (setf (aref (a64-x *a*) 0) #xDEADBEEFFFFFFFFF
        (aref (a64-x *b*) 0) #xDEADBEEFFFFFFFFF)
  (cond
    ((= sz 0)
     ;; 9 x crc32{c}b w0, w0, w{1..9}
     (dotimes (i 9)
       (let ((byte-val (logior #xAABBCC00 (+ 49 i))))
         (declare (type u64 byte-val))
         (setf (aref (a64-x *a*) (+ i 1)) byte-val
               (aref (a64-x *b*) (+ i 1)) byte-val)
         (load-insn (* i 4) (enc-crc32 0 c 0 0 0 (+ i 1)))))
     (load-insn 36 +brk-0+))
    ((= sz 1)
     ;; 4 x crc32{c}h + 1 x crc32{c}b
     (setf (aref (a64-x *a*) 1) #xFFFF3231 (aref (a64-x *b*) 1) #xFFFF3231
           (aref (a64-x *a*) 2) #xFFFF3433 (aref (a64-x *b*) 2) #xFFFF3433
           (aref (a64-x *a*) 3) #xFFFF3635 (aref (a64-x *b*) 3) #xFFFF3635
           (aref (a64-x *a*) 4) #xFFFF3837 (aref (a64-x *b*) 4) #xFFFF3837
           (aref (a64-x *a*) 5) #xFFFF0039 (aref (a64-x *b*) 5) #xFFFF0039)
     (load-insn 0  (enc-crc32 0 c 1 0 0 1))
     (load-insn 4  (enc-crc32 0 c 1 0 0 2))
     (load-insn 8  (enc-crc32 0 c 1 0 0 3))
     (load-insn 12 (enc-crc32 0 c 1 0 0 4))
     (load-insn 16 (enc-crc32 0 c 0 0 0 5))
     (load-insn 20 +brk-0+))
    ((= sz 2)
     ;; 2 x crc32{c}w + 1 x crc32{c}b
     (setf (aref (a64-x *a*) 1) #x1122334434333231 (aref (a64-x *b*) 1) #x1122334434333231
           (aref (a64-x *a*) 2) #x5566778838373635 (aref (a64-x *b*) 2) #x5566778838373635
           (aref (a64-x *a*) 3) #x99AABBCC00000039 (aref (a64-x *b*) 3) #x99AABBCC00000039)
     (load-insn 0  (enc-crc32 0 c 2 0 0 1))
     (load-insn 4  (enc-crc32 0 c 2 0 0 2))
     (load-insn 8  (enc-crc32 0 c 0 0 0 3))
     (load-insn 12 +brk-0+))
    (t
     ;; 1 x crc32{c}x + 1 x crc32{c}b
     (setf (aref (a64-x *a*) 1) #x3837363534333231 (aref (a64-x *b*) 1) #x3837363534333231
           (aref (a64-x *a*) 2) #xCAFEBABE00000039 (aref (a64-x *b*) 2) #xCAFEBABE00000039)
     (load-insn 0 (enc-crc32 1 c 3 0 0 1))
     (load-insn 4 (enc-crc32 0 c 0 0 0 2))
     (load-insn 8 +brk-0+)))
  (let ((n (rec-run-one *b* #xFFFFFFFFFFFFFFFF 32)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *a*))
    (unless (regs-same-p)
      (host-write-string "MISMATCH c=") (host-write-dec c)
      (host-write-string " sz=") (host-write-dec sz) (host-newline))
    (logxor (aref (a64-x *b*) 0) #xFFFFFFFF)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (let ((saved-feats *rec-host-features*))
    (declare (type u64 saved-feats))

    ;; 1. Native SSE4.2 emission check for all 4 Castagnoli widths (8/16/32/64-bit)
    (let ((ok-emit 1))
      (declare (type u32 ok-emit))
      (dotimes (sz 4)
        (let* ((sf (if (= sz 3) 1 0))
               (want-op (if (= sz 0) #xF0 #xF1))
               (w (enc-crc32 sf 1 sz 0 1 2)))
          (declare (type u32 sf want-op w))
          (setq *rec-native* 0 *rec-fallback* 0)
          (let ((same (run-one-crc w #x123456789ABCDEF0 #xFEDCBA9876543210 1 2))
                (has-op (if (code-has-x86-crc32-p 0 *rec-pos* want-op) 1 0)))
            (declare (type u32 same has-op))
            (unless (and (= same 1) (= *rec-native* 1) (= *rec-fallback* 1) (= has-op 1))
              (setq ok-emit 0)
              (host-write-string "FAIL emit sz=") (host-write-dec sz)
              (host-write-string " same=") (host-write-dec same)
              (host-write-string " native=") (host-write-dec *rec-native*)
              (host-write-string " fb=") (host-write-dec *rec-fallback*)
              (host-write-string " op=") (host-write-dec has-op)
              (host-newline)))))
      (host-write-string "crc32c native emit (8/16/32/64): ")
      (host-write-string (if (= ok-emit 1) "ok" "FAIL"))
      (host-newline))

    ;; 2. Standard RFC 3720 check string "123456789" -> 0xE3069283 for all 4 widths
    (let ((ok-c 1))
      (declare (type u32 ok-c))
      (dotimes (sz 4)
        (setq *rec-native* 0 *rec-fallback* 0)
        (let ((got (check-str-crc 1 sz)))
          (declare (type u64 got))
          (unless (and (= got #xE3069283) (= *rec-fallback* 1))
            (setq ok-c 0)
            (host-write-string "FAIL crc32c sz=") (host-write-dec sz)
            (host-write-string " got=") (host-write-hex got 8)
            (host-write-string " fb=") (host-write-dec *rec-fallback*)
            (host-newline))))
      (host-write-string "crc32c \"123456789\" (8/16/32/64): ")
      (host-write-string (if (= ok-c 1) "ok" "FAIL"))
      (host-newline))

    ;; 3. IEEE 802.3 check string "123456789" -> 0xCBF43926 for all 4 widths
    (let ((ok-i 1))
      (declare (type u32 ok-i))
      (dotimes (sz 4)
        (let ((got (check-str-crc 0 sz)))
          (declare (type u64 got))
          (unless (= got #xCBF43926)
            (setq ok-i 0)
            (host-write-string "FAIL crc32 sz=") (host-write-dec sz)
            (host-write-string " got=") (host-write-hex got 8)
            (host-newline))))
      (host-write-string "crc32  \"123456789\" (8/16/32/64): ")
      (host-write-string (if (= ok-i 1) "ok" "FAIL"))
      (host-newline))

    ;; 4. Edge cases: WZR/XZR (31), aliased operands, and regs 0..15 (byte-REX 4..7)
    (let ((ok-edge 1))
      (declare (type u32 ok-edge))
      (dotimes (sz 4)
        (let ((sf (if (= sz 3) 1 0)))
          (declare (type u32 sf))
          ;; rd=31, rn=31, rm=31, rn=rm=31, rd=rn, rd=rm, rd=rn=rm
          (when (= (run-one-crc (enc-crc32 sf 1 sz 31 1 2) #x1122334455667788 #x99AABBCCDDEEFF00 1 2) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 0 31 2) 0 #x99AABBCCDDEEFF00 31 2) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 0 1 31) #x1122334455667788 0 1 31) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 0 31 31) 0 0 31 31) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 1 1 2) #x1122334455667788 #x99AABBCCDDEEFF00 1 2) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 2 1 2) #x1122334455667788 #x99AABBCCDDEEFF00 1 2) 0) (setq ok-edge 0))
          (when (= (run-one-crc (enc-crc32 sf 1 sz 3 3 3) #x1122334455667788 #x1122334455667788 3 3) 0) (setq ok-edge 0))
          ;; regs 0..15 as rm (covers x86 spl/bpl/sil/dil byte-REX)
          (dotimes (r 16)
            (let ((rn (if (= r 0) 1 0)))
              (declare (type u32 rn))
              (when (= (run-one-crc (enc-crc32 sf 1 sz 2 rn r) #xA5A5A5A55A5A5A5A #x0123456789ABCDEF rn r) 0)
                (setq ok-edge 0))))))
      (host-write-string "crc32c edge cases & byte-REX: ")
      (host-write-string (if (= ok-edge 1) "ok" "FAIL"))
      (host-newline))

    ;; 5. Feature gating: clear :sse4-2 -> must fall back cleanly, zero 0F 38 F0/F1 bytes, bit-exact
    (setq *rec-host-features* (logandc2 saved-feats +sse42-bit+))
    (let ((ok-gate 1))
      (declare (type u32 ok-gate))
      (dotimes (sz 4)
        (let* ((sf (if (= sz 3) 1 0))
               (want-op (if (= sz 0) #xF0 #xF1))
               (w (enc-crc32 sf 1 sz 0 1 2)))
          (declare (type u32 sf want-op w))
          (setq *rec-native* 0 *rec-fallback* 0)
          (let ((same (run-one-crc w #x123456789ABCDEF0 #xFEDCBA9876543210 1 2))
                (has-op (if (code-has-x86-crc32-p 0 *rec-pos* want-op) 1 0)))
            (declare (type u32 same has-op))
            (unless (and (= same 1) (= *rec-native* 0) (= *rec-fallback* 2) (= has-op 0))
              (setq ok-gate 0)
              (host-write-string "FAIL gate sz=") (host-write-dec sz)
              (host-write-string " same=") (host-write-dec same)
              (host-write-string " native=") (host-write-dec *rec-native*)
              (host-write-string " fb=") (host-write-dec *rec-fallback*)
              (host-write-string " op=") (host-write-dec has-op)
              (host-newline))))
        (let ((got (check-str-crc 1 sz)))
          (declare (type u64 got))
          (unless (= got #xE3069283) (setq ok-gate 0))))
      ;; Restore :sse4-2 and confirm native emission returns
      (setq *rec-host-features* saved-feats)
      (setq *rec-native* 0 *rec-fallback* 0)
      (let ((same (run-one-crc (enc-crc32 1 1 3 0 1 2) #x123456789ABCDEF0 #xFEDCBA9876543210 1 2))
            (has-op (if (code-has-x86-crc32-p 0 *rec-pos* #xF1) 1 0)))
        (declare (type u32 same has-op))
        (unless (and (= same 1) (= *rec-native* 1) (= *rec-fallback* 1) (= has-op 1))
          (setq ok-gate 0)))
      (host-write-string "crc32c sse4-2 feature gate: ")
      (host-write-string (if (= ok-gate 1) "ok" "FAIL"))
      (host-newline)))
  0)
