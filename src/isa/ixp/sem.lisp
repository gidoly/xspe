;;;; sem.lisp - Intel IXP2400/IXP2800 Microengine v2 instruction semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Intel's IXP2400/IXP2800 PRM and IXA SDK keep the raw 40-bit microword
;;;; bit-field assignments proprietary, so encoding/decoding is refused
;;;; (:no-public-encoding, matching src/isa/tpu) and each documented Microengine
;;;; v2 operation is formalized as an explicit semantic function on state IXP.

(in-package :isa.ixp)

(defun ixp-set-cc (cpu res carry ov)
  "Update Z, N, C, V flags from 32-bit RES, CARRY (0/1), and OV (0/1)."
  (declare (type ixp cpu) (type (unsigned-byte 32) res) (type (unsigned-byte 8) carry ov))
  (let ((w (wrap 32 res)))
    (declare (type (unsigned-byte 32) w))
    (setf (ixp-cc-z cpu) (if (= w 0) 1 0)
          (ixp-cc-n cpu) (bit-at w 31)
          (ixp-cc-c cpu) (logand carry 1)
          (ixp-cc-v cpu) (logand ov 1)))
  nil)

(defun ixp-immed (cpu bank reg mode imm16 sign-p)
  "Load zero-extended or sign-extended 16-bit immediate into DST."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) bank reg mode sign-p)
           (type (unsigned-byte 16) imm16))
  (let* ((lo (logand imm16 #xFFFF))
         (val (if (= sign-p 0) lo (wrap 32 (sext 16 lo)))))
    (declare (type (unsigned-byte 32) lo val))
    (unless (= bank +bank-none+)
      (ixp-gpr-set cpu bank reg mode val))
    (ixp-set-cc cpu val 0 0)
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-immed-w0 (cpu bank reg mode imm16)
  "Replace low 16 bits [15:0] of DST with IMM16, preserving bits [31:16]."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) bank reg mode)
           (type (unsigned-byte 16) imm16))
  (let* ((cur (ixp-gpr-get cpu bank reg mode))
         (val (logior (logand cur #xFFFF0000) (logand imm16 #xFFFF))))
    (declare (type (unsigned-byte 32) cur val))
    (unless (= bank +bank-none+)
      (ixp-gpr-set cpu bank reg mode val))
    (ixp-set-cc cpu val 0 0)
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-immed-w1 (cpu bank reg mode imm16)
  "Replace high 16 bits [31:16] of DST with IMM16, preserving bits [15:0]."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) bank reg mode)
           (type (unsigned-byte 16) imm16))
  (let* ((cur (ixp-gpr-get cpu bank reg mode))
         (val (logior (logand cur #x0000FFFF)
                      (wrap 32 (ash (logand imm16 #xFFFF) 16)))))
    (declare (type (unsigned-byte 32) cur val))
    (unless (= bank +bank-none+)
      (ixp-gpr-set cpu bank reg mode val))
    (ixp-set-cc cpu val 0 0)
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-immed-byte (cpu bank reg mode byte-idx imm8)
  "Replace byte BYTE-IDX (0=LSB..3=MSB) of DST with IMM8, preserving other bytes."
  (declare (type ixp cpu) (type (unsigned-byte 8) bank reg mode byte-idx imm8))
  (let* ((sh (* (logand byte-idx 3) 8))
         (mask (wrap 32 (ash #xFF sh)))
         (cur (ixp-gpr-get cpu bank reg mode))
         (val (logior (logand cur (wrap 32 (lognot mask)))
                      (wrap 32 (ash (logand imm8 #xFF) sh)))))
    (declare (type (unsigned-byte 8) sh) (type (unsigned-byte 32) mask cur val))
    (unless (= bank +bank-none+)
      (ixp-gpr-set cpu bank reg mode val))
    (ixp-set-cc cpu val 0 0)
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-shift32 (val shf-mode shf-amt)
  "Barrel shift 32-bit VAL by SHF-AMT (0..31) under SHF-MODE."
  (declare (type (unsigned-byte 32) val) (type (unsigned-byte 8) shf-mode shf-amt))
  (let ((v (wrap 32 val))
        (amt (logand shf-amt 31)))
    (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) amt))
    (cond
      ((= shf-mode +shf-lsl+) (wrap 32 (ash v amt)))
      ((= shf-mode +shf-lsr+) (wrap 32 (ash v (- amt))))
      ((= shf-mode +shf-asr+) (wrap 32 (ash (sext 32 v) (- amt))))
      ((= shf-mode +shf-ror+)
       (if (= amt 0)
           v
           (logior (wrap 32 (ash v (- amt)))
                   (wrap 32 (ash v (- 32 amt))))))
      (t v))))

(defun ixp-alu-shf (cpu dst-bank dst-reg dst-mode op a b-val shf-mode shf-amt)
  "Execute IXP ALU/ALU_SHF with barrel shift on B-VAL, update CC, store to DST."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) dst-bank dst-reg dst-mode op shf-mode shf-amt)
           (type (unsigned-byte 32) a b-val))
  (let ((ua (wrap 32 a))
        (b (ixp-shift32 b-val shf-mode shf-amt))
        (res 0)
        (carry 0)
        (ov 0))
    (declare (type (unsigned-byte 32) ua b res) (type (unsigned-byte 8) carry ov))
    (cond
      ((= op +alu-b+)
       (setq res b))
      ((= op +alu-not-b+)
       (setq res (wrap 32 (lognot b))))
      ((= op +alu-add+)
       (let ((sum (+ ua b)))
         (declare (type (unsigned-byte 64) sum))
         (setq res (wrap 32 sum)
               carry (if (>= sum #x100000000) 1 0)
               ov (if (and (= (bit-at ua 31) (bit-at b 31))
                           (/= (bit-at res 31) (bit-at ua 31)))
                      1 0))))
      ((= op +alu-sub+)
       (let ((diff (- ua b)))
         (declare (type (signed-byte 64) diff))
         (setq res (wrap 32 diff)
               carry (if (>= ua b) 1 0)
               ov (if (and (/= (bit-at ua 31) (bit-at b 31))
                           (/= (bit-at res 31) (bit-at ua 31)))
                      1 0))))
      ((= op +alu-rsub+)
       (let ((diff (- b ua)))
         (declare (type (signed-byte 64) diff))
         (setq res (wrap 32 diff)
               carry (if (>= b ua) 1 0)
               ov (if (and (/= (bit-at b 31) (bit-at ua 31))
                           (/= (bit-at res 31) (bit-at b 31)))
                      1 0))))
      ((= op +alu-adc+)
       (let ((sum (+ ua b (ixp-cc-c cpu))))
         (declare (type (unsigned-byte 64) sum))
         (setq res (wrap 32 sum)
               carry (if (>= sum #x100000000) 1 0)
               ov (if (and (= (bit-at ua 31) (bit-at b 31))
                           (/= (bit-at res 31) (bit-at ua 31)))
                      1 0))))
      ((= op +alu-sbb+)
       (let* ((borrow (- 1 (logand (ixp-cc-c cpu) 1)))
              (diff (- ua b borrow)))
         (declare (type (unsigned-byte 8) borrow) (type (signed-byte 64) diff))
         (setq res (wrap 32 diff)
               carry (if (>= ua (+ b borrow)) 1 0)
               ov (if (and (/= (bit-at ua 31) (bit-at b 31))
                           (/= (bit-at res 31) (bit-at ua 31)))
                      1 0))))
      ((= op +alu-and+) (setq res (logand ua b)))
      ((= op +alu-or+)  (setq res (logior ua b)))
      ((= op +alu-xor+) (setq res (logxor ua b)))
      ((= op +alu-and-not+) (setq res (logand ua (wrap 32 (lognot b)))))
      ((= op +alu-not-and+) (setq res (logand (wrap 32 (lognot ua)) b)))
      ((= op +alu-add16+)
       (let* ((alo (logand ua #xFFFF))
              (blo (logand b #xFFFF))
              (sum (+ alo blo))
              (rlo (logand sum #xFFFF)))
         (declare (type (unsigned-byte 32) alo blo sum rlo))
         (setq res (logior (logand ua #xFFFF0000) rlo)
               carry (if (>= sum #x10000) 1 0)
               ov (if (and (= (bit-at alo 15) (bit-at blo 15))
                           (/= (bit-at rlo 15) (bit-at alo 15)))
                      1 0))))
      ((= op +alu-add-sat+)
       (let ((sum (+ ua b)))
         (declare (type (unsigned-byte 64) sum))
         (if (>= sum #x100000000)
             (setq res #xFFFFFFFF carry 1 ov 1)
             (setq res (wrap 32 sum) carry 0 ov 0))))
      ((= op +alu-popcount+)
       (let ((cnt 0))
         (declare (type (unsigned-byte 32) cnt))
         (dotimes (i 32)
           (when (= (bit-at b i) 1) (setq cnt (+ cnt 1))))
         (setq res cnt)))
      ((= op +alu-ffs+)
       (let ((found 32))
         (declare (type (unsigned-byte 32) found))
         (dotimes (i 32)
           (when (and (= found 32) (= (bit-at b i) 1))
             (setq found i)))
         (setq res found)))
      (t (setq res ua)))
    (ixp-set-cc cpu res carry ov)
    (unless (= dst-bank +bank-none+)
      (ixp-gpr-set cpu dst-bank dst-reg dst-mode res))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    res))

(defun ixp-ld-field (cpu dst-bank dst-reg dst-mode mask shf-bytes src clear-p)
  "LD_FIELD / LD_FIELD_W_CLR: shift SRC right by SHF-BYTES*8 and insert bytes selected by 4-bit MASK."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) dst-bank dst-reg dst-mode mask shf-bytes clear-p)
           (type (unsigned-byte 32) src))
  (let* ((shifted (wrap 32 (ash (wrap 32 src) (- (* (logand shf-bytes 3) 8)))))
         (base (if (or (= clear-p 1) (= dst-bank +bank-none+))
                   0
                   (ixp-gpr-get cpu dst-bank dst-reg dst-mode)))
         (res 0))
    (declare (type (unsigned-byte 32) shifted base res))
    (dotimes (i 4)
      (let* ((sh (* i 8))
             (use-new (/= (logand mask (ash 1 i)) 0))
             (b (logand (ash (if use-new shifted base) (- sh)) #xFF)))
        (declare (type (unsigned-byte 8) sh) (type (unsigned-byte 32) b))
        (setq res (logior res (wrap 32 (ash b sh))))))
    (ixp-set-cc cpu res 0 0)
    (unless (= dst-bank +bank-none+)
      (ixp-gpr-set cpu dst-bank dst-reg dst-mode res))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    res))

(defun ixp-mul-32x32 (cpu dst-bank dst-reg dst-mode a b signed-p)
  "Multiply 32x32 (signed if SIGNED-P=1 else unsigned), writing MUL-LO/MUL-HI and optional DST."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) dst-bank dst-reg dst-mode signed-p)
           (type (unsigned-byte 32) a b))
  (let ((lo 0) (hi 0))
    (declare (type (unsigned-byte 32) lo hi))
    (if (= signed-p 1)
        (let ((prod (* (sext 32 a) (sext 32 b))))
          (declare (type (signed-byte 64) prod))
          (setq lo (wrap 32 prod)
                hi (wrap 32 (ash prod -32))))
        (let ((prod (* (wrap 32 a) (wrap 32 b))))
          (declare (type (unsigned-byte 64) prod))
          (setq lo (wrap 32 prod)
                hi (wrap 32 (ash prod -32)))))
    (setf (ixp-mul-lo cpu) lo
          (ixp-mul-hi cpu) hi)
    (ixp-set-cc cpu lo 0 0)
    (unless (= dst-bank +bank-none+)
      (ixp-gpr-set cpu dst-bank dst-reg dst-mode lo))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    lo))

(defun ixp-cam-touch (cpu idx)
  "Promote CAM entry IDX (0..15) to MRU rank 15 while keeping ranks 0..15 a permutation."
  (declare (type ixp cpu) (type (unsigned-byte 8) idx))
  (let* ((k (logand idx 15))
         (old (aref (ixp-cam-lru cpu) k)))
    (declare (type (unsigned-byte 8) k old))
    (dotimes (i 16)
      (when (> (aref (ixp-cam-lru cpu) i) old)
        (setf (aref (ixp-cam-lru cpu) i) (- (aref (ixp-cam-lru cpu) i) 1))))
    (setf (aref (ixp-cam-lru cpu) k) 15))
  nil)

(defun ixp-cam-clear (cpu)
  "Invalidate all 16 CAM entries and reset LRU ages 0..15."
  (declare (type ixp cpu))
  (dotimes (i 16)
    (setf (aref (ixp-cam-tag cpu) i) 0
          (aref (ixp-cam-state cpu) i) 0
          (aref (ixp-cam-lru cpu) i) i))
  (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
  nil)

(defun ixp-cam-write (cpu entry tag state-val)
  "Write TAG and 4-bit STATE-VAL into CAM slot ENTRY and mark MRU."
  (declare (type ixp cpu) (type (unsigned-byte 8) entry state-val) (type (unsigned-byte 32) tag))
  (let ((idx (logand entry 15)))
    (declare (type (unsigned-byte 8) idx))
    (setf (aref (ixp-cam-tag cpu) idx) (wrap 32 tag)
          (aref (ixp-cam-state cpu) idx) (logand state-val 15))
    (ixp-cam-touch cpu idx)
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-cam-lookup (cpu tag)
  "Lookup TAG in 16-entry CAM: returns (hit<<7 | state<<3 | entry) on hit, else LRU victim index."
  (declare (type ixp cpu) (type (unsigned-byte 32) tag))
  (let ((wtag (wrap 32 tag))
        (hit -1)
        (victim 0)
        (min-lru 16)
        (res 0))
    (declare (type (unsigned-byte 32) wtag res)
             (type (signed-byte 32) hit)
             (type (unsigned-byte 8) victim min-lru))
    (dotimes (i 16)
      (when (and (< hit 0)
                 (/= (aref (ixp-cam-state cpu) i) 0)
                 (= (aref (ixp-cam-tag cpu) i) wtag))
        (setq hit i))
      (when (< (aref (ixp-cam-lru cpu) i) min-lru)
        (setq min-lru (aref (ixp-cam-lru cpu) i)
              victim i)))
    (if (>= hit 0)
        (progn
          (ixp-cam-touch cpu hit)
          (setq res (logior #x80
                            (ash (logand (aref (ixp-cam-state cpu) hit) 15) 3)
                            (logand hit 15))))
        (setq res victim))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    res))

(defun ixp-crc-init (cpu seed)
  "Initialize CRC remainder register to SEED."
  (declare (type ixp cpu) (type (unsigned-byte 32) seed))
  (setf (ixp-crc-rem cpu) (wrap 32 seed)
        (ixp-steps cpu) (+ (ixp-steps cpu) 1))
  (ixp-crc-rem cpu))

(defun ixp-crc-step (cpu mode data nbytes)
  "Feed NBYTES (1..4, MSB-first from DATA) through hardware CRC engine under MODE."
  (declare (type ixp cpu) (type (unsigned-byte 8) mode nbytes) (type (unsigned-byte 32) data))
  (let ((crc (ixp-crc-rem cpu))
        (n (if (< nbytes 1) 1 (if (> nbytes 4) 4 nbytes))))
    (declare (type (unsigned-byte 32) crc) (type (unsigned-byte 8) n))
    (dotimes (k n)
      (let* ((sh (* (- n 1 k) 8))
             (b (logand (ash data (- sh)) #xFF)))
        (declare (type (unsigned-byte 8) sh) (type (unsigned-byte 32) b))
        (cond
          ((= mode +crc-32-be+)
           (setq crc (logxor crc (wrap 32 (ash b 24))))
           (dotimes (bit 8)
             (if (= (bit-at crc 31) 1)
                 (setq crc (logxor (wrap 32 (ash crc 1)) #x04C11DB7))
                 (setq crc (wrap 32 (ash crc 1))))))
          ((= mode +crc-32-le+)
           (setq crc (logxor crc b))
           (dotimes (bit 8)
             (if (= (bit-at crc 0) 1)
                 (setq crc (logxor (ash crc -1) #xEDB88320))
                 (setq crc (ash crc -1)))))
          (t
           (setq crc (logand (logxor crc (ash b 8)) #xFFFF))
           (dotimes (bit 8)
             (if (= (bit-at crc 15) 1)
                 (setq crc (logand (logxor (ash crc 1) #x1021) #xFFFF))
                 (setq crc (logand (ash crc 1) #xFFFF))))))))
    (setf (ixp-crc-rem cpu) (wrap 32 crc)
          (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    (ixp-crc-rem cpu)))

(defun ixp-lm-step (cpu lm-reg inc-mode)
  "Apply optional post-increment (1) or post-decrement (2) to LM-ADDR[lm-reg & 3]."
  (declare (type ixp cpu) (type (unsigned-byte 8) lm-reg inc-mode))
  (let* ((r (logand lm-reg 3))
         (cur (aref (ixp-lm-addr cpu) r)))
    (declare (type (unsigned-byte 8) r) (type (unsigned-byte 16) cur))
    (when (= inc-mode 1)
      (setf (aref (ixp-lm-addr cpu) r) (mod (+ cur 1) 640)))
    (when (and (= inc-mode 2) (> cur 0))
      (setf (aref (ixp-lm-addr cpu) r) (- cur 1))))
  nil)

(defun ixp-lmem-read (cpu dst-bank dst-reg dst-mode lm-reg disp inc-mode)
  "Read 32-bit word from Local Memory[LM_ADDR[lm-reg]+disp] into DST."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) dst-bank dst-reg dst-mode lm-reg inc-mode)
           (type (signed-byte 32) disp))
  (with-ixp
    (let ((idx (+ (aref (ixp-lm-addr cpu) (logand lm-reg 3)) disp)))
      (declare (type (signed-byte 32) idx))
      (when (or (< idx 0) (>= idx 640))
        (raise :lmem-range :address (wrap 32 idx))
        (return-from ixp-lmem-read 0))
      (let ((val (aref (ixp-lmem cpu) idx)))
        (declare (type (unsigned-byte 32) val))
        (unless (= dst-bank +bank-none+)
          (ixp-gpr-set cpu dst-bank dst-reg dst-mode val))
        (ixp-lm-step cpu lm-reg inc-mode)
        (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
        val))))

(defun ixp-lmem-write (cpu lm-reg disp inc-mode val)
  "Write 32-bit VAL into Local Memory[LM_ADDR[lm-reg]+disp]."
  (declare (type ixp cpu)
           (type (unsigned-byte 8) lm-reg inc-mode)
           (type (signed-byte 32) disp)
           (type (unsigned-byte 32) val))
  (with-ixp
    (let ((idx (+ (aref (ixp-lm-addr cpu) (logand lm-reg 3)) disp)))
      (declare (type (signed-byte 32) idx))
      (when (or (< idx 0) (>= idx 640))
        (raise :lmem-range :address (wrap 32 idx))
        (return-from ixp-lmem-write nil))
      (setf (aref (ixp-lmem cpu) idx) (wrap 32 val))
      (ixp-lm-step cpu lm-reg inc-mode)
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-sram-read (cpu xfer-idx sram-addr count ctx-sig-bit)
  "Burst-read COUNT 32-bit words from SRAM byte address SRAM-ADDR into sram-rd[xfer-idx..]."
  (declare (type ixp cpu) (type (unsigned-byte 8) xfer-idx ctx-sig-bit) (type (unsigned-byte 32) sram-addr count))
  (with-ixp
    (let ((end (+ sram-addr (* count 4))))
      (declare (type (unsigned-byte 64) end))
      (when (> end +sram-bytes+)
        (raise :sram-range :address (wrap 32 sram-addr))
        (return-from ixp-sram-read nil))
      (dotimes (i count)
        (setf (aref (ixp-sram-rd cpu) (logand (+ xfer-idx i) 127))
              (ixp-word32 (wrap 32 (+ +sram-base+ sram-addr (* i 4))))))
      (let ((c (logand (ixp-ctx cpu) 7)))
        (declare (type (unsigned-byte 8) c))
        (setf (aref (ixp-ctx-sig cpu) c)
              (logior (aref (ixp-ctx-sig cpu) c) (logand (ash 1 (logand ctx-sig-bit 15)) #xFFFF))))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-sram-write (cpu xfer-idx sram-addr count ctx-sig-bit)
  "Burst-write COUNT 32-bit words from sram-wr[xfer-idx..] to SRAM byte address SRAM-ADDR."
  (declare (type ixp cpu) (type (unsigned-byte 8) xfer-idx ctx-sig-bit) (type (unsigned-byte 32) sram-addr count))
  (with-ixp
    (let ((end (+ sram-addr (* count 4))))
      (declare (type (unsigned-byte 64) end))
      (when (> end +sram-bytes+)
        (raise :sram-range :address (wrap 32 sram-addr))
        (return-from ixp-sram-write nil))
      (dotimes (i count)
        (ixp-set-word32 (wrap 32 (+ +sram-base+ sram-addr (* i 4)))
                        (aref (ixp-sram-wr cpu) (logand (+ xfer-idx i) 127))))
      (let ((c (logand (ixp-ctx cpu) 7)))
        (declare (type (unsigned-byte 8) c))
        (setf (aref (ixp-ctx-sig cpu) c)
              (logior (aref (ixp-ctx-sig cpu) c) (logand (ash 1 (logand ctx-sig-bit 15)) #xFFFF))))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-dram-read (cpu xfer-idx dram-addr count ctx-sig-bit)
  "Burst-read COUNT 32-bit words from DRAM byte address DRAM-ADDR into dram-rd[xfer-idx..]."
  (declare (type ixp cpu) (type (unsigned-byte 8) xfer-idx ctx-sig-bit) (type (unsigned-byte 32) dram-addr count))
  (with-ixp
    (let ((end (+ dram-addr (* count 4))))
      (declare (type (unsigned-byte 64) end))
      (when (> end +dram-bytes+)
        (raise :dram-range :address (wrap 32 dram-addr))
        (return-from ixp-dram-read nil))
      (dotimes (i count)
        (setf (aref (ixp-dram-rd cpu) (logand (+ xfer-idx i) 127))
              (ixp-word32 (wrap 32 (+ +dram-base+ dram-addr (* i 4))))))
      (let ((c (logand (ixp-ctx cpu) 7)))
        (declare (type (unsigned-byte 8) c))
        (setf (aref (ixp-ctx-sig cpu) c)
              (logior (aref (ixp-ctx-sig cpu) c) (logand (ash 1 (logand ctx-sig-bit 15)) #xFFFF))))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-dram-write (cpu xfer-idx dram-addr count ctx-sig-bit)
  "Burst-write COUNT 32-bit words from dram-wr[xfer-idx..] to DRAM byte address DRAM-ADDR."
  (declare (type ixp cpu) (type (unsigned-byte 8) xfer-idx ctx-sig-bit) (type (unsigned-byte 32) dram-addr count))
  (with-ixp
    (let ((end (+ dram-addr (* count 4))))
      (declare (type (unsigned-byte 64) end))
      (when (> end +dram-bytes+)
        (raise :dram-range :address (wrap 32 dram-addr))
        (return-from ixp-dram-write nil))
      (dotimes (i count)
        (ixp-set-word32 (wrap 32 (+ +dram-base+ dram-addr (* i 4)))
                        (aref (ixp-dram-wr cpu) (logand (+ xfer-idx i) 127))))
      (let ((c (logand (ixp-ctx cpu) 7)))
        (declare (type (unsigned-byte 8) c))
        (setf (aref (ixp-ctx-sig cpu) c)
              (logior (aref (ixp-ctx-sig cpu) c) (logand (ash 1 (logand ctx-sig-bit 15)) #xFFFF))))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-nn-put (cpu val)
  "Enqueue 32-bit VAL into Next-Neighbor 128-word ring buffer."
  (declare (type ixp cpu) (type (unsigned-byte 32) val))
  (let ((ptr (logand (ixp-nn-put-ptr cpu) 127)))
    (declare (type (unsigned-byte 8) ptr))
    (setf (aref (ixp-nn cpu) ptr) (wrap 32 val)
          (ixp-nn-put-ptr cpu) (mod (+ ptr 1) 128)
          (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-nn-get (cpu dst-bank dst-reg dst-mode)
  "Dequeue next 32-bit word from Next-Neighbor ring into DST."
  (declare (type ixp cpu) (type (unsigned-byte 8) dst-bank dst-reg dst-mode))
  (let* ((ptr (logand (ixp-nn-get-ptr cpu) 127))
         (val (aref (ixp-nn cpu) ptr)))
    (declare (type (unsigned-byte 8) ptr) (type (unsigned-byte 32) val))
    (setf (ixp-nn-get-ptr cpu) (mod (+ ptr 1) 128))
    (unless (= dst-bank +bank-none+)
      (ixp-gpr-set cpu dst-bank dst-reg dst-mode val))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    val))

(defun ixp-ctx-set-pc (cpu target-ctx addr)
  "Enable hardware context TARGET-CTX and initialize its PC to ADDR."
  (declare (type ixp cpu) (type (unsigned-byte 8) target-ctx) (type (unsigned-byte 32) addr))
  (with-ixp
    (when (>= target-ctx 8)
      (raise :ctx-range :address target-ctx)
      (return-from ixp-ctx-set-pc nil))
    (let ((w (wrap 32 addr)))
      (declare (type (unsigned-byte 32) w))
      (setf (aref (ixp-ctx-pc cpu) target-ctx) w
            (ixp-ctx-enables cpu) (logior (ixp-ctx-enables cpu) (ash 1 target-ctx)))
      (when (= target-ctx (ixp-ctx cpu))
        (setf (ixp-pc cpu) w
              (ixp-npc cpu) (wrap 32 (+ w 1))))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))))
  nil)

(defun ixp-ctx-signal (cpu target-ctx sig-bit)
  "Raise signal bit SIG-BIT (0..15) on hardware context TARGET-CTX."
  (declare (type ixp cpu) (type (unsigned-byte 8) target-ctx sig-bit))
  (with-ixp
    (when (>= target-ctx 8)
      (raise :ctx-range :address target-ctx)
      (return-from ixp-ctx-signal nil))
    (setf (aref (ixp-ctx-sig cpu) target-ctx)
          (logior (aref (ixp-ctx-sig cpu) target-ctx)
                  (logand (ash 1 (logand sig-bit 15)) #xFFFF)))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1)))
  nil)

(defun ixp-br-cond (cpu cond-code target)
  "Branch to TARGET if COND-CODE matches CC flags; returns 1 if taken else 0."
  (declare (type ixp cpu) (type (unsigned-byte 8) cond-code) (type (unsigned-byte 32) target))
  (let ((taken 0)
        (wt (wrap 32 target)))
    (declare (type (unsigned-byte 8) taken) (type (unsigned-byte 32) wt))
    (cond
      ((= cond-code +br-always+) (setq taken 1))
      ((= cond-code +br-eq0+)    (setq taken (if (= (ixp-cc-z cpu) 1) 1 0)))
      ((= cond-code +br-ne0+)    (setq taken (if (= (ixp-cc-z cpu) 0) 1 0)))
      ((= cond-code +br-lt0+)    (setq taken (if (= (ixp-cc-n cpu) 1) 1 0)))
      ((= cond-code +br-ge0+)    (setq taken (if (= (ixp-cc-n cpu) 0) 1 0)))
      ((= cond-code +br-cs+)     (setq taken (if (= (ixp-cc-c cpu) 1) 1 0)))
      ((= cond-code +br-cc+)     (setq taken (if (= (ixp-cc-c cpu) 0) 1 0))))
    (if (= taken 1)
        (setf (ixp-npc cpu) wt
              (ixp-pc cpu) wt
              (aref (ixp-ctx-pc cpu) (logand (ixp-ctx cpu) 7)) wt)
        (let ((nxt (wrap 32 (+ (ixp-pc cpu) 1))))
          (declare (type (unsigned-byte 32) nxt))
          (setf (ixp-npc cpu) nxt
                (ixp-pc cpu) nxt
                (aref (ixp-ctx-pc cpu) (logand (ixp-ctx cpu) 7)) nxt)))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    taken))

(defun ixp-br-bit (cpu val bit-pos expected target)
  "BR_BSET / BR_BCLR: branch to TARGET if bit BIT-POS of VAL equals EXPECTED (0/1)."
  (declare (type ixp cpu) (type (unsigned-byte 32) val target) (type (unsigned-byte 8) bit-pos expected))
  (let ((taken (if (= (bit-at val (logand bit-pos 31)) (logand expected 1)) 1 0))
        (wt (wrap 32 target)))
    (declare (type (unsigned-byte 8) taken) (type (unsigned-byte 32) wt))
    (if (= taken 1)
        (setf (ixp-npc cpu) wt
              (ixp-pc cpu) wt
              (aref (ixp-ctx-pc cpu) (logand (ixp-ctx cpu) 7)) wt)
        (let ((nxt (wrap 32 (+ (ixp-pc cpu) 1))))
          (declare (type (unsigned-byte 32) nxt))
          (setf (ixp-npc cpu) nxt
                (ixp-pc cpu) nxt
                (aref (ixp-ctx-pc cpu) (logand (ixp-ctx cpu) 7)) nxt)))
    (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
    taken))

(defun ixp-pick-runnable (cpu cur)
  "Find next enabled context starting after CUR whose ctx-wait bits are all signaled; -1 if none."
  (declare (type ixp cpu) (type (unsigned-byte 8) cur))
  (let ((found -1)
        (en (ixp-ctx-enables cpu)))
    (declare (type (signed-byte 32) found) (type (unsigned-byte 8) en))
    (dotimes (off 8)
      (let* ((cand (mod (+ cur 1 off) 8))
             (wait (aref (ixp-ctx-wait cpu) cand))
             (sig (aref (ixp-ctx-sig cpu) cand)))
        (declare (type (unsigned-byte 8) cand) (type (unsigned-byte 16) wait sig))
        (when (and (< found 0)
                   (/= (logand en (ash 1 cand)) 0)
                   (= (logand wait (logand (lognot sig) #xFFFF)) 0))
          (setq found cand))))
    found))

(defun ixp-ctx-arb (cpu wait-mask resume-pc)
  "Yield current context waiting on WAIT-MASK, saving RESUME-PC and switching round-robin."
  (declare (type ixp cpu) (type (unsigned-byte 16) wait-mask) (type (unsigned-byte 32) resume-pc))
  (let ((cur (logand (ixp-ctx cpu) 7)))
    (declare (type (unsigned-byte 8) cur))
    (setf (aref (ixp-ctx-pc cpu) cur) (wrap 32 resume-pc)
          (aref (ixp-ctx-wait cpu) cur) (logand wait-mask #xFFFF))
    (let ((cand (ixp-pick-runnable cpu cur)))
      (declare (type (signed-byte 32) cand))
      (if (>= cand 0)
          (let ((c (logand cand 7)))
            (declare (type (unsigned-byte 8) c))
            (setf (aref (ixp-ctx-sig cpu) c)
                  (logand (aref (ixp-ctx-sig cpu) c)
                          (logand (lognot (aref (ixp-ctx-wait cpu) c)) #xFFFF))
                  (aref (ixp-ctx-wait cpu) c) 0
                  (ixp-ctx cpu) c
                  (ixp-pc cpu) (aref (ixp-ctx-pc cpu) c)
                  (ixp-npc cpu) (wrap 32 (+ (aref (ixp-ctx-pc cpu) c) 1)))
            (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
            c)
          (progn
            (setf (ixp-halted cpu) 1
                  (ixp-steps cpu) (+ (ixp-steps cpu) 1))
            cur)))))

(defun ixp-ctx-arb-kill (cpu)
  "Terminate current context and switch to next runnable context; halt ME if none remain."
  (declare (type ixp cpu))
  (let ((cur (logand (ixp-ctx cpu) 7)))
    (declare (type (unsigned-byte 8) cur))
    (setf (ixp-ctx-enables cpu) (logand (ixp-ctx-enables cpu) (logand (lognot (ash 1 cur)) #xFF))
          (aref (ixp-ctx-wait cpu) cur) 0)
    (let ((cand (ixp-pick-runnable cpu cur)))
      (declare (type (signed-byte 32) cand))
      (if (>= cand 0)
          (let ((c (logand cand 7)))
            (declare (type (unsigned-byte 8) c))
            (setf (aref (ixp-ctx-sig cpu) c)
                  (logand (aref (ixp-ctx-sig cpu) c)
                          (logand (lognot (aref (ixp-ctx-wait cpu) c)) #xFFFF))
                  (aref (ixp-ctx-wait cpu) c) 0
                  (ixp-ctx cpu) c
                  (ixp-pc cpu) (aref (ixp-ctx-pc cpu) c)
                  (ixp-npc cpu) (wrap 32 (+ (aref (ixp-ctx-pc cpu) c) 1))))
          (setf (ixp-halted cpu) 1))
      (setf (ixp-steps cpu) (+ (ixp-steps cpu) 1))
      (ixp-ctx cpu))))

;;; ---- Declarative core:definsn Table (Canonical 40-bit Microengine v2 Encoding) ------------------
;;; Intel's silicon 40-bit microword bit-field layout is proprietary (:no-public-encoding).
;;; These 26 mutually disjoint 40-bit core:definsn forms expose all Microengine v2 operations
;;; (major opcode [39:34] = 0x00..0x19; 0x1A..0x3F refused) to the generalized solver.

(definsn ixp immed "000000 dbank:3 dreg:7 dmode:1 sign:1 ------ imm16:16"
  (:doc "IMMED: load zero/sign-extended 16-bit immediate")
  (ixp-immed cpu dbank dreg dmode imm16 sign)
  nil)

(definsn ixp immed-w0 "000001 dbank:3 dreg:7 dmode:1 ------- imm16:16"
  (:doc "IMMED_W0: replace low 16 bits [15:0] with imm16")
  (ixp-immed-w0 cpu dbank dreg dmode imm16)
  nil)

(definsn ixp immed-w1 "000010 dbank:3 dreg:7 dmode:1 ------- imm16:16"
  (:doc "IMMED_W1: replace high 16 bits [31:16] with imm16")
  (ixp-immed-w1 cpu dbank dreg dmode imm16)
  nil)

(definsn ixp immed-byte "000011 dbank:3 dreg:7 dmode:1 bidx:2 ------------- imm8:8"
  (:doc "IMMED_B0..B3: replace byte bidx with imm8")
  (ixp-immed-byte cpu dbank dreg dmode bidx imm8)
  nil)

(definsn ixp alu-shf "000100 dbank:3 dreg:7 dmode:1 op:4 shfm:3 shfa:5 sa:4 sb:4 am:1 bm:1 -"
  (:doc "ALU / ALU_SHF: 32-bit ALU with barrel shift on B")
  (let ((a (ixp-gpr-get cpu +bank-a+ sa am))
        (b (ixp-gpr-get cpu +bank-b+ sb bm)))
    (declare (type (unsigned-byte 32) a b))
    (ixp-alu-shf cpu dbank dreg dmode op a b shfm shfa))
  nil)

(definsn ixp ld-field "000101 dbank:3 dreg:7 dmode:1 mask:4 shfb:2 clr:1 sbank:3 sreg:7 smode:1 -----"
  (:doc "LD_FIELD / LD_FIELD_W_CLR: byte-masked field insert")
  (let ((src (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) src))
    (ixp-ld-field cpu dbank dreg dmode mask shfb src clr))
  nil)

(definsn ixp mul-32x32 "000110 dbank:3 dreg:7 dmode:1 sign:1 sa:7 am:1 sb:7 bm:1 ------"
  (:doc "MUL_STEP: 32x32->64 multiply")
  (let ((a (ixp-gpr-get cpu +bank-a+ sa am))
        (b (ixp-gpr-get cpu +bank-b+ sb bm)))
    (declare (type (unsigned-byte 32) a b))
    (ixp-mul-32x32 cpu dbank dreg dmode a b sign))
  nil)

(definsn ixp cam-clear "000111 ----------------------------------"
  (:doc "CAM_CLEAR: reset 16-entry CAM tags, states, and LRU")
  (ixp-cam-clear cpu)
  nil)

(definsn ixp cam-write "001000 entry:4 sbank:3 sreg:7 smode:1 stval:8 -----------"
  (:doc "CAM_WRITE: write tag and state into CAM entry")
  (let ((tag (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) tag))
    (ixp-cam-write cpu entry tag stval))
  nil)

(definsn ixp cam-lookup "001001 dbank:3 dreg:7 dmode:1 sbank:3 sreg:7 smode:1 ------------"
  (:doc "CAM_LOOKUP: associative CAM lookup with LRU update")
  (let* ((tag (ixp-gpr-get cpu sbank sreg smode))
         (res (ixp-cam-lookup cpu tag)))
    (declare (type (unsigned-byte 32) tag res))
    (unless (= dbank +bank-none+)
      (ixp-gpr-set cpu dbank dreg dmode res)))
  nil)

(definsn ixp crc-init "001010 sbank:3 sreg:7 smode:1 -----------------------"
  (:doc "CRC_INIT: initialize CRC remainder from register")
  (let ((seed (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) seed))
    (ixp-crc-init cpu seed))
  nil)

(definsn ixp crc-step "001011 mode:2 nbytes:3 sbank:3 sreg:7 smode:1 ------------------"
  (:doc "CRC_BE/LE/CCITT: feed nbytes into CRC engine")
  (let ((data (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) data))
    (ixp-crc-step cpu mode data nbytes))
  nil)

(definsn ixp lmem-read "001100 dbank:3 dreg:7 dmode:1 lmreg:2 incm:2 disp:11 --------"
  (:doc "LOCAL_CSR_RD / LMEM read with post-increment")
  (let ((sdisp (if (>= disp 1024) (- disp 2048) disp)))
    (declare (type (signed-byte 32) sdisp))
    (ixp-lmem-read cpu dbank dreg dmode lmreg sdisp incm))
  nil)

(definsn ixp lmem-write "001101 lmreg:2 incm:2 disp:11 sbank:3 sreg:7 smode:1 --------"
  (:doc "LMEM write with post-increment")
  (let ((sdisp (if (>= disp 1024) (- disp 2048) disp))
        (val (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (signed-byte 32) sdisp) (type (unsigned-byte 32) val))
    (ixp-lmem-write cpu lmreg sdisp incm val))
  nil)

(definsn ixp sram-read "001110 xfer:7 cnt:4 sig:4 abank:3 areg:7 amode:1 --------"
  (:doc "SRAM[read]: burst read into SRAM transfer registers")
  (let ((addr (ixp-gpr-get cpu abank areg amode)))
    (declare (type (unsigned-byte 32) addr))
    (ixp-sram-read cpu xfer addr cnt sig))
  nil)

(definsn ixp sram-write "001111 xfer:7 cnt:4 sig:4 abank:3 areg:7 amode:1 --------"
  (:doc "SRAM[write]: burst write from SRAM transfer registers")
  (let ((addr (ixp-gpr-get cpu abank areg amode)))
    (declare (type (unsigned-byte 32) addr))
    (ixp-sram-write cpu xfer addr cnt sig))
  nil)

(definsn ixp dram-read "010000 xfer:7 cnt:4 sig:4 abank:3 areg:7 amode:1 --------"
  (:doc "DRAM[read]: burst read into DRAM transfer registers")
  (let ((addr (ixp-gpr-get cpu abank areg amode)))
    (declare (type (unsigned-byte 32) addr))
    (ixp-dram-read cpu xfer addr cnt sig))
  nil)

(definsn ixp dram-write "010001 xfer:7 cnt:4 sig:4 abank:3 areg:7 amode:1 --------"
  (:doc "DRAM[write]: burst write from DRAM transfer registers")
  (let ((addr (ixp-gpr-get cpu abank areg amode)))
    (declare (type (unsigned-byte 32) addr))
    (ixp-dram-write cpu xfer addr cnt sig))
  nil)

(definsn ixp nn-put "010010 sbank:3 sreg:7 smode:1 -----------------------"
  (:doc "NN_PUT: push 32-bit word into Next-Neighbor ring")
  (let ((val (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) val))
    (ixp-nn-put cpu val))
  nil)

(definsn ixp nn-get "010011 dbank:3 dreg:7 dmode:1 -----------------------"
  (:doc "NN_GET: pop 32-bit word from Next-Neighbor ring")
  (ixp-nn-get cpu dbank dreg dmode)
  nil)

(definsn ixp ctx-signal "010100 tctx:3 sig:4 ---------------------------"
  (:doc "CTX_SIGNAL: assert signal bit on target context")
  (ixp-ctx-signal cpu tctx sig)
  nil)

(definsn ixp br-cond "010101 ccode:3 target:16 ---------------"
  (:doc "BR / BR=0 / BR!=0 / BR<0 / BR>=0 / BR_CS / BR_CC")
  (ixp-br-cond cpu ccode target)
  nil)

(definsn ixp br-bit "010110 sbank:3 sreg:7 smode:1 bpos:5 exp:1 target:16 -"
  (:doc "BR_BSET / BR_BCLR: branch on bit test")
  (let ((val (ixp-gpr-get cpu sbank sreg smode)))
    (declare (type (unsigned-byte 32) val))
    (ixp-br-bit cpu val bpos exp target))
  nil)

(definsn ixp ctx-arb "010111 wmask:16 rpca:16 --"
  (:doc "CTX_ARB: yield context waiting on signal mask")
  (ixp-ctx-arb cpu wmask rpca)
  nil)

(definsn ixp ctx-arb-kill "011000 ----------------------------------"
  (:doc "CTX_ARB[kill]: terminate current context")
  (ixp-ctx-arb-kill cpu)
  nil)

(definsn ixp ctx-set-pc "011001 tctx:3 target:16 ---------------"
  (:doc "CTX_SET_PC: set entry PC and enable target context")
  (ixp-ctx-set-pc cpu tctx target)
  nil)

(defun ixp-illegal (cpu insn)
  (declare (type ixp cpu) (type (unsigned-byte 40) insn))
  (setf (ixp-exc cpu) +exc-refused+
        (ixp-fault cpu) (logand insn #xFFFFFFFF))
  nil)

(define-executor ixp-execute ixp :illegal ixp-illegal)
(define-decoder ixp-decode ixp)
