;;;; tests/isa/ixp/sem.lisp - semantic unit tests for Intel IXP2400/IXP2800 Microengine v2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ixp)

(defvar *pass* 0)
(defvar *fail* 0)

(defun chk (name got want)
  (let ((*print-pretty* nil))
    (if (equal got want)
        (incf *pass*)
        (progn
          (format t "FAIL ~A: got ~S want ~S~%" name got want)
          (incf *fail*)))))

;; 1. ixp-immed: zero-extended and sign-extended 16-bit immediates
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-immed cpu +bank-a+ 0 +addr-rel+ #xFFFE 1)
  (chk "immed-sext" (ixp-gpr-get cpu +bank-a+ 0 +addr-rel+) #xFFFFFFFE)
  (ixp-immed cpu +bank-a+ 1 +addr-rel+ #xFFFE 0)
  (chk "immed-zext" (ixp-gpr-get cpu +bank-a+ 1 +addr-rel+) #x0000FFFE))

;; 2. ixp-immed-w1 / ixp-immed-w0 / ixp-immed-byte
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-immed-w1 cpu +bank-a+ 0 +addr-rel+ #x1234)
  (ixp-immed-w0 cpu +bank-a+ 0 +addr-rel+ #x5678)
  (chk "immed-w1w0" (ixp-gpr-get cpu +bank-a+ 0 +addr-rel+) #x12345678)
  (ixp-immed-byte cpu +bank-a+ 0 +addr-rel+ 2 #xAB)
  (chk "immed-byte2" (ixp-gpr-get cpu +bank-a+ 0 +addr-rel+) #x12AB5678))

;; 3. ixp-alu-shf: arithmetic, shifts, saturation, popcount, ffs, flags
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-alu-shf cpu +bank-a+ 0 +addr-rel+ +alu-add+ 10 3 +shf-lsl+ 2)
  (chk "alu-add-lsl" (ixp-gpr-get cpu +bank-a+ 0 +addr-rel+) 22)
  (chk "alu-add-ccz" (ixp-cc-z cpu) 0)
  (ixp-alu-shf cpu +bank-a+ 1 +addr-rel+ +alu-sub+ 5 5 +shf-none+ 0)
  (chk "alu-sub-z" (list (ixp-gpr-get cpu +bank-a+ 1 +addr-rel+) (ixp-cc-z cpu) (ixp-cc-c cpu)) '(0 1 1))
  (ixp-alu-shf cpu +bank-a+ 2 +addr-rel+ +alu-add-sat+ #xFFFFFFF0 #x40 +shf-none+ 0)
  (chk "alu-add-sat" (list (ixp-gpr-get cpu +bank-a+ 2 +addr-rel+) (ixp-cc-c cpu) (ixp-cc-v cpu))
       '(#xFFFFFFFF 1 1))
  (ixp-alu-shf cpu +bank-b+ 0 +addr-rel+ +alu-popcount+ 0 #xF0F00F0F +shf-none+ 0)
  (chk "alu-popcount" (ixp-gpr-get cpu +bank-b+ 0 +addr-rel+) 16)
  (ixp-alu-shf cpu +bank-b+ 1 +addr-rel+ +alu-ffs+ 0 #x00100000 +shf-none+ 0)
  (chk "alu-ffs" (ixp-gpr-get cpu +bank-b+ 1 +addr-rel+) 20)
  (ixp-alu-shf cpu +bank-b+ 2 +addr-rel+ +alu-b+ 0 #x00000001 +shf-ror+ 4)
  (chk "alu-ror4" (ixp-gpr-get cpu +bank-b+ 2 +addr-rel+) #x10000000))

;; 4. ixp-ld-field: byte-lane extraction with clear-p=0 and clear-p=1
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-gpr-set cpu +bank-a+ 0 +addr-rel+ #x11223344)
  (ixp-ld-field cpu +bank-a+ 0 +addr-rel+ #b0110 0 #xAABBCCDD 0)
  (chk "ld-field-merge" (ixp-gpr-get cpu +bank-a+ 0 +addr-rel+) #x11BBCC44)
  (ixp-ld-field cpu +bank-a+ 1 +addr-rel+ #b0001 2 #x4511003C 1)
  (chk "ld-field-w-clr" (ixp-gpr-get cpu +bank-a+ 1 +addr-rel+) #x00000011))

;; 5. ixp-mul-32x32: unsigned and signed 32x32 -> 64-bit mul-hi:mul-lo
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-mul-32x32 cpu +bank-a+ 0 +addr-rel+ #x10000000 #x00000020 0)
  (chk "mul-unsigned" (list (ixp-mul-lo cpu) (ixp-mul-hi cpu)) '(0 2))
  (ixp-mul-32x32 cpu +bank-a+ 1 +addr-rel+ #xFFFFFFFE #x00000003 1)
  (chk "mul-signed" (list (ixp-mul-lo cpu) (ixp-mul-hi cpu)) '(#xFFFFFFFA #xFFFFFFFF)))

;; 6. CAM clear, write, hit, LRU miss eviction
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-cam-clear cpu)
  (ixp-cam-write cpu 3 #xC0A80101 5)
  (chk "cam-hit" (ixp-cam-lookup cpu #xC0A80101) #xAB)
  (chk "cam-miss-lru" (< (ixp-cam-lookup cpu #xDEADBEEF) 16) t))

;; 7. Hardware CRC-32-LE ("1234" -> #x9BE3E0A3) and CRC-32-BE
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-crc-init cpu #xFFFFFFFF)
  (let ((c (ixp-crc-step cpu +crc-32-le+ #x31323334 4)))
    (chk "crc32-le" (logxor c #xFFFFFFFF) #x9BE3E0A3))
  (ixp-crc-init cpu #xFFFFFFFF)
  (chk "crc32-be" (ixp-crc-step cpu +crc-32-be+ #xDEADBEEF 4) #x81DA1A18))

;; 8. Local memory read/write with post-increment + range exception
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (ixp-lmem-write cpu 0 0 1 #xDEAD1234)
  (chk "lmem-addr-after-w" (aref (ixp-lm-addr cpu) 0) 1)
  (ixp-lmem-read cpu +bank-a+ 3 +addr-rel+ 0 -1 1)
  (chk "lmem-read-back" (list (ixp-gpr-get cpu +bank-a+ 3 +addr-rel+) (aref (ixp-lm-addr cpu) 0))
       '(#xDEAD1234 2))
  (ixp-lmem-read cpu +bank-a+ 4 +addr-rel+ 0 640 0)
  (chk "lmem-oob-exc" (ixp-exc cpu) +exc-lmem-range+))

;; 9. SRAM/DRAM wide-memory transfers, NN FIFO, branches, and 2-context ctx_arb
(let ((cpu (make-ixp)))
  (ixp-reset cpu)
  (setf (aref (ixp-sram-wr cpu) 0) #xCAFEBABE)
  (ixp-sram-write cpu 0 #x100 1 4)
  (ixp-sram-read cpu 0 #x100 1 5)
  (chk "sram-xfer-sig" (list (aref (ixp-sram-rd cpu) 0) (logand (aref (ixp-ctx-sig cpu) 0) #x30))
       '(#xCAFEBABE #x30))
  (ixp-nn-put cpu #x11112222)
  (ixp-nn-put cpu #x33334444)
  (chk "nn-fifo" (list (ixp-nn-get cpu +bank-b+ 0 +addr-rel+)
                       (ixp-nn-get cpu +bank-b+ 1 +addr-rel+))
       '(#x11112222 #x33334444))
  (ixp-ctx-set-pc cpu 1 #x20)
  (ixp-ctx-arb cpu 4 #x10)
  (chk "arb-to-ctx1" (ixp-ctx cpu) 1)
  (ixp-ctx-signal cpu 0 2)
  (ixp-ctx-arb-kill cpu)
  (chk "arb-back-to-ctx0" (list (ixp-ctx cpu) (ixp-pc cpu) (ixp-halted cpu)) '(0 #x10 0))
  (ixp-ctx-arb-kill cpu)
  (chk "arb-kill-halt" (ixp-halted cpu) 1))

(let ((*print-pretty* nil))
  (format t "ixp_sem: ~D checks, ~D failed~%" (+ *pass* *fail*) *fail*))
(when (/= *fail* 0) (error "ixp_sem failed"))
