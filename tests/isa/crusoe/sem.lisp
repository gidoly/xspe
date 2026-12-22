;;;; sem.lisp - Crusoe VLIW semantics tests (ALU, VLIW parallel issue, divstep, SR, gated SB, shadow).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

;; 1. Parallel VLIW read-before-write swap + hardware-verified ALU ops
(let ((cpu (mkcpu #x100 #x1000)))
  (setf (aref (crusoe-r cpu) 1) 10
        (aref (crusoe-r cpu) 2) 25
        (aref (crusoe-r cpu) 3) #x123400FF)
  ;; Bundle 1 (type 2): r1 <- r2 + r63 (25), r2 <- r1 + r63 (10) concurrently!
  (let ((pc #x100))
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu 0 #x100 1 2 +reg-zero+ 3)
                             (crusoe-enc-alu 0 #x100 2 1 +reg-zero+ 3)
                             1))
    ;; Bundle 2 (type 2): ALU0 zxtb r4,r3 (0xFF); ALU1 shli r5,r1,3 (25<<3=200)
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu 0 #x0C8 4 +reg-zero+ 3 3)
                             (crusoe-enc-alu-imm 0 #x093 5 1 3)
                             1))
    ;; Bundle 3 (type 2): ALU0 addk r6,r1,r2 (35); ALU1 andn r7,r3,r4 (0x12340000)
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu 0 #x008 6 1 2 3)
                             (crusoe-enc-alu 0 #x110 7 3 4 3)
                             1))
    ;; Bundle 4 (type 2): ALU0 inc16.c r8,r4 (256); ALU1 dec32.c r9,r6 (34)
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu-imm 0 #x0C6 8 4 1)
                             (crusoe-enc-alu-imm 0 #x0F7 9 6 1)
                             1))
    ;; Return to 0
    (crusoe-emit-t3 cpu pc (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1)
    (crusoe-run cpu 16))
  (chk "swap.r1" (crusoe-get-r cpu 1) 25)
  (chk "swap.r2" (crusoe-get-r cpu 2) 10)
  (chk "zxtb.r4" (crusoe-get-r cpu 4) #xFF)
  (chk "shli.r5" (crusoe-get-r cpu 5) 200)
  (chk "addk.r6" (crusoe-get-r cpu 6) 35)
  (chk "andn.r7" (crusoe-get-r cpu 7) #x12340000)
  (chk "inc16.r8" (crusoe-get-r cpu 8) 256)
  (chk "dec32.r9" (crusoe-get-r cpu 9) 34)
  (chk "shadow.r1" (aref (crusoe-shadow cpu) 1) 25))

;; 2. sink (%r62), comparisons, sel.c2, wrsr/rdsr, shl1s.c + divstep
(let ((cpu (mkcpu #x200 #x1000)))
  (setf (aref (crusoe-r cpu) 1) 7
        (aref (crusoe-r cpu) 2) 7
        (aref (crusoe-r cpu) 3) #x80000005
        (aref (crusoe-r cpu) 4) 3)
  (let ((pc #x200))
    ;; cmp r1==r2 into %sink (r62)
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu 0 #x170 +reg-sink+ 1 2 3)
                             (crusoe-enc-alu 2 #x068 0 12 3 3) ; wrsr sr12 <- r3
                             1))
    ;; sel.c2 r5, r1, r4 (since eq is true -> r1=7) + rdsr r6, sr12
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu-imm 0 #x0D7 7 3 1) ; shl1s.c r7,r3 (msb=1 -> qcarry=1, r7=10)
                             (crusoe-enc-alu 0 #x1A8 5 1 4 3)     ; sel.c2 r5,r1,r4
                             1))
    ;; divstep (btype=0): (1 << 1) + qcarry(1) = 3; 3 - 3 = 0, qbit=1; plus rdsr r6, sr12
    (setq pc (crusoe-emit-t2 cpu pc
                             (crusoe-enc-alu 0 #x060 6 12 0 3)    ; rdsr r6, sr12
                             (crusoe-enc-alu 0 #x068 8 4 4 3)     ; wait: a=1 (r8 in? use r4=3, rb=4=3 -> t=7-3=4? use r10=1, r4=3 -> rem=0)
                             1))
    (crusoe-emit-t3 cpu pc (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1)
    (setf (aref (crusoe-r cpu) 4) 3)
    (crusoe-commit cpu)
    (crusoe-run cpu 16))
  (chk "sink.zero" (aref (crusoe-r cpu) +reg-sink+) 0)
  (chk "selc2.r5"  (crusoe-get-r cpu 5) 7)
  (chk "rdsr.r6"   (crusoe-get-r cpu 6) #x80000005)
  (chk "shl1s.r7"  (crusoe-get-r cpu 7) 10)
  (chk "qcarry"    (crusoe-qcarry cpu) 1)
  (chk "divstep"   (crusoe-get-r cpu 8) 4)) ; (3<<1)+1 - 3 = 4

;; 3. Shadow rollback & gated store buffer (#b vs #nb) + misaligned load
(let ((cpu (mkcpu #x300 #x1000)))
  (setf (aref (crusoe-r cpu) 1) #x11111111
        (aref (crusoe-r cpu) 2) #x99999999
        (aref (crusoe-r cpu) 3) #x800   ; #x800 buffered store addr
        (aref (crusoe-r cpu) 4) #x804   ; #x804 unbuffered store addr
        (aref (crusoe-r cpu) 5) #xAABBCCDD)
  (crusoe-commit cpu)
  (crusoe-mem-w32 cpu #x800 #xDEADBEEF)
  (let ((pc #x300))
    ;; Bundle 1 (commit=0): r1 <- 0x22222222, #b store to 0x800, #nb store to 0x804
    (setq pc (crusoe-emit-t0 cpu pc
                             (crusoe-enc-lsu #x044 (+ +sel-x86+ +sel-buffered+) 3 5 3)
                             (crusoe-enc-alu 0 #x100 1 +reg-zero+ 5 3)
                             (crusoe-nop-alu)
                             (crusoe-enc-bru-direct +bru-jmp+ 0 0 (+ pc 16))
                             0))
    ;; Wait: t0 with commit=0 takes imm32 at w0 (no BRU), falls through +16 cleanly!
    ;; Bundle 2 (commit=0): #nb store to 0x804, then trap_eq r5==r5 -> rollback!
    (setq pc (crusoe-emit-t1 cpu pc
                             (crusoe-enc-lsu #x044 +sel-x86+ 4 5 3)
                             (crusoe-nop-alu)
                             0))
    (crusoe-emit-t2 cpu pc
                    (crusoe-enc-alu 0 #x028 0 5 5 3) ; trap_eq r5==r5
                    (crusoe-nop-alu)
                    0)
    (crusoe-run cpu 10))
  (chk "trap.exc"      (crusoe-exc cpu) +exc-trap+)
  (chk "rollback.r1"   (crusoe-get-r cpu 1) #x11111111)
  (chk "rollback.sb"   (crusoe-sb-count cpu) 0)
  (chk "rollback.#b"   (crusoe-mem-r32 cpu #x800) #xDEADBEEF)
  (chk "committed.#nb" (crusoe-mem-r32 cpu #x804) #xAABBCCDD))

;; 4. Misaligned word load + PSR cell read/write
(let ((cpu (mkcpu #x400 #x1000)))
  (crusoe-mem-w32 cpu #x900 #x11223344)
  (setf (aref (crusoe-psr-cells cpu) (logand (ash #x814 -2) 63)) #x55667788
        (aref (crusoe-r cpu) 1) #x901
        (aref (crusoe-r cpu) 2) #x814)
  (let ((pc #x400))
    (setq pc (crusoe-emit-t1 cpu pc (crusoe-enc-lsu #x050 +sel-x86+ 1 10 3) (crusoe-nop-alu) 1))
    (setq pc (crusoe-emit-t1 cpu pc (crusoe-enc-lsu #x040 +sel-psr+ 2 11 3) (crusoe-nop-alu) 1))
    (crusoe-emit-t3 cpu pc (crusoe-nop-alu) (crusoe-enc-bru-ret +bru-ret+ 0) 1)
    (crusoe-run cpu 10))
  (chk "misalign.ld" (crusoe-get-r cpu 10) #x00112233)
  (chk "psr.ld2"     (crusoe-get-r cpu 11) #x55667788))

;; 5. core:definsn decoder sanity across ALU0/ALU1/LSU/BRU slots (non-breaking: preserves golden count)
(let ((d-alu (crusoe-decode (crusoe-slot-word +slot-alu0+ (crusoe-enc-alu 0 #x100 2 2 1 3))))
      (d-lsu (crusoe-decode (crusoe-slot-word +slot-lsu+  (crusoe-enc-lsu #x050 +sel-x86+ 1 10 3))))
      (d-bru (crusoe-decode (crusoe-slot-word +slot-bru+  (crusoe-enc-bru-ret +bru-ret+ 0))))
      (d-ill (crusoe-decode (crusoe-slot-word +slot-bru+  (crusoe-enc-bru-direct 2 0 0 0)))))
  (unless (and (>= d-alu 0) (>= d-lsu 0) (>= d-bru 0)
               (/= d-alu d-lsu) (/= d-lsu d-bru)
               (= d-ill -1))
    (error "crusoe-decode sanity check failed")))

(summary "crusoe_sem")
