;;;; cevax_sem.lisp - Semantic checks for CEVA-X DSP ISA model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

;;; 1. 16-byte line reversal mapping (lmap) and physical instruction layout
(want "lmap(0x0) = 0xE" (cevax-lmap 0) #xE)
(want "lmap(0xE) = 0x0" (cevax-lmap #xE) 0)
(want "lmap(0x12) = 0x1C" (cevax-lmap #x12) #x1C)
(want "lmap(lmap(0x2A)) roundtrip" (cevax-lmap (cevax-lmap #x2A)) #x2A)

;;; 2. Scalar 32-bit moves, ALU, MAC, shifts, logic, predicates & store saturation
(let ((cpu (setup '((s.mov #x12345678 a0)
                    (s.mov #x00000010 a1)
                    (m0.add a0 a1 a2)
                    (m0.sub a2 a1 a3)
                    (m0.add a3 5 a4)
                    (s.shift.lg a1 -2 a5)
                    (m0.neg a1 a6)
                    (m0.abs a6 a7)
                    (sc.mov #x1000 r0)
                    (ls0.st a4 (r0)+)
                    ;; Test saturation on store when modg = 0: +0x7FFFFFFF + 0x10 -> 0x8000000F (40-bit) -> clamps to 0x7FFFFFFF
                    (s.mov #x7FFFFFFF a8)
                    (m0.add a8 a1 a9)
                    (ls0.st a9 (r0))
                    ;; Disable store saturation via modg = #x1B, store wraps cleanly to #x8000000F
                    (s.mov #x1B modg)
                    (ls0.st a9 (r0))
                    ;; 16x16 MAC: a10 = 0x00030004 (lo=4, hi=3), a11 = 0x00050006 (lo=6, hi=5) -> 4*6 + 3*5 = 39
                    (s.mov #x00030004 a10)
                    (s.mov #x00050006 a11)
                    (m0.mpy a10l a11l a12)
                    (m0.mac a10h a11h a12)
                    (halt)))))
  (steps cpu 10)
  (want "S.mov #imm32 a0" (cevax-a-get cpu 0) #x12345678)
  (want "M0.add a0+a1" (cevax-a-get cpu 2) #x12345688)
  (want "M0.sub a2-a1" (cevax-a-get cpu 3) #x12345678)
  (want "M0.add #5" (cevax-a-get cpu 4) #x1234567D)
  (want "S.shift.lg -2" (cevax-a-get cpu 5) 4)
  (want "M0.abs(M0.neg a1)" (cevax-a-get cpu 7) #x10)
  (want "LS0.st + inc dmem" (mem-read 32 #x1000 :little) #x1234567D)
  (want "LS0.st post-inc r0" (aref (cevax-r cpu) 0) #x1004)
  (steps cpu 3)
  (want "sat on store clamps 40b->7FFFFFFF" (mem-read 32 #x1004 :little) #x7FFFFFFF)
  (steps cpu 2)
  (want "modg=#x1B disables sat -> 8000000F" (mem-read 32 #x1004 :little) #x8000000F)
  (cevax-run cpu 20)
  (want "M0.mpy + M0.mac 4*6+3*5=39" (cevax-a-get cpu 12) 39))

;;; 3. Predicated store, BKREP loop (lci0 + 1 passes), CALL/RET, CPM DMA
(let ((cpu (setup '(start
                    (s.mov #x1B modg)
                    (sc.mov 0 r1)
                    (sc.cmpzs.eq r1 prs0)
                    (sc.mov #x2000 r2)
                    (s.mov #xCAFEBABE a0)
                    (ls0.st a0 (r2)+ prs0)   ; taken -> stores, r2 = #x2004
                    (sc.cmpzs.neq r1 prs0)   ; prs0 = 0
                    (ls0.st a0 (r2)+ prs0)   ; skipped -> no store, r2 stays #x2004
                    ;; Loop 4 times (lci0 = 3 -> 3 + 1 passes), add 10 each iteration
                    (s.mov 3 a2)
                    (sq.mov a2 lci0)
                    (s.mov 0 a3)
                    (s.mov 10 a4)
                    (sq.bkrep lci0 loop_end)
                    (m0.add a3 a4 a3)
                    loop_end
                    ;; CPM Data DMA: ext #x3000 -> int dmem #x400 (16 bytes), then int #x400 -> ext #x3100
                    (sc.mov #x3000 r0)
                    (sc.mov #x400 r1)
                    (sc.mov #x1C000010 r3)
                    (sc.mov #x1C r4) (sc.out.cpm r0 (r4))
                    (sc.mov #x20 r4) (sc.out.cpm r1 (r4))
                    (sc.mov #x24 r4) (sc.out.cpm r3 (r4))
                    (sc.in.cpm (r4) g1)
                    (halt)))))
  (mem-write 32 #x3000 #x11223344 :little)
  (mem-write 32 #x3004 #x55667788 :little)
  (cevax-run cpu 80)
  (want "predicated store writes" (mem-read 32 #x2000 :little) #xCAFEBABE)
  (want "false predicated store skips r2 inc" (aref (cevax-r cpu) 2) #x2004)
  (want "bkrep (lci0=3 -> 4 passes) * 10 = 40" (cevax-a-get cpu 3) 40)
  (want "CPM DDMA ext->dmem[0x400]" (cevax-dmem-read32 cpu #x400) #x11223344)
  (want "CPM DDMA ext->dmem[0x404]" (cevax-dmem-read32 cpu #x404) #x55667788)
  (want "CPM DDMA busy bit 29 clear" (logand (aref (cevax-g cpu) 1) (ash 1 29)) 0))

;;; 4. Dual-VU 16x32-bit vector load/ALU/fill/shift/store
(let ((cpu (setup '((s.mov #x1B modg)
                    (sc.mov #x4000 r0)
                    (sc.mov #x4100 r1)
                    (sc.mov #x4200 r2)
                    (ls0.vlddw (r0) vi0)
                    (vb.vmovi 1 vc0)
                    (vb.vfill vc0 vi1)
                    (vb.vadd32 vi0 vi1 vi2)
                    (vb.vshift.lg vi2 vc0 vi3)
                    (ls0.vstdw vi3 (r2))
                    (halt)))))
  (dotimes (i 16)
    (mem-write 32 (+ #x4000 (* i 4)) (+ 100 i) :little))
  (cevax-run cpu 40)
  (want "vadd32 + vshift.lg lane 0" (mem-read 32 #x4200 :little) (ash 101 1))
  (want "vadd32 + vshift.lg lane 15" (mem-read 32 #x423C :little) (ash 116 1)))

(summary)
(unless (= *fails* 0)
  (error "CEVA-X semantic checks failed: ~D" *fails*))
