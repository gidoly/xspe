;;;; sem.lisp - VideoCore IV 16/32/48-bit scalar, memory, ALU, and FPU semantics tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(let ((cpu (make-vc4-cpu)))
  ;; 16-bit ALU + CMP/CMN/BTEST + LDM/STM + LDSB + VERSION + CB
  (vc4-start cpu #x1000)
  (vc4-exec-bytes cpu (vc4-assemble '((imm16 mov r0 10) (imm16 add r0 5))) #x1000)
  (vc4-step cpu)
  (check-eq "imm16 mov+add" (vc4-reg cpu 0) 15)

  (vc4-set-reg cpu 1 3)
  (vc4-exec-bytes cpu (vc4-assemble '((alu16 cmp r0 r1))) #x1000) ; 15 - 3 -> C=0, gt
  (check-true "cmp gt" (vc4-cond-p (vc4-sr cpu) 12))
  (vc4-exec-bytes cpu (vc4-assemble '((alu16 cmp r1 r0))) #x1000) ; 3 - 15 -> C=1 (lo/cs)
  (check-true "cmp lo/cs" (vc4-cond-p (vc4-sr cpu) 2))

  (vc4-exec-bytes cpu (vc4-assemble '((alu16 btest r0 r1))) #x1000) ; bit 3 of 15 = 1 -> Z=0
  (check-true "btest bit3 set -> ne" (vc4-cond-p (vc4-sr cpu) 1))

  ;; LDM/STM stack
  (vc4-set-reg cpu 25 #x4000) ; sp
  (vc4-set-reg cpu 6 #x1111)
  (vc4-set-reg cpu 7 #x2222)
  (vc4-set-reg cpu 26 #x1234) ; lr
  (vc4-exec-bytes cpu (vc4-assemble '((stm 1 1 t))) #x1000) ; push lr, r7, r6
  (check-eq "stm sp" (vc4-reg cpu 25) #x3FF4)
  (vc4-set-reg cpu 6 0) (vc4-set-reg cpu 7 0)
  (vc4-exec-bytes cpu (vc4-assemble '((ldm 1 1 t))) #x1000) ; pop r6, r7, pc
  (check-eq "ldm r6" (vc4-reg cpu 6) #x1111)
  (check-eq "ldm r7" (vc4-reg cpu 7) #x2222)
  (check-eq "ldm pc" (vc4-cpu-pc cpu) #x1234)
  (check-eq "ldm sp" (vc4-reg cpu 25) #x4000)

  ;; LDSB (ww=3, st=1 in 16-bit 0000 1 ww st s:4 d:4) -> h0 = 0x0F10 (rs=r1, rd=r0)
  (vc4-wr8 #x5000 #xFE)
  (vc4-set-reg cpu 1 #x5000)
  (vc4-exec-bytes cpu (vc4-assemble '((stw r0 r1 3))) #x1000)
  (check-eq "ldsb -2" (vc4-reg cpu 0) #xFFFFFFFE)

  ;; VERSION, CBCLR/CBADD, EI/DI/USER
  (vc4-exec-bytes cpu (vc4-assemble '((ver r2))) #x1000)
  (check-eq "version" (vc4-reg cpu 2) #x04000000)
  (vc4-exec-bytes cpu '(#x07 #x00 #x08 #x00) #x1000) ; cbadd1 + cbadd2
  (vc4-step cpu)
  (check-eq "cbadd" (logand (ash (vc4-sr cpu) -4) 3) 3)
  (vc4-exec-bytes cpu '(#x06 #x00) #x1000) ; cbclr
  (check-eq "cbclr" (logand (ash (vc4-sr cpu) -4) 3) 0)

  ;; 32-bit ADDCMPB, ALU32, COND32 (mulhd, div, saturation, count, msb, brev, bmask, signext)
  (vc4-set-reg cpu 0 3)
  (vc4-exec-bytes cpu (vc4-assemble '((addcmpbi gt r0 -1 1 #x1020))) #x1000) ; r0=2 > 1 -> branch
  (check-eq "addcmpbi r0" (vc4-reg cpu 0) 2)
  (check-eq "addcmpbi pc" (vc4-cpu-pc cpu) #x1020)

  (vc4-set-reg cpu 3 #x80000000)
  (vc4-set-reg cpu 4 4)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 mulhd.ss al r5 r3 r4 nil))) #x1000)
  (check-eq "mulhd.ss" (vc4-reg cpu 5) #xFFFFFFFE)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 mulhd.uu al r5 r3 r4 nil))) #x1000)
  (check-eq "mulhd.uu" (vc4-reg cpu 5) 2)

  (vc4-set-reg cpu 3 #xFFFFFFEC) ; -20
  (vc4-set-reg cpu 4 3)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 div.ss al r5 r3 r4 nil))) #x1000)
  (check-eq "div.ss -20/3" (vc4-reg cpu 5) #xFFFFFFFA) ; -6
  (vc4-set-reg cpu 3 #x7FFFFFF0)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 adds al r5 r3 31 t))) #x1000)
  (check-eq "adds sat" (vc4-reg cpu 5) #x7FFFFFFF)
  (vc4-set-reg cpu 3 #x00010000)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 clipsh al r5 r3 r3 nil))) #x1000)
  (check-eq "clipsh" (vc4-reg cpu 5) #x7FFF)
  (vc4-set-reg cpu 3 #x0F0F0001)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 count al r5 r3 r3 nil))) #x1000)
  (check-eq "count" (vc4-reg cpu 5) 9)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 msb al r5 r3 r3 nil))) #x1000)
  (check-eq "msb" (vc4-reg cpu 5) 27)
  (vc4-set-reg cpu 3 #xB2) ; 1011_0010 -> rev8 = 0100_1101 = 4Dh
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 brev al r5 r3 8 t))) #x1000)
  (check-eq "brev" (vc4-reg cpu 5) #x4D)
  (vc4-exec-bytes cpu (vc4-assemble '((cond32 signext al r5 r3 8 t))) #x1000)
  (check-eq "signext 8" (vc4-reg cpu 5) #xFFFFFFB2)

  ;; 32-bit pre-decrement / post-increment memory access & mov pd, ra
  (vc4-set-reg cpu 1 #x6004)
  (vc4-set-reg cpu 2 #xAABBCCDD)
  ;; st.al r2, (--r1): h0=1010 0100 00 1 00010 = #xA422, h1=00001 1110 00 00000 = #x0F00
  (vc4-exec-bytes cpu '(#x22 #xA4 #x00 #x0F) #x1000)
  (check-eq "predec r1" (vc4-reg cpu 1) #x6000)
  (check-eq "predec mem" (vc4-rd32 #x6000) #xAABBCCDD)
  ;; ld.al r3, (r1++): h0=1010 0101 00 0 00011 = #xA503, h1=00001 1110 00 00000 = #x0F00
  (vc4-exec-bytes cpu '(#x03 #xA5 #x00 #x0F) #x1000)
  (check-eq "postinc r3" (vc4-reg cpu 3) #xAABBCCDD)
  (check-eq "postinc r1" (vc4-reg cpu 1) #x6004)

  ;; mov p5, r2 (#xCC05 #x0002) and mov r4, p5 (#xCC24 #x0005)
  (vc4-exec-bytes cpu '(#x05 #xCC #x02 #x00) #x1000)
  (check-eq "mov p5, r2" (aref (vc4-cpu-preg cpu) 5) #xAABBCCDD)
  (vc4-exec-bytes cpu '(#x24 #xCC #x05 #x00) #x1000)
  (check-eq "mov r4, p5" (vc4-reg cpu 4) #xAABBCCDD)

  ;; 32-bit Scalar FPU: fadd.al r2, r1, float6(1.0) & fcmp.al & ftrunc
  (vc4-set-reg cpu 1 #x40000000) ; 2.0f
  ;; fadd.al (fop=0) d=2 a=1 cc=14(al) i6=#x0C(1.0f): h0=1100 100 0000 00010 = #xC802, h1=00001 1110 1 001100 = #x0F4C
  (vc4-exec-bytes cpu '(#x02 #xC8 #x4C #x0F) #x1000)
  (check-eq "fadd 2+1=3" (vc4-reg cpu 2) #x40400000)
  ;; ftrunc.al r3, r2, sasl 1 -> (int)(3.0 * 2) = 6: h0=1100 101 0 000 00011 = #xCA03, h1=00010 1110 1 000001 = #x1741
  (vc4-exec-bytes cpu '(#x03 #xCA #x41 #x17) #x1000)
  (check-eq "ftrunc 3*2=6" (vc4-reg cpu 3) 6)

  ;; 48-bit ALU48 & J48
  (vc4-exec-bytes cpu (vc4-assemble '((alu48 mov r8 #xDEAD1234) (j48 #x2000))) #x1000)
  (vc4-step cpu)
  (check-eq "alu48" (vc4-reg cpu 8) #xDEAD1234)
  (check-eq "j48"   (vc4-cpu-pc cpu) #x2000)

  ;; core:definsn decoder sanity (NOP=#x0001, ALU32=#xB001, J48=#xE000, illegal=#xF000)
  (check-true "dec-nop"   (>= (vc4-decode #x0001) 0))
  (check-true "dec-alu32" (>= (vc4-decode #xB001) 0))
  (check-true "dec-j48"   (>= (vc4-decode #xE000) 0))
  (check-true "dec-diff"  (/= (vc4-decode #x0001) (vc4-decode #xE000)))
  (check-eq   "dec-ill"   (vc4-decode #xF000) -1))

(finish-suite "videocore_sem")
