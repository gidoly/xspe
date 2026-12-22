;;;; sem.lisp - Vivante GCxxx float/vec4, integer/bitwise, amode, control, and memory tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vivante)

(let ((gpu (make-viv-gpu)))
  (viv-start gpu 0)
  ;; Float MOV, ADD, MUL, MAD, SAT, NEG/ABS, SWIZZLE
  (viv-set-uniform gpu 0 0 #x3F800000) ; u0.x = 1.0
  (viv-set-uniform gpu 0 1 #x40000000) ; u0.y = 2.0
  (viv-set-uniform gpu 0 2 #x40400000) ; u0.z = 3.0
  (viv-set-uniform gpu 0 3 #x40800000) ; u0.w = 4.0
  (viv-exec-insn gpu '(mov t0 void void u0.wzyx))
  (check-eq "mov swiz wzyx[0]=4.0" (viv-read-temp gpu 0 0) #x40800000)
  (check-eq "mov swiz wzyx[3]=1.0" (viv-read-temp gpu 0 3) #x3F800000)

  (viv-exec-insn gpu '(add t1 t0 void u0)) ; [4+1=5, 3+2=5, 2+3=5, 1+4=5]
  (check-eq "add f32 4+1=5.0" (viv-read-temp gpu 1 0) #x40A00000)
  (check-eq "add f32 1+4=5.0" (viv-read-temp gpu 1 3) #x40A00000)

  (viv-exec-insn gpu '(mad.sat t2.xy t0.xy u0.xy -u0.xy)) ; x: 4*1 - 1 = 3 -> sat 1.0
  (check-eq "mad.sat clamp 1.0" (viv-read-temp gpu 2 0) #x3F800000)

  ;; DP2, DP3, DP4, RCP, RSQ, SQRT, FLOOR, CEIL, FRC
  (viv-exec-insn gpu '(dp3 t3.x u0.xyz u0.xyz void)) ; 1*1 + 2*2 + 3*3 = 14.0
  (check-eq "dp3 14.0" (viv-read-temp gpu 3 0) #x41600000)
  (viv-exec-insn gpu '(dp4 t3.y u0 u0 void)) ; 1 + 4 + 9 + 16 = 30.0
  (check-eq "dp4 30.0" (viv-read-temp gpu 3 1) #x41F00000)
  (viv-exec-insn gpu '(rcp t3.z void void u0.yyyy)) ; 1/2.0 = 0.5
  (check-eq "rcp 0.5" (viv-read-temp gpu 3 2) #x3F000000)
  (viv-exec-insn gpu '(rsq t3.w void void u0.wwww)) ; 1/sqrt(4.0) = 0.5
  (check-eq "rsq 0.5" (viv-read-temp gpu 3 3) #x3F000000)
  (viv-set-uniform gpu 1 0 #x40200000) ; u1.x = 2.5
  (viv-exec-insn gpu '(frc t4.x void void u1.xxxx)) ; 0.5
  (check-eq "frc 2.5=0.5" (viv-read-temp gpu 4 0) #x3F000000)
  (viv-exec-insn gpu '(floor t4.y void void u1.xxxx)) ; 2.0
  (check-eq "floor 2.5=2.0" (viv-read-temp gpu 4 1) #x40000000)
  (viv-exec-insn gpu '(ceil t4.z void void u1.xxxx)) ; 3.0
  (check-eq "ceil 2.5=3.0" (viv-read-temp gpu 4 2) #x40400000)

  ;; SELECT.<cond> & SET.<cond>
  (viv-exec-insn gpu '(select.lt t4.w u0.xxxx u0.zzzz u0.wwww)) ; 1 < 3 -> pick src1 (3.0)
  (check-eq "select.lt" (viv-read-temp gpu 4 3) #x40400000)
  (viv-exec-insn gpu '(set.gt t5.x u0.zzzz u0.xxxx void)) ; 3 > 1 -> 1.0
  (check-eq "set.gt" (viv-read-temp gpu 5 0) #x3F800000)

  ;; Integer & Bitwise ops + AMODE
  (viv-write-temp gpu 6 0 12)
  (viv-write-temp gpu 6 1 #xFFFFFFFB) ; -5
  (viv-write-temp gpu 6 2 3)
  (viv-exec-insn gpu '(imullo0.s32 t7.x t6.xxxx t6.yyyy)) ; 12 * -5 = -60
  (check-eq "imullo0 -60" (viv-read-temp gpu 7 0) (wrap 32 -60))
  (viv-exec-insn gpu '(imadlo0.u32 t7.y t6.xxxx t6.zzzz t6.zzzz)) ; 12 * 3 + 3 = 39
  (check-eq "imadlo0 39" (viv-read-temp gpu 7 1) 39)
  (viv-exec-insn gpu '(popcount.u32 t7.z void void t7.yyyy)) ; popcount(39 = 0x27 = 100111) = 4
  (check-eq "popcount" (viv-read-temp gpu 7 2) 4)
  (viv-exec-insn gpu '(leadzero.u32 t7.w void void t7.zzzz)) ; clz(4) = 29
  (check-eq "leadzero" (viv-read-temp gpu 7 3) 29)
  (viv-write-temp gpu 8 0 1)
  (viv-exec-insn gpu '(movai.s32 a0.x void void t8.xxxx)) ; a0.x = 1
  (check-eq "movai a0.x" (aref (viv-gpu-addr gpu) 0) 1)
  (viv-write-temp gpu 9 0 #x11223344)
  (viv-write-temp gpu 10 0 #xAABBCCDD)
  ;; Read t10 via r=9 + a0.x (amode = 1)
  (viv-exec-insn gpu (list 'mov (list :reg 11 :comps 1) nil nil (list :rgroup 0 :reg 9 :amode 1 :swiz 0)))
  (check-eq "amode add_a_x" (viv-read-temp gpu 11 0) #xAABBCCDD)

  ;; LOAD / STORE / ATOM_ADD & CALL/RET/TEXKILL
  (viv-write-temp gpu 12 0 #x4000)
  (viv-exec-insn gpu '(store.u32 t12.x t12.xxxx void t10))
  (check-eq "store mem" (viv-rd32 #x4000) #xAABBCCDD)
  (viv-write-temp gpu 13 0 5)
  (viv-wr32 #x4010 100)
  (viv-write-temp gpu 14 0 #x4010)
  (viv-exec-insn gpu '(atom_add.u32 t15.x t14.xxxx void t13.xxxx))
  (check-eq "atom_add old" (viv-read-temp gpu 15 0) 100)
  (check-eq "atom_add new" (viv-rd32 #x4010) 105)
  (viv-exec-insn gpu '(texkill void void void void))
  (check-eq "texkill" (viv-gpu-killed gpu) 1)

  ;; core:definsn decoder sanity (NOP=#x00, ADD=#x01, DP2=#x73 via viv-pack-insn, illegal=#x7F)
  (let* ((dp2-ws (viv-encode :op 'dp2 :dst 't1.x :src0 't0.xy :src1 'u0.xy))
         (dp2-hdr (viv-pack-insn (first dp2-ws) (third dp2-ws))))
    (check-true "dec-nop"  (>= (viv-decode #x00000000) 0))
    (check-true "dec-add"  (>= (viv-decode #x00000001) 0))
    (check-true "dec-dp2"  (>= (viv-decode dp2-hdr) 0))
    (check-true "dec-diff" (/= (viv-decode #x00000001) (viv-decode dp2-hdr)))
    (check-eq   "dec-ill"  (viv-decode #x8000003F) -1)))

(finish-suite "vivante_sem")
