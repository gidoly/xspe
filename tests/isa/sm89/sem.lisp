;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM89 semantics checks: integer ALU, predicates, uniform datapath, I/O, and refusals.
(in-package :isa.sm89)

(let ((fails 0) (checks 0))
  (labels ((chk (label got want)
             (incf checks)
             (unless (equal got want)
               (incf fails)
               (format t "FAIL ~A: got ~S want ~S~%" label got want)))
           (run1 (cpu insn)
             (sm89-lane-step cpu insn #x1000)))
    (let ((cpu (make-sm89 :lane 3)))
      ;; IADD3 + carry out + RZ zero register
      (setf (aref (sm89-r cpu) 1) #xFFFFFFF0 (aref (sm89-r cpu) 2) #x20)
      (run1 cpu (sm89-assemble 'iadd3-rr :rd 3 :ra 1 :rb 2 :rc 255 :p 0))
      (chk "iadd3-sum" (aref (sm89-r cpu) 3) #x10)
      (chk "iadd3-carry" (bit-at (sm89-pr cpu) 0) 1)
      (run1 cpu (sm89-assemble 'iadd3-rr :rd 255 :ra 1 :rb 2 :rc 255))
      (chk "rz-zero" (aref (sm89-r cpu) 255) 0)

      ;; IMAD + IMAD.WIDE
      (setf (aref (sm89-r cpu) 1) 7 (aref (sm89-r cpu) 2) 6 (aref (sm89-r cpu) 3) 5)
      (run1 cpu (sm89-assemble 'imad-rr :rd 4 :ra 1 :rb 2 :rc 3))
      (chk "imad" (aref (sm89-r cpu) 4) 47)

      ;; LOP3 (XOR of 3 = #x96)
      (setf (aref (sm89-r cpu) 1) #xF0 (aref (sm89-r cpu) 2) #xCC (aref (sm89-r cpu) 3) #xAA)
      (run1 cpu (sm89-assemble 'lop3-rr :rd 5 :ra 1 :rb 2 :rc 3 :lut #x96))
      (chk "lop3-xor3" (aref (sm89-r cpu) 5) #x96)

      ;; POPC, BREV, FLO, IABS, SGXT
      (setf (aref (sm89-r cpu) 2) #xF0000001)
      (run1 cpu (sm89-assemble 'popc-rr :rd 6 :rb 2))
      (chk "popc" (aref (sm89-r cpu) 6) 5)
      (run1 cpu (sm89-assemble 'brev-rr :rd 7 :rb 2))
      (chk "brev" (aref (sm89-r cpu) 7) #x8000000F)
      (run1 cpu (sm89-assemble 'flo-rr :rd 8 :rb 2))
      (chk "flo" (aref (sm89-r cpu) 8) 31)
      (setf (aref (sm89-r cpu) 2) #xFFFFFFFB) ; -5
      (run1 cpu (sm89-assemble 'iabs-rr :rd 9 :rb 2))
      (chk "iabs" (aref (sm89-r cpu) 9) 5)

      ;; ISETP + SEL + PLOP3
      (setf (aref (sm89-r cpu) 1) 10 (aref (sm89-r cpu) 2) 20)
      (run1 cpu (sm89-assemble 'isetp-rr :ra 1 :rb 2 :cmp 1 :pred-d 1 :pred-dn 2))
      (chk "isetp-lt" (bit-at (sm89-pr cpu) 1) 1)
      (chk "isetp-lt-n" (bit-at (sm89-pr cpu) 2) 0)
      (run1 cpu (sm89-assemble 'sel-rr :rd 10 :ra 1 :rb 2 :pred-s 1))
      (chk "sel" (aref (sm89-r cpu) 10) 10)
      (run1 cpu (sm89-assemble 'plop3 :pred-d 3 :pred-dn 4 :pred-a 1 :pred-b 2 :pred-c 7 :lut0-hi #x18 :lut0-lo 0 :lut1 #x3C))
      (chk "plop3-and" (bit-at (sm89-pr cpu) 3) 0)
      (chk "plop3-xor" (bit-at (sm89-pr cpu) 4) 1)

      ;; Uniform datapath + uniform guard + ULDC + S2R
      (setf (aref *sm89-cb* 4) #x12345678)
      (run1 cpu (sm89-assemble 'uldc :urd 1 :bank 0 :offset 16 :type 4))
      (chk "uldc" (aref *sm89-ur* 1) #x12345678)
      (run1 cpu (sm89-assemble 'umov-ir :rd 2 :imm 2))
      (run1 cpu (sm89-assemble 'uiadd3-rr :rd 3 :ra 1 :rb 2 :rc 63))
      (chk "uiadd3" (aref *sm89-ur* 3) #x1234567A)
      (run1 cpu (sm89-assemble 's2r :rd 11 :sr 0))
      (chk "s2r-lane" (aref (sm89-r cpu) 11) 3)

      ;; Single-precision FPU: FADD, FMUL (.scale, .FMZ), FFMA, FMNMX, FSET, FSETP, FSEL, MUFU
      (setf (aref (sm89-r cpu) 1) #x3F800000 ; 1.0f
            (aref (sm89-r cpu) 2) #x40200000 ; 2.5f
            (aref (sm89-r cpu) 3) #x3FC00000) ; 1.5f
      (run1 cpu (sm89-assemble 'fadd-rr :rd 12 :ra 1 :rb 2))
      (chk "fadd" (aref (sm89-r cpu) 12) #x40600000) ; 3.5f
      (run1 cpu (sm89-assemble 'fadd-rr :rd 12 :ra 1 :rb 2 :sat 1))
      (chk "fadd-sat" (aref (sm89-r cpu) 12) #x3F800000) ; 1.0f
      (run1 cpu (sm89-assemble 'fmul-rr :rd 13 :ra 3 :rb 2 :scale 5)) ; * 2 (M2)
      (chk "fmul-m2" (aref (sm89-r cpu) 13) #x40F00000) ; 7.5f
      (setf (aref (sm89-r cpu) 4) #x80000000 (aref (sm89-r cpu) 5) #x7F800000) ; -0.0f, +Inf
      (run1 cpu (sm89-assemble 'fmul-rr :rd 13 :ra 4 :rb 5 :fmz 1))
      (chk "fmul-fmz" (aref (sm89-r cpu) 13) #x80000000) ; -0.0f
      (run1 cpu (sm89-assemble 'ffma-rr :rd 14 :ra 1 :rb 2 :rc 3))
      (chk "ffma" (aref (sm89-r cpu) 14) #x40800000) ; 4.0f
      (setf (aref (sm89-r cpu) 4) #x7FC00001) ; NaN
      (run1 cpu (sm89-assemble 'fmnmx-rr :rd 15 :ra 4 :rb 2 :pred-s 7 :nan 0))
      (chk "fmnmx-num" (aref (sm89-r cpu) 15) #x40200000)
      (run1 cpu (sm89-assemble 'fmnmx-rr :rd 15 :ra 4 :rb 2 :pred-s 7 :nan 1))
      (chk "fmnmx-nan" (aref (sm89-r cpu) 15) #x7FC00000)
      (run1 cpu (sm89-assemble 'fset-rr :rd 16 :ra 1 :rb 2 :cmp 1)) ; 1.0 < 2.5
      (chk "fset-bf" (aref (sm89-r cpu) 16) #x3F800000)
      (run1 cpu (sm89-assemble 'fsetp-rr :pred-d 0 :pred-dn 1 :ra 1 :rb 2 :cmp 1))
      (chk "fsetp-t" (bit-at (sm89-pr cpu) 0) 1)
      (chk "fsetp-f" (bit-at (sm89-pr cpu) 1) 0)
      (run1 cpu (sm89-assemble 'fsel-rr :rd 17 :ra 1 :rb 2 :f87w3 0))
      (chk "fsel" (aref (sm89-r cpu) 17) #x3F800000)
      (setf (aref (sm89-r cpu) 4) #x40000000) ; 2.0f
      (run1 cpu (sm89-assemble 'mufu-rr :rd 18 :rb 4 :mufuop 4)) ; RCP(2.0)
      (chk "mufu-rcp" (aref (sm89-r cpu) 18) #x3F000000)
      (setf (aref (sm89-r cpu) 4) #x40800000) ; 4.0f
      (run1 cpu (sm89-assemble 'mufu-rr :rd 18 :rb 4 :mufuop 8)) ; SQRT(4.0)
      (chk "mufu-sqrt" (aref (sm89-r cpu) 18) #x40000000)

      ;; Conversions & Rounding: F2F, F2I, I2F, FRND
      (run1 cpu (sm89-assemble 'f2f-rr :rd 19 :rb 3 :srcfmt 2 :dstfmt 1)) ; 1.5f -> F16
      (chk "f2f-f32-f16" (aref (sm89-r cpu) 19) #x3E00)
      (run1 cpu (sm89-assemble 'f2f-rr :rd 19 :rb 19 :srcfmt 1 :dstfmt 2)) ; 1.5h -> F32
      (chk "f2f-f16-f32" (aref (sm89-r cpu) 19) #x3FC00000)
      (setf (aref (sm89-r cpu) 4) #x40700000) ; 3.75f
      (run1 cpu (sm89-assemble 'f2i-rr :rd 20 :rb 4 :srcfmt 2 :dstfmt-hi 2 :dstfmt-lo 1 :rnd 3))
      (chk "f2i-s32" (aref (sm89-r cpu) 20) 3)
      (setf (aref (sm89-r cpu) 4) #xFFFFFFD6) ; -42
      (run1 cpu (sm89-assemble 'i2f-rr :rd 21 :rb 4 :srcfmt-hi 2 :srcfmt-lo 1 :dstfmt 2))
      (chk "i2f-s32" (aref (sm89-r cpu) 21) #xC2280000) ; -42.0f
      (setf (aref (sm89-r cpu) 4) #x40300000) ; 2.75f
      (run1 cpu (sm89-assemble 'frnd-rr :rd 22 :rb 4 :fmt-hi 2 :fmt-lo 2 :rnd 1)) ; floor
      (chk "frnd-floor" (aref (sm89-r cpu) 22) #x40000000)

      ;; Double-precision FPU: DADD, DMUL, DFMA, DSETP
      (setf (aref (sm89-r cpu) 24) #x00000000 (aref (sm89-r cpu) 25) #x3FF80000 ; 1.5d0
            (aref (sm89-r cpu) 26) #x00000000 (aref (sm89-r cpu) 27) #x40020000) ; 2.25d0
      (run1 cpu (sm89-assemble 'dadd-rr :rd 28 :ra 24 :rc 26))
      (chk "dadd-hi" (aref (sm89-r cpu) 29) #x400E0000) ; 3.75d0
      (run1 cpu (sm89-assemble 'dmul-rr :rd 28 :ra 24 :rb 26))
      (chk "dmul-hi" (aref (sm89-r cpu) 29) #x400B0000) ; 3.375d0
      (run1 cpu (sm89-assemble 'dsetp-rr :pred-d 2 :pred-dn 3 :ra 24 :rb 26 :cmp 1))
      (chk "dsetp-lt" (bit-at (sm89-pr cpu) 2) 1)

      ;; Packed half/bfloat16: HADD2, HMUL2, HFMA2 (F16 & BF16), HSETP2
      (setf (aref (sm89-r cpu) 30) #x40003C00 ; (2.0h, 1.0h)
            (aref (sm89-r cpu) 31) #x3E003800 ; (1.5h, 0.5h)
            (aref (sm89-r cpu) 32) #x38003C00) ; (0.5h, 1.0h)
      (run1 cpu (sm89-assemble 'hadd2-rr :rd 33 :ra 30 :rb 31))
      (chk "hadd2" (aref (sm89-r cpu) 33) #x43003E00) ; (3.5h, 1.5h)
      (run1 cpu (sm89-assemble 'hmul2-rr :rd 34 :ra 30 :rb 31))
      (chk "hmul2" (aref (sm89-r cpu) 34) #x42003800) ; (3.0h, 0.5h)
      (run1 cpu (sm89-assemble 'hfma2-rr :rd 35 :ra 30 :rb 31 :rc 32))
      (chk "hfma2" (aref (sm89-r cpu) 35) #x43003E00) ; (3.5h, 1.5h)
      (setf (aref (sm89-r cpu) 36) #x40003FC0 ; (2.0bf, 1.5bf)
            (aref (sm89-r cpu) 37) #x40404000 ; (3.0bf, 2.0bf)
            (aref (sm89-r cpu) 38) #x3F803F00) ; (1.0bf, 0.5bf)
      (run1 cpu (sm89-assemble 'hfma2-rr :rd 39 :ra 36 :rb 37 :rc 38 :ofmt-hi 1 :ofmt-lo 0))
      (chk "hfma2-bf16" (aref (sm89-r cpu) 39) #x40E04060) ; (7.0bf, 3.5bf)
      (run1 cpu (sm89-assemble 'hsetp2-rr :pred-d 4 :pred-dn 5 :ra 30 :rb 31 :cmp 1))
      (chk "hsetp2-lo" (bit-at (sm89-pr cpu) 4) 0)
      (chk "hsetp2-hi" (bit-at (sm89-pr cpu) 5) 0)

      ;; Ada Lovelace FP8 (E4M3FN / E5M2) and packed F2FP
      ;; E4M3 PACK_AB_MERGE_C (merge=5: merge-hi=2, merge-lo=1, dstfmt=5: hi=2 lo=1)
      (setf (aref (sm89-r cpu) 40) #x43FA0000 ; 500.0f (> 448.0 max E4M3FN)
            (aref (sm89-r cpu) 41) #xC0000000 ; -2.0f
            (aref (sm89-r cpu) 42) #xCAFE0000) ; high half extract=1 -> 0xCAFE
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 43 :ra 40 :rb 41 :rc 42
                               :merge-hi 2 :merge-lo 1 :dstfmt-hi 2 :dstfmt-lo 1 :srcfmt 0 :satfinite 1 :extract 1))
      (chk "f2fp-e4m3-satfinite" (aref (sm89-r cpu) 43) #xCAFE7EC0) ; hi=0xCAFE, lo=(0x7E=448, 0xC0=-2.0)
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 43 :ra 40 :rb 41 :rc 42
                               :merge-hi 2 :merge-lo 1 :dstfmt-hi 2 :dstfmt-lo 1 :srcfmt 0 :satfinite 0 :relu 1 :extract 1))
      (chk "f2fp-e4m3-nan-relu" (aref (sm89-r cpu) 43) #xCAFE7F00) ; overflow->NaN(0x7F), negative->0 under relu
      ;; UNPACK_B E4M3 -> 2x F16 (merge=2: merge-hi=1, merge-lo=0, srcfmt=3, dstfmt=0)
      (setf (aref (sm89-r cpu) 44) #x000038C0) ; (1.0=0x38, -2.0=0xC0)
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 45 :ra 255 :rb 44 :rc 255 :merge-hi 1 :merge-lo 0 :srcfmt 3 :dstfmt-hi 0 :dstfmt-lo 0))
      (chk "f2fp-e4m3-unpack" (aref (sm89-r cpu) 45) #x3C00C000) ; (1.0h, -2.0h)
      ;; E5M2 UNPACK_B_MERGE_C + UNPACK_B
      (setf (aref (sm89-r cpu) 46) #x4000BC00) ; (2.0h, -1.0h)
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 47 :ra 255 :rb 46 :rc 255 :merge-hi 2 :merge-lo 0 :srcfmt 1 :dstfmt-hi 2 :dstfmt-lo 0))
      (chk "f2fp-e5m2-pack" (logand (aref (sm89-r cpu) 47) #xFFFF) #x40BC) ; 0x40=2.0, 0xBC=-1.0
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 48 :ra 255 :rb 47 :rc 255 :merge-hi 1 :merge-lo 0 :srcfmt 2 :dstfmt-hi 0 :dstfmt-lo 0))
      (chk "f2fp-e5m2-unpack" (aref (sm89-r cpu) 48) #x4000BC00)
      ;; TF32 PACK_B (merge=3: merge-hi=1, merge-lo=1, dstfmt=3: hi=1 lo=1)
      (setf (aref (sm89-r cpu) 49) #x3F801001) ; rounds bit 12+sticky
      (run1 cpu (sm89-assemble 'f2fp-rr :rd 50 :ra 255 :rb 49 :rc 255 :merge-hi 1 :merge-lo 1 :dstfmt-hi 1 :dstfmt-lo 1 :srcfmt 0))
      (chk "f2fp-tf32" (aref (sm89-r cpu) 50) #x3F802000)

      ;; LDST: LDC, LDG/STG (.E 64-bit), LDS/STS, LDL/STL
      (setf (aref *sm89-cb* 8) #xAABBCC85) ; bank 0, offset 32
      (setf (aref (sm89-r cpu) 51) 16)
      (run1 cpu (sm89-assemble 'ldc :rd 52 :ra 51 :cbuf-bank 0 :cbuf-offset 16 :sz 1)) ; S8 low byte #x85
      (chk "ldc-s8" (aref (sm89-r cpu) 52) #xFFFFFF85)
      (setf (aref (sm89-r cpu) 53) #x10000 (aref (sm89-r cpu) 54) 0 ; 64-bit EA #x10000
            (aref (sm89-r cpu) 55) #xDEADBE81)
      (run1 cpu (sm89-assemble 'stg-nou :ra 53 :rb 55 :offset 16 :e 1 :sz 4))
      (run1 cpu (sm89-assemble 'ldg-nou :rd 56 :ra 53 :offset 16 :e 1 :sz 1)) ; S8 byte #x81
      (chk "stg-ldg-s8" (aref (sm89-r cpu) 56) #xFFFFFF81)
      (setf (aref (sm89-r cpu) 60) #x11223344 (aref (sm89-r cpu) 61) #x55667788)
      (run1 cpu (sm89-assemble 'sts-nou :ra 255 :rb 60 :offset 64 :sz 5))
      (run1 cpu (sm89-assemble 'lds :rd 62 :ra 255 :offset 64 :sz 5))
      (chk "sts-lds-64" (list (aref (sm89-r cpu) 62) (aref (sm89-r cpu) 63)) '(#x11223344 #x55667788))
      (run1 cpu (sm89-assemble 'stl-nou :ra 255 :rb 60 :offset 32 :sz 4))
      (run1 cpu (sm89-assemble 'ldl :rd 64 :ra 255 :offset 32 :sz 4))
      (chk "stl-ldl-32" (aref (sm89-r cpu) 64) #x11223344)

      ;; FLOW: LEPC, BRA, CALL.REL, RET, EXIT, and SIMT divergent warp execution
      (run1 cpu (sm89-assemble 'lepc :rd 66))
      (chk "lepc" (aref (sm89-r cpu) 66) #x1000)
      (let ((w (make-sm89-warp))
            (l0 nil) (l1 nil))
        (setf l0 (aref (sm89-warp-lanes w) 0)
              l1 (aref (sm89-warp-lanes w) 1)
              (sm89-warp-mask w) 3
              (sm89-warp-pc w) #x20000
              (aref (sm89-r l0) 1) 1 (aref (sm89-r l1) 1) 0)
        ;; 20000: ISETP.NE P0, R1, RZ -> P0=1 on lane 0, P0=0 on lane 1
        ;; 20010: @P0 BRA +16 (to 20030)
        ;; 20020: MOV32I R2, 22 (lane 1 only)
        ;; 20030: LEPC R4; CALL.REL +32 (to 20060) -> R4=#x20040
        ;; 20050: EXIT (after return)
        ;; 20060: MOV32I R3, 99
        ;; 20070: RET.ABS R4, +32 (to 20050)
        (with-isa (sm89)
          (set-mem 128 #x20000 (sm89-assemble 'isetp-rr :pred-d 0 :pred-dn 7 :ra 1 :rb 255 :cmp 5))
          (set-mem 128 #x20010 (sm89-assemble 'bra :pred 0 :offset 4)) ; next (#x20020) + 16 = #x20030
          (set-mem 128 #x20020 (sm89-assemble 'mov-ir :rd 2 :imm 22))
          (set-mem 128 #x20030 (sm89-assemble 'lepc :rd 4))
          (set-mem 128 #x20040 (sm89-assemble 'call-rel :offset 4)) ; next (#x20050) + 16 = #x20060
          (set-mem 128 #x20050 (sm89-assemble 'exit))
          (set-mem 128 #x20060 (sm89-assemble 'mov-ir :rd 3 :imm 99))
          (set-mem 128 #x20070 (sm89-assemble 'ret :abs-ret 1 :ra 4 :offset 8))) ; R4 (#x20030) + 32 = #x20050
        (sm89-warp-run w 32)
        (chk "warp-exc" (sm89-warp-exc w) 0)
        (chk "warp-diverged-l0" (aref (sm89-r l0) 2) 0)
        (chk "warp-diverged-l1" (aref (sm89-r l1) 2) 22)
        (chk "warp-call-ret" (list (aref (sm89-r l0) 3) (aref (sm89-r l1) 3)) '(99 99))
        (chk "warp-exit" (list (sm89-done l0) (sm89-done l1)) '(1 1)))

      ;; Refused instructions raise +exc-refused+
      (run1 cpu (sm89-assemble 'psetp))
      (chk "psetp-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'qmma :rd 1 :ra 2 :rb 3 :rc 4))
      (chk "qmma-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'fadd-ir :rd 1 :ra 2 :imm 0))
      (chk "fadd-ir-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'mufu-rr :rd 1 :rb 2 :mufuop 9))
      (chk "mufu-tanh-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'fswzadd :rd 1 :ra 2))
      (chk "fswzadd-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'f2ip :rd 1 :ra 2))
      (chk "f2ip-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'hfma2-mma-rr :rd 1 :ra 2 :rb 3 :rc 4))
      (chk "hfma2-mma-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'atomg :rd 1))
      (chk "atomg-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'tex))
      (chk "tex-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'shfl-rr :rd 1 :ra 2))
      (chk "shfl-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'bar))
      (chk "bar-refused" (sm89-exc cpu) +exc-refused+)))
  (format t "sm89_sem: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
