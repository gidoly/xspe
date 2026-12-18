;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM89 semantics checks: integer ALU, predicates, uniform datapath, I/O, and refusals.
(in-package :isa.nvsass)

(defvar *tex-store-tag* 0)
(defvar *surf-atom-val* #x100)

(defun core::shade-tex-sample (k handle dim lod-kind flags x y z ref lod)
  (declare (type (unsigned-byte 8) k dim lod-kind flags)
           (type (unsigned-byte 32) handle x y z ref lod)
           (ignore y z ref lod))
  (if (= (logand handle #xFF) #x88)
      (if (= k 1) #x3F800000 #x40000000)
      (logior (ash k 28) (ash dim 24) (ash lod-kind 20) (ash flags 16)
              (ash (logand handle #xFF) 8) (logand x #xFF))))

(defun core::shade-tex-fetch (k handle dim flags x y z lod)
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z lod)
           (ignore y z))
  (logior (ash k 28) (ash dim 24) (ash 15 20) (ash flags 16)
          (ash (logand handle #xFF) 8) (logand (+ x lod) #xFF)))

(defun core::shade-tex-gather (k handle dim flags comp x y z ref)
  (declare (type (unsigned-byte 8) k dim flags comp)
           (type (unsigned-byte 32) handle x y z ref)
           (ignore y z ref))
  (logior (ash k 28) (ash dim 24) (ash comp 20) (ash flags 16)
          (ash (logand handle #xFF) 8) (logand x #xFF)))

(defun core::shade-tex-query (k handle lod)
  (declare (type (unsigned-byte 8) k)
           (type (unsigned-byte 32) handle lod))
  (logior (ash k 28) (ash (logand handle #xFF) 8) (logand lod #xFF)))

(defun sm89-tex-sample-grad (k handle dim flags x y z dx0 dx1 dx2 dy0 dy1 dy2)
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z dx0 dx1 dx2 dy0 dy1 dy2)
           (ignore y z dx1 dx2 dy0 dy1 dy2))
  (logior (ash k 28) (ash dim 24) (ash flags 16)
          (ash (logand handle #xFF) 8) (logand (+ x dx0) #xFF)))

(defun sm89-tex-lod (k handle dim flags x y z)
  (declare (type (unsigned-byte 8) k dim flags)
           (type (unsigned-byte 32) handle x y z)
           (ignore y z))
  (logior (ash k 28) (ash dim 24) (ash #xE 20) (ash flags 16)
          (ash (logand handle #xFF) 8) (logand x #xFF)))

(defun sm89-surf-load (k handle dim x y z)
  (declare (type (unsigned-byte 8) k dim)
           (type (unsigned-byte 32) handle x y z)
           (ignore y z))
  (logior (ash k 28) (ash dim 24) (ash (logand handle #xFF) 8) (logand x #xFF)))

(defun sm89-surf-store (handle dim mask x y z c0 c1 c2 c3)
  (declare (type (unsigned-byte 8) dim mask)
           (type (unsigned-byte 32) handle x y z c0 c1 c2 c3)
           (ignore y z c0 c3))
  (setq *tex-store-tag*
        (logior (ash dim 24) (ash mask 20) (ash (logand handle #xFF) 12)
                (ash (logand x #xF) 8) (ash (logand c1 #xF) 4) (logand c2 #xF)))
  nil)

(defun sm89-surf-atom (handle dim how atype x y z val)
  (declare (type (unsigned-byte 8) dim how atype)
           (type (unsigned-byte 32) handle x y z val)
           (ignore handle dim atype x y z))
  (let ((old *surf-atom-val*))
    (setq *surf-atom-val* (case how (0 (+ old val)) (8 val) (t (logand old val))))
    old))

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
      (setf (aref *sm89-ur* 1) 10 (aref *sm89-ur* 2) 20)
      (run1 cpu (sm89-assemble 'uisetp-rr :ra 1 :rb 2 :cmp 1 :pred-d 0 :pred-dn 1))
      (chk "uisetp-lt" (bit-at *sm89-up* 0) 1)
      (chk "uisetp-lt-n" (bit-at *sm89-up* 1) 0)
      (run1 cpu (sm89-assemble 'uplop3 :pred-d 2 :pred-dn 3 :pred-a 0 :pred-b 1 :pred-c 7 :lut0-hi #x18 :lut0-lo 0 :lut1 #x3C))
      (chk "uplop3-and" (bit-at *sm89-up* 2) 0)
      (chk "uplop3-xor" (bit-at *sm89-up* 3) 1)

      ;; Uniform datapath + uniform guard + ULDC + S2R
      (setf (aref *sm89-cb* 4) #x12345678)
      (run1 cpu (sm89-assemble 'uldc :urd 1 :bank 0 :offset 16 :type 4))
      (chk "uldc" (aref *sm89-ur* 1) #x12345678)
      (run1 cpu (sm89-assemble 'umov-ir :rd 2 :imm 2))
      (run1 cpu (sm89-assemble 'uiadd3-rr :rd 3 :ra 1 :rb 2 :rc 63))
      (chk "uiadd3" (aref *sm89-ur* 3) #x1234567A)
      (setf (aref (sm89-r cpu) 11) #x1234)
      (run1 cpu (sm89-assemble 'cs2r :rd 11 :sr 255))
      (chk "cs2r-srz" (aref (sm89-r cpu) 11) 0)
      (run1 cpu (sm89-assemble 'cs2r :rd 11 :sr #x50))
      (chk "cs2r-refused" (sm89-exc cpu) +exc-refused+)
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
      (run1 cpu (sm89-assemble 'fsel-rr :rd 17 :ra 1 :rb 2 :f87w3 1 :a-neg 1 :b-neg 1))
      (chk "fsel-neg-false" (aref (sm89-r cpu) 17) #xC0200000)
      (setf (aref (sm89-r cpu) 70) #x3F800000 (aref (sm89-r cpu) 71) #x40000000) ; 1.0f, 2.0f
      (run1 cpu (sm89-assemble 'fswzadd :rd 74 :ra 70 :f64w8 71 :f32w8 #x00 :f72w19 #x20))
      (chk "fswzadd-bit77" (aref (sm89-r cpu) 74) #x40400000)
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

      ;; FADD-IR/CR/UR, DADD-IR/CR/UR, HADD2-IR/CR/UR + HADD2.F32, F2IP, FSWZADD
      (setf (aref (sm89-r cpu) 1) #x3F800000 ; 1.0f
            (aref *sm89-cb* 12) #x40200000   ; c[0][48] = 2.5f
            (aref *sm89-ur* 4) #x3FC00000)   ; UR4 = 1.5f
      (run1 cpu (sm89-assemble 'fadd-ir :rd 12 :ra 1 :imm #x40200000))
      (chk "fadd-ir" (aref (sm89-r cpu) 12) #x40600000) ; 3.5f
      (run1 cpu (sm89-assemble 'fadd-cr :rd 12 :ra 1 :cbuf-bank 0 :cbuf-offset 48))
      (chk "fadd-cr" (aref (sm89-r cpu) 12) #x40600000) ; 3.5f
      (run1 cpu (sm89-assemble 'fadd-ur :rd 12 :ra 1 :ub 4))
      (chk "fadd-ur" (aref (sm89-r cpu) 12) #x40200000) ; 2.5f

      (setf (aref (sm89-r cpu) 24) #x00000000 (aref (sm89-r cpu) 25) #x3FF80000 ; 1.5d0
            (aref (sm89-r cpu) 26) #x00000000 (aref (sm89-r cpu) 27) #x40020000) ; 2.25d0
      (run1 cpu (sm89-assemble 'dadd-ir :rd 28 :ra 24 :rc 26))
      (chk "dadd-ir-hi" (aref (sm89-r cpu) 29) #x400E0000)
      (run1 cpu (sm89-assemble 'dadd-cr :rd 28 :ra 24 :rc 26))
      (chk "dadd-cr-hi" (aref (sm89-r cpu) 29) #x400E0000)
      (run1 cpu (sm89-assemble 'dadd-ur :rd 28 :ra 24 :rc 26))
      (chk "dadd-ur-hi" (aref (sm89-r cpu) 29) #x400E0000)

      (setf (aref (sm89-r cpu) 30) #x40003C00 ; (2.0h, 1.0h)
            (aref (sm89-r cpu) 31) #x3E003800 ; (1.5h, 0.5h)
            (aref *sm89-cb* 13) #x3E003800    ; c[0][52] = (1.5h, 0.5h)
            (aref *sm89-ur* 5) #x3E003800)    ; UR5 = (1.5h, 0.5h)
      (run1 cpu (sm89-assemble 'hadd2-ir :rd 33 :ra 30 :imm #x3E003800))
      (chk "hadd2-ir" (aref (sm89-r cpu) 33) #x43003E00)
      (run1 cpu (sm89-assemble 'hadd2-cr :rd 33 :ra 30 :cbuf-bank 0 :cbuf-offset 52))
      (chk "hadd2-cr" (aref (sm89-r cpu) 33) #x43003E00)
      (run1 cpu (sm89-assemble 'hadd2-ur :rd 33 :ra 30 :ub 5))
      (chk "hadd2-ur" (aref (sm89-r cpu) 33) #x43003E00)
      (run1 cpu (sm89-assemble 'hadd2-rr :rd 33 :ra 30 :rb 31 :ofmt 1)) ; HADD2.F32 low=1.5f
      (chk "hadd2-f32" (aref (sm89-r cpu) 33) #x3FC00000)

      (setf (aref (sm89-r cpu) 70) #x437F0000 ; 255.0f
            (aref (sm89-r cpu) 71) #xC0A00000 ; -5.0f
            (aref (sm89-r cpu) 72) #x0000CAFE)
      (run1 cpu (sm89-assemble 'f2ip :rd 73 :ra 70 :f32w8 71 :f64w8 72 :f72w8 #x04))
      (chk "f2ip-u8" (aref (sm89-r cpu) 73) #xCAFEFF00)
      (run1 cpu (sm89-assemble 'f2ip :rd 73 :ra 70 :f32w8 71 :f64w8 72 :f72w8 #x14)) ; S8: 127, -5 (0xFB)
      (chk "f2ip-s8" (aref (sm89-r cpu) 73) #xCAFE7FFB)
      (setf (aref (sm89-r cpu) 70) #x3F800000 (aref (sm89-r cpu) 71) #x40000000) ; 1.0f, 2.0f
      (run1 cpu (sm89-assemble 'fswzadd :rd 74 :ra 70 :f64w8 71 :f32w8 #x00)) ; lane 3 mode 0: a+b
      (chk "fswzadd-add" (aref (sm89-r cpu) 74) #x40400000) ; 3.0f
      (run1 cpu (sm89-assemble 'fswzadd :rd 74 :ra 70 :f64w8 71 :f32w8 #x02)) ; lane 3 mode 2: a-b
      (chk "fswzadd-sub" (aref (sm89-r cpu) 74) #xBF800000) ; -1.0f
      (run1 cpu (sm89-assemble 'fswzadd :rd 74 :ra 70 :f64w8 71 :f32w8 #x03)) ; lane 3 mode 3: b
      (chk "fswzadd-b" (aref (sm89-r cpu) 74) #x40000000) ; 2.0f

      ;; UP2UR, BMOV, BAR, HFMA2.MMA
      (setf (aref *sm89-ur* 6) 0 (aref *sm89-ur* 7) #x03 *sm89-up* #x83)
      (run1 cpu (sm89-assemble 'up2ur-ir :rd 8 :ra 6 :imm 3 :byte-sel 1))
      (chk "up2ur-ir" (aref *sm89-ur* 8) #x00000300)
      (run1 cpu (sm89-assemble 'up2ur-rr :rd 9 :ra 6 :rb 7 :byte-sel 0))
      (chk "up2ur-rr" (aref *sm89-ur* 9) #x00000003)
      (run1 cpu (sm89-assemble 'up2ur-ri :rd 8 :ra 6 :rb 7 :byte-sel 2))
      (chk "up2ur-ri" (aref *sm89-ur* 8) #x00030000)

      (run1 cpu (sm89-assemble 'bmov-r :rd 255))
      (chk "bmov-r-rz" (sm89-exc cpu) 0)
      (run1 cpu (sm89-assemble 'bmov-r :rd 4))
      (chk "bmov-r-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'bmov-bi :ra 3))
      (chk "bmov-bi-ok" (sm89-exc cpu) 0)
      (run1 cpu (sm89-assemble 'bmov-bi :ra 16))
      (chk "bmov-bi-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'bmov-bl :rd 5))
      (chk "bmov-bl-ok" (sm89-exc cpu) 0)
      (run1 cpu (sm89-assemble 'bmov-bl :rd 28))
      (chk "bmov-bl-refused" (sm89-exc cpu) +exc-refused+)

      (run1 cpu (sm89-assemble 'bar))
      (chk "bar-sync0" (sm89-exc cpu) 0)
      (run1 cpu (sm89-assemble 'bar :mode 1))
      (chk "bar-mode1-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'membar :sco 0))
      (chk "membar-sco0" (sm89-exc cpu) 0)
      (run1 cpu (sm89-assemble 'membar :sco 4))
      (chk "membar-sco4-illegal" (sm89-exc cpu) +exc-illegal+)

      (setf (aref (sm89-r cpu) 75) #x40003C00)
      (run1 cpu (sm89-assemble 'hfma2-mma-ri :rd 76 :ra 255 :rb 255 :imm #x40003C00 :a-neg 1))
      (chk "hfma2-mma-ri" (aref (sm89-r cpu) 76) #x40003C00)
      (run1 cpu (sm89-assemble 'hfma2-mma-rr :rd 76 :ra 255 :rb 255 :rc 75))
      (chk "hfma2-mma-rr" (aref (sm89-r cpu) 76) #x40003C00)
      (run1 cpu (sm89-assemble 'hfma2-mma-rr :rd 76 :ra 1 :rb 2 :rc 75))
      (chk "hfma2-mma-nonrz-refused" (sm89-exc cpu) +exc-refused+)

      ;; Atomics & Reductions: ATOMG, ATOMG.NOU, RED, ATOMS, ATOMS.NOU, ATOMS.POPC.INC
      (setf (aref (sm89-r cpu) 80) #x30000 (aref (sm89-r cpu) 81) 0
            (aref *sm89-ur* 10) 16 (aref *sm89-ur* 11) 0)
      (with-isa (sm89) (set-mem 32 #x30010 100))
      (setf (aref (sm89-r cpu) 82) 25)
      (run1 cpu (sm89-assemble 'atomg :rd 83 :ra 80 :data 82 :ur 10 :offset 0 :e 1 :kind 0 :how 0))
      (chk "atomg-add-old" (aref (sm89-r cpu) 83) 100)
      (chk "atomg-add-mem" (with-isa (sm89) (mem 32 #x30010)) 125)
      (setf (aref (sm89-r cpu) 82) 77)
      (run1 cpu (sm89-assemble 'atomg-nou :rd 83 :ra 80 :data 82 :offset 16 :e 1 :kind 0 :how 8)) ; EXCH
      (chk "atomg-nou-exch-old" (aref (sm89-r cpu) 83) 125)
      (chk "atomg-nou-exch-mem" (with-isa (sm89) (mem 32 #x30010)) 77)
      (with-isa (sm89) (set-mem 32 #x30010 #x3F800000)) ; 1.0f
      (setf (aref (sm89-r cpu) 82) #x40200000) ; 2.5f
      (run1 cpu (sm89-assemble 'red :rd 255 :ra 80 :data 82 :ur 10 :b91 1 :offset 0 :e 1 :kind 3 :how 0))
      (chk "red-fadd-mem" (with-isa (sm89) (mem 32 #x30010)) #x40600000) ; 3.5f
      ;; U64 (kind 2) global atomic & reduction
      (with-isa (sm89) (set-mem 64 #x30020 #x00000001FFFFFFF0))
      (setf (aref (sm89-r cpu) 82) #x20 (aref (sm89-r cpu) 83) 0)
      (run1 cpu (sm89-assemble 'atomg-nou :rd 88 :ra 80 :data 82 :offset 32 :e 1 :kind 2 :how 0))
      (chk "atomg-u64-old-lo" (aref (sm89-r cpu) 88) #xFFFFFFF0)
      (chk "atomg-u64-old-hi" (aref (sm89-r cpu) 89) 1)
      (chk "atomg-u64-mem" (with-isa (sm89) (mem 64 #x30020)) #x0000000200000010)
      (run1 cpu (sm89-assemble 'red :rd 255 :ra 80 :data 82 :ur 63 :b91 0 :offset 32 :e 1 :kind 2 :how 0))
      (chk "red-u64-mem" (with-isa (sm89) (mem 64 #x30020)) #x0000000200000030)

      (setf (aref *sm89-shared* 32) 50
            (aref (sm89-r cpu) 84) 128
            (aref (sm89-r cpu) 85) 15)
      (run1 cpu (sm89-assemble 'atoms :rd 86 :ra 84 :data 85 :ur 63 :b91 0 :offset 0 :kind 0 :how 0))
      (chk "atoms-add-old" (aref (sm89-r cpu) 86) 50)
      (chk "atoms-add-mem" (aref *sm89-shared* 32) 65)
      (setf (aref (sm89-r cpu) 85) #x0F)
      (run1 cpu (sm89-assemble 'atoms-nou :rd 86 :ra 84 :data 85 :ur 63 :b91 0 :offset 0 :kind 0 :how 5)) ; AND
      (chk "atoms-nou-and-old" (aref (sm89-r cpu) 86) 65)
      (chk "atoms-nou-and-mem" (aref *sm89-shared* 32) 1)
      (run1 cpu (sm89-assemble 'atoms-popc-inc :ra 84 :offset 0))
      (chk "atoms-popc-inc" (aref *sm89-shared* 32) 2)
      (run1 cpu (sm89-assemble 'atoms :rd 86 :ra 84 :data 85 :ur 63 :b91 0 :offset 0 :kind 3 :how 0))
      (chk "atoms-f32-refused" (sm89-exc cpu) +exc-refused+)

      ;; Warp collectives & matrix ops via SM89-WARP-STEP:
      ;; SHFL (-ii/-ri/-ir/-rr), VOTE, UVOTE, MATCH, REDUX, MOVM, LDSM, HMMA
      (let* ((w (make-sm89-warp))
             (prog (sm89-program
                    (list (list 'shfl-ii :rd 10 :ra 1 :f58w2 3 :f53w5 1 :f40w13 #x1F :f81w3 0)
                          (list 'shfl-ri :rd 20 :ra 1 :f58w2 3 :f32w8 9 :f40w13 #x1F :f81w3 0)
                          (list 'shfl-ir :rd 21 :ra 1 :f58w2 3 :f53w5 1 :f64w8 15 :f81w3 0)
                          (list 'shfl-rr :rd 22 :ra 1 :f58w2 3 :f32w8 9 :f64w8 15 :f81w3 0)
                          (list 'vote :rd 11 :f87w3 1 :f72w2 1 :f81w3 2)
                          (list 'uvote :f16w6 12 :f87w3 1 :f72w2 0 :f81w3 2)
                          (list 'match :rd 12 :ra 2 :b79 1)
                          (list 'redux :f16w6 13 :ra 3 :f78w3 3)
                          (list 'movm :rd 13 :ra 4)
                          (list 'ldsm :rd 14 :ra 5 :imm24 0 :f72w2 0)
                          (list 'hmma :rd 16 :ra 6 :rb 8 :rc 255 :f72w19 #x10))
                    :code #x40000)))
        (dotimes (i (length prog))
          (with-isa (sm89) (set-mem 128 (+ #x40000 (* 16 i)) (aref prog i))))
        (dotimes (lane 32)
          (let ((lc (aref (sm89-warp-lanes w) lane)))
            (setf (aref (sm89-r lc) 1) (+ 100 lane)
                  (aref (sm89-r lc) 2) (logand lane 1)
                  (aref (sm89-r lc) 3) (+ 10 lane)
                  (aref (sm89-r lc) 4) (logior lane (ash (+ lane 32) 16))
                  (aref (sm89-r lc) 5) (* 16 lane)
                  (aref (sm89-r lc) 6) #x3C003C00
                  (aref (sm89-r lc) 7) #x3C003C00
                  (aref (sm89-r lc) 8) #x3C003C00
                  (aref (sm89-r lc) 9) 1
                  (aref (sm89-r lc) 15) #x1F
                  (sm89-pr lc) (logior #x80 (if (oddp lane) 2 0)))
            (dotimes (k 4)
              (setf (aref *sm89-shared* (+ (* 4 lane) k)) (+ (* 16 lane) k)))))
        (setf (sm89-warp-mask w) #xF (sm89-warp-pc w) #x40000)
        (dotimes (i 8) (sm89-warp-step w))
        (let ((l0 (aref (sm89-warp-lanes w) 0))
              (l1 (aref (sm89-warp-lanes w) 1)))
          (chk "warp-shfl-ii-l0" (aref (sm89-r l0) 10) 101)
          (chk "warp-shfl-ii-l1" (aref (sm89-r l1) 10) 100)
          (chk "warp-shfl-ri-l0" (aref (sm89-r l0) 20) 101)
          (chk "warp-shfl-ir-l0" (aref (sm89-r l0) 21) 101)
          (chk "warp-shfl-rr-l1" (aref (sm89-r l1) 22) 100)
          (chk "warp-vote-ballot" (aref (sm89-r l0) 11) #xA)
          (chk "warp-vote-p2" (bit-at (sm89-pr l0) 2) 1)
          (chk "warp-uvote-ur12" (aref *sm89-ur* 12) #xA)
          (chk "warp-uvote-up2" (bit-at *sm89-up* 2) 0)
          (chk "warp-match-l0" (aref (sm89-r l0) 12) #x5)
          (chk "warp-match-l1" (aref (sm89-r l1) 12) #xA)
          (chk "warp-redux-sum" (aref *sm89-ur* 13) 46))
        (setf (sm89-warp-mask w) #xFFFFFFFF)
        (dotimes (i 3) (sm89-warp-step w))
        (let ((l0 (aref (sm89-warp-lanes w) 0))
              (l3 (aref (sm89-warp-lanes w) 3)))
          (chk "warp-movm-l0" (aref (sm89-r l0) 13) #x00040000)
          (chk "warp-ldsm-l0" (aref (sm89-r l0) 14) 0)
          (chk "warp-ldsm-l3" (aref (sm89-r l3) 14) 3)
          (chk "warp-hmma-d0" (aref (sm89-r l0) 16) #x41000000) ; 8.0f
          (chk "warp-hmma-d3" (aref (sm89-r l3) 19) #x41000000)))

      ;; PSETP, OUT (-rr/-ir/-cr/-ur), ISBEWR/ISBERD, STUB_SET/STUB_END, and QMMA
      (setf (sm89-pr cpu) #x83)
      (run1 cpu (sm89-assemble 'psetp :pred-a 0 :pred-b 1 :bop-ab 0 :pred-c 7 :bop 0 :pred-d 3 :pred-dn 4))
      (chk "psetp-and-d" (bit-at (sm89-pr cpu) 3) 1)
      (chk "psetp-and-dn" (bit-at (sm89-pr cpu) 4) 0)
      (run1 cpu (sm89-assemble 'psetp :pred-a 0 :pred-b 2 :bop-ab 2 :pred-c 1 :bop 0 :pred-d 5 :pred-dn 6))
      (chk "psetp-xor-d" (bit-at (sm89-pr cpu) 5) 1)
      (chk "psetp-xor-dn" (bit-at (sm89-pr cpu) 6) 0)

      (setf (sm89-gs-emits cpu) 0 (sm89-gs-cuts cpu) 0 (sm89-gs-stream cpu) 0
            (aref (sm89-r cpu) 2) #x42 (aref (sm89-r cpu) 3) 2
            (aref *sm89-ur* 14) 3
            (aref *sm89-cb* (+ (* 2 +cb-words+) 2)) #x11223344)
      (run1 cpu (sm89-assemble 'out-rr :rd 1 :ra 2 :rb 3 :kind 1))
      (chk "out-rr-rd" (aref (sm89-r cpu) 1) #x42)
      (chk "out-rr-emits" (sm89-gs-emits cpu) 1)
      (chk "out-rr-stream" (sm89-gs-stream cpu) 2)
      (run1 cpu (sm89-assemble 'out-ir :rd 1 :ra 2 :imm 1 :kind 3 :a-neg 1))
      (chk "out-ir-neg" (aref (sm89-r cpu) 1) #xFFFFFFBE)
      (chk "out-ir-emits" (sm89-gs-emits cpu) 2)
      (chk "out-ir-cuts" (sm89-gs-cuts cpu) 1)
      (run1 cpu (sm89-assemble 'out-cr :rd 1 :ra 2 :cbuf-bank 2 :cbuf-offset 8 :kind 2))
      (chk "out-cr-cuts" (sm89-gs-cuts cpu) 2)
      (chk "out-cr-stream" (sm89-gs-stream cpu) #x11223344)
      (run1 cpu (sm89-assemble 'out-ur :rd 1 :ra 2 :ub 14 :kind 0))
      (chk "out-ur-stream" (sm89-gs-stream cpu) 3)

      (setf (aref (sm89-r cpu) 4) #x20 (aref (sm89-r cpu) 5) #xDEADBEEF)
      (run1 cpu (sm89-assemble 'isbewr :ra 4 :data 5 :imm 4 :mem-type 2 :access 3 :output 1))
      (run1 cpu (sm89-assemble 'isberd :rd 1 :ra 4 :imm 4 :mem-type 2 :access 3 :output 1))
      (chk "isberd-b32" (aref (sm89-r cpu) 1) #xDEADBEEF)
      (run1 cpu (sm89-assemble 'isberd :rd 1 :ra 4 :imm 6 :mem-type 1 :access 3 :output 1))
      (chk "isberd-u16" (aref (sm89-r cpu) 1) #xDEAD)
      (setf (aref (sm89-r cpu) 5) #x77)
      (run1 cpu (sm89-assemble 'isbewr :ra 4 :data 5 :imm 5 :mem-type 0 :access 0 :output 1))
      (run1 cpu (sm89-assemble 'isberd :rd 1 :ra 4 :imm 4 :mem-type 2 :access 0 :output 1))
      (chk "isberd-u8-wr" (aref (sm89-r cpu) 1) #xDEAD77EF)

      (run1 cpu (sm89-assemble 'stub-set))
      (chk "stub-set" (sm89-stub-active cpu) 1)
      (run1 cpu (sm89-assemble 'stub-end))
      (chk "stub-end" (sm89-stub-active cpu) 0)

      ;; Ada FP8 QMMA full-warp tests: m16n8k16 E4M3*E4M3->F32 and m16n8k32 (-E5M2)*E4M3->F16
      (let* ((w (make-sm89-warp))
             (prog (sm89-program
                    (list (list 'qmma :rd 20 :ra 0 :rb 4 :rc 255 :size 0 :dst-fmt 1 :src-fmt-a 0 :src-fmt-b 0)
                          (list 'qmma :rd 24 :ra 8 :rb 12 :rc 255 :size 1 :dst-fmt 0 :src-fmt-a 1 :src-fmt-b 0 :a-neg 1))
                    :code #x50000)))
        (dotimes (i (length prog))
          (with-isa (sm89) (set-mem 128 (+ #x50000 (* 16 i)) (aref prog i))))
        (dotimes (lane 32)
          (let ((lc (aref (sm89-warp-lanes w) lane)))
            ;; E4M3 1.0 = 0x38, E4M3 0.5 = 0x30, E5M2 1.0 = 0x3C
            (setf (aref (sm89-r lc) 0) #x38383838 (aref (sm89-r lc) 1) #x38383838
                  (aref (sm89-r lc) 4) #x38383838
                  (aref (sm89-r lc) 8) #x3C3C3C3C (aref (sm89-r lc) 9) #x3C3C3C3C
                  (aref (sm89-r lc) 10) #x3C3C3C3C (aref (sm89-r lc) 11) #x3C3C3C3C
                  (aref (sm89-r lc) 12) #x30303030 (aref (sm89-r lc) 13) #x30303030)))
        (setf (sm89-warp-mask w) #xFFFFFFFF (sm89-warp-pc w) #x50000)
        (sm89-warp-step w)
        (sm89-warp-step w)
        (let ((l0 (aref (sm89-warp-lanes w) 0))
              (l3 (aref (sm89-warp-lanes w) 3)))
          (chk "qmma-k16-e4m3-f32-d0" (aref (sm89-r l0) 20) #x41800000) ; 16.0f
          (chk "qmma-k16-e4m3-f32-d3" (aref (sm89-r l3) 23) #x41800000)
          (chk "qmma-k32-neg-f16-d0" (aref (sm89-r l0) 24) #xCC00CC00) ; (-16.0, -16.0)
          (chk "qmma-k32-neg-f16-d1" (aref (sm89-r l3) 25) #xCC00CC00)))

      ;; Refused sub-case raises +exc-refused+
      (run1 cpu (sm89-assemble 'mufu-rr :rd 1 :rb 2 :mufuop 9))
      (chk "mufu-tanh-refused" (sm89-exc cpu) +exc-refused+))

    ;; Texture & surface semantics (TEX, TLD, TLD4, TXQ, TMML, TXD, SULD.P, SUST.P, SURED, SUATOM)
    (let ((cpu (make-sm89 :lane 0))
          (cb-ref (logior (ash 2 14) 4)))
      (setf (aref *sm89-cb* (+ (* 2 +cb-words+) 4)) #x00100042
            (aref *sm89-ur* 5) #x00100055
            (aref (sm89-r cpu) 10) #x3F0000A1
            (aref (sm89-r cpu) 11) #x3F0000B2
            (aref (sm89-r cpu) 12) #x00100077)
      (run1 cpu (sm89-assemble 'tex :rd 4 :rd2 6 :ra 10 :rb 255 :handle cb-ref :dim 1 :mask 15))
      (chk "tex-2d-r4" (aref (sm89-r cpu) 4) #x010042A1)
      (chk "tex-2d-r6" (aref (sm89-r cpu) 6) #x210042A1)
      (run1 cpu (sm89-assemble 'tex-b :rd 20 :rd2 22 :ra 10 :rb 12 :dim 1 :scr 1 :lod 1 :mask 10))
      (chk "tex-b-scr-y" (aref (sm89-r cpu) 20) #x112077A1)
      (chk "tex-b-scr-w" (aref (sm89-r cpu) 21) #x312077A1)
      (setf (aref (sm89-r cpu) 12) #x00100088)
      (run1 cpu (sm89-assemble 'tex-b :rd 24 :ra 10 :rb 12 :dim 1 :scr 1 :f16 1 :mask 10))
      (chk "tex-b-f16" (aref (sm89-r cpu) 24) #x40003C00)
      (setf (aref (sm89-r cpu) 10) 3 (aref (sm89-r cpu) 11) #x3F0000A5
            (aref (sm89-r cpu) 12) #x3F0000B6 (aref (sm89-r cpu) 14) #x3F800000 (aref (sm89-r cpu) 15) #x3F800000)
      (run1 cpu (sm89-assemble 'tex-u :rd 16 :rd2 18 :ra 10 :rb 14 :ua 5 :b91 1 :dim 5 :lod 2 :dc 1 :mask 15))
      (chk "tex-u-dc-r16" (aref (sm89-r cpu) 16) #x011655A5)
      (chk "tex-u-dc-r17" (aref (sm89-r cpu) 17) 0)
      (chk "tex-u-dc-r19" (aref (sm89-r cpu) 19) #x3F800000)
      ;; TLD, TLD.U
      (setf (aref (sm89-r cpu) 10) #x10 (aref (sm89-r cpu) 11) #x20 (aref (sm89-r cpu) 14) 3)
      (run1 cpu (sm89-assemble 'tld :rd 4 :ra 10 :rb 14 :handle cb-ref :dim 1 :lod 3 :mask 3))
      (chk "tld-2d-ll-r4" (aref (sm89-r cpu) 4) #x01F04213)
      (chk "tld-2d-ll-r5" (aref (sm89-r cpu) 5) #x11F04213)
      (setf (aref (sm89-r cpu) 10) 2 (aref (sm89-r cpu) 11) #x21)
      (run1 cpu (sm89-assemble 'tld-u :rd 6 :ra 10 :ua 5 :b91 1 :dim 5 :lod 1 :mask 1))
      (chk "tld-u-arr-lz" (aref (sm89-r cpu) 6) #x01F45521)
      ;; TLD4, TLD4.B, TLD4.U
      (setf (aref (sm89-r cpu) 10) #xA1 (aref (sm89-r cpu) 11) #xB2
            (aref (sm89-r cpu) 12) #x00100077 (aref (sm89-r cpu) 13) #x3F000000)
      (run1 cpu (sm89-assemble 'tld4 :rd 4 :rd2 6 :ra 10 :handle cb-ref :dim 1 :comp 2 :mask 15))
      (chk "tld4-r4" (aref (sm89-r cpu) 4) #x012042A1)
      (chk "tld4-r6" (aref (sm89-r cpu) 6) #x212042A1)
      (run1 cpu (sm89-assemble 'tld4-b :rd 8 :ra 10 :rb 12 :dim 1 :comp 1 :dc 1 :mask 1))
      (chk "tld4-b-dc" (aref (sm89-r cpu) 8) #x011277A1)
      (run1 cpu (sm89-assemble 'tld4-u :rd 9 :rd2 11 :ra 10 :ua 5 :b91 1 :dim 1 :comp 3 :mask 5))
      (chk "tld4-u-r9" (aref (sm89-r cpu) 9) #x013055A1)
      (chk "tld4-u-r10" (aref (sm89-r cpu) 10) #x213055A1)
      ;; TXQ, TXQ.B, TXQ.U
      (setf (aref (sm89-r cpu) 10) 2 (aref (sm89-r cpu) 12) #x00100077 (aref (sm89-r cpu) 13) 4)
      (run1 cpu (sm89-assemble 'txq :rd 4 :rd2 8 :ra 10 :handle cb-ref :query 0 :mask 15))
      (chk "txq-r4" (aref (sm89-r cpu) 4) #x00004202)
      (chk "txq-r8" (aref (sm89-r cpu) 8) #x20004202)
      (run1 cpu (sm89-assemble 'txq-b :rd 14 :ra 12 :query 0 :mask 9))
      (chk "txq-b-r14" (aref (sm89-r cpu) 14) #x00007704)
      (chk "txq-b-r15" (aref (sm89-r cpu) 15) #x30007704)
      (run1 cpu (sm89-assemble 'txq-u :rd 16 :ra 10 :ua 5 :b91 1 :query 0 :mask 1))
      (chk "txq-u-r16" (aref (sm89-r cpu) 16) #x00005502)
      ;; TMML, TXD, TXD.U
      (setf (aref (sm89-r cpu) 10) #xA1)
      (run1 cpu (sm89-assemble 'tmml :rd 4 :ra 10 :handle cb-ref :dim 1 :mask 3))
      (chk "tmml-2d" (aref (sm89-r cpu) 4) #x01E042A1)
      (setf (aref (sm89-r cpu) 10) #x20 (aref (sm89-r cpu) 11) #x30 (aref (sm89-r cpu) 12) 4 (aref (sm89-r cpu) 14) #x05)
      (run1 cpu (sm89-assemble 'txd-u :rd 4 :ra 10 :rb 14 :ua 5 :b91 1 :dim 5 :mask 1))
      (chk "txd-u-arr" (aref (sm89-r cpu) 4) #x01045525)
      (run1 cpu (sm89-assemble 'txd :rd 4 :ra 10 :rb 14 :handle cb-ref :dim 1 :mask 1))
      (chk "txd-2d" (aref (sm89-r cpu) 4) #x01004225)
      ;; SULD.P, SUST.P, SURED, SUATOM
      (setf (aref (sm89-r cpu) 10) #x33 (aref (sm89-r cpu) 11) #x44)
      (run1 cpu (sm89-assemble 'suld-p :rd 4 :ra 10 :handle cb-ref :dim 3 :mask 5))
      (chk "suld-p-r4" (aref (sm89-r cpu) 4) #x03004233)
      (chk "suld-p-r5" (aref (sm89-r cpu) 5) #x23004233)
      (setf (aref (sm89-r cpu) 20) #x0A (aref (sm89-r cpu) 21) #x0B)
      (run1 cpu (sm89-assemble 'sust-p :ra 10 :data 20 :handle cb-ref :dim 3 :mask 6))
      (chk "sust-p-tag" *tex-store-tag* #x036423AB)
      (setf (aref (sm89-r cpu) 20) #x25)
      (run1 cpu (sm89-assemble 'sured :ra 10 :data 20 :handle cb-ref :dim 3 :atype 0 :how 0))
      (chk "sured-add" *surf-atom-val* #x125)
      (setf (aref (sm89-r cpu) 20) #x77)
      (run1 cpu (sm89-assemble 'suatom :rd 4 :ra 10 :data 20 :handle cb-ref :dim 1 :atype 1 :how 8))
      (chk "suatom-exch-old" (aref (sm89-r cpu) 4) #x125)
      (chk "suatom-exch-mem" *surf-atom-val* #x77)
      ;; Tex/surface illegal & refused checks
      (run1 cpu (sm89-assemble 'tex :rd 4 :ra 10 :dim 6 :mask 1))
      (chk "tex-dim6-illegal" (sm89-exc cpu) +exc-illegal+)
      (run1 cpu (sm89-assemble 'tex :rd 4 :ra 10 :dim 7 :mask 1))
      (chk "tex-dim7-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'tld :rd 4 :ra 10 :dim 1 :lod 0 :mask 1))
      (chk "tld-lod0-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'tld4 :rd 4 :ra 10 :dim 1 :aoffi 3 :mask 1))
      (chk "tld4-aoffi3-illegal" (sm89-exc cpu) +exc-illegal+)
      (run1 cpu (sm89-assemble 'txq :rd 4 :ra 10 :query 1 :mask 1))
      (chk "txq-q1-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'suld-p :rd 4 :ra 10 :dim 6 :mask 1))
      (chk "suld-dim6-illegal" (sm89-exc cpu) +exc-illegal+)
      (run1 cpu (sm89-assemble 'suatom :rd 4 :ra 10 :data 20 :dim 3 :atype 0 :how 3))
      (chk "suatom-how3-refused" (sm89-exc cpu) +exc-refused+)))
  (format t "sm89_sem: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
