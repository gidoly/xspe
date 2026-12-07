;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM89 semantics checks: integer ALU, predicates, uniform datapath, I/O, and refusals.
(in-package :isa.sm89)

(let ((fails 0) (checks 0))
  (labels ((chk (label got want)
             (incf checks)
             (unless (eql got want)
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

      ;; Refused instructions raise +exc-refused+
      (run1 cpu (sm89-assemble 'psetp))
      (chk "psetp-refused" (sm89-exc cpu) +exc-refused+)
      (run1 cpu (sm89-assemble 'qmma :rd 1 :ra 2 :rb 3 :rc 4))
      (chk "qmma-refused" (sm89-exc cpu) +exc-refused+)))
  (format t "sm89_sem: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
