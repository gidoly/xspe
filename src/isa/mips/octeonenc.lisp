;;;; octeonenc.lisp - Cavium/Marvell Octeon (MIPS64r2 + IOCT/IOCTP/IOCT2) encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Inherits standard MIPS I/II/III integer encodings from :vr4300 (excluding
;;;; COP0/COP1/COP2, cache, and lwc2/ldc2/swc2/sdc2 whose major opcodes 0xC8/
;;;; 0xD8/0xE8/0xF8 are repurposed by Octeon BBIT0/BBIT032/BBIT1/BBIT132), and
;;;; adds MIPS64r2 integer + Octeon/Octeon+/Octeon2 encodings from GNU binutils
;;;; 2.44 (opcodes/mips-opc.c [BINUTILS]).

(in-package :isa.mips)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((skip '(lwc2 ldc2 swc2 sdc2 mfc2 dmfc2 mtc2 dmtc2 cfc2 ctc2 bc2f bc2fl bc2t bc2tl c2
                mfc0 dmfc0 mtc0 dmtc0 cfc0 ctc0 bc0f bc0fl bc0t bc0tl c0
                tlbp tlbr tlbwi tlbwr eret wait cache
                lwc1 ldc1 swc1 sdc1 mfc1 dmfc1 mtc1 dmtc1 cfc1 ctc1 bc1f bc1fl bc1t bc1tl c1))
        (updated nil))
    (dolist (e (reverse *mips-encodings*))
      (let* ((name (first e))
             (enc (second e))
             (models (third e))
             (pinfo (fifth e))
             (top6 (subseq enc 0 (min 6 (length enc)))))
        (if (and (member :vr4300 models)
                 (not (member :octeon models))
                 (not (member name skip))
                 (not (member :cp pinfo))
                 (not (member top6 '("010000" "010001" "010010" "110001" "110101" "111001" "111101")
                              :test #'string=)))
            (push (list* name enc (append models '(:octeon)) (cdddr e)) updated)
            (push e updated))))
    (setq *mips-encodings* updated)))

;;; ---- MIPS64 Release 2 integer encodings ----

(defmipsenc mul    "011100 rs:5 rt:5 rd:5 00000 000010" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc madd   "011100 rs:5 rt:5 0000000000 000000" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc maddu  "011100 rs:5 rt:5 0000000000 000001" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc msub   "011100 rs:5 rt:5 0000000000 000100" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc msubu  "011100 rs:5 rt:5 0000000000 000101" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc clz    "011100 rs:5 ..... rd:5 00000 100000" :in (:octeon) :args "U,s"  :pinfo (:wr-1 :rd-2))
(defmipsenc clo    "011100 rs:5 ..... rd:5 00000 100001" :in (:octeon) :args "U,s"  :pinfo (:wr-1 :rd-2))
(defmipsenc dclz   "011100 rs:5 ..... rd:5 00000 100100" :in (:octeon) :args "U,s"  :pinfo (:wr-1 :rd-2))
(defmipsenc dclo   "011100 rs:5 ..... rd:5 00000 100101" :in (:octeon) :args "U,s"  :pinfo (:wr-1 :rd-2))

(defmipsenc rotr    "000000 00001 rt:5 rd:5 sa:5 000010"    :in (:octeon) :args "d,w,<"   :pinfo (:wr-1 :rd-2))
(defmipsenc rotrv   "000000 rs:5 rt:5 rd:5 00001 000110"    :in (:octeon) :args "d,t,s"   :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc drotr   "000000 00001 rt:5 rd:5 sa:5 111010"    :in (:octeon) :args "d,w,<"   :pinfo (:wr-1 :rd-2))
(defmipsenc drotr32 "000000 00001 rt:5 rd:5 sa:5 111110"    :in (:octeon) :args "d,w,<"   :pinfo (:wr-1 :rd-2))
(defmipsenc drotrv  "000000 rs:5 rt:5 rd:5 00001 010110"    :in (:octeon) :args "d,t,s"   :pinfo (:wr-1 :rd-2 :rd-3))

(defmipsenc ext    "011111 rs:5 rt:5 msbd:5 lsb:5 000000" :in (:octeon) :args "t,r,+A,+C" :pinfo (:wr-1 :rd-2))
(defmipsenc dextm  "011111 rs:5 rt:5 msbd:5 lsb:5 000001" :in (:octeon) :args "t,r,+A,+G" :pinfo (:wr-1 :rd-2))
(defmipsenc dextu  "011111 rs:5 rt:5 msbd:5 lsb:5 000010" :in (:octeon) :args "t,r,+E,+H" :pinfo (:wr-1 :rd-2))
(defmipsenc dext   "011111 rs:5 rt:5 msbd:5 lsb:5 000011" :in (:octeon) :args "t,r,+A,+H" :pinfo (:wr-1 :rd-2))
(defmipsenc ins    "011111 rs:5 rt:5 msb:5  lsb:5 000100" :in (:octeon) :args "t,r,+A,+B" :pinfo (:wr-1 :rd-2))
(defmipsenc dinsm  "011111 rs:5 rt:5 msb:5  lsb:5 000101" :in (:octeon) :args "t,r,+A,+F" :pinfo (:wr-1 :rd-2))
(defmipsenc dinsu  "011111 rs:5 rt:5 msb:5  lsb:5 000110" :in (:octeon) :args "t,r,+E,+F" :pinfo (:wr-1 :rd-2))
(defmipsenc dins   "011111 rs:5 rt:5 msb:5  lsb:5 000111" :in (:octeon) :args "t,r,+A,+B" :pinfo (:wr-1 :rd-2))

(defmipsenc wsbh   "011111 00000 rt:5 rd:5 00010 100000" :in (:octeon) :args "d,w" :pinfo (:wr-1 :rd-2))
(defmipsenc seb    "011111 00000 rt:5 rd:5 10000 100000" :in (:octeon) :args "d,w" :pinfo (:wr-1 :rd-2))
(defmipsenc seh    "011111 00000 rt:5 rd:5 11000 100000" :in (:octeon) :args "d,w" :pinfo (:wr-1 :rd-2))
(defmipsenc dsbh   "011111 00000 rt:5 rd:5 00010 100100" :in (:octeon) :args "d,w" :pinfo (:wr-1 :rd-2))
(defmipsenc dshd   "011111 00000 rt:5 rd:5 00101 100100" :in (:octeon) :args "d,w" :pinfo (:wr-1 :rd-2))

;;; ---- Cavium/Marvell Octeon (IOCT) encodings ----

(defmipsenc dmul   "011100 rs:5 rt:5 rd:5 00000 000011" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc mtm0   "011100 rs:5 rt:5 0000000000 001000" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc mtp0   "011100 rs:5 rt:5 0000000000 001001" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc mtp1   "011100 rs:5 rt:5 0000000000 001010" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc mtp2   "011100 rs:5 rt:5 0000000000 001011" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc mtm1   "011100 rs:5 rt:5 0000000000 001100" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc mtm2   "011100 rs:5 rt:5 0000000000 001101" :in (:octeon) :args "s,t"   :pinfo (:rd-1 :rd-2))
(defmipsenc vmulu  "011100 rs:5 rt:5 rd:5 00000 001111" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc vmm0   "011100 rs:5 rt:5 rd:5 00000 010000" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc v3mulu "011100 rs:5 rt:5 rd:5 00000 010001" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))

(defmipsenc baddu  "011100 rs:5 rt:5 rd:5 00000 101000" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc seq    "011100 rs:5 rt:5 rd:5 00000 101010" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc sne    "011100 rs:5 rt:5 rd:5 00000 101011" :in (:octeon) :args "d,v,t" :pinfo (:wr-1 :rd-2 :rd-3))
(defmipsenc pop    "011100 rs:5 00000 rd:5 00000 101100" :in (:octeon) :args "d,v"  :pinfo (:wr-1 :rd-2))
(defmipsenc dpop   "011100 rs:5 00000 rd:5 00000 101101" :in (:octeon) :args "d,v"  :pinfo (:wr-1 :rd-2))
(defmipsenc seqi   "011100 rs:5 rt:5 imm:10 101110"       :in (:octeon) :args "t,r,+Q" :pinfo (:wr-1 :rd-2))
(defmipsenc snei   "011100 rs:5 rt:5 imm:10 101111"       :in (:octeon) :args "t,r,+Q" :pinfo (:wr-1 :rd-2))
(defmipsenc cins   "011100 rs:5 rt:5 rd:5 sa:5 110010"   :in (:octeon) :args "t,r,+p,+S" :pinfo (:wr-1 :rd-2))
(defmipsenc cins32 "011100 rs:5 rt:5 rd:5 sa:5 110011"   :in (:octeon) :args "t,r,+p,+s" :pinfo (:wr-1 :rd-2))
(defmipsenc exts   "011100 rs:5 rt:5 rd:5 sa:5 111010"   :in (:octeon) :args "t,r,+p,+S" :pinfo (:wr-1 :rd-2))
(defmipsenc exts32 "011100 rs:5 rt:5 rd:5 sa:5 111011"   :in (:octeon) :args "t,r,+p,+s" :pinfo (:wr-1 :rd-2))

(defmipsenc bbit0   "110010 rs:5 sa:5 offset:16" :in (:octeon) :args "s,+x,p" :pinfo (:rd-1 :cbd))
(defmipsenc bbit032 "110110 rs:5 sa:5 offset:16" :in (:octeon) :args "s,+X,p" :pinfo (:rd-1 :cbd))
(defmipsenc bbit1   "111010 rs:5 sa:5 offset:16" :in (:octeon) :args "s,+x,p" :pinfo (:rd-1 :cbd))
(defmipsenc bbit132 "111110 rs:5 sa:5 offset:16" :in (:octeon) :args "s,+X,p" :pinfo (:rd-1 :cbd))

(defmipsenc synciobdma "000000 000000000000000 00010 001111" :in (:octeon) :args "" :pinfo (:nods))
(defmipsenc syncw      "000000 000000000000000 00100 001111" :in (:octeon) :args "" :pinfo (:nods))
(defmipsenc syncws     "000000 000000000000000 00101 001111" :in (:octeon) :args "" :pinfo (:nods))
(defmipsenc syncs      "000000 000000000000000 00110 001111" :in (:octeon) :args "" :pinfo (:nods))

;;; ---- Octeon+ (IOCTP) and Octeon2 (IOCT2) encodings ----

(defmipsenc saa     "011100 rs:5 rt:5 0000000000 011000" :in (:octeon) :args "t,(b)" :pinfo (:rd-1 :rd-2 :sm))
(defmipsenc saad    "011100 rs:5 rt:5 0000000000 011001" :in (:octeon) :args "t,(b)" :pinfo (:rd-1 :rd-2 :sm))

(defmipsenc lai     "011100 rs:5 00000 rd:5 00010 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc laid    "011100 rs:5 00000 rd:5 00011 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc lad     "011100 rs:5 00000 rd:5 00110 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc ladd    "011100 rs:5 00000 rd:5 00111 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc las     "011100 rs:5 00000 rd:5 01010 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc lasd    "011100 rs:5 00000 rd:5 01011 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc lac     "011100 rs:5 00000 rd:5 01110 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc lacd    "011100 rs:5 00000 rd:5 01111 011111" :in (:octeon) :args "d,(b)"   :pinfo (:wr-1 :rd-2 :lm :sm))
(defmipsenc laa     "011100 rs:5 rt:5  rd:5 10010 011111" :in (:octeon) :args "d,(b),t" :pinfo (:wr-1 :rd-2 :rd-3 :lm :sm))
(defmipsenc laad    "011100 rs:5 rt:5  rd:5 10011 011111" :in (:octeon) :args "d,(b),t" :pinfo (:wr-1 :rd-2 :rd-3 :lm :sm))
(defmipsenc law     "011100 rs:5 rt:5  rd:5 10110 011111" :in (:octeon) :args "d,(b),t" :pinfo (:wr-1 :rd-2 :rd-3 :lm :sm))
(defmipsenc lawd    "011100 rs:5 rt:5  rd:5 10111 011111" :in (:octeon) :args "d,(b),t" :pinfo (:wr-1 :rd-2 :rd-3 :lm :sm))
(defmipsenc zcb     "011100 rs:5 00000 00000 11100 011111" :in (:octeon) :args "(b)"    :pinfo (:rd-1 :sm))
(defmipsenc zcbt    "011100 rs:5 00000 00000 11101 011111" :in (:octeon) :args "(b)"    :pinfo (:rd-1 :sm))

(defmipsenc lwx     "011111 rs:5 rt:5 rd:5 00000 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc lhx     "011111 rs:5 rt:5 rd:5 00100 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc lbux    "011111 rs:5 rt:5 rd:5 00110 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc ldx     "011111 rs:5 rt:5 rd:5 01000 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc lwux    "011111 rs:5 rt:5 rd:5 10000 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc lhux    "011111 rs:5 rt:5 rd:5 10100 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))
(defmipsenc lbx     "011111 rs:5 rt:5 rd:5 10110 001010" :in (:octeon) :args "d,t(b)" :pinfo (:wr-1 :rd-2 :rd-3 :lm))

(defmipsenc qmacs.00 "011100 rs:5 rt:5 00000 00000 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmacs.01 "011100 rs:5 rt:5 00000 00001 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmacs.02 "011100 rs:5 rt:5 00000 00010 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmacs.03 "011100 rs:5 rt:5 00000 00011 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmac.00  "011100 rs:5 rt:5 00000 10000 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmac.01  "011100 rs:5 rt:5 00000 10001 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmac.02  "011100 rs:5 rt:5 00000 10010 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
(defmipsenc qmac.03  "011100 rs:5 rt:5 00000 10011 010010" :in (:octeon) :args "s,t" :pinfo (:rd-1 :rd-2))
