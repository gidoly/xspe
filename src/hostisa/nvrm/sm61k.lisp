;;;; sm61k.lisp - the compute kernels of a Pascal GPU (sm60, sm61) for the raw NVIDIA RM host, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each kernel is a program of the ISA's own instructions (src/isa/nvsass, SM53's names and fields) with its
;;;; scheduling hints (SM53-PROGRAM's :SCHED: :WR-BAR, :RD-BAR, :WAIT, a stall of 15). This file is no part of a kit: evaluated
;;;; under XSPE_NVSASS_SM61 it prints gen/sm61k.lisp, the words the host loads, and the test nvrm_sm61k_gen
;;;; compares the two (-DXSPE_ACCEPT=ON writes the file). The words run on the ISA's executor in nvrm_kmd's and
;;;; nvrm_present's reference GPU (sm61ref.lisp), and on a card in nvrm_sm61_hw and nvrm_present_hw.
;;;;
;;;; S2R's registers: #x21 is the thread's x in its group, #x25 and #x26 the group's x and y. CMP: 1 less,
;;;; 2 equal, 6 greater or equal. An address is a register pair.

(in-package :isa.nvsass)

(defun mad32 (&key rd ra rb rc (wait 0))
  "RD = RA * RB + RC as three XMADs, 16 bits of each factor at a time. RD is none of RA and RB."
  `((xmad-r :rd ,rd :ra ,ra :rb ,rb :rc ,rc :wait ,wait)
    (xmad-r :rd ,rd :ra ,ra :rb ,rb :rc ,rd :half-a 1 :psl 1)
    (xmad-r :rd ,rd :ra ,ra :rb ,rb :rc ,rd :half-b 1 :psl 1)))

(defun print-kernel (name doc items)
  (let ((words (sm53-program (loop for i in items
                                   append (if (and (consp i) (eq (car i) 'mad32)) (apply #'mad32 (cdr i)) (list i)))
                             :sched t)))
    (format t "~%(defnvrm-sm61k ~A~%  ~S" name (substitute #\Space #\Newline (first-line doc)))
    (dotimes (i (length words))
      (format t "~A#x~16,'0X" (if (= (mod i 4) 0) (format nil "~%  ") " ") (aref words i)))
    (format t ")~%")))

(defun first-line (doc) (subseq doc 0 (or (position #\Newline doc) (length doc))))

(defmacro defsm61k (name doc &rest items) `(print-kernel ,name ,doc ',items))

(format t ";;;; sm61k.lisp - the words of a Pascal GPU's compute kernels (generated from ../sm61k.lisp, do not edit).~%")
(format t ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%;;;;~%")
(format t ";;;; A line is a bundle: the scheduling word and three instructions (nvrm_sm61k_gen).~%~%(in-package :hostisa.nvrm)~%")

(defsm61k "add-tid"
  "out[tid] = c[0][8] + c[0][12] + tid, out at c[0][0]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 3)
  (iadd3-r :rd 2 :ra 2 :rb 6 :rc 6 :wait 1)  ; the S2R
  (iadd3-r :rd 2 :ra 2 :rb 6 :rc 6)
  (iadd3-r :rd 4 :ra 4 :rb 5 :rc 6)
  (stg :ra 2 :rd 4 :e 1 :size 4)
  (exit))

(defsm61k "ldg-add"
  "dst[tid] = src[tid] + c[0][0x10], src at c[0][0], dst at c[0][8]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 3)
  (mov-c :rd 7 :cbuf-bank 0 :cbuf-offset 4)
  (shl-i :rd 8 :ra 6 :imm 2 :wait 1)  ; the S2R
  (iadd-r :rd 2 :ra 2 :rb 8)
  (iadd-r :rd 4 :ra 4 :rb 8)
  (ldg :rd 9 :ra 2 :e 1 :size 4 :wr-bar 0)
  (iadd-r :rd 9 :ra 9 :rb 7 :wait 1)  ; the LDG
  (stg :ra 4 :rd 9 :e 1 :size 4)
  (exit))

(defsm61k "shfl-xor"
  "v = c[0][8] + tid through shared memory: out[tid] = v + the v of tid xor 32, out at c[0][0]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (mov32i :rd 7 :imm32 #x80)
  (iadd-r :rd 5 :ra 4 :rb 6 :wait 1)
  (shl-i :rd 8 :ra 6 :imm 2)
  (sts :ra 8 :rd 5 :size 4 :rd-bar 1)
  (bar :pa 7 :count-imm 1 :bar-imm 1 :wait 2)  ; the STS has read R5
  (lop3-r :rd 9 :ra 8 :rb 7 :rc 255 :lut #x3C)
  (lds :rd 10 :ra 9 :size 4 :wr-bar 0)
  (iadd-r :rd 11 :ra 5 :rb 10 :wait 1)  ; the LDS
  (iadd-r :rd 2 :ra 2 :rb 8)
  (stg :ra 2 :rd 11 :e 1 :size 4)
  (exit))

(defsm61k "warp-shfl-bfly"
  "v = c[0][8] + tid through SHFL: out[tid] = v + the v of tid xor 16, out at c[0][0]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (iadd-r :rd 5 :ra 4 :rb 6 :wait 1)  ; the S2R
  (shfl :rd 7 :ra 5 :f30w2 3 :b28 1 :rb 16 :b29 1 :f34w13 #x1F :f48w3 7 :wr-bar 0)
  (iadd-r :rd 8 :ra 5 :rb 7 :wait 1)  ; the SHFL
  (shl-i :rd 9 :ra 6 :imm 2)
  (iadd-r :rd 2 :ra 2 :rb 9)
  (stg :ra 2 :rd 8 :e 1 :size 4)
  (exit))

(defsm61k "grid-atomg"
  "a 2D grid of groups: two counters added to atomically, a branch on the lane, a bias from c[1]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (s2r :rd 7 :sr #x25 :wr-bar 0)
  (s2r :rd 8 :sr #x26 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)  ; out_va lo
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)  ; out_va hi
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)  ; atom_va lo
  (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 3)  ; atom_va hi
  (mov-c :rd 9 :cbuf-bank 0 :cbuf-offset 4)  ; gx
  (mov-c :rd 10 :cbuf-bank 0 :cbuf-offset 5)  ; bx
  (mov-c :rd 11 :cbuf-bank 1 :cbuf-offset 0)  ; bias from c[1][0]
  (mov32i :rd 16 :imm32 #x1)
  (mad32 :rd 12 :ra 8 :rb 9 :rc 7 :wait 1)  ; R12 = ctaid_y * gx + ctaid_x (wait s2r)
  (mad32 :rd 13 :ra 12 :rb 10 :rc 6)  ; R13 = gidx
  (iadd-r :rd 14 :ra 13 :rb 11)  ; R14 = gidx + bias
  (atom :rd 15 :ra 4 :rb 16 :e 1 :f52w4 0 :wr-bar 0)
  (mov32i :rd 17 :imm32 #x1)
  (lop3-r :rd 17 :ra 6 :rb 17 :rc 255 :lut #xC0)  ; tid_x & 1
  (isetp-i :pred-d 0 :pred-dn 1 :cmp 2 :ra 17 :imm 0)  ; P0=even, P1=odd
  (bra :pred 1 :target (:to odd))
  (red :rd 14 :ra 4 :offset 4 :e 1 :f23w3 0 :rd-bar 0)
  (bra :target (:to join))
  odd
  (mov32i :rd 18 :imm32 #x10000)
  (iadd-r :rd 14 :ra 14 :rb 18)  ; odd: contrib += 0x10000
  join
  (shl-i :rd 19 :ra 13 :imm 2)
  (iadd-r :rd 2 :ra 2 :rb 19)
  (stg :ra 2 :rd 14 :e 1 :size 4)
  (exit :wait 1)  ; wait bar 0 (atomg/red)
  )

(defsm61k "fill"
  "a rectangle of 32-bit words filled through a mask; c[0] as SM89's fill (kernels.lisp)"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (s2r :rd 7 :sr #x25 :wr-bar 0)
  (s2r :rd 8 :sr #x26 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)  ; R2 = dst_va lo
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)  ; R3 = dst_va hi
  (mov-c :rd 9 :cbuf-bank 0 :cbuf-offset 2)  ; R9 = width
  (mov-c :rd 10 :cbuf-bank 0 :cbuf-offset 3)  ; R10 = pitch_dwords
  (mov-c :rd 11 :cbuf-bank 0 :cbuf-offset 4)  ; R11 = bx
  (mov-c :rd 12 :cbuf-bank 0 :cbuf-offset 5)  ; R12 = val
  (mov-c :rd 13 :cbuf-bank 0 :cbuf-offset 6)  ; R13 = write_mask
  (mad32 :rd 14 :ra 7 :rb 11 :rc 6 :wait 1)  ; R14 = x = ctaid.x*bx + tid.x (wait bar 0)
  (isetp-r :pred-d 0 :cmp 6 :ra 14 :rb 9)
  (bra :pred 0 :target (:to exit))
  (mad32 :rd 15 :ra 8 :rb 10 :rc 14)  ; R15 = y*pitch + x
  (shl-i :rd 16 :ra 15 :imm 2)  ; R16 = byte_off lo
  (shr-i :rd 17 :ra 15 :imm 30)  ; R17 = byte_off hi
  (iadd-r :rd 2 :ra 2 :rb 16)  ; R2 = new_lo
  (isetp-r :pred-d 1 :cmp 1 :ra 2 :rb 16)  ; P1 = carry
  (iadd-r :rd 3 :ra 3 :rb 17)  ; R3 = new_hi
  (mov32i :rd 18 :imm32 #x1)  ; R18 = 1
  (iadd-r :rd 3 :ra 3 :rb 18 :pred 1)  ; [@P1] R3 += 1
  (isetp-i :pred-d 2 :cmp 2 :ra 13 :imm #x7FFFF :imm-sign 1)  ; P2 = full mask (-1)
  (bra :pred 2 :target (:to store))
  (ldg :rd 19 :ra 2 :e 1 :size 4 :wr-bar 0)  ; R19 = old
  (lop3-r :rd 12 :ra 12 :rb 13 :rc 19 :lut #xE2 :wait 1)  ; (val & mask) | (old & ~mask)
  store
  (stg :ra 2 :rd 12 :e 1 :size 4)
  exit
  (exit))

(defsm61k "blit"
  "a scaled copy of a picture with its bytes reordered; c[0] as SM89's blit"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (s2r :rd 7 :sr #x25 :wr-bar 0)
  (s2r :rd 8 :sr #x26 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 3)
  (mov-c :rd 9 :cbuf-bank 0 :cbuf-offset 4)
  (mov-c :rd 10 :cbuf-bank 0 :cbuf-offset 5)
  (mov-c :rd 11 :cbuf-bank 0 :cbuf-offset 6)
  (mov-c :rd 12 :cbuf-bank 0 :cbuf-offset 7)
  (mov-c :rd 13 :cbuf-bank 0 :cbuf-offset 8)
  (mov-c :rd 14 :cbuf-bank 0 :cbuf-offset 9)
  (mov-c :rd 15 :cbuf-bank 0 :cbuf-offset 10)
  (mov-c :rd 16 :cbuf-bank 0 :cbuf-offset 11)
  (mov-c :rd 17 :cbuf-bank 0 :cbuf-offset 12)
  (mov-c :rd 18 :cbuf-bank 0 :cbuf-offset 13)
  (mov-c :rd 19 :cbuf-bank 0 :cbuf-offset 14)
  (mov-c :rd 20 :cbuf-bank 0 :cbuf-offset 15)
  (mov-c :rd 21 :cbuf-bank 0 :cbuf-offset 16)
  (mov-c :rd 22 :cbuf-bank 0 :cbuf-offset 17)
  (mad32 :rd 23 :ra 7 :rb 11 :rc 6 :wait 1)  ; R23 = px
  (isetp-r :pred-d 0 :cmp 6 :ra 23 :rb 9)
  (bra :pred 0 :target (:to exit))
  (isetp-r :pred-d 1 :cmp 6 :ra 8 :rb 22)
  (bra :pred 1 :target (:to exit))
  (mov32i :rd 26 :imm32 #x0)  ; R26 = 0
  (mad32 :rd 24 :ra 23 :rb 16 :rc 15)  ; R24 = u_q16
  (shr-i :rd 24 :ra 24 :imm 16 :signed 1)  ; sx = u_q16 >> 16 (signed)
  (imnmx-r :rd 24 :ra 24 :rb 26 :signed 1 :pred-s-not 1)
  (imnmx-r :rd 24 :ra 24 :rb 13 :signed 1)
  (mad32 :rd 27 :ra 8 :rb 18 :rc 17)  ; R27 = v_q16
  (shr-i :rd 27 :ra 27 :imm 16 :signed 1)  ; sy = v_q16 >> 16 (signed)
  (imnmx-r :rd 27 :ra 27 :rb 26 :signed 1 :pred-s-not 1)
  (imnmx-r :rd 27 :ra 27 :rb 14 :signed 1)
  (mov32i :rd 25 :imm32 #x1)  ; R25 = 1
  ;; src EA = {R4,R5} + (sy*src_pitch + sx)*4
  (mad32 :rd 28 :ra 27 :rb 12 :rc 24)
  (shl-i :rd 29 :ra 28 :imm 2)
  (shr-i :rd 30 :ra 28 :imm 30)
  (iadd-r :rd 4 :ra 4 :rb 29)
  (isetp-r :pred-d 2 :cmp 1 :ra 4 :rb 29)
  (iadd-r :rd 5 :ra 5 :rb 30)
  (iadd-r :rd 5 :ra 5 :rb 25 :pred 2)
  (ldg :rd 31 :ra 4 :e 1 :size 4 :wr-bar 1)  ; R31 = texel (wr-bar 1)
  ;; dst EA = {R2,R3} + (y*dst_pitch + px)*4 overlapped with LDG latency
  (mad32 :rd 28 :ra 8 :rb 10 :rc 23)
  (shl-i :rd 29 :ra 28 :imm 2)
  (shr-i :rd 30 :ra 28 :imm 30)
  (iadd-r :rd 2 :ra 2 :rb 29)
  (isetp-r :pred-d 3 :cmp 1 :ra 2 :rb 29)
  (iadd-r :rd 3 :ra 3 :rb 30)
  (iadd-r :rd 3 :ra 3 :rb 25 :pred 3)
  (prmt-r :rd 31 :ra 31 :rb 19 :rc 255 :wait 2)  ; swizzle (wt bar 1)
  (lop3-r :rd 31 :ra 31 :rb 20 :rc 255 :lut #xFC)  ; | alpha_or
  (isetp-i :pred-d 4 :cmp 2 :ra 21 :imm #x7FFFF :imm-sign 1)
  (bra :pred 4 :target (:to store))
  (ldg :rd 32 :ra 2 :e 1 :size 4 :wr-bar 1)
  (lop3-r :rd 31 :ra 31 :rb 21 :rc 32 :lut #xE2 :wait 2)
  store
  (stg :ra 2 :rd 31 :e 1 :size 4)
  exit
  (exit))

(defsm61k "tri"
  "a triangle by its edges, its colour interpolated; c[0] as SM89's triangle"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (s2r :rd 7 :sr #x25 :wr-bar 0)
  (s2r :rd 8 :sr #x26 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 9 :cbuf-bank 0 :cbuf-offset 2)  ; bb_x0
  (mov-c :rd 10 :cbuf-bank 0 :cbuf-offset 3)  ; bb_y0
  (mov-c :rd 11 :cbuf-bank 0 :cbuf-offset 4)  ; bb_w
  (mov-c :rd 12 :cbuf-bank 0 :cbuf-offset 5)  ; bb_h
  (mov-c :rd 13 :cbuf-bank 0 :cbuf-offset 6)  ; dst_pitch
  (mov-c :rd 14 :cbuf-bank 0 :cbuf-offset 7)  ; bx
  (mad32 :rd 15 :ra 7 :rb 14 :rc 6 :wait 1)  ; lx
  (isetp-r :pred-d 0 :cmp 6 :ra 15 :rb 11)
  (bra :pred 0 :target (:to exit))
  (isetp-r :pred-d 1 :cmp 6 :ra 8 :rb 12)
  (bra :pred 1 :target (:to exit))
  (iadd-r :rd 16 :ra 9 :rb 15)  ; R16 = px
  (iadd-r :rd 17 :ra 10 :rb 8)  ; R17 = py
  ;; Edge 0..2
  (mov-c :rd 20 :cbuf-bank 0 :cbuf-offset 8)
  (mov-c :rd 21 :cbuf-bank 0 :cbuf-offset 9)
  (mov-c :rd 22 :cbuf-bank 0 :cbuf-offset 10)
  (mad32 :rd 22 :ra 16 :rb 20 :rc 22)
  (mad32 :rd 22 :ra 17 :rb 21 :rc 22)  ; R22 = e0
  (mov-c :rd 20 :cbuf-bank 0 :cbuf-offset 11)
  (mov-c :rd 21 :cbuf-bank 0 :cbuf-offset 12)
  (mov-c :rd 23 :cbuf-bank 0 :cbuf-offset 13)
  (mad32 :rd 23 :ra 16 :rb 20 :rc 23)
  (mad32 :rd 23 :ra 17 :rb 21 :rc 23)  ; R23 = e1
  (mov-c :rd 20 :cbuf-bank 0 :cbuf-offset 14)
  (mov-c :rd 21 :cbuf-bank 0 :cbuf-offset 15)
  (mov-c :rd 24 :cbuf-bank 0 :cbuf-offset 16)
  (mad32 :rd 24 :ra 16 :rb 20 :rc 24)
  (mad32 :rd 24 :ra 17 :rb 21 :rc 24)  ; R24 = e2
  (lop3-r :rd 22 :ra 22 :rb 23 :rc 24 :lut #xFE)  ; e0 | e1 | e2
  (isetp-r :pred-d 2 :cmp 1 :ra 22 :rb 255 :signed 1)
  (bra :pred 2 :target (:to exit))
  ;; Barycentrics w1 = float(e1)*inv_area, w2 = float(e2)*inv_area
  (mov-c :rd 18 :cbuf-bank 0 :cbuf-offset 17)
  (i2f-r :rd 23 :rb 23 :signed 1 :src-fmt 2 :dst-fmt 2 :wr-bar 1)  ; wr-bar 1
  (i2f-r :rd 24 :rb 24 :signed 1 :src-fmt 2 :dst-fmt 2 :wr-bar 1)  ; wr-bar 1
  (fmul-r :rd 23 :ra 23 :rb 18 :wait 2)  ; w1 (wt bar 1)
  (fmul-r :rd 24 :ra 24 :rb 18)  ; w2
  (mov32i :rd 20 :imm32 #x0)  ; clamp lo = 0
  (mov32i :rd 21 :imm32 #xFF)  ; clamp hi = 255
  ;; channel 0
  (mov-c :rd 25 :cbuf-bank 0 :cbuf-offset 18)
  (mov-c :rd 26 :cbuf-bank 0 :cbuf-offset 22)
  (mov-c :rd 27 :cbuf-bank 0 :cbuf-offset 26)
  (ffma-r :rd 25 :ra 23 :rb 26 :rc 25)
  (ffma-r :rd 25 :ra 24 :rb 27 :rc 25)
  (f2i-r :rd 25 :rb 25 :signed 1 :src-fmt 2 :dst-fmt 2 :rnd 3 :wr-bar 1)  ; s32 trunc (wr-bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 20 :signed 1 :pred-s-not 1 :wait 2)  ; max(0, c) (wt bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 21 :signed 1)  ; min(255, c)
  (iadd-r :rd 31 :ra 25 :rb 255)
  ;; channel 1
  (mov-c :rd 25 :cbuf-bank 0 :cbuf-offset 19)
  (mov-c :rd 26 :cbuf-bank 0 :cbuf-offset 23)
  (mov-c :rd 27 :cbuf-bank 0 :cbuf-offset 27)
  (ffma-r :rd 25 :ra 23 :rb 26 :rc 25)
  (ffma-r :rd 25 :ra 24 :rb 27 :rc 25)
  (f2i-r :rd 25 :rb 25 :signed 1 :src-fmt 2 :dst-fmt 2 :rnd 3 :wr-bar 1)  ; s32 trunc (wr-bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 20 :signed 1 :pred-s-not 1 :wait 2)  ; max(0, c) (wt bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 21 :signed 1)  ; min(255, c)
  (shl-i :rd 25 :ra 25 :imm 8)
  (lop3-r :rd 31 :ra 31 :rb 25 :rc 255 :lut #xFC)
  ;; channel 2
  (mov-c :rd 25 :cbuf-bank 0 :cbuf-offset 20)
  (mov-c :rd 26 :cbuf-bank 0 :cbuf-offset 24)
  (mov-c :rd 27 :cbuf-bank 0 :cbuf-offset 28)
  (ffma-r :rd 25 :ra 23 :rb 26 :rc 25)
  (ffma-r :rd 25 :ra 24 :rb 27 :rc 25)
  (f2i-r :rd 25 :rb 25 :signed 1 :src-fmt 2 :dst-fmt 2 :rnd 3 :wr-bar 1)  ; s32 trunc (wr-bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 20 :signed 1 :pred-s-not 1 :wait 2)  ; max(0, c) (wt bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 21 :signed 1)  ; min(255, c)
  (shl-i :rd 25 :ra 25 :imm 16)
  (lop3-r :rd 31 :ra 31 :rb 25 :rc 255 :lut #xFC)
  ;; channel 3
  (mov-c :rd 25 :cbuf-bank 0 :cbuf-offset 21)
  (mov-c :rd 26 :cbuf-bank 0 :cbuf-offset 25)
  (mov-c :rd 27 :cbuf-bank 0 :cbuf-offset 29)
  (ffma-r :rd 25 :ra 23 :rb 26 :rc 25)
  (ffma-r :rd 25 :ra 24 :rb 27 :rc 25)
  (f2i-r :rd 25 :rb 25 :signed 1 :src-fmt 2 :dst-fmt 2 :rnd 3 :wr-bar 1)  ; s32 trunc (wr-bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 20 :signed 1 :pred-s-not 1 :wait 2)  ; max(0, c) (wt bar 1)
  (imnmx-r :rd 25 :ra 25 :rb 21 :signed 1)  ; min(255, c)
  (shl-i :rd 25 :ra 25 :imm 24)
  (lop3-r :rd 31 :ra 31 :rb 25 :rc 255 :lut #xFC)
  ;; dst EA = {R2,R3} + (py*dst_pitch + px)*4
  (mad32 :rd 28 :ra 17 :rb 13 :rc 16)
  (shl-i :rd 29 :ra 28 :imm 2)
  (shr-i :rd 30 :ra 28 :imm 30)
  (mov32i :rd 20 :imm32 #x1)
  (iadd-r :rd 2 :ra 2 :rb 29)
  (isetp-r :pred-d 3 :cmp 1 :ra 2 :rb 29)
  (iadd-r :rd 3 :ra 3 :rb 30)
  (iadd-r :rd 3 :ra 3 :rb 20 :pred 3)
  (mov-c :rd 20 :cbuf-bank 0 :cbuf-offset 31)  ; prmt_sel (0 -> #x3210)
  (mov-c :rd 21 :cbuf-bank 0 :cbuf-offset 32)  ; alpha_or
  (mov32i :rd 22 :imm32 #x3210)
  (isetp-r :pred-d 4 :cmp 2 :ra 20 :rb 255)
  (sel-r :rd 20 :ra 22 :rb 20 :pred-s 4)
  (prmt-r :rd 31 :ra 31 :rb 20 :rc 255)
  (lop3-r :rd 31 :ra 31 :rb 21 :rc 255 :lut #xFC)
  (mov-c :rd 19 :cbuf-bank 0 :cbuf-offset 30)  ; write_mask
  (isetp-i :pred-d 4 :cmp 2 :ra 19 :imm #x7FFFF :imm-sign 1)
  (bra :pred 4 :target (:to store))
  (ldg :rd 32 :ra 2 :e 1 :size 4 :wr-bar 1)
  (lop3-r :rd 31 :ra 31 :rb 19 :rc 32 :lut #xE2 :wait 2)
  store
  (stg :ra 2 :rd 31 :e 1 :size 4)
  exit
  (exit))

(defsm61k "idp4a"
  "SM61 only: out[tid] = the signed dot product of four bytes of a[tid] and b[tid], + c[0][0x18];
   out, a and b at c[0][0], [8] and [0x10]"
  (s2r :rd 6 :sr #x21 :wr-bar 0)
  (mov-c :rd 2 :cbuf-bank 0 :cbuf-offset 0)
  (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 1)
  (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 2)
  (mov-c :rd 5 :cbuf-bank 0 :cbuf-offset 3)
  (mov-c :rd 8 :cbuf-bank 0 :cbuf-offset 4)
  (mov-c :rd 9 :cbuf-bank 0 :cbuf-offset 5)
  (mov-c :rd 10 :cbuf-bank 0 :cbuf-offset 6)  ; acc
  (shl-i :rd 7 :ra 6 :imm 2 :wait 1)  ; byte_off = tid * 4 (wait s2r)
  (iadd-r :rd 2 :ra 2 :rb 7)
  (iadd-r :rd 4 :ra 4 :rb 7)
  (iadd-r :rd 8 :ra 8 :rb 7)
  (ldg :rd 11 :ra 4 :e 1 :size 4 :wr-bar 0)
  (ldg :rd 12 :ra 8 :e 1 :size 4 :wr-bar 0)
  (idp-r :rd 13 :ra 11 :rb 12 :rc 10 :a-signed 1 :b-signed 1 :wait 1)  ; wait bar 0 (ldgs)
  (stg :ra 2 :rd 13 :e 1 :size 4)
  (exit))
