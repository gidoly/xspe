;;;; vif.lisp - the VIF: VIF codes as an instruction set on a vector unit's memories and registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [VUUM] ch. 6 "VIF Commands"; PCSX2 [PCSX2] (pcsx2/Vif_Codes.cpp,
;;;; Vif_Unpack.cpp at v2.2.0) where it settles what the manual calls
;;;; indeterminate. A VIF code is a word: CMD in bits 24-30, the interrupt
;;;; bit 31, NUM 16-23, IMMEDIATE 0-15; some are followed by data words. Each
;;;; is declared below (VIFCODE, src/core/commands.lisp).
;;;;
;;;; UNPACK (FLG adds TOPS) writes NUM quadwords from packed vectors of vn + 1
;;;; elements of 32 >> vl bits (vn 3 vl 3: 5-5-5-1 colours), signed unless
;;;; USN: S fills x y z w with one value, V2 writes v0 v1 v0 v1, V3 is read
;;;; as V4 (its w the next element: real hardware, PCSX2's note). With
;;;; CYCLE's CL >= WL it writes WL quadwords of every CL (skipping); with
;;;; CL < WL it writes WL of which the first CL take new data (filling:
;;;; the others repeat the next vector, normally masked). MODE 1 adds ROW,
;;;; 2 accumulates into ROW, 3 sets ROW; the MASK register (m set) chooses
;;;; per element and cycle row data, ROW, COL or no write.
;;;;
;;;; A code with the interrupt bit, at its end (its data words taken):
;;;; unless ERR's MII (bit 0) masks it, STAT's INT (bit 11) and VIS (10)
;;;; are set, the machine's line is raised, and the VIF stalls before its
;;;; next code; FBRST's STC clears VSS, VFS, VIS, INT, ER0 and ER1 (STAT
;;;; bits 8-13) and the VIF goes on [VUUM] "VIF1_STAT", "VIF1_FBRST";
;;;; [PCSX2] Vif_Transfer.cpp vifTransferLoop and vifTransfer, Vif.cpp
;;;; vif1FBRST. The words that come while it is stalled wait in the VIF
;;;; (its FIFO; 64 here, the rest counted as lost) until then: the
;;;; machine's DMA stops at a stall, so at most a quadword's rest waits.
;;;;
;;;; The machine provides what a VIF reaches beyond its VU, by defining
;;;; again: VIF-DIRECT-QWORD (DIRECT's quadwords to the GIF's PATH2),
;;;; VIF-START-MICRO (MSCAL/MSCNT: run the micro program, by default to its
;;;; end at once), VIF-RAISE (a code with the interrupt bit), VIF-MSKPATH3,
;;;; VIF-FLUSHA (VIF1 waits for PATH3 too).

(in-package :isa.vu)

(defconstant +vif-stat+ 0)
(defconstant +vif-err+ 2)
(defconstant +vif-mark+ 3)
(defconstant +vif-cycle+ 4)
(defconstant +vif-mode+ 5)
(defconstant +vif-num+ 6)
(defconstant +vif-mask+ 7)
(defconstant +vif-code+ 8)
(defconstant +vif-itops+ 9)
(defconstant +vif-base+ 10)
(defconstant +vif-ofst+ 11)
(defconstant +vif-tops+ 12)
(defconstant +vif-itop+ 13)
(defconstant +vif-top+ 14)
(defconstant +vif-r0+ 16)
(defconstant +vif-c0+ 20)

(defmacro vreg (v i) `(aref (vif-regs ,v) ,i))

(defun vif-reg-index (offset)
  "the register index of OFFSET from the VIF's register base"
  (declare (type (unsigned-byte 32) offset))
  (ldb (byte 5 4) offset))

;;; ---- the machine's hooks ------------------------------------------------------------------

(declaim (notinline vif-direct-qword vif-direct-bulk vif-start-micro vif-raise vif-mskpath3 vif-flusha))
(defun vif-direct-qword (v lo hi)
  "a quadword of DIRECT/DIRECTHL for the GIF (the machine's PATH2)"
  (declare (type vif v) (type (unsigned-byte 64) lo hi) (ignore v lo hi))
  nil)
(defun vif-direct-bulk (v ea qwc)
  "QWC contiguous little-endian quadwords of DIRECT/DIRECTHL from flat EA for the GIF (the machine's PATH2)"
  (declare (type vif v) (type (unsigned-byte 64) ea) (type (unsigned-byte 32) qwc))
  (let ((a ea))
    (declare (type (unsigned-byte 64) a))
    (dotimes (i qwc)
      (vif-direct-qword v (bswap 64 (mem-read 64 a)) (bswap 64 (mem-read 64 (+ a 8))))
      (setq a (+ a 16))))
  nil)
(defun vif-start-micro (v u pc)
  "MSCAL/MSCALF/MSCNT: start U's micro program at PC (bytes)"
  (declare (type vif v) (type vu u) (type (unsigned-byte 32) pc) (ignore v))
  (vu-run u pc)
  nil)
(defun vif-raise (v)
  "a VIF code with the interrupt bit has run"
  (declare (type vif v) (ignore v))
  nil)
(defun vif-mskpath3 (v on)
  (declare (type vif v) (type (unsigned-byte 1) on) (ignore v on))
  nil)
(defun vif-flusha (v)
  "FLUSHA: the codes after it wait for PATH3's transfers too"
  (declare (type vif v) (ignore v))
  nil)

;;; ---- UNPACK -------------------------------------------------------------------------------

(defun vif-unpack-bits (cmd)
  "the bits of one packed vector of UNPACK CMD"
  (declare (type (unsigned-byte 32) cmd))
  (let ((vn (ldb (byte 2 2) cmd)) (vl (ldb (byte 2 0) cmd)))
    (if (= vl 3) 16 (* (+ vn 1) (ash 32 (- vl))))))

(defun vif-unpack-words (v cmd num)
  "the data words of UNPACK CMD writing NUM quadwords with the current CYCLE"
  (declare (type vif v) (type (unsigned-byte 32) cmd num))
  (let* ((cl (ldb (byte 8 0) (vreg v +vif-cycle+))) (wl (max 1 (ldb (byte 8 8) (vreg v +vif-cycle+))))
         (vectors (if (>= cl wl) num (+ (* (floor num wl) cl) (min (mod num wl) cl)))))
    (ceiling (* vectors (vif-unpack-bits cmd)) 32)))

(defun vif-data-element (v byte bits usn)
  "the element of BITS at BYTE of UNPACK's data, extended to 32 bits"
  (declare (type vif v) (type (unsigned-byte 32) byte) (type (unsigned-byte 8) bits) (type (unsigned-byte 1) usn))
  (let* ((w (aref (vif-buf v) (logand (ash byte -2) 1023)))
         (e (ldb (byte bits (* 8 (logand byte 3))) w)))
    (cond ((= bits 32) e)
          ((= usn 1) e)
          ((logbitp (- bits 1) e) (wrap 32 (- e (ash 1 bits))))
          (t e))))

(defun vif-write-element (v u addr k data cl doMask mode)
  "element K of quadword ADDR of U's data memory, from DATA, by MASK and MODE"
  (declare (type vif v) (type vu u) (type (unsigned-byte 32) addr data) (type (unsigned-byte 8) k cl mode)
           (type (unsigned-byte 1) doMask))
  (let* ((m (if (= doMask 1) (ldb (byte 2 (+ (* 8 (min cl 3)) (* 2 k))) (vreg v +vif-mask+)) 0))
         (a (+ (vu-data-base u) (logand (+ (* 16 addr) (* 4 k)) (vu-data-mask u))))
         (row (+ +vif-r0+ k)))
    (case m
      (0 (mem-write 32 a (bswap 32 (case mode
                                     (1 (wrap 32 (+ data (vreg v row))))
                                     (2 (setf (vreg v row) (wrap 32 (+ (vreg v row) data))) (vreg v row))
                                     (3 (setf (vreg v row) data) data)
                                     (t data)))))
      (1 (mem-write 32 a (bswap 32 (vreg v row))))
      (2 (mem-write 32 a (bswap 32 (vreg v (+ +vif-c0+ (min cl 3))))))
      (t nil)))
  nil)

(defun vif-write-quad-plain (base dmask addr e0 e1 e2 e3)
  "write one unmasked mode-0 quadword to VU data memory at quadword ADDR"
  (declare (type (unsigned-byte 32) base dmask addr e0 e1 e2 e3))
  (let ((a (+ base (logand (ash addr 4) dmask))))
    (declare (type (unsigned-byte 32) a))
    (mem-write 64 a (bswap 64 (logior e0 (ash e1 32))))
    (mem-write 64 (+ a 8) (bswap 64 (logior e2 (ash e3 32)))))
  nil)

(defun vif-unpack (v u vn vl domask usn num addr)
  "UNPACK's NUM quadwords from ADDR, its data in BUF"
  (declare (type vif v) (type vu u) (type (unsigned-byte 8) vn vl domask usn) (type (unsigned-byte 32) num addr))
  (let* ((regs (vif-regs v)) (buf (vif-buf v))
         (base (vu-data-base u)) (dmask (vu-data-mask u))
         (cycle (aref regs +vif-cycle+))
         (cl (ldb (byte 8 0) cycle)) (wl (max 1 (ldb (byte 8 8) cycle)))
         (filling (< cl wl))
         (skip (if filling 0 (- cl wl)))
         (mode (if (and (= vn 3) (= vl 3)) 0 (logand (aref regs +vif-mode+) 3))))
    (declare (type (unsigned-byte 32) base dmask cycle cl wl skip) (type (unsigned-byte 8) mode))
    (setf (vif-unpacks v) (wrap 64 (+ (vif-unpacks v) 1)))
    (if (and (= domask 0) (= mode 0) (not filling) (= (logand dmask 15) 15)
             (or (= vl 0) (= vn 3)))
        ;; Fast path: unmasked, mode 0, non-filling (cl >= wl) for S-32, V2-32, V3-32, V4-32, V4-16, V4-8, V4-5
        (let ((wi 0) (c 0))
          (declare (type (unsigned-byte 32) wi c))
          (case (logior (ash vn 2) vl)
            (#x0C ;; V4-32
             (dotimes (i num)
               (let ((w0 (aref buf (logand wi 1023)))
                     (w1 (aref buf (logand (+ wi 1) 1023)))
                     (w2 (aref buf (logand (+ wi 2) 1023)))
                     (w3 (aref buf (logand (+ wi 3) 1023))))
                 (declare (type (unsigned-byte 32) w0 w1 w2 w3))
                 (vif-write-quad-plain base dmask addr w0 w1 w2 w3))
               (setq wi (+ wi 4) addr (logand (+ addr 1) #x3FF) c (+ c 1))
               (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0))))
            (#x08 ;; V3-32 (w3 reads the next word, matching real hardware)
             (dotimes (i num)
               (let ((w0 (aref buf (logand wi 1023)))
                     (w1 (aref buf (logand (+ wi 1) 1023)))
                     (w2 (aref buf (logand (+ wi 2) 1023)))
                     (w3 (aref buf (logand (+ wi 3) 1023))))
                 (declare (type (unsigned-byte 32) w0 w1 w2 w3))
                 (vif-write-quad-plain base dmask addr w0 w1 w2 w3))
               (setq wi (+ wi 3) addr (logand (+ addr 1) #x3FF) c (+ c 1))
               (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0))))
            (#x04 ;; V2-32
             (dotimes (i num)
               (let* ((w0 (aref buf (logand wi 1023)))
                      (w1 (aref buf (logand (+ wi 1) 1023)))
                      (q (bswap 64 (logior w0 (ash w1 32))))
                      (a (+ base (logand (ash addr 4) dmask))))
                 (declare (type (unsigned-byte 32) w0 w1 a) (type (unsigned-byte 64) q))
                 (mem-write 64 a q)
                 (mem-write 64 (+ a 8) q))
               (setq wi (+ wi 2) addr (logand (+ addr 1) #x3FF) c (+ c 1))
               (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0))))
            (#x00 ;; S-32
             (dotimes (i num)
               (let* ((w0 (aref buf (logand wi 1023)))
                      (q (bswap 64 (logior w0 (ash w0 32))))
                      (a (+ base (logand (ash addr 4) dmask))))
                 (declare (type (unsigned-byte 32) w0 a) (type (unsigned-byte 64) q))
                 (mem-write 64 a q)
                 (mem-write 64 (+ a 8) q))
               (setq wi (+ wi 1) addr (logand (+ addr 1) #x3FF) c (+ c 1))
               (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0))))
            (#x0D ;; V4-16
             (if (= usn 1)
                 (dotimes (i num)
                   (let ((w0 (aref buf (logand wi 1023)))
                         (w1 (aref buf (logand (+ wi 1) 1023))))
                     (declare (type (unsigned-byte 32) w0 w1))
                     (vif-write-quad-plain base dmask addr
                                           (ldb (byte 16 0) w0) (ldb (byte 16 16) w0)
                                           (ldb (byte 16 0) w1) (ldb (byte 16 16) w1)))
                   (setq wi (+ wi 2) addr (logand (+ addr 1) #x3FF) c (+ c 1))
                   (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))
                 (dotimes (i num)
                   (let* ((w0 (aref buf (logand wi 1023)))
                          (w1 (aref buf (logand (+ wi 1) 1023)))
                          (e0 (ldb (byte 16 0) w0)) (e1 (ldb (byte 16 16) w0))
                          (e2 (ldb (byte 16 0) w1)) (e3 (ldb (byte 16 16) w1)))
                     (declare (type (unsigned-byte 32) w0 w1 e0 e1 e2 e3))
                     (when (logbitp 15 e0) (setq e0 (logior e0 #xFFFF0000)))
                     (when (logbitp 15 e1) (setq e1 (logior e1 #xFFFF0000)))
                     (when (logbitp 15 e2) (setq e2 (logior e2 #xFFFF0000)))
                     (when (logbitp 15 e3) (setq e3 (logior e3 #xFFFF0000)))
                     (vif-write-quad-plain base dmask addr e0 e1 e2 e3))
                   (setq wi (+ wi 2) addr (logand (+ addr 1) #x3FF) c (+ c 1))
                   (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))))
            (#x0E ;; V4-8
             (if (= usn 1)
                 (dotimes (i num)
                   (let ((w0 (aref buf (logand wi 1023))))
                     (declare (type (unsigned-byte 32) w0))
                     (vif-write-quad-plain base dmask addr
                                           (ldb (byte 8 0) w0) (ldb (byte 8 8) w0)
                                           (ldb (byte 8 16) w0) (ldb (byte 8 24) w0)))
                   (setq wi (+ wi 1) addr (logand (+ addr 1) #x3FF) c (+ c 1))
                   (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))
                 (dotimes (i num)
                   (let* ((w0 (aref buf (logand wi 1023)))
                          (e0 (ldb (byte 8 0) w0)) (e1 (ldb (byte 8 8) w0))
                          (e2 (ldb (byte 8 16) w0)) (e3 (ldb (byte 8 24) w0)))
                     (declare (type (unsigned-byte 32) w0 e0 e1 e2 e3))
                     (when (logbitp 7 e0) (setq e0 (logior e0 #xFFFFFF00)))
                     (when (logbitp 7 e1) (setq e1 (logior e1 #xFFFFFF00)))
                     (when (logbitp 7 e2) (setq e2 (logior e2 #xFFFFFF00)))
                     (when (logbitp 7 e3) (setq e3 (logior e3 #xFFFFFF00)))
                     (vif-write-quad-plain base dmask addr e0 e1 e2 e3))
                   (setq wi (+ wi 1) addr (logand (+ addr 1) #x3FF) c (+ c 1))
                   (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))))
            (t ;; #x0F: V4-5
             (let ((data 0))
               (declare (type (unsigned-byte 32) data))
               (dotimes (i num)
                 (let* ((w (aref buf (logand (ash data -2) 1023)))
                        (h (ldb (byte 16 (* 8 (logand data 2))) w)))
                   (declare (type (unsigned-byte 32) w h))
                   (vif-write-quad-plain base dmask addr
                                         (ash (ldb (byte 5 0) h) 3) (ash (ldb (byte 5 5) h) 3)
                                         (ash (ldb (byte 5 10) h) 3) (ash (ldb (byte 1 15) h) 7)))
                 (setq data (+ data 2) addr (logand (+ addr 1) #x3FF) c (+ c 1))
                 (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))))))
        ;; General path: masked, mode 1-3, filling, or sub-32-bit non-V4 formats (V4-5 hoisted outside loop)
        (let ((bits (if (= vl 3) 16 (ash 32 (- vl))))
              (vbytes (ash (vif-unpack-bits (logior (ash vn 2) vl)) -3))
              (data 0) (c 0))
          (declare (type (unsigned-byte 8) bits) (type (unsigned-byte 32) vbytes data c))
          (if (and (= vn 3) (= vl 3))
              (dotimes (i num)
                (let ((h (vif-data-element v data 16 1)))
                  (vif-write-element v u addr 0 (ash (ldb (byte 5 0) h) 3) c domask 0)
                  (vif-write-element v u addr 1 (ash (ldb (byte 5 5) h) 3) c domask 0)
                  (vif-write-element v u addr 2 (ash (ldb (byte 5 10) h) 3) c domask 0)
                  (vif-write-element v u addr 3 (ash (ldb (byte 1 15) h) 7) c domask 0))
                (setq addr (logand (+ addr 1) #x3FF) c (+ c 1))
                (if filling
                    (progn
                      (when (<= c cl) (setq data (+ data vbytes)))
                      (when (= c wl) (setq c 0)))
                    (progn
                      (setq data (+ data vbytes))
                      (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))))
              (let ((eb (ash bits -3)))
                (declare (type (unsigned-byte 32) eb))
                (dotimes (i num)
                  (let* ((e0 (vif-data-element v data bits usn))
                         (e1 (if (= vn 0) e0 (vif-data-element v (+ data eb) bits usn)))
                         (e2 (case vn (0 e0) (1 e0) (t (vif-data-element v (+ data (* 2 eb)) bits usn))))
                         (e3 (case vn (0 e0) (1 e1) (t (vif-data-element v (+ data (* 3 eb)) bits usn)))))
                    (vif-write-element v u addr 0 e0 c domask mode)
                    (vif-write-element v u addr 1 e1 c domask mode)
                    (vif-write-element v u addr 2 e2 c domask mode)
                    (vif-write-element v u addr 3 e3 c domask mode))
                  (setq addr (logand (+ addr 1) #x3FF) c (+ c 1))
                  (if filling
                      (progn
                        (when (<= c cl) (setq data (+ data vbytes)))
                        (when (= c wl) (setq c 0)))
                      (progn
                        (setq data (+ data vbytes))
                        (when (>= c wl) (setq addr (logand (+ addr skip) #x3FF) c 0)))))))))
    (setf (aref regs +vif-num+) 0))
  nil)

;;; ---- codes ---------------------------------------------------------------------------------

(defun vif-micro (v u pc)
  "MSCAL / MSCALF / MSCNT: ITOP <- ITOPS; VIF1's double buffer: TOP <- TOPS, DBF flips, TOPS
   <- BASE (+ OFST when DBF is now set); then the program"
  (declare (type vif v) (type vu u) (type (unsigned-byte 32) pc))
  (setf (vreg v +vif-itop+) (vreg v +vif-itops+))
  (when (= (vif-id v) 1)
    (setf (vreg v +vif-top+) (logand (vreg v +vif-tops+) #x3FF))
    (if (logbitp 7 (vreg v +vif-stat+))
        (setf (vreg v +vif-tops+) (vreg v +vif-base+)
              (vreg v +vif-stat+) (logand (vreg v +vif-stat+) (lognot #x80)))
        (setf (vreg v +vif-tops+) (logand (+ (vreg v +vif-base+) (vreg v +vif-ofst+)) #x3FF)
              (vreg v +vif-stat+) (logior (vreg v +vif-stat+) #x80))))
  (vif-start-micro v u pc)
  nil)

(defcommands vifcode
  :width 32 :state (vif v) :with ((u vu))
  :item w :word (vif-cmd v) :left (vif-left v) :at (vif-pos v)
  :begin ((setf (vreg v +vif-code+) insn (vif-codes v) (wrap 64 (+ (vif-codes v) 1))))
  :done ((when (logbitp 31 insn) (vif-interrupt v)))
  :unknown ((setf (vif-unknown v) (wrap 32 (+ (vif-unknown v) 1))))
  :doc "the VIF codes: the interrupt bit, CMD, NUM, IMMEDIATE, [VUUM] ch. 6")

;; whether micro memory was written since a recompiler last asked (src/rec/vu.lisp, VU-REC-STATUS-ASK),
;; and whether a program ran whose blocks left status out (the weakening VU-STATUS, src/isa/vu/state.lisp)
(declaim (type (unsigned-byte 8) *vu-micro-written* *vu-status-gone*))
(defparameter *vu-micro-written* 1)
(defparameter *vu-status-gone* 0 "1: a program ran whose blocks left status out")

(defmacro num-or (n most) "a count whose 0 is MOST" `(if (= ,n 0) ,most ,n))

(definsn vifcode nop      "- 0000000 -------- ----------------")
(definsn vifcode stcycl   "- 0000001 -------- imm:16" (setf (vreg v +vif-cycle+) imm))
(definsn vifcode offset   "- 0000010 -------- ------ ofst:10"
  (setf (vreg v +vif-ofst+) ofst
        (vreg v +vif-stat+) (logand (vreg v +vif-stat+) (lognot #x80))
        (vreg v +vif-tops+) (vreg v +vif-base+)))
(definsn vifcode base     "- 0000011 -------- ------ base:10" (setf (vreg v +vif-base+) base))
(definsn vifcode itop     "- 0000100 -------- ------ addr:10" (setf (vreg v +vif-itops+) addr))
(definsn vifcode stmod    "- 0000101 -------- -------------- mode:2" (setf (vreg v +vif-mode+) mode))
(definsn vifcode mskpath3 "- 0000110 -------- on:1 ---------------" (vif-mskpath3 v on))
(definsn vifcode mark     "- 0000111 -------- mark:16"
  (setf (vreg v +vif-mark+) mark (vreg v +vif-stat+) (logior (vreg v +vif-stat+) #x40)))
(definsn vifcode flushe   "- 0010000 -------- ----------------")
(definsn vifcode flush    "- 0010001 -------- ----------------")
(definsn vifcode flusha   "- 0010011 -------- ----------------" (vif-flusha v))
(definsn vifcode mscal    "- 001010- -------- pc:16" (:doc "MSCAL, MSCALF (GIF paths waited for)") (vif-micro v u (* 8 pc)))
(definsn vifcode mscnt    "- 0010111 -------- ----------------" (vif-micro v u (vu-tpc u)))
(definsn vifcode stmask   "- 0100000 -------- ----------------" (:then ((setf (vreg v +vif-mask+) w))))
(definsn vifcode strow    "- 0110000 -------- ----------------" (:then (:times 4 (setf (vreg v (+ +vif-r0+ i)) w))))
(definsn vifcode stcol    "- 0110001 -------- ----------------" (:then (:times 4 (setf (vreg v (+ +vif-c0+ i)) w))))
(definsn vifcode mpg      "- 1001010 num:8 addr:16"
  (:doc "NUM instructions of two words into the micro memory")
  (:then (:times (* 2 (num-or num 256))
           (mem-write 32 (+ (vu-micro-base u) (logand (vif-addr v) (vu-micro-mask u))) (bswap 32 w))
           (setq *vu-micro-written* 1)
           (setf (vif-addr v) (wrap 32 (+ (vif-addr v) 4)))))
  (setf (vif-addr v) (* 8 addr)))
(definsn vifcode direct   "- 101000- -------- qwords:16"
  (:doc "DIRECT, DIRECTHL (which waits for PATH3's image data): quadwords for the GIF")
  (:then (:times (* 4 (num-or qwords 65536))
           (setf (aref (vif-qacc v) (logand i 3)) w)
           (when (= (logand i 3) 3)
             (vif-direct-qword v (logior (aref (vif-qacc v) 0) (ash (aref (vif-qacc v) 1) 32))
                               (logior (aref (vif-qacc v) 2) (ash (aref (vif-qacc v) 3) 32)))))))
(definsn vifcode unpack   "- 11 m:1 vn:2 vl:2 num:8 flg:1 usn:1 ---- addr:10"
  (:then (:times (vif-unpack-words v (logior (ash vn 2) vl) (num-or num 256))
           (setf (aref (vif-buf v) (logand i 1023)) w))
         (:end (vif-unpack v u vn vl m usn (num-or num 256)
                           (logand (+ addr (if (and (= (vif-id v) 1) (= flg 1)) (vreg v +vif-tops+) 0)) #x3FF))))
  (setf (vreg v +vif-num+) num))
(define-commands vifcode :take vif-take)

(defun vif-interrupt (v)
  "a code with the interrupt bit has ended: unless ERR's MII masks it, STAT's INT and VIS, the stall, the line"
  (declare (type vif v))
  (unless (logbitp 0 (vreg v +vif-err+))
    (setf (vreg v +vif-stat+) (logior (vreg v +vif-stat+) #xC00) (vif-stall v) 1)
    (vif-raise v))
  nil)

(defun vif-word (v u w)
  "the next word of the VIF's stream: taken, or held while the VIF is stalled"
  (declare (type vif v) (type vu u) (type (unsigned-byte 32) w))
  (cond ((= (vif-stall v) 0) (vif-take v u w))
        ((< (vif-nheld v) 64) (setf (aref (vif-held v) (vif-nheld v)) w (vif-nheld v) (+ (vif-nheld v) 1)))
        (t (setf (vif-lost v) (wrap 32 (+ (vif-lost v) 1)))))
  nil)

(defun vif-qwords-bulk (v u ea qwc)
  "Feed up to QWC contiguous little-endian quadwords from flat address EA into VIF V / VU U.
   Fast-paths DIRECT/DIRECTHL bulk qword forwarding, UNPACK/MPG bulk word loads, 4x NOP quadwords,
   and single-word NOP/STCYCL/OFFSET/BASE/ITOP/STMOD codes. Stops after any quadword that stalls V
   or executes MSKPATH3/FLUSHA -> quadwords consumed"
  (declare (type vif v) (type vu u) (type (unsigned-byte 64) ea) (type (unsigned-byte 32) qwc))
  (let ((cur ea) (done 0) (regs (vif-regs v)))
    (declare (type (unsigned-byte 64) cur) (type (unsigned-byte 32) done))
    (loop while (and (< done qwc) (= (vif-stall v) 0)) do
      (let ((left (vif-left v)))
        (declare (type (unsigned-byte 32) left))
        (cond
          ;; Active DIRECT / DIRECTHL on a quadword boundary: forward whole quadwords in bulk
          ((and (>= left 4)
                (= (logand (ash (vif-cmd v) -24) #x7E) #x50)
                (= (logand (vif-pos v) 3) 0))
           (let* ((cmd (vif-cmd v))
                  (k (min (- qwc done) (ash left -2)))
                  (nw (ash k 2)))
             (declare (type (unsigned-byte 32) cmd k nw))
             (vif-direct-bulk v cur k)
             (setq cur (+ cur (ash k 4)) done (+ done k))
             (setf (vif-pos v) (+ (vif-pos v) nw)
                   (vif-left v) (- left nw))
             (when (and (= (vif-left v) 0) (logbitp 31 cmd))
               (vif-interrupt v))))
          ;; Active UNPACK: bulk copy whole quadwords of payload into vif-buf
          ((and (>= left 4)
                (>= (logand (ash (vif-cmd v) -24) #x7F) #x60))
           (let* ((cmd (vif-cmd v))
                  (k (min (- qwc done) (ash left -2)))
                  (nw (ash k 2))
                  (pos (vif-pos v))
                  (buf (vif-buf v)))
             (declare (type (unsigned-byte 32) cmd k nw pos))
             (dotimes (j k)
               (let ((lo (bswap 64 (mem-read 64 cur)))
                     (hi (bswap 64 (mem-read 64 (+ cur 8)))))
                 (declare (type (unsigned-byte 64) lo hi))
                 (setq cur (+ cur 16))
                 (setf (aref buf (logand pos 1023)) (ldb (byte 32 0) lo)
                       (aref buf (logand (+ pos 1) 1023)) (ldb (byte 32 32) lo)
                       (aref buf (logand (+ pos 2) 1023)) (ldb (byte 32 0) hi)
                       (aref buf (logand (+ pos 3) 1023)) (ldb (byte 32 32) hi))
                 (setq pos (+ pos 4))))
             (setq done (+ done k))
             (setf (vif-pos v) pos (vif-left v) (- left nw))
             (when (= (vif-left v) 0)
               (let ((m (ldb (byte 1 28) cmd)) (vn (ldb (byte 2 26) cmd)) (vl (ldb (byte 2 24) cmd))
                     (num (ldb (byte 8 16) cmd)) (flg (ldb (byte 1 15) cmd)) (usn (ldb (byte 1 14) cmd))
                     (addr (ldb (byte 10 0) cmd)))
                 (declare (type (unsigned-byte 8) m vn vl flg usn) (type (unsigned-byte 32) num addr))
                 (vif-unpack v u vn vl m usn (num-or num 256)
                             (logand (+ addr (if (and (= (vif-id v) 1) (= flg 1)) (aref regs +vif-tops+) 0)) #x3FF)))
               (when (logbitp 31 cmd) (vif-interrupt v)))))
          ;; Active MPG: bulk copy whole quadwords into VU micro memory
          ((and (>= left 4)
                (= (logand (ash (vif-cmd v) -24) #x7F) #x4A))
           (let* ((cmd (vif-cmd v))
                  (k (min (- qwc done) (ash left -2)))
                  (nw (ash k 2))
                  (mbase (vu-micro-base u)) (mmask (vu-micro-mask u))
                  (maddr (vif-addr v)))
             (declare (type (unsigned-byte 32) cmd k nw mbase mmask maddr))
             (dotimes (j nw)
               (mem-write 32 (+ mbase (logand maddr mmask)) (mem-read 32 cur))
               (setq cur (+ cur 4) maddr (wrap 32 (+ maddr 4))))
             (setq *vu-micro-written* 1 done (+ done k))
             (setf (vif-addr v) maddr (vif-pos v) (+ (vif-pos v) nw) (vif-left v) (- left nw))
             (when (and (= (vif-left v) 0) (logbitp 31 cmd))
               (vif-interrupt v))))
          ;; General quadword (with 4x NOP and single-word command fast paths)
          (t
           (let ((lo (bswap 64 (mem-read 64 cur)))
                 (hi (bswap 64 (mem-read 64 (+ cur 8)))))
             (declare (type (unsigned-byte 64) lo hi))
             (setq cur (+ cur 16) done (+ done 1))
             (if (and (= left 0) (= lo 0) (= hi 0))
                 (setf (aref regs +vif-code+) 0
                       (vif-codes v) (wrap 64 (+ (vif-codes v) 4)))
                 (let ((saw-sync 0))
                   (declare (type (unsigned-byte 1) saw-sync))
                   (dotimes (wi 4)
                     (let ((w (case wi
                                (0 (ldb (byte 32 0) lo))
                                (1 (ldb (byte 32 32) lo))
                                (2 (ldb (byte 32 0) hi))
                                (t (ldb (byte 32 32) hi)))))
                       (declare (type (unsigned-byte 32) w))
                       (if (and (= (vif-stall v) 0) (= (vif-left v) 0))
                           (let ((op (ldb (byte 7 24) w)))
                             (declare (type (unsigned-byte 8) op))
                             (if (<= op 5)
                                 (progn
                                   (setf (aref regs +vif-code+) w
                                         (vif-codes v) (wrap 64 (+ (vif-codes v) 1)))
                                   (case op
                                     (0 nil)
                                     (1 (setf (aref regs +vif-cycle+) (ldb (byte 16 0) w)))
                                     (2 (setf (aref regs +vif-ofst+) (ldb (byte 10 0) w)
                                              (aref regs +vif-stat+) (logand (aref regs +vif-stat+) (lognot #x80))
                                              (aref regs +vif-tops+) (aref regs +vif-base+)))
                                     (3 (setf (aref regs +vif-base+) (ldb (byte 10 0) w)))
                                     (4 (setf (aref regs +vif-itops+) (ldb (byte 10 0) w)))
                                     (t (setf (aref regs +vif-mode+) (ldb (byte 2 0) w))))
                                   (when (logbitp 31 w) (vif-interrupt v)))
                                 (progn
                                   (when (or (= op #x06) (= op #x13)) (setq saw-sync 1))
                                   (vif-take v u w))))
                           (vif-word v u w))))
                   (when (= saw-sync 1) (return done)))))))))
    done))

(defun vif-cancel-stall (v u)
  "FBRST's STC: STAT's VSS, VFS, VIS, INT, ER0 and ER1 cleared; the held words taken in order, until one stalls
   the VIF again -> 1 when the VIF is no longer stalled"
  (declare (type vif v) (type vu u))
  (setf (vreg v +vif-stat+) (logand (vreg v +vif-stat+) (lognot #x3F00)) (vif-stall v) 0)
  (let ((i 0) (n (vif-nheld v)))
    (declare (type (unsigned-byte 32) i n))
    (loop while (and (< i n) (= (vif-stall v) 0)) do
      (vif-take v u (aref (vif-held v) i))
      (setq i (+ i 1)))
    ;; the words not taken move to the front
    (dotimes (k (- n i))
      (setf (aref (vif-held v) k) (aref (vif-held v) (+ k i))))
    (setf (vif-nheld v) (- n i)))
  (if (= (vif-stall v) 0) 1 0))
