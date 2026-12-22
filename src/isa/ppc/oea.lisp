;;;; oea.lisp - the 750 family's operating environment: MSR, SPRs, segment registers, BATs, exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded for a model with the feature :oea (gekko, broadway, espresso;
;;;; files.cmake), after util.lisp and before the instructions: what the operating
;;;; environment architecture of a 32-bit PowerPC ([PPC32PEM] chapters 2, 6 and 7) and
;;;; the 750 add to the user ISA, for a machine that runs the console's own
;;;; code with no kernel HLE under it. The cell model has
;;;; none of it: LV2's HLE answers sc there, and no exception is delivered.
;;;;
;;;; State (the slots state.lisp adds for :oea): msr; spr, the SPRs by
;;;; number (the 750's, OEA-SPR-P; any other number is an illegal
;;;; instruction); sr, the 16 segment registers; tbo, what mttbl and mttbu
;;;; put between the machine's time base (ppu-timebase) and the one the
;;;; program reads; dec-tb, the machine's time base when DEC was written.
;;;; The decrementer counts down at the time base's rate from the value
;;;; written and on past 0 ([PPC32PEM] 2.3.13.1); the machine raises its
;;;; exception (it is told of each write, PPU-DEC-WRITTEN).
;;;;
;;;; Supervisor state is MSR[PR] = 0. In user state mfmsr, mtmsr, rfi, mfsr,
;;;; mtsr, mfsrin, mtsrin, tlbie, tlbsync, dcbi and a move of an SPR whose
;;;; number has bit 4 set raise :privileged, a program exception
;;;; ([PPC32PEM] 6.4.7). The user SPRs are XER, LR, CTR, the time base's
;;;; reads (268, 269) and the performance monitor's mirrors (936 to 942:
;;;; what 952 to 958 hold, [DOLPHIN] mfspr's UPMC cases; read-only,
;;;; *(unverified)*: Dolphin stores a write to them).
;;;;
;;;; Exceptions are delivered by the machine that runs the step: an
;;;; instruction leaves its kind's code in ppu-exc with pc on itself
;;;; (exec.lisp), and the machine calls (ppc-take-exception cpu). That saves
;;;; SRR0 (the instruction, or the next one after sc), SRR1 (MSR's bits
;;;; #x87C0FFFF, and a program exception's cause), clears MSR's #x04EF36,
;;;; copies ILE into LE and jumps to the vector, at #xFFF00000 + its offset
;;;; when MSR[IP] is set ([DOLPHIN] PowerPC.cpp CheckExceptions,
;;;; ExceptionUtils.h; [PPC32PEM] 6.1, 6.4). The external interrupt and the
;;;; decrementer's are the machine's to raise while MSR[EE] is set:
;;;; (ppc-interrupt cpu offset).
;;;;
;;;; Address translation: (ppc-translate cpu ea fetch) is the physical
;;;; address a BAT gives ([PPC32PEM] 7.4: (ea & ~BL) = BEPI, physical
;;;; BRPN | (ea & BL), Vs in supervisor state and Vp in user state;
;;;; [DOLPHIN] MMU.cpp UpdateBATs), ea itself in real mode (MSR[IR] clear
;;;; for a fetch, MSR[DR] for data), or +PPC-NO-BAT+ when no BAT maps ea.
;;;; The page table walk through the segment registers and SDR1 is not
;;;; described yet: a machine says so and stops, rather than make one up.
;;;; Not described either: the FP enabled exceptions (FE0, FE1), the trace
;;;; and breakpoint exceptions, eciwx and ecowx (illegal).

(in-package :isa.ppc)

;;; the kinds the 750's code raises, beyond util.lisp's three: their codes in ppu-exc
(defconstant +exc-privileged+ 3)         ; :privileged, util.lisp's +exc-spr+ under its name here
(defconstant +exc-syscall+ 4)            ; :syscall, sc
(defconstant +exc-fp-unavailable+ 5)     ; :cop-unusable, an FP instruction with MSR[FP] clear
(defconstant +exc-float+ 6)              ; :float, an FP enabled exception (not raised yet)
(defconstant +exc-alignment+ 7)          ; :alignment
(defconstant +exc-dsi+ 8)                ; :page-fault of a load or a store (the machine's)
(defconstant +exc-isi+ 9)                ; :page-fault of a fetch (the machine's)
(defconstant +exc-trace+ 10)             ; :trace, single-step when MSR[SE] is set
(defexceptions ppu :place (ppu-exc cpu)
  :kinds ((:trap 1) (:illegal 2) (:privileged 3) (:syscall 4) (:cop-unusable 5) (:float 6) (:alignment 7)
          (:page-fault (:load 8) (:store 8) (:fetch 9)) (:trace 10)))

;;; MSR, LSB-0 ([PPC32PEM] 2.3.1)
(defconstant +msr-ile+ 16)
(defconstant +msr-ee+ 15)
(defconstant +msr-pr+ 14)
(defconstant +msr-fp+ 13)
(defconstant +msr-se+ 10)                ; MSR[SE] (MSB-0 bit 21, #x00000400)
(defconstant +msr-be+ 9)                 ; MSR[BE] (MSB-0 bit 22, #x00000200)
(defconstant +msr-ip+ 6)
(defconstant +msr-ir+ 5)
(defconstant +msr-dr+ 4)

(defmacro msr-bit (i) `(ldb (byte 1 ,i) (ppu-msr cpu)))
(defmacro spr-ref (n) `(aref (ppu-spr cpu) ,n))

;; BODY in supervisor state; :privileged in user state
(defmacro supervisor-only (&body body)
  `(if (= (msr-bit +msr-pr+) 1) (raise :privileged) (progn ,@body)))

;;; the SPRs this file gives a meaning (the others are stored as written)
(defconstant +spr-dsisr+ 18)
(defconstant +spr-dar+ 19)
(defconstant +spr-dec+ 22)
(defconstant +spr-sdr1+ 25)
(defconstant +spr-srr0+ 26)
(defconstant +spr-srr1+ 27)
(defconstant +spr-tbl-w+ 284)
(defconstant +spr-tbu-w+ 285)
(defconstant +spr-pvr+ 287)
(defconstant +spr-ibat0u+ 528)
(defconstant +spr-dbat0u+ 536)
(defconstant +spr-ibat4u+ 560)           ; :high-bats (750CL / broadway / espresso): IBAT4-7
(defconstant +spr-dbat4u+ 568)           ; :high-bats: DBAT4-7
(defconstant +spr-gqr0+ 912)
(defconstant +spr-hid2+ 920)
(defconstant +spr-wpar+ 921)
(defconstant +spr-dmau+ 922)
(defconstant +spr-dmal+ 923)
(defconstant +spr-hid5+ 944)             ; :espresso: HID5
(defconstant +spr-upir+ 1007)            ; :espresso: user read-only mirror of PIR (bit 4 clear)
(defconstant +spr-hid0+ 1008)
(defconstant +spr-hid1+ 1009)
(defconstant +spr-hid4+ 1011)            ; :high-bats: HID4 (bit 25 LSB-0 / bit 6 MSB-0: SBE)
(defconstant +spr-pir+ 1023)             ; :espresso: Processor Identification Register (0, 1, 2)
(defconstant +hid4-sbe+ 25)              ; HID4[SBE] (Secondary BAT Enable, LSB-0)

;; the 750's SPRs ([DOLPHIN] Gekko.h, the SPR_ enumeration): XER LR CTR,
;; DSISR DAR DEC SDR1 SRR0 SRR1, the time base, SPRG0-3, EAR, PVR, the BATs,
;; GQR0-7 HID2 WPAR DMAU DMAL, the performance monitor's, HID0 HID1 IABR
;; DABR L2CR ICTC THRM1-3; plus IBAT4-7/DBAT4-7 and HID4 under :high-bats
;; (broadway, espresso), and HID5/UPIR/PIR under :espresso
(defun oea-spr-p (n)
  (declare (type (unsigned-byte 10) n))
  (with-isa (ppu)
    (or (= n 1) (= n 8) (= n 9) (= n 18) (= n 19) (= n 22) (= n 25) (= n 26) (= n 27)
        (= n 268) (= n 269) (and (>= n 272) (<= n 275)) (= n 282) (= n 284) (= n 285) (= n 287)
        (and (>= n 528) (<= n 543)) (and (>= n 912) (<= n 923)) (and (>= n 936) (<= n 942))
        (and (>= n 952) (<= n 958)) (and (>= n 1008) (<= n 1010)) (= n 1013) (= n 1017)
        (and (>= n 1019) (<= n 1022))
        (feature-case (:high-bats (or (and (>= n 560) (<= n 575)) (= n +spr-hid4+))) (t nil))
        (feature-case (:espresso (or (= n +spr-hid5+) (= n +spr-upir+) (= n +spr-pir+))) (t nil)))))

;;; the time base and the decrementer

;; the time base the program reads: the machine's, moved by what mttbl and mttbu wrote
(defmacro oea-timebase () `(wrap 64 (+ (ppu-timebase) (ppu-tbo cpu))))
;; the decrementer now: the value written, less the time base's ticks since
(defmacro oea-dec () `(wrap 32 (- (spr-ref +spr-dec+) (- (ppu-timebase) (ppu-dec-tb cpu)))))

;; the machine defines them again: no direct calls
(declaim (notinline ppu-dec-written ppu-locked-dma))
(defun ppu-dec-written (cpu old new)
  "DEC was written: NEW, where it had counted down to OLD (the machine raises its exception when it
   passes 0, and at once when NEW's bit 31 is set and OLD's is not, [DOLPHIN] mtspr SPR_DEC)"
  (declare (type ppu cpu) (type (unsigned-byte 32) old new) (ignore cpu old new))
  nil)
(defun ppu-locked-dma (cpu)
  "DMAL was written with its T bit: the locked cache's DMA (DMAU, DMAL) is the machine's"
  (declare (type ppu cpu) (ignore cpu))
  nil)

;;; the SPR moves of a model with :oea (branch.lisp's mfspr and mtspr): N
;;; the SPR, RT or V in scope

(defmacro oea-mfspr ()
  `(cond ((= n +spr-xer+) (set-reg gpr rt (reg xer)))
         ((= n +spr-lr+) (set-reg gpr rt (reg lr)))
         ((= n +spr-ctr+) (set-reg gpr rt (reg ctr)))
         ((= n +spr-tb+) (set-reg gpr rt (wrap 32 (oea-timebase))))
         ((= n +spr-tbu+) (set-reg gpr rt (wrap 32 (ash (oea-timebase) -32))))
         ((not (oea-spr-p n)) (raise :illegal))
         ((and (>= n 936) (<= n 942)) (set-reg gpr rt (spr-ref (+ n 16))))
         ,@(when (ppu-model-has :espresso)
             '(((= n +spr-upir+) (set-reg gpr rt (spr-ref +spr-pir+)))))
         ((= (msr-bit +msr-pr+) 1) (raise :privileged))
         ((= n +spr-dec+) (set-reg gpr rt (oea-dec)))
         ((= n +spr-pvr+) (set-reg gpr rt (model-value :pvr)))
         (t (set-reg gpr rt (spr-ref n)))))

;; HID1 keeps its writable bits 0-4 (MSB-0) and HID2 its lower half but
;; DMAQL ([DOLPHIN] mtspr SPR_HID1, SPR_HID2); PVR ignores a write
;; ([DOLPHIN] mtspr SPR_PVR); a write to DEC, the time base or DMAL acts
(defmacro oea-mtspr ()
  `(cond ((= n +spr-xer+) (set-reg xer (logand v #xE000007F)))
         ((= n +spr-lr+) (set-reg lr v))
         ((= n +spr-ctr+) (set-reg ctr v))
         ((not (oea-spr-p n)) (raise :illegal))
         ((= (logand n #x10) 0) (raise :illegal))          ; the user SPRs but XER, LR, CTR are read-only
         ((= (msr-bit +msr-pr+) 1) (raise :privileged))
         ((= n +spr-dec+)
          (let ((old (oea-dec)))
            (setf (spr-ref +spr-dec+) (wrap 32 v) (ppu-dec-tb cpu) (ppu-timebase))
            (ppu-dec-written cpu old (wrap 32 v))))
         ((= n +spr-tbl-w+)
          (setf (ppu-tbo cpu) (wrap 64 (- (logior (logand (oea-timebase) #xFFFFFFFF00000000) (wrap 32 v))
                                          (ppu-timebase)))))
         ((= n +spr-tbu-w+)
          (setf (ppu-tbo cpu) (wrap 64 (- (logior (ash (wrap 32 v) 32) (logand (oea-timebase) #xFFFFFFFF))
                                          (ppu-timebase)))))
         ((= n +spr-pvr+) nil)
         ,@(when (ppu-model-has :espresso)
             '(((= n +spr-pir+) nil)))
         ((= n +spr-hid1+) (setf (spr-ref n) (logand v #xF8000000)))
         ((= n +spr-hid2+) (setf (spr-ref n) (logior (logand v #xF0FF0000) (logand (spr-ref n) #x0F000000))))
         ((= n +spr-dmal+)
          (setf (spr-ref n) (wrap 32 v))
          (when (= (ldb (byte 1 1) v) 1)
            (ppu-locked-dma cpu)
            (setf (spr-ref n) (logand (spr-ref n) (lognot 2)))))
         (t (setf (spr-ref n) (wrap 32 v)))))

;;; exceptions

;; deliver the exception at OFFSET: SRR0 <- WHERE, SRR1 <- MSR's saved bits
;; and CAUSE, MSR's bits cleared and LE <- ILE, pc at the vector
(defun ppc-deliver (cpu offset where cause)
  (declare (type ppu cpu) (type (unsigned-byte 32) offset cause) (type (unsigned-byte 64) where))
  (let* ((msr (ppu-msr cpu))
         (to (logior offset (if (= (ldb (byte 1 +msr-ip+) msr) 1) #xFFF00000 0))))
    (setf (aref (ppu-spr cpu) +spr-srr0+) (wrap 32 where)
          (aref (ppu-spr cpu) +spr-srr1+) (logior (logand msr #x87C0FFFF) cause)
          (ppu-msr cpu) (logior (logand msr (lognot #x04EF37)) (ldb (byte 1 +msr-ile+) msr))
          (ppu-pc cpu) to
          (ppu-npc cpu) to))
  nil)

(defun ppc-take-exception (cpu)
  "the exception the instruction at pc raised (its code in ppu-exc) delivered; ppu-exc cleared"
  (declare (type ppu cpu))
  (let ((code (ppu-exc cpu)) (pc (ppu-pc cpu)))
    (setf (ppu-exc cpu) 0)
    (cond ((= code +exc-trap+) (ppc-deliver cpu #x700 pc #x00020000))
          ((= code +exc-illegal+) (ppc-deliver cpu #x700 pc #x00080000))
          ((= code +exc-privileged+) (ppc-deliver cpu #x700 pc #x00040000))
          ((= code +exc-float+) (ppc-deliver cpu #x700 pc #x00100000))
          ((= code +exc-syscall+) (ppc-deliver cpu #xC00 (+ pc 4) 0))
          ((= code +exc-fp-unavailable+) (ppc-deliver cpu #x800 pc 0))
          ((= code +exc-alignment+) (ppc-deliver cpu #x600 pc 0))
          ((= code +exc-dsi+) (ppc-deliver cpu #x300 pc 0))
          ((= code +exc-isi+) (ppc-deliver cpu #x400 pc (ppu-fault-srr1 cpu)))
          ((= code +exc-trace+) (ppc-deliver cpu #xD00 pc 0))))
  nil)

(defun ppc-interrupt (cpu offset)
  "an interrupt (#x500 external, #x900 the decrementer's) delivered before the instruction at pc,
   when MSR[EE] is set -> 1, else 0 (it stays pending with whoever raised it)"
  (declare (type ppu cpu) (type (unsigned-byte 32) offset))
  (if (= (ldb (byte 1 +msr-ee+) (ppu-msr cpu)) 0)
      0
      (progn (ppc-deliver cpu offset (ppu-pc cpu) 0) 1)))

;;; address translation

(defconstant +ppc-no-bat+ #x100000000)
(defconstant +ppc-fault+ #x100000001)

;; DSISR bits (32-bit, MSB-0): 1 (not found), 4 (protection), 6 (store) ([PPC32PEM] 6.4.3)
(defconstant +dsisr-notfound+ #x40000000)
(defconstant +dsisr-protect+ #x08000000)
(defconstant +dsisr-store+ #x02000000)

;; SRR1 bits for ISI (32-bit, MSB-0): 1 (not found), 3 (no-execute), 4 (protection) ([PPC32PEM] 6.4.4)
(defconstant +srr1-isi-notfound+ #x40000000)
(defconstant +srr1-isi-noexec+ #x10000000)
(defconstant +srr1-isi-protect+ #x08000000)

;; physical memory accesses for the 32-bit hashed page table walk; the machine defines them again
(declaim (notinline ppc32-phys-read32 ppc32-phys-write32))
(defun ppc32-phys-read32 (pa)
  (declare (type (unsigned-byte 32) pa) (ignore pa))
  0)
(defun ppc32-phys-write32 (pa v)
  (declare (type (unsigned-byte 32) pa v) (ignore pa v))
  nil)

(defun ppc32-data-fault (cpu ea store bits)
  "record a 32-bit DSI fault: DAR <- EA, DSISR <- BITS | (store ? DSISR_STORE : 0), ppu-exc <- +exc-dsi+"
  (declare (type ppu cpu) (type (unsigned-byte 32) ea bits) (type (unsigned-byte 1) store))
  (setf (aref (ppu-spr cpu) +spr-dar+) ea
        (aref (ppu-spr cpu) +spr-dsisr+) (logior bits (if (= store 1) +dsisr-store+ 0))
        (ppu-exc cpu) +exc-dsi+)
  +ppc-fault+)

(defun ppc32-pteg (sdr1 hash)
  "the physical address of the 64-byte PTEG for HASH (19 bits) under SDR1 ([PPC32PEM] 7.6.1.2)"
  (declare (type (unsigned-byte 32) sdr1 hash))
  (let* ((htaborg (logand sdr1 #xFFFF0000))
         (htabmask (ldb (byte 9 0) sdr1))
         (mid9 (logand (ldb (byte 9 10) hash) htabmask))
         (lo10 (logand hash #x3FF)))
    (logior htaborg (ash mid9 16) (ash lo10 6))))

(defun ppc32-pte-find (sdr1 hash hbit vsid api)
  "search the 8 PTEs in the PTEG at HASH for V=1, H=HBIT, matching VSID (24 bits) and API (6 bits);
   returns the physical address of the matching PTE, or +ppc-fault+"
  (declare (type (unsigned-byte 32) sdr1 hash vsid api) (type (unsigned-byte 1) hbit))
  (let ((base (ppc32-pteg sdr1 hash))
        (found +ppc-fault+))
    (declare (type (unsigned-byte 64) found) (type (unsigned-byte 32) base))
    (dotimes (i 8)
      (let* ((pte (+ base (* 8 i)))
             (w0 (ppc32-phys-read32 pte)))
        (when (and (= found +ppc-fault+)
                   (= (ldb (byte 1 31) w0) 1)
                   (= (ldb (byte 1 6) w0) hbit)
                   (= (ldb (byte 24 7) w0) vsid)
                   (= (ldb (byte 6 0) w0) api))
          (setq found pte))))
    found))

(defun ppc32-pte-search (sdr1 sr ea)
  "search the primary and secondary PTEGs for EA in segment SR under SDR1; PTE physical address or +ppc-fault+"
  (declare (type (unsigned-byte 32) sdr1 sr ea))
  (let* ((vsid (ldb (byte 24 0) sr))
         (page-idx (ldb (byte 16 12) ea))
         (api (ldb (byte 6 22) ea))
         (h1 (logxor (logand vsid #x7FFFF) page-idx))
         (h2 (logand (lognot h1) #x7FFFF))
         (pte (ppc32-pte-find sdr1 h1 0 vsid api)))
    (declare (type (unsigned-byte 64) pte))
    (if (= pte +ppc-fault+)
        (ppc32-pte-find sdr1 h2 1 vsid api)
        pte)))

(defun ppc32-pp-read-p (key pp)
  (declare (type (unsigned-byte 1) key) (type (unsigned-byte 2) pp))
  (not (and (= key 1) (= pp 0))))

(defun ppc32-pp-write-p (key pp)
  (declare (type (unsigned-byte 1) key) (type (unsigned-byte 2) pp))
  (or (and (= key 0) (/= pp 3)) (and (= key 1) (= pp 2))))

(defun ppc32-translate-data (cpu ea store)
  "translate data effective address EA (STORE 1 for store, 0 for load):
   real mode -> EA; DBAT hit -> PA; otherwise walk SR[EA>>28] and SDR1 hashed page table;
   on miss or protection failure raises DSI (+exc-dsi+) with DAR/DSISR and returns +ppc-fault+"
  (declare (type ppu cpu) (type (unsigned-byte 32) ea) (type (unsigned-byte 1) store))
  (let ((pa (ppc-translate cpu ea 0)))
    (declare (type (unsigned-byte 64) pa))
    (if (/= pa +ppc-no-bat+)
        pa
        (let* ((msr (ppu-msr cpu))
               (sr (aref (ppu-sr cpu) (ldb (byte 4 28) ea))))
          (if (= (ldb (byte 1 31) sr) 1)
              (ppc32-data-fault cpu ea store +dsisr-notfound+)
              (let ((pte (ppc32-pte-search (aref (ppu-spr cpu) +spr-sdr1+) sr ea)))
                (declare (type (unsigned-byte 64) pte))
                (if (= pte +ppc-fault+)
                    (ppc32-data-fault cpu ea store +dsisr-notfound+)
                    (let* ((pte32 (logand pte #xFFFFFFFF))
                           (w1 (ppc32-phys-read32 (+ pte32 4)))
                           (pp (ldb (byte 2 0) w1))
                           (key (if (= (ldb (byte 1 +msr-pr+) msr) 1)
                                    (ldb (byte 1 29) sr)
                                    (ldb (byte 1 30) sr))))
                      (declare (type (unsigned-byte 32) pte32 w1) (type (unsigned-byte 1) key))
                      (if (if (= store 1)
                              (not (ppc32-pp-write-p key pp))
                              (not (ppc32-pp-read-p key pp)))
                          (ppc32-data-fault cpu ea store +dsisr-protect+)
                          (let ((w1b (logior w1 (ash 1 8) (if (= store 1) (ash 1 7) 0))))
                            (when (/= w1b w1) (ppc32-phys-write32 (+ pte32 4) w1b))
                            (logior (logand w1 #xFFFFF000) (logand ea #xFFF))))))))))))

(defun ppc32-insn-fault (cpu bits)
  "record a 32-bit ISI fault: fault-srr1 <- BITS, ppu-exc <- +exc-isi+"
  (declare (type ppu cpu) (type (unsigned-byte 32) bits))
  (setf (ppu-fault-srr1 cpu) bits
        (ppu-exc cpu) +exc-isi+)
  +ppc-fault+)

(defun ppc32-translate-insn (cpu ea)
  "translate instruction effective address EA:
   real mode -> EA; IBAT hit -> PA; otherwise walk SR[EA>>28] and SDR1 hashed page table;
   checks SR[T], SR[N] (no-execute), and PP read permission;
   on miss or violation raises ISI (+exc-isi+) with fault-srr1 and returns +ppc-fault+;
   on hit sets PTE.R bit"
  (declare (type ppu cpu) (type (unsigned-byte 32) ea))
  (let ((pa (ppc-translate cpu ea 1)))
    (declare (type (unsigned-byte 64) pa))
    (if (/= pa +ppc-no-bat+)
        pa
        (let* ((msr (ppu-msr cpu))
               (sr (aref (ppu-sr cpu) (ldb (byte 4 28) ea))))
          (cond ((= (ldb (byte 1 31) sr) 1)
                 (ppc32-insn-fault cpu +srr1-isi-notfound+))
                ((= (ldb (byte 1 28) sr) 1)
                 (ppc32-insn-fault cpu +srr1-isi-noexec+))
                (t
                 (let ((pte (ppc32-pte-search (aref (ppu-spr cpu) +spr-sdr1+) sr ea)))
                   (declare (type (unsigned-byte 64) pte))
                   (if (= pte +ppc-fault+)
                       (ppc32-insn-fault cpu +srr1-isi-notfound+)
                       (let* ((pte32 (logand pte #xFFFFFFFF))
                              (w1 (ppc32-phys-read32 (+ pte32 4)))
                              (pp (ldb (byte 2 0) w1))
                              (key (if (= (ldb (byte 1 +msr-pr+) msr) 1)
                                       (ldb (byte 1 29) sr)
                                       (ldb (byte 1 30) sr))))
                         (declare (type (unsigned-byte 32) pte32 w1) (type (unsigned-byte 1) key))
                         (if (not (ppc32-pp-read-p key pp))
                             (ppc32-insn-fault cpu +srr1-isi-protect+)
                             (let ((w1b (logior w1 (ash 1 8))))
                               (when (/= w1b w1) (ppc32-phys-write32 (+ pte32 4) w1b))
                               (logior (logand w1 #xFFFFF000) (logand ea #xFFF)))))))))))))

(defun ppc-bat-lookup (cpu ea base valid-bit)
  "search four BAT pairs starting at SPR BASE for EA; physical address or +ppc-no-bat+"
  (declare (type ppu cpu) (type (unsigned-byte 32) ea) (type (unsigned-byte 16) base)
           (type (unsigned-byte 8) valid-bit))
  (let ((pa +ppc-no-bat+) (i 0))
    (declare (type (unsigned-byte 64) pa) (type (unsigned-byte 8) i))
    (loop
      (when (or (>= i 4) (/= pa +ppc-no-bat+)) (return pa))
      (let* ((u (aref (ppu-spr cpu) (+ base (* 2 i))))
             (l (aref (ppu-spr cpu) (+ base (* 2 i) 1)))
             (mask (logior (ash (ldb (byte 11 2) u) 17) #x1FFFF)))
        (when (and (= (ldb (byte 1 valid-bit) u) 1)
                   (= (logandc2 ea mask) (logandc2 (logand u #xFFFE0000) mask)))
          (setq pa (logior (logandc2 (logand l #xFFFE0000) mask) (logand ea mask)))))
      (setq i (+ i 1)))))

(defun ppc-translate (cpu ea fetch)
  "the physical address of EA (FETCH 1: an instruction's, through the IBATs; 0: data, the DBATs),
   EA itself in real mode, or +ppc-no-bat+ when no BAT maps it; checks BATs 4-7 when :high-bats
   and HID4[SBE] is set"
  (declare (type ppu cpu) (type (unsigned-byte 32) ea) (type (unsigned-byte 1) fetch))
  (let ((msr (ppu-msr cpu)))
    (if (= (ldb (byte 1 (if (= fetch 1) +msr-ir+ +msr-dr+)) msr) 0)
        ea
        (let* ((valid-bit (if (= (ldb (byte 1 +msr-pr+) msr) 1) 0 1))
               (pa (ppc-bat-lookup cpu ea (if (= fetch 1) +spr-ibat0u+ +spr-dbat0u+) valid-bit)))
          (with-isa (ppu)
            (feature-case
              (:high-bats
               (if (and (= pa +ppc-no-bat+)
                        (= (ldb (byte 1 +hid4-sbe+) (aref (ppu-spr cpu) +spr-hid4+)) 1))
                   (ppc-bat-lookup cpu ea (if (= fetch 1) +spr-ibat4u+ +spr-dbat4u+) valid-bit)
                   pa))
              (t pa)))))))

;;; the supervisor instructions ([PPC32PEM] 8, its instruction set)

(defppu mfmsr ((31 6) "rt:5 ..... ....." (83 10) ".") (:asm "mfmsr" rt) (:feature :oea)
  (:doc "Move From Machine State Register")
  (supervisor-only (set-reg gpr rt (ppu-msr cpu))))

(defppu mtmsr ((31 6) "rs:5 ..... ....." (146 10) ".") (:asm "mtmsr" rs) (:feature :oea)
  (:doc "Move To Machine State Register")
  (supervisor-only (setf (ppu-msr cpu) (wrap 32 (reg gpr rs)))))

;; MSR's saved bits back from SRR1, POW (bit 18) cleared ([DOLPHIN] rfi), and on at SRR0
(defppu rfi ((19 6) "..... ..... ....." (50 10) ".") (:asm "rfi") (:feature :oea)
  (:doc "Return From Interrupt")
  (supervisor-only
    (setf (ppu-msr cpu) (logand (logior (logandc2 (ppu-msr cpu) #x87C0FFFF)
                                        (logand (spr-ref +spr-srr1+) #x87C0FFFF))
                                #xFFFBFFFF))
    (branch-to (logand (spr-ref +spr-srr0+) #xFFFFFFFC))))

(defppu mfsr ((31 6) "rt:5 . sr:4 ....." (595 10) ".") (:asm "mfsr" rt sr) (:feature :oea)
  (:doc "Move From Segment Register")
  (supervisor-only (set-reg gpr rt (aref (ppu-sr cpu) sr))))

(defppu mtsr ((31 6) "rs:5 . sr:4 ....." (210 10) ".") (:asm "mtsr" sr rs) (:feature :oea)
  (:doc "Move To Segment Register")
  (supervisor-only (setf (aref (ppu-sr cpu) sr) (wrap 32 (reg gpr rs)))))

(defppu mfsrin ((31 6) "rt:5 ..... rb:5" (659 10) ".") (:asm "mfsrin" rt rb) (:feature :oea)
  (:doc "Move From Segment Register Indirect")
  (supervisor-only (set-reg gpr rt (aref (ppu-sr cpu) (ldb (byte 4 28) (reg gpr rb))))))

(defppu mtsrin ((31 6) "rs:5 ..... rb:5" (242 10) ".") (:asm "mtsrin" rs rb) (:feature :oea)
  (:doc "Move To Segment Register Indirect")
  (supervisor-only (setf (aref (ppu-sr cpu) (ldb (byte 4 28) (reg gpr rb))) (wrap 32 (reg gpr rs)))))

;; no TLB is described (no page table walk): its invalidations have nothing to act on
(defppu tlbie ((31 6) "..... ..... rb:5" (306 10) ".") (:asm "tlbie" rb) (:feature :oea)
  (:doc "Translation Lookaside Buffer Invalidate Entry")
  (supervisor-only nil))

(defppu tlbsync ((31 6) "..... ..... ....." (566 10) ".") (:asm "tlbsync") (:feature :oea)
  (:doc "TLB Synchronize")
  (supervisor-only nil))

;; no data cache is described: memory always holds what was stored, so
;; there are no lines to discard
(defppu dcbi ((31 6) "..... ra:5 rb:5" (470 10) ".") (:asm "dcbi" ra rb) (:feature :oea)
  (:doc "Data Cache Block Invalidate")
  (supervisor-only nil))

;; a user instruction of the 32-bit PowerPC that 64-bit PowerISA left out:
;; CR field bf <- XER's SO OV CA and a 0, which are cleared
(defppu mcrxr ((31 6) "bf:3 .. ..... ....." (512 10) ".") (:asm "mcrxr" bf) (:feature :ppc32)
  (:doc "Move to Condition Register from XER")
  (set-cr-field bf (ldb (byte 4 28) (reg xer)))
  (set-reg xer (logand (reg xer) #x0FFFFFFF)))
