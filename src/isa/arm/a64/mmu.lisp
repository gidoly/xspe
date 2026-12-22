;;;; mmu.lisp - the a57 model's stage-1 translation (4/16/64 KiB granules), its TLB, the virtual accesses of the bodies and the fetch, AT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [SAILARM] v8_base.sail: AArch64.S1Translate, S1Walk, S1DisabledOutput,
;;;; S1DirectBasePermissions, S1CheckPermissions, S1HasAlignmentFault,
;;;; VAIsOutOfRange, AddrTop, and Mem_read/Mem_set for the alignment and the
;;;; split of an unaligned access; ARMv8.0 as the Cortex-A57 has it
;;;; [A57TRM]: no hardware Access flag or dirty state, no PAN, 44-bit PAs.
;;;;
;;;; The regime of an access at EL n: EL1&0 for EL0 and EL1 (TTBR0_EL1 and
;;;; TTBR1_EL1 by VA bit 55, TCR_EL1, SCTLR_EL1, MAIR_EL1, ASIDs), EL2 and
;;;; EL3 their own (TTBR0_ELx, TCR_ELx: one range, no ASID). The Security
;;;; state of EL0-EL2 is SCR_EL3.NS's, of EL3 Secure. With HCR_EL2.TGE and
;;;; EL2 enabled the EL1&0 stage 1 is off; with HCR_EL2.VM (stage 2) the
;;;; access is refused (+REFUSED-STAGE2+).
;;;;
;;;; MMU off (SCTLR_ELx.M 0): the PA is the VA; a VA with a bit set between
;;;; its top (55 with TBI, else 63) and the PA size (44) is an Address size
;;;; fault at level 0. Data are Device-nGnRnE (Normal with HCR_EL2.DC for
;;;; EL1&0), fetches Normal. The NS attribute is the Security state's.
;;;;
;;;; MMU on: 4 KiB (TG0 00, TG1 10), 16 KiB (TG0 10, TG1 01), and 64 KiB
;;;; (TG0 01, TG1 11) granules; reserved TG encodings are refused
;;;; (+REFUSED-GRANULE+). TxSZ clamped to 16-39; the VA's bits from
;;;; its top to 64 - TxSZ must be all 0 (TTBR0) or all 1 (TTBR1), else a
;;;; Translation fault at level 0, as is a walk with TCR.EPDn set. The walk
;;;; starts at level 4 - ceil((64 - TxSZ - 12) / 9); a descriptor with bit
;;;; 0 clear, a block at level 0, or bits 1-0 01 at level 3 is a
;;;; Translation fault at its level; a table or output address at or above
;;;; the PA size (TCR.IPS or PS, at most 44 bits) is an Address size fault.
;;;; A table descriptor's APTable, UXNTable (XNTable), PXNTable and, in a
;;;; Secure regime, NSTable apply to the levels below it. A leaf with AF 0
;;;; is an Access flag fault (not for DC and IC by VA: the IMPLEMENTATION
;;;; DEFINED choice "no Access flag fault on IC/DC operations"). The
;;;; descriptors are read through the bus, little-endian (SCTLR_ELx.EE 1 is
;;;; refused at its write, sys.lisp), at the walk's NS.
;;;;
;;;; Then, in this order: an Alignment fault for Device memory and an
;;;; unaligned access or DC ZVA; the permissions. EL1&0: AP[2:1] 00 EL1
;;;; RW, 01 EL1 and EL0 RW, 10 EL1 RO, 11 both RO; APTable[0] takes EL0's
;;;; access away, APTable[1] the writes; EL1 may not execute where EL0 may
;;;; write; PXN, UXN. EL2, EL3: AP[2] read only, XN. SCTLR.WXN: writable is
;;;; not executable. SCR_EL3.SIF: Secure state does not execute Non-secure
;;;; memory. A fetch from Device memory is a Permission fault (the
;;;; CONSTRAINED UNPREDICTABLE choice FAULT).
;;;;
;;;; An access of N bytes not aligned to N: an Alignment fault with
;;;; SCTLR_ELx.A (the regime of the current EL), else one access of a byte
;;;; each, each translated (Mem_read's split), so a fault names the byte.
;;;; The exclusives and the acquire and release accesses must be aligned
;;;; (ldst.lisp, ARMv8.0: AArch64.UnalignedAccessFaults).
;;;;
;;;; A fault is a Data Abort (EC #x24) or an Instruction Abort (#x20), +1
;;;; when taken to the EL it came from, FAR the VA, ISS: DFSC/IFSC (address
;;;; size #b0000LL, translation #b0001LL, access flag #b0010LL, permission
;;;; #b0011LL, alignment #b100001), WnR (writes, and cache maintenance), CM
;;;; (cache maintenance), ISV 0 (no instruction syndrome: stage 1 faults).
;;;;
;;;; The TLB: 64 entries, direct mapped by the VA's page (the top byte
;;;; dropped under TBI), each tagged with the regime, the Security state of
;;;; EL1&0, the ASID (TCR_EL1.A1's TTBR, 8 or 16 bits by TCR_EL1.AS) when
;;;; nG; one entry per 4 KiB page, also of a block. An entry holds the PA's
;;;; page and the leaf's attributes after the walk (AP, PXN, XN with the
;;;; table bits, NS, Device, the level, AttrIndx), so the permission is
;;;; checked on every access, and only an access with AF 1 fills it. Every
;;;; TLBI empties it all (more than an entry: allowed), and so does a write
;;;; of SCTLR, TCR, TTBR, MAIR of any EL, HCR_EL2 and SCR_EL3 (sreg.lisp's
;;;; :flush): a program that changes them without TLBI sees the change.
;;;;
;;;; In a body, the core's MEM and SET-MEM become A64-VA-READ8 ..
;;;; A64-VA-WRITE64 (state.lisp's DEFMEM :bus a64-va): the access as above,
;;;; and on a fault the body left at once with the abort raised.

(in-package :isa.a64)

;; a write watch, for a machine's debugging (sys/nx's --watch): a write whose VA, or PA, falls in the
;; 64 bytes from *A64-WATCH-VA* (*A64-WATCH-PA*) (or that covers its first) is counted in *A64-WATCH-N* and its last 16 kept in
;; *A64-WATCH* (pc, VA, PA, value, bytes) for the machine to say; 0 watches nothing
(declaim (type u64 *a64-watch-va* *a64-watch-pa* *a64-watch-n*))
(defparameter *a64-watch-va* 0)
(defparameter *a64-watch-pa* 0)
(defparameter *a64-watch-n* 0)
(declaim (type (simple-array u64 (80)) *a64-watch*))
(defparameter *a64-watch* (make-array 80 :element-type 'u64 :initial-element 0))

(defun a64-watch-note (cpu va pa bytes v)
  "a write to the watched bytes kept (see *A64-WATCH*)"
  (declare (type a64 cpu) (type u64 va pa v) (type (unsigned-byte 8) bytes))
  (let ((i (* 5 (logand *a64-watch-n* 15))))
    (setf (aref *a64-watch* i) (a64-pc cpu) (aref *a64-watch* (+ i 1)) va (aref *a64-watch* (+ i 2)) pa
          (aref *a64-watch* (+ i 3)) v (aref *a64-watch* (+ i 4)) bytes)
    (setq *a64-watch-n* (wrap 64 (+ *a64-watch-n* 1))))
  nil)

(defun a64-watch-hit (cpu va pa bytes v)
  "a write of BYTES at VA (PA) checked against the watch, and kept when it touches it"
  (declare (type a64 cpu) (type u64 va pa v) (type (unsigned-byte 8) bytes))
  (when (or (and (/= *a64-watch-va* 0)
                 (or (< (wrap 64 (- va *a64-watch-va*)) 64) (< (wrap 64 (- *a64-watch-va* va)) bytes)))
            (and (/= *a64-watch-pa* 0)
                 (or (< (wrap 64 (- pa *a64-watch-pa*)) 64) (< (wrap 64 (- *a64-watch-pa* pa)) bytes))))
    (a64-watch-note cpu va pa bytes v))
  nil)

(defmacro a64-watch-check (cpu va pa bytes v)
  `(unless (= (logior *a64-watch-va* *a64-watch-pa*) 0) (a64-watch-hit ,cpu ,va ,pa ,bytes ,v)))

;; the bus of the bodies' MEM in a57: macros on the body's CPU; empty in el0
(defmacro a64-va-read (bytes a)
  (let ((v (gensym "V")))
    `(let ((,v (a64-read cpu ,a ,bytes)))
       (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
       ,v)))
(defmacro a64-va-write (bytes a v)
  `(progn (a64-write cpu ,a ,bytes ,v)
          (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))
          nil))
(defmacro a64-va-read8 (a) `(wrap 8 (a64-va-read 1 ,a)))
(defmacro a64-va-read16 (a) `(wrap 16 (a64-va-read 2 ,a)))
(defmacro a64-va-read32 (a) `(wrap 32 (a64-va-read 4 ,a)))
(defmacro a64-va-read64 (a) `(a64-va-read 8 ,a))
(defmacro a64-va-write8 (a v) `(a64-va-write 1 ,a ,v))
(defmacro a64-va-write16 (a v) `(a64-va-write 2 ,a ,v))
(defmacro a64-va-write32 (a v) `(a64-va-write 4 ,a ,v))
(defmacro a64-va-write64 (a v) `(a64-va-write 8 ,a ,v))
;; a Q register's 16 bytes: two accesses of 8, the low one first (single-copy
;; atomic in 64-bit parts [SAILARM]); SCTLR_ELx.A checks each against 8
(defmacro a64-va-read128 (a)
  (let ((va (gensym "VA")) (lo (gensym "LO")))
    `(let* ((,va ,a) (,lo (a64-va-read 8 ,va)))
       (logior ,lo (ash (a64-va-read 8 (wrap 64 (+ ,va 8))) 64)))))
(defmacro a64-va-write128 (a v)
  (let ((va (gensym "VA")) (x (gensym "X")))
    `(let ((,va ,a) (,x ,v))
       (a64-va-write 8 ,va (wrap 64 ,x))
       (a64-va-write 8 (wrap 64 (+ ,va 8)) (wrap 64 (ash ,x -64))))))

(when-a64-has (:mmu)

;;; the access's kind, bits of ACC
(defconstant +acc-write+ 1)
(defconstant +acc-fetch+ 2)
(defconstant +acc-maint+ 4)       ; DC or IC by VA: CM, WnR, no Access flag fault
(defconstant +acc-zva+ 8)         ; DC ZVA: Device memory is an Alignment fault
(defconstant +acc-unaligned+ 16)  ; a byte of an unaligned access: the same
(defconstant +acc-noperm+ 32)     ; no permission check (IC IVAU, DC by VA at EL1)

;;; A64-TRANSLATE's result: the PA 47-0, NS 48, Device 49, AttrIndx 52-50,
;;; SH 54-53; or bit 63 and the fault status code (FSC) in 5-0
(defconstant +xl-fault+ #x8000000000000000)
(defconstant +xl-s2fault+ #x4000000000000000) ; bit 62: stage-2 fault, IPA[47:12] in 47-12
(defconstant +fsc-addr-size+ #x00)
(defconstant +fsc-trans+ #x04)
(defconstant +fsc-access+ #x08)
(defconstant +fsc-perm+ #x0C)
(defconstant +fsc-align+ #x21)

(defun a64-tlb-flush (cpu)
  "the TLB empty (a write of the translation's registers; reset)"
  (declare (type a64 cpu))
  (dotimes (i 64) (setf (aref (a64-tlb-va cpu) i) 0))
  nil)

(declaim (notinline a64-tlbi-broadcast))
(defun a64-tlbi-broadcast (cpu op1 crm op2 xt ns)
  "TLBI *IS broadcast to sibling cores: nothing with one core; a machine with
   more defines it again to call A64-TLBI-LOCAL on every other core."
  (declare (type a64 cpu) (type (unsigned-byte 3) op1 op2) (type (unsigned-byte 4) crm)
           (type (unsigned-byte 64) xt) (type (unsigned-byte 1) ns)
           (ignore cpu op1 crm op2 xt ns))
  nil)

(defun a64-tlbi-local (cpu op1 crm op2 xt ns)
  "Invalidate matching entries in CPU's 64-entry TLB for TLBI (op1, crm, op2, Xt, ns).
   UNVERIFIED silicon detail: ARMv8.0-A selective VA/ASID/regime/NS matching."
  (declare (type a64 cpu) (type (unsigned-byte 3) op1 op2) (type (unsigned-byte 4) crm)
           (type (unsigned-byte 64) xt) (type (unsigned-byte 1) ns))
  (let* ((va-bits (logand xt #xFFFFFFFFFFF))
         (asid-mask (if (= (bit-at (sreg tcr-el1) 36) 1) #xFFFF #xFF))
         (asid (logand (bit-field xt 48 16) asid-mask))
         (va-tbl (a64-tlb-va cpu))
         (ctx-tbl (a64-tlb-ctx cpu)))
    (dotimes (i 64)
      (let ((va-tag (aref va-tbl i)))
        (when (/= va-tag 0)
          (let* ((ctx (aref ctx-tbl i))
                 (er (logand ctx 3))
                 (ens (bit-at ctx 2))
                 (eng (bit-at ctx 3))
                 (easid (logand (bit-field ctx 16 16) asid-mask))
                 (eva-bits (logand (ash va-tag -1) #xFFFFFFFFFFF))
                 (hit 0))
            (case op1
              (0
               (when (and (= er 1) (= ens ns))
                 (case op2
                   (0 (setq hit 1))
                   ((1 5) (when (and (= eva-bits va-bits) (or (= eng 0) (= easid asid)))
                            (setq hit 1)))
                   (2 (when (and (= eng 1) (= easid asid)) (setq hit 1)))
                   ((3 7) (when (= eva-bits va-bits) (setq hit 1))))))
              (4
               (if (or (= crm 0) (= crm 4))
                   (when (and (= er 1) (= ens 1)) (setq hit 1))
                   (case op2
                     (0 (when (and (= er 2) (= ens 1)) (setq hit 1)))
                     ((1 5) (when (and (= er 2) (= ens 1) (= eva-bits va-bits))
                              (setq hit 1)))
                     ((4 6) (when (and (= er 1) (= ens 1)) (setq hit 1))))))
              (6
               (when (and (= er 3) (= ens 0))
                 (case op2
                   (0 (setq hit 1))
                   ((1 5) (when (= eva-bits va-bits) (setq hit 1)))))))
            (when (= hit 1)
              (setf (aref va-tbl i) 0)))))))
  nil)

(defun a64-tlbi (cpu op1 crm op2 xt)
  "Execute TLBI (op1, crm, op2, Xt) on CPU; broadcast to sibling cores for IS forms (CRm 3 or 0)."
  (declare (type a64 cpu) (type (unsigned-byte 3) op1 op2) (type (unsigned-byte 4) crm)
           (type (unsigned-byte 64) xt))
  (let ((ns (if (= op1 6) 0 (if (= op1 4) 1 (scr-ns)))))
    (a64-tlbi-local cpu op1 crm op2 xt ns)
    (when (or (= crm 3) (= crm 0))
      (a64-tlbi-broadcast cpu op1 crm op2 xt ns)))
  nil)

;; the PA size of TCR's IPS or PS field F, at most the A57's 44 bits
(defmacro pa-bits (f)
  `(case ,f (0 32) (1 36) (2 40) (3 42) (t 44)))

;; the regime's registers: 1 EL1&0, 2 EL2, 3 EL3
(defmacro regime-sctlr (r) `(case ,r (1 (sreg sctlr-el1)) (2 (sreg sctlr-el2)) (t (sreg sctlr-el3))))
(defmacro regime-tcr (r) `(case ,r (1 (sreg tcr-el1)) (2 (sreg tcr-el2)) (t (sreg tcr-el3))))
(defmacro regime-mair (r) `(case ,r (1 (sreg mair-el1)) (2 (sreg mair-el2)) (t (sreg mair-el3))))

;; TBI for VA in regime R
(defmacro regime-tbi (r va tcr)
  `(if (= ,r 1)
       (if (= (bit-at ,va 55) 1) (bit-at ,tcr 38) (bit-at ,tcr 37))
       (bit-at ,tcr 20)))

;; the MAIR attribute of index I is Device (its high nibble 0)
(defmacro mair-device (mair i) `(if (= (bit-field ,mair (+ (* ,i 8) 4) 4) 0) 1 0))

;; the permission check of a translated access (S1DirectBasePermissions,
;; S1CheckPermissions): INFO the TLB entry's low bits (A64-WALK), R the
;; regime, EL the access's EL, SECURE the Security state -> 0 or a fault's FSC
(defun a64-perm (cpu info r el acc secure)
  (declare (type a64 cpu) (type (unsigned-byte 12) info) (type (unsigned-byte 2) r) (type (unsigned-byte 2) el)
           (type (unsigned-byte 8) acc) (type (unsigned-byte 1) secure))
  (let* ((ap2 (bit-at info 0)) (ap1 (bit-at info 1)) (pxn (bit-at info 2)) (xn (bit-at info 3))
         (ns (bit-at info 4)) (dev (bit-at info 5)) (level (bit-field info 6 2))
         (w (if (and (= r 1) (= el 0)) (logand ap1 (- 1 ap2)) (- 1 ap2)))
         (rd (if (and (= r 1) (= el 0)) ap1 1))
         (x (cond ((/= r 1) (- 1 xn))
                  ((= el 0) (- 1 xn))
                  ;; EL1 may not execute what EL0 may write
                  (t (if (or (= pxn 1) (= (logand ap1 (- 1 ap2)) 1)) 0 1)))))
    (when (and (= (bit-at (regime-sctlr r) 19) 1) (= w 1)) (setq x 0))
    (when (and (= secure 1) (= ns 1) (= (bit-at (sreg scr-el3) 9) 1)) (setq x 0))
    (cond ((/= (logand acc +acc-noperm+) 0) 0)
          ((/= (logand acc +acc-fetch+) 0) (if (or (= dev 1) (= x 0)) (+ +fsc-perm+ level) 0))
          ((/= (logand acc +acc-write+) 0) (if (= w 0) (+ +fsc-perm+ level) 0))
          (t (if (= rd 0) (+ +fsc-perm+ level) 0)))))

;; pack a stage-2 fault with IPA[47:12] for HPFAR_EL2 and FSC in bits 5-0
(defmacro s2-fault (ipa fsc)
  `(logior +xl-fault+ +xl-s2fault+ (logand ,ipa #xFFFFFFFFF000) ,fsc))

;; AArch64.S2Walk (4/16/64 KiB granules, VTCR_EL2.TG0=0/2/1): translate IPA to host PA
;; under VTTBR_EL2 / VTCR_EL2 for access ACC (UNAL=1 for unaligned / DC ZVA).
;; Returns PA | (NS<<48) | (dev<<49) | (sh<<53), or +XL-FAULT+ | +XL-S2FAULT+ | IPA[47:12] | FSC.
(defun a64-s2-walk (cpu ipa acc unal)
  (declare (type a64 cpu) (type (unsigned-byte 64) ipa) (type (unsigned-byte 8) acc)
           (type (unsigned-byte 1) unal))
  (block s2
    (let* ((vtcr (sreg vtcr-el2))
           (vttbr (sreg vttbr-el2))
           (tg0 (bit-field vtcr 14 2))
           (gshift (case tg0 (0 12) (2 14) (1 16) (t 0)))
           (bpl (if (= gshift 0) 0 (- gshift 3)))
           (gmask (if (= gshift 0) 0 (wrap 64 (lognot (- (ash 1 gshift) 1)))))
           (t0sz0 (bit-field vtcr 0 6))
           (t0sz (cond ((< t0sz0 16) 16) ((> t0sz0 39) 39) (t t0sz0)))
           (ia (- 64 t0sz))
           (sl0 (bit-field vtcr 6 2))
           (pab (pa-bits (bit-field vtcr 16 3)))
           (level (cond ((= gshift 12) (case sl0 (0 2) (1 1) (2 0) (t 4)))
                        ((= gshift 14) (case sl0 (0 3) (1 2) (2 1) (t 4)))
                        ((= gshift 16) (case sl0 (0 3) (1 2) (t 4)))
                        (t 4))))
      (declare (type (unsigned-byte 8) tg0 gshift bpl t0sz ia sl0 pab level))
      (when (= gshift 0)
        (a64-refuse cpu +refused-granule+)
        (return-from s2 (s2-fault ipa +fsc-trans+)))
      (when (> level 3)
        (return-from s2 (s2-fault ipa +fsc-trans+)))
      (when (/= (ash ipa (- ia)) 0)
        (return-from s2 (s2-fault ipa +fsc-trans+)))
      (let* ((stride (+ gshift (* bpl (- 3 level))))
             (diff (- ia stride)))
        (when (<= diff 0)
          (return-from s2 (s2-fault ipa +fsc-trans+)))
        (let* ((xbits (if (< (+ diff 3) 4) 4 (+ diff 3)))
               (base (logand vttbr #xFFFFFFFFFFFF (wrap 64 (lognot (- (ash 1 xbits) 1))))))
          (when (/= (ash base (- pab)) 0)
            (return-from s2 (s2-fault ipa +fsc-addr-size+)))
          (loop
            (let* ((shift (+ gshift (* bpl (- 3 level))))
                   (nbits (if (= shift stride) diff bpl))
                   (index (bit-field ipa shift nbits))
                   (desc (a64-bus-read64 (+ base (* index 8)) 1)))
              (cond
                ((or (= (logand desc 1) 0)
                     (and (= level 3) (= (logand desc 2) 0))
                     (and (= level 0) (= (logand desc 2) 0))
                     (and (/= gshift 12) (= level 1) (= (logand desc 2) 0)))
                 (return-from s2 (s2-fault ipa (+ +fsc-trans+ level))))
                ((and (< level 3) (= (logand desc 2) 2))
                 (setq base (logand desc #xFFFFFFFFFFFF gmask))
                 (when (/= (ash base (- pab)) 0)
                   (return-from s2 (s2-fault ipa (+ +fsc-addr-size+ level))))
                 (setq level (+ level 1)))
                (t
                 (let* ((oa (logior (logand desc #xFFFFFFFFFFFF gmask (wrap 64 (lognot (- (ash 1 shift) 1))))
                                    (logand ipa (- (ash 1 shift) 1) #xFFFFFFFFF000)))
                        (s2ap (bit-field desc 6 2))
                        (s2xn (bit-at desc 54))
                        (memattr (bit-field desc 2 4))
                        (dev (if (= (logand memattr #xC) 0) 1 0))
                        (sh (bit-field desc 8 2))
                        (fetch (if (= (logand acc +acc-fetch+) 0) 0 1)))
                   (when (/= (ash oa (- pab)) 0)
                     (return-from s2 (s2-fault ipa (+ +fsc-addr-size+ level))))
                   (when (and (= (bit-at desc 10) 0) (= (logand acc +acc-maint+) 0))
                     (return-from s2 (s2-fault ipa (+ +fsc-access+ level))))
                   (when (and (= dev 1) (= unal 1) (= fetch 0))
                     (return-from s2 (s2-fault ipa +fsc-align+)))
                   (when (= (logand acc +acc-noperm+) 0)
                     (cond
                       ((/= fetch 0)
                        (when (or (= dev 1) (= s2xn 1))
                          (return-from s2 (s2-fault ipa (+ +fsc-perm+ level)))))
                       ((/= (logand acc +acc-write+) 0)
                        (when (= (bit-at s2ap 1) 0)
                          (return-from s2 (s2-fault ipa (+ +fsc-perm+ level)))))
                       (t
                        (when (= (bit-at s2ap 0) 0)
                          (return-from s2 (s2-fault ipa (+ +fsc-perm+ level)))))))
                   (return-from s2 (logior oa (logand ipa #xFFF) (ash 1 48)
                                           (ash dev 49) (ash sh 53)))))))))))))

;; the walk (AArch64.S1Walk) of VA in regime R, Security state SECURE, ASID
;; ASID, for an access ACC: the TLB entry made (and the result's low bits:
;; the TLB's tag, PA page and info, as A64-TRANSLATE reads them back), or
;; +XL-FAULT+ and an FSC
(defun a64-walk (cpu va r secure asid acc tcr page idx s2on)
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 2) r) (type (unsigned-byte 1) secure)
           (type (unsigned-byte 16) asid) (type (unsigned-byte 8) acc) (type (unsigned-byte 64) tcr)
           (type (unsigned-byte 64) page) (type (unsigned-byte 6) idx) (type (unsigned-byte 1) s2on))
  (block walk
    (let* ((upper (if (= r 1) (bit-at va 55) 0))
           (tg (if (= upper 1) (bit-field tcr 30 2) (bit-field tcr 14 2)))
           (gshift (if (= upper 1)
                       (case tg (2 12) (1 14) (3 16) (t 0))
                       (case tg (0 12) (2 14) (1 16) (t 0))))
           (bpl (if (= gshift 0) 0 (- gshift 3)))
           (gmask (if (= gshift 0) 0 (wrap 64 (lognot (- (ash 1 gshift) 1)))))
           (txsz0 (if (= upper 1) (bit-field tcr 16 6) (bit-field tcr 0 6)))
           (txsz (cond ((< txsz0 16) 16) ((> txsz0 39) 39) (t txsz0)))
           (ia (- 64 txsz))
           (top (if (= (regime-tbi r va tcr) 1) 55 63))
           (pab (pa-bits (if (= r 1) (bit-field tcr 32 3) (bit-field tcr 16 3))))
           (ttbr (case r (1 (if (= upper 1) (sreg ttbr1-el1) (sreg ttbr0-el1))) (2 (sreg ttbr0-el2)) (t (sreg ttbr0-el3))))
           (level (if (= gshift 0) 0
                      (cond ((> ia (+ gshift (* 3 bpl))) 0)
                            ((> ia (+ gshift (* 2 bpl))) 1)
                            ((> ia (+ gshift bpl)) 2)
                            (t 3))))
           (ns (if (= secure 1) 0 1))
           (aptable 0) (xntable 0) (pxntable 0))
      (declare (type (unsigned-byte 8) level gshift bpl))
      (when (= gshift 0)
        (a64-refuse cpu +refused-granule+)
        (return-from walk (logior +xl-fault+ +fsc-trans+)))
      ;; the VA's bits above the input size: all 0 (TTBR0), all 1 (TTBR1); EPDn
      (let ((hi (bit-field va ia (+ (- top ia) 1))))
        (when (or (/= hi (if (= upper 1) (- (ash 1 (+ (- top ia) 1)) 1) 0))
                  (and (= r 1) (= (bit-at tcr (if (= upper 1) 23 7)) 1)))
          (return-from walk (logior +xl-fault+ +fsc-trans+))))
      (let* ((stride (+ gshift (* bpl (- 3 level))))
             (xbits (+ (- ia stride) 3))
             (base (logand ttbr #xFFFFFFFFFFFF (wrap 64 (lognot (- (ash 1 xbits) 1))))))
        (when (/= (ash base (- pab)) 0)
          (return-from walk (logior +xl-fault+ +fsc-addr-size+)))
        (loop
          (let* ((shift (+ gshift (* bpl (- 3 level))))
                 (nbits (if (= shift stride) (- ia shift) bpl))
                 (index (bit-field va shift nbits))
                 (da (+ base (* index 8)))
                 (desc (if (= s2on 1)
                           (let ((s2 (a64-s2-walk cpu da 0 0)))
                             (when (/= (logand s2 +xl-fault+) 0)
                               (return-from walk s2))
                             (a64-bus-read64 (logand s2 #xFFFFFFFFFFFF) 1))
                           (a64-bus-read64 da ns))))
            (cond
              ((or (= (logand desc 1) 0)
                   (and (= level 3) (= (logand desc 2) 0))
                   (and (= level 0) (= (logand desc 2) 0))
                   (and (/= gshift 12) (= level 1) (= (logand desc 2) 0)))
               (return-from walk (logior +xl-fault+ +fsc-trans+ level)))
              ((and (< level 3) (= (logand desc 2) 2))
               ;; a table: the next level's base, and the table bits for what is below
               (setq base (logand desc #xFFFFFFFFFFFF gmask))
               (when (/= (ash base (- pab)) 0)
                 (return-from walk (logior +xl-fault+ +fsc-addr-size+ level)))
               (setq aptable (logior aptable (bit-field desc 61 2))
                     xntable (logior xntable (bit-at desc 60))
                     pxntable (logior pxntable (bit-at desc 59)))
               (when (and (= secure 1) (= (bit-at desc 63) 1)) (setq ns 1))
               (setq level (+ level 1)))
              (t
               ;; a block (levels 1, 2 for 4 KiB; level 2 for 16/64 KiB) or a page (level 3)
               (let* ((oa (logior (logand desc #xFFFFFFFFFFFF gmask (wrap 64 (lognot (- (ash 1 shift) 1))))
                                  (logand va (- (ash 1 shift) 1) #xFFFFFFFFF000)))
                      (attr (bit-field desc 2 3))
                      (ns-out (if (= secure 1) (logior ns (bit-at desc 5)) 1))
                      (unpriv (if (= r 1) 1 0))
                      (ap2 (logior (bit-at desc 7) (bit-at aptable 1)))
                      (ap1 (if (= unpriv 1) (logand (bit-at desc 6) (- 1 (bit-at aptable 0))) 0))
                      (pxn (if (= unpriv 1) (logior (bit-at desc 53) pxntable) 0))
                      (xn (logior (bit-at desc 54) xntable))
                      (dev (mair-device (regime-mair r) attr))
                      (ng (if (= unpriv 1) (bit-at desc 11) 0))
                      (sh (bit-field desc 8 2))
                      (info (logior ap2 (ash ap1 1) (ash pxn 2) (ash xn 3) (ash ns-out 4) (ash dev 5)
                                    (ash level 6) (ash attr 8))))
                 (when (/= (ash oa (- pab)) 0)
                   (return-from walk (logior +xl-fault+ +fsc-addr-size+ level)))
                 (when (and (= (bit-at desc 10) 0) (= (logand acc +acc-maint+) 0))
                   (return-from walk (logior +xl-fault+ +fsc-access+ level)))
                 (when (= (bit-at desc 10) 1)
                   (setf (aref (a64-tlb-va cpu) idx) (logior (ash page 1) 1)
                         (aref (a64-tlb-pa cpu) idx) (logior oa info)
                         (aref (a64-tlb-ctx cpu) idx) (logior r (ash (- 1 secure) 2) (ash ng 3) (ash sh 4)
                                                             (ash asid 16))))
                 (return-from walk (logior oa info (ash sh 56))))))))))))

(defun a64-translate (cpu va acc el)
  "AArch64.FullTranslate of VA for an access ACC (+ACC-...+ bits) at exception level EL ->
   the PA with NS 48, Device 49, AttrIndx 52-50, SH 54-53; or +XL-FAULT+ with the FSC.
   No exception is raised here (AT reads it so); a refusal is recorded (A64-REFUSE)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) acc) (type (unsigned-byte 2) el))
  (block xl
    (let* ((r (if (< el 2) 1 el))
           (secure (cond ((= r 3) 1) ((= r 2) 0) (t (- 1 (scr-ns)))))
           (el2on (- 1 secure))
           (sctlr (regime-sctlr r))
           (tcr (regime-tcr r))
           (tbi (regime-tbi r va tcr))
           (fetch (if (= (logand acc +acc-fetch+) 0) 0 1))
           (unal (if (= (logand acc (logior +acc-unaligned+ +acc-zva+)) 0) 0 1)))
      (let ((s2on (if (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 0) 1) (= (bit-at (sreg hcr-el2) 27) 0)) 1 0)))
        (declare (type (unsigned-byte 1) s2on))
        ;; Preserve refusal for unconfigured HCR_EL2.VM=1 (VTTBR_EL2=0 and VTCR_EL2=0)
        (when (and (= s2on 1) (= (sreg vttbr-el2) 0) (= (sreg vtcr-el2) 0))
          (a64-refuse cpu +refused-stage2+)
          (return-from xl (logior +xl-fault+ +fsc-trans+)))
        (if (or (= (logand sctlr 1) 0) (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 27) 1)))
            ;; stage 1 off (AArch64.S1DisabledOutput)
            (let ((dev (if (or (= fetch 1) (and (= r 1) (= el2on 1) (= (bit-at (sreg hcr-el2) 12) 1))) 0 1)))
              (cond ((/= (bit-field va 44 (- (if (= tbi 1) 55 63) 43)) 0)
                     (logior +xl-fault+ +fsc-addr-size+))
                    ((and (= dev 1) (= unal 1)) (logior +xl-fault+ +fsc-align+))
                    ((= s2on 1)
                     (let* ((ipa (logand va #xFFFFFFFFFFF))
                            (s2 (a64-s2-walk cpu ipa acc unal)))
                       (if (/= (logand s2 +xl-fault+) 0)
                           s2
                           (let ((s2dev (bit-at s2 49)))
                             (logior (logand s2 #xFFFFFFFFFFFF) (ash 1 48) (ash (logior dev s2dev) 49)
                                     (if (= (logior dev s2dev) 1) (ash 2 53) (ash (bit-field s2 53 2) 53)))))))
                    (t (logior (logand va #xFFFFFFFFFFF) (ash (- 1 secure) 48) (ash dev 49)
                               (if (= dev 1) (ash 2 53) 0)))))
            (let* ((page (ash (if (= tbi 1) (logand va #x00FFFFFFFFFFFFFF) va) -12))
                   (idx (logand page 63))
                   (asid (if (= r 1)
                             (let ((t1 (if (= (bit-at tcr 22) 1) (sreg ttbr1-el1) (sreg ttbr0-el1))))
                               (if (= (bit-at tcr 36) 1) (bit-field t1 48 16) (bit-field t1 48 8)))
                             0))
                   (ctx (aref (a64-tlb-ctx cpu) idx))
                   (e (if (and (= (aref (a64-tlb-va cpu) idx) (logior (ash page 1) 1))
                               (= (logand ctx 7) (logior r (ash (- 1 secure) 2)))
                               (or (= (bit-at ctx 3) 0) (= (bit-field ctx 16 16) asid)))
                          (logior (aref (a64-tlb-pa cpu) idx) (ash (bit-field ctx 4 2) 56))
                          (a64-walk cpu va r secure asid acc tcr page idx s2on))))
              (if (/= (logand e +xl-fault+) 0)
                  e
                  (let* ((info (logand e #xFFF))
                         (dev (bit-at info 5))
                         (f (if (and (= dev 1) (= unal 1) (= fetch 0))
                                +fsc-align+
                                (a64-perm cpu info r el acc secure))))
                    (if (/= f 0)
                        (logior +xl-fault+ f)
                        (let ((ipa (logior (logand e #xFFFFFFFFF000) (logand va #xFFF))))
                          (if (= s2on 1)
                              (let ((s2 (a64-s2-walk cpu ipa acc unal)))
                                (if (/= (logand s2 +xl-fault+) 0)
                                    s2
                                    (logior (logand s2 #xFFFFFFFFFFFF) (ash 1 48)
                                            (ash (logior dev (bit-at s2 49)) 49)
                                            (ash (bit-field info 8 3) 50)
                                            (ash (bit-field e 56 2) 53))))
                              (logior ipa (ash (bit-at info 4) 48)
                                      (ash dev 49) (ash (bit-field info 8 3) 50)
                                      (ash (bit-field e 56 2) 53)))))))))))))

;; the EL whose permissions an access has: EL0 for LDTR and STTR at EL1
(defmacro acc-el () `(if (and (= (a64-unpriv cpu) 1) (= (a64-el cpu) 1)) 0 (a64-el cpu)))

;; raise the abort of FSC at VA for an access ACC (a Data Abort; an
;; Instruction Abort for a fetch)
(defun a64-abort (cpu va fsc acc)
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) fsc) (type (unsigned-byte 8) acc))
  (unless (= (a64-exc cpu) +exc-refused+)
    (if (/= (logand acc +acc-fetch+) 0)
        (a64-pend-sync cpu +ec-iabort+ fsc 0 va)
        (a64-pend-sync cpu +ec-dabort+
                       (logior fsc (if (/= (logand acc (logior +acc-write+ +acc-maint+ +acc-zva+)) 0) #x40 0)
                               (if (/= (logand acc +acc-maint+) 0) #x100 0))
                       0 va)))
  nil)

(defun a64-abort-xl (cpu va p acc)
  "raise the abort from A64-TRANSLATE result P; stage-2 faults set HPFAR_EL2 and route to EL2"
  (declare (type a64 cpu) (type (unsigned-byte 64) va p) (type (unsigned-byte 8) acc))
  (unless (= (a64-exc cpu) +exc-refused+)
    (let ((fsc (logand p 63))
          (s2 (if (/= (logand p +xl-s2fault+) 0) 1 0)))
      (when (= s2 1)
        (setf (sreg hpfar-el2) (ash (logand (ash p -12) #xFFFFFFFFF) 4)))
      (if (/= (logand acc +acc-fetch+) 0)
          (a64-pend-sync cpu +ec-iabort+ fsc (if (= s2 1) 2 0) va)
          (a64-pend-sync cpu +ec-dabort+
                         (logior fsc (if (/= (logand acc (logior +acc-write+ +acc-maint+ +acc-zva+)) 0) #x40 0)
                                 (if (/= (logand acc +acc-maint+) 0) #x100 0))
                         (if (= s2 1) 2 0) va))))
  nil)

;; the alignment check of SCTLR_ELx.A for the regime of the current EL
(defmacro strict-align ()
  `(bit-at (let ((el (a64-el cpu))) (if (< el 2) (sreg sctlr-el1) (if (= el 2) (sreg sctlr-el2) (sreg sctlr-el3)))) 1))

(defun a64-hw-wp-hit (cpu va bytes wnr)
  "Check DBGWVR0_EL1/DBGWCR0_EL1 when MDSCR_EL1.MDE=1 and EL=0; pend EC=#x34 -> T if hit."
  (declare (type a64 cpu) (type u64 va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 1) wnr))
  (let ((wcr (aref (a64-sr cpu) +sr-dbgwcr0-el1+)))
    (when (and (= (a64-el cpu) 0)
               (= (logand wcr 5) 5)
               (= (bit-at wcr (if (= wnr 1) 4 3)) 1)
               (= (logand va #xFFFFFFFFFFFFFFF8)
                  (logand (aref (a64-sr cpu) +sr-dbgwvr0-el1+) #xFFFFFFFFFFFFFFF8)))
      (let* ((bas (bit-field wcr 5 8))
             (off (logand va 7))
             (mask (logand (ash (- (ash 1 bytes) 1) off) #xFF)))
        (when (/= (logand bas mask) 0)
          (a64-pend-sync cpu +ec-hw-wp+ (if (= wnr 1) #x62 #x22) (a64-route-debug cpu) va)
          (return-from a64-hw-wp-hit t)))))
  nil)

(defmacro a64-hw-wp-check (cpu va bytes wnr)
  `(and (/= (logand (aref (a64-sr ,cpu) +sr-mdscr-el1+) #x8000) 0)
        (a64-hw-wp-hit ,cpu ,va ,bytes ,wnr)))

(defun a64-read (cpu va bytes)
  "a data read of BYTES (1, 2, 4, 8) at VA, translated -> the value; on a fault the abort is
   pending (A64-EXC) and the value 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes))
  (block rd
    (if (= (logand va (- bytes 1)) 0)
        (let ((p (a64-translate cpu va 0 (acc-el))))
          (if (/= (logand p +xl-fault+) 0)
              (progn (a64-abort-xl cpu va p 0) 0)
              (if (a64-hw-wp-check cpu va bytes 0)
                  0
                  (let ((pa (logand p #xFFFFFFFFFFFF)) (ns (bit-at p 48)))
                    (case bytes
                      (1 (a64-bus-read8 pa ns))
                      (2 (a64-bus-read16 pa ns))
                      (4 (a64-bus-read32 pa ns))
                      (t (a64-bus-read64 pa ns)))))))
        (if (= (strict-align) 1)
            (progn (a64-abort cpu va +fsc-align+ 0) 0)
            (let ((v 0))
              (declare (type (unsigned-byte 64) v))
              (dotimes (i bytes)
                (let* ((a (wrap 64 (+ va i))) (p (a64-translate cpu a +acc-unaligned+ (acc-el))))
                  (when (/= (logand p +xl-fault+) 0)
                    (a64-abort-xl cpu a p 0)
                    (return-from rd 0))
                  (when (a64-hw-wp-check cpu a 1 0)
                    (return-from rd 0))
                  (setq v (logior v (ash (a64-bus-read8 (logand p #xFFFFFFFFFFFF) (bit-at p 48)) (* 8 i))))))
              v)))))

(defun a64-write (cpu va bytes v)
  "a data write of the BYTES (1, 2, 4, 8) low bytes of V at VA, translated; on a fault the
   abort is pending (A64-EXC) and nothing more written"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 64) v))
  (block wr
    (if (= (logand va (- bytes 1)) 0)
        (let ((p (a64-translate cpu va +acc-write+ (acc-el))))
          (if (/= (logand p +xl-fault+) 0)
              (a64-abort-xl cpu va p +acc-write+)
              (if (a64-hw-wp-check cpu va bytes 1)
                  nil
                  (let ((pa (logand p #xFFFFFFFFFFFF)) (ns (bit-at p 48)))
                    (a64-watch-check cpu va pa bytes v)
                    (case bytes
                      (1 (a64-bus-write8 pa ns (wrap 8 v)))
                      (2 (a64-bus-write16 pa ns (wrap 16 v)))
                      (4 (a64-bus-write32 pa ns (wrap 32 v)))
                      (t (a64-bus-write64 pa ns v)))))))
        (if (= (strict-align) 1)
            (a64-abort cpu va +fsc-align+ +acc-write+)
            (dotimes (i bytes)
              (let* ((a (wrap 64 (+ va i))) (p (a64-translate cpu a (logior +acc-write+ +acc-unaligned+) (acc-el))))
                (when (/= (logand p +xl-fault+) 0)
                  (a64-abort-xl cpu a p +acc-write+)
                  (return-from wr nil))
                (when (a64-hw-wp-check cpu a 1 1)
                  (return-from wr nil))
                (a64-watch-check cpu a (logand p #xFFFFFFFFFFFF) 1 (wrap 8 (ash v (- (* 8 i)))))
                (a64-bus-write8 (logand p #xFFFFFFFFFFFF) (bit-at p 48) (wrap 8 (ash v (- (* 8 i))))))))))
  nil)

(defun a64-check-aligned (cpu va bytes acc)
  "an access that must be aligned (an exclusive, an acquire or a release): unaligned, the
   Alignment fault is pending -> 1; else 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) bytes) (type (unsigned-byte 8) acc))
  (if (= (logand va (- bytes 1)) 0) 0 (progn (a64-abort cpu va +fsc-align+ acc) 1)))

(defun a64-pa-of (cpu va acc)
  "VA translated for ACC at the access's EL -> the PA with NS at 48; a fault pending (0)"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 8) acc))
  (let ((p (a64-translate cpu va acc (acc-el))))
    (if (/= (logand p +xl-fault+) 0)
        (progn (a64-abort-xl cpu va p acc) 0)
        (logand p #x1FFFFFFFFFFFF))))

(defun a64-fetch (cpu pc)
  "the instruction at PC: a PC alignment fault, or the translated fetch -> the word; on a
   fault the exception is pending (A64-EXC) and the word 0"
  (declare (type a64 cpu) (type (unsigned-byte 64) pc))
  (if (/= (logand pc 3) 0)
      (progn (a64-pend-sync cpu +ec-pc-align+ 0 0 pc) 0)
      (let ((p (a64-translate cpu pc +acc-fetch+ (a64-el cpu))))
        (if (/= (logand p +xl-fault+) 0)
            (progn (a64-abort-xl cpu pc p +acc-fetch+) 0)
            (a64-bus-read32 (logand p #xFFFFFFFFFFFF) (bit-at p 48))))))

(defun a64-dc-zva (cpu va)
  "DC ZVA: the 64-byte block holding VA zeroed (DCZID_EL0's 2^4 words), as one write
   (Device memory: an Alignment fault); a fault pending"
  (declare (type a64 cpu) (type (unsigned-byte 64) va))
  (let* ((base (logand va (wrap 64 (lognot 63))))
         (p (a64-translate cpu base (logior +acc-write+ +acc-zva+) (a64-el cpu))))
    (if (/= (logand p +xl-fault+) 0)
        (a64-abort-xl cpu va p (logior +acc-write+ +acc-zva+))
        (progn
          (a64-watch-check cpu base (logand p #xFFFFFFFFFFFF) 64 0)
          (dotimes (i 8) (a64-bus-write64 (+ (logand p #xFFFFFFFFFFFF) (* 8 i)) (bit-at p 48) 0)))))
  nil)

(defun a64-at (cpu va el write)
  "AT S1E<EL>R (W when WRITE): PAR_EL1 := the translation of VA at EL: PA[47:12], NS 9, SH 8-7,
   the MAIR attribute 63-56 (F 0); or F 1 and the FST 6-1; bit 11 RES1 in both. No exception"
  (declare (type a64 cpu) (type (unsigned-byte 64) va) (type (unsigned-byte 2) el) (type (unsigned-byte 1) write))
  (let ((p (a64-translate cpu va (if (= write 1) +acc-write+ 0) el)))
    (unless (= (a64-exc cpu) +exc-refused+)
      (setf (sreg par-el1)
            (if (/= (logand p +xl-fault+) 0)
                (logior #x801 (ash (logand p 63) 1) (if (/= (logand p +xl-s2fault+) 0) #x200 0))
                ;; the attribute: MAIR's of the leaf; with the MMU off Device-nGnRnE (0),
                ;; or Normal Write-Back (#xFF) under HCR_EL2.DC
                (let* ((r (if (< el 2) 1 el))
                       (attr (if (= (logand (regime-sctlr r) 1) 0)
                                 (if (= (bit-at p 49) 1) 0 #xFF)
                                 (bit-field (regime-mair r) (* 8 (bit-field p 50 3)) 8))))
                  (logior (logand p #xFFFFFFFFF000) #x800 (ash (bit-at p 48) 9) (ash (bit-field p 53 2) 7)
                          (ash attr 56)))))))
  nil)

) ; when-a64-has
