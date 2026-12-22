;;;; mmu.lisp - Starlet (ARM926EJ-S) ARMv5TEJ 2-level MMU & 64-entry direct-mapped TLB.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements ARMv5TEJ / ARM926EJ-S short-descriptor 2-level page table walk when
;;;; CP15 SCTLR bit 0 (M, MMU enable) is set (UNVERIFIED live):
;;;;   - L1 table at (TTBR0 & FFFFC000h) | ((VA >> 20) << 2):
;;;;       type 2: 1 MiB Section         -> (L1 & FFF00000h) | (VA & 000FFFFFh)
;;;;       type 1: Coarse L2 table at (L1 & FFFFFC00h) | (((VA >> 12) & FFh) << 2):
;;;;                 type 1: 64 KiB Large page -> (L2 & FFFF0000h) | (VA & 0000FFFFh)
;;;;                 type 2/3: 4 KiB Small / Extended Small page -> (L2 & FFFFF000h) | (VA & 00000FFFh)
;;;;       type 3: Fine L2 table at (L1 & FFFFF000h) | (((VA >> 10) & 3FFh) << 2):
;;;;                 type 1/2: 64 KiB Large / 4 KiB Small page (as above)
;;;;                 type 3: 1 KiB Tiny page -> (L2 & FFFFFC00h) | (VA & 000003FFh) (never cached in 4 KiB TLB)
;;;;       type 0 or domain 00/10 (no-access) or client AP deny: record DFSR/IFSR & FAR and raise Data/Prefetch abort.
;;;;   - 64-entry direct-mapped 4 KiB software TLB (caching domain + R/W/priv/user permissions)
;;;;     flushed on CP15 c8 / TTBR0 / DACR / SCTLR write.
;;;;   - Zero overhead when SCTLR.M = 0 (identity VA -> PA).

(in-package :sys.wii.lle)

(defconstant +starlet-tlb-size+ 64)
(defconstant +starlet-tlb-mask+ 63)
(defconstant +starlet-boot0-size+ #x01000) ; 4 KiB boot0 ROM

(declaim (type u64 *starlet-mmu-faults*)
         (type (simple-array u8 (#x01000)) *starlet-boot0*)
         (type (simple-array u8 (64)) *starlet-tlb-valid* *starlet-tlb-flags* *starlet-tlb-dom*)
         (type (simple-array u32 (64)) *starlet-tlb-vpage* *starlet-tlb-ppage*))

(defparameter *starlet-mmu-faults* 0)
(defparameter *starlet-boot0* (make-array #x01000 :element-type 'u8 :initial-element 0))
(defparameter *starlet-tlb-valid* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *starlet-tlb-flags* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *starlet-tlb-dom*   (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *starlet-tlb-vpage* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *starlet-tlb-ppage* (make-array 64 :element-type 'u32 :initial-element 0))

(defun starlet-tlb-flush ()
  "Invalidate all entries in Starlet's software TLB."
  (dotimes (i +starlet-tlb-size+)
    (setf (aref *starlet-tlb-valid* i) 0))
  nil)

(defun starlet-tlb-flush-mva (mva)
  "Invalidate software TLB entries covering MVA (4 KiB small/ext, 64 KiB large, or 1 MiB section; UNVERIFIED live)."
  (declare (type u32 mva))
  (let ((mvpn (ash mva -12)))
    (declare (type u32 mvpn))
    (dotimes (i +starlet-tlb-size+)
      (when (= (aref *starlet-tlb-valid* i) 1)
        (let* ((f (aref *starlet-tlb-flags* i))
               (v (aref *starlet-tlb-vpage* i))
               (mask (cond ((/= (logand f #x40) 0) #xFFF00) ; 1 MiB section
                           ((/= (logand f #x20) 0) #xFFFF0) ; 64 KiB large page
                           (t #xFFFFF))))                    ; 4 KiB small/ext page
          (declare (type u8 f) (type u32 v mask))
          (when (= (logand v mask) (logand mvpn mask))
            (setf (aref *starlet-tlb-valid* i) 0))))))
  nil)

(defun starlet-mmu-perm-mask (ap sctlr)
  "ARMv5TEJ client-domain AP/S/R permission bitmask:
bit 0=priv-R, bit 1=priv-W, bit 2=user-R, bit 3=user-W (UNVERIFIED live)."
  (declare (type u32 ap sctlr))
  (cond
    ((= ap 0)
     (let ((s (logand (ash sctlr -8) 1))
           (r (logand (ash sctlr -9) 1)))
       (declare (type u32 s r))
       (cond
         ((and (= s 1) (= r 0)) 1)  ; priv RO, user no access
         ((and (= s 0) (= r 1)) 5)  ; priv RO, user RO
         (t 0))))                   ; S=0,R=0 no access or S=1,R=1 reserved
    ((= ap 1) 3)                    ; priv RW, user no access
    ((= ap 2) 7)                    ; priv RW, user RO
    (t 15)))                        ; AP=3: priv RW, user RW

(defun starlet-mmu-access-bit (cpu write-p)
  "Return the permission mask bit for CPU's current privilege mode and WRITE-P."
  (declare (type arm cpu) (type u8 write-p))
  (if (= (logand (arm-cpsr cpu) #x1F) #x10)
      (if (= write-p 1) 8 4)
      (if (= write-p 1) 2 1)))

(defun starlet-mmu-uniform-ap-p (l2)
  "1 if all four subpage AP fields (bits [11:4]) of L2 descriptor are equal."
  (declare (type u32 l2))
  (let ((ap-all (logand (ash l2 -4) #xFF)))
    (declare (type u32 ap-all))
    (if (= (logand ap-all #x3F) (ash ap-all -2)) 1 0)))

(defun starlet-mmu-ptw-read32 (pa sram)
  "Read a 32-bit little-endian page-table descriptor from physical address PA (MEM1, MEM2, or Starlet SRAM)."
  (declare (type u32 pa)
           (type (simple-array u8 (#x18000)) sram))
  (let ((a (logand pa #xFFFFFFFC)))
    (declare (type u32 a))
    (cond
      ((or (and (< a +mem1-size+) (<= 4 (- +mem1-size+ a)))
           (and (>= a +mem2-base+) (< (- a +mem2-base+) +mem2-size+)
                (<= 4 (- +mem2-size+ (- a +mem2-base+)))))
       (logior (sys.gc::gc-read8 a)
               (ash (sys.gc::gc-read8 (wrap 32 (+ a 1))) 8)
               (ash (sys.gc::gc-read8 (wrap 32 (+ a 2))) 16)
               (ash (sys.gc::gc-read8 (wrap 32 (+ a 3))) 24)))
      ((and (>= a #x0D400000) (< a #x0D418000) (<= 4 (- #x0D418000 a)))
       (let ((o (- a #x0D400000)))
         (declare (type u32 o))
         (logior (aref sram o)
                 (ash (aref sram (+ o 1)) 8)
                 (ash (aref sram (+ o 2)) 16)
                 (ash (aref sram (+ o 3)) 24))))
      ((and (>= a #xFFFF0000) (< a #xFFFF8000) (<= 4 (- #xFFFF8000 a)))
       (if (and (< a #xFFFF1000)
                (= (logand sys.gc::*hw-boot0* #x1000) 0))
           ;; boot0 ROM (read-only) while HW_BOOT0 bit 12 is clear (UNVERIFIED live)
           (let ((bo (- a #xFFFF0000)))
             (declare (type u32 bo))
             (logior (aref *starlet-boot0* bo)
                     (ash (aref *starlet-boot0* (+ bo 1)) 8)
                     (ash (aref *starlet-boot0* (+ bo 2)) 16)
                     (ash (aref *starlet-boot0* (+ bo 3)) 24)))
           (let* ((off (logand a #x7FFF))
                  (o (if (/= (logand sys.gc::*hw-srnprot* #x20) 0) off (+ #x10000 off))))
             (declare (type u32 off o))
             (logior (aref sram o)
                     (ash (aref sram (+ o 1)) 8)
                     (ash (aref sram (+ o 2)) 16)
                     (ash (aref sram (+ o 3)) 24)))))
      (t 0))))

(defun starlet-mmu-fault (cpu va fsr fetch-p)
  "Record ARM926EJ-S MMU fault in CP15 DFSR/IFSR & FAR and raise Data/Prefetch abort; -> -1."
  (declare (type arm cpu) (type u32 va fsr) (type u8 fetch-p))
  (setf (aref (arm-cp15 cpu) +cp15-far+) va)
  (if (= fetch-p 1)
      (progn
        (setf (aref (arm-cp15 cpu) +cp15-ifsr+) fsr)
        (setf (arm-exc cpu) +exc-breakpoint+))
      (progn
        (setf (aref (arm-cp15 cpu) +cp15-dfsr+) fsr)
        (setf (arm-exc cpu) +exc-alignment+)))
  (setq *starlet-mmu-faults* (+ *starlet-mmu-faults* 1))
  -1)

(defun starlet-mmu-mva (cpu va)
  "Apply ARM926EJ-S CP15 c13,c0,0 FCSE PID to VA -> MVA (UNVERIFIED live).
Addresses below 32 MiB (bits [31:25] == 0) are prefixed with FCSE.PID[31:25];
addresses >= 32 MiB pass through unchanged."
  (declare (type arm cpu) (type u32 va))
  (let ((pid (logand (aref (arm-cp15 cpu) +cp15-fcse+) #xFE000000)))
    (declare (type u32 pid))
    (if (= (logand va #xFE000000) 0)
        (logior pid va)
        va)))

(defun starlet-align-check (cpu addr align)
  "Enforce ARM926EJ-S CP15 SCTLR.A (bit 1) data alignment check before MMU translation.
Returns 1 if aligned or SCTLR.A=0; else records DFSR=01h, FAR=MVA(addr), raises Data Abort
(+exc-alignment+), increments *STARLET-MMU-FAULTS*, and returns 0 (UNVERIFIED live)."
  (declare (type arm cpu) (type u32 addr align))
  (let ((sctlr (aref (arm-cp15 cpu) +cp15-control+)))
    (declare (type u32 sctlr))
    (if (and (/= (logand sctlr 2) 0)
             (/= (logand addr (- align 1)) 0))
        (let ((va (if (/= (logand sctlr 1) 0)
                      (starlet-mmu-mva cpu addr)
                      addr)))
          (declare (type u32 va))
          (starlet-mmu-fault cpu va #x01 0)
          0)
        1)))

(defun starlet-mmu-translate-access (cpu sram va fetch-p write-p)
  "Translate Starlet virtual address VA using ARM926EJ-S 2-level MMU with FCSE PID and client-domain AP/S/R checks.
Returns translated 32-bit PA as s64 (>= 0), or -1 on translation/domain/permission fault."
  (declare (type arm cpu)
           (type (simple-array u8 (#x18000)) sram)
           (type u32 va)
           (type u8 fetch-p write-p))
  (let ((sctlr (aref (arm-cp15 cpu) +cp15-control+)))
    (declare (type u32 sctlr))
    (if (= (logand sctlr 1) 0)
        va
        (let* ((mva (starlet-mmu-mva cpu va))
               (vpn (ash mva -12))
               (idx (logand vpn +starlet-tlb-mask+))
               (acc-bit (starlet-mmu-access-bit cpu write-p)))
          (declare (type u32 mva vpn idx acc-bit))
          (if (and (= (aref *starlet-tlb-valid* idx) 1)
                   (= (aref *starlet-tlb-vpage* idx) vpn))
              (let ((flags (aref *starlet-tlb-flags* idx)))
                (declare (type u8 flags))
                (if (/= (logand flags acc-bit) 0)
                    (logior (ash (aref *starlet-tlb-ppage* idx) 12) (logand mva #xFFF))
                    (starlet-mmu-fault cpu mva
                                       (logior (ash (aref *starlet-tlb-dom* idx) 4)
                                               (if (/= (logand flags 16) 0) #x0F #x0D))
                                       fetch-p)))
              (let* ((ttbr0 (logand (aref (arm-cp15 cpu) +cp15-ttbr0+) #xFFFFC000))
                     (l1-pa (logior ttbr0 (ash (ash mva -20) 2)))
                     (l1 (starlet-mmu-ptw-read32 l1-pa sram))
                     (l1-type (logand l1 3))
                     (domain (logand (ash l1 -5) #xF))
                     (dacr (aref (arm-cp15 cpu) +cp15-dacr+))
                     (dom-acc (logand (ash dacr (- (ash domain 1))) 3)))
                (declare (type u32 ttbr0 l1-pa l1 l1-type domain dacr dom-acc))
                (cond
                  ;; Type 2: 1 MiB Section
                  ((= l1-type 2)
                   (if (or (= dom-acc 0) (= dom-acc 2))
                       (starlet-mmu-fault cpu mva (logior (ash domain 4) #x09) fetch-p)
                       (let* ((pmask (if (= dom-acc 3)
                                         15
                                         (starlet-mmu-perm-mask (logand (ash l1 -10) 3) sctlr)))
                              (pa (logior (logand l1 #xFFF00000) (logand mva #x000FFFFF))))
                         (declare (type u32 pmask pa))
                         (setf (aref *starlet-tlb-valid* idx) 1
                               (aref *starlet-tlb-flags* idx) (logior pmask #x40)
                               (aref *starlet-tlb-dom* idx) domain
                               (aref *starlet-tlb-vpage* idx) vpn
                               (aref *starlet-tlb-ppage* idx) (ash pa -12))
                         (if (/= (logand pmask acc-bit) 0)
                             pa
                             (starlet-mmu-fault cpu mva (logior (ash domain 4) #x0D) fetch-p)))))
                  ;; Type 1: Coarse L2 (256 x 4B, MVA[19:12]) or Type 3: Fine L2 (1024 x 4B, MVA[19:10])
                  ((or (= l1-type 1) (= l1-type 3))
                   (let* ((fine-p (= l1-type 3))
                          (l2-pa (if fine-p
                                     (logior (logand l1 #xFFFFF000)
                                             (ash (logand (ash mva -10) #x3FF) 2))
                                     (logior (logand l1 #xFFFFFC00)
                                             (ash (logand (ash mva -12) #xFF) 2))))
                          (l2 (starlet-mmu-ptw-read32 l2-pa sram))
                          (l2-type (logand l2 3)))
                     (declare (type u32 l2-pa l2 l2-type))
                     (cond
                       ((= l2-type 0)
                        (starlet-mmu-fault cpu mva (logior (ash domain 4) #x07) fetch-p))
                       ((or (= dom-acc 0) (= dom-acc 2))
                        (starlet-mmu-fault cpu mva (logior (ash domain 4) #x0B) fetch-p))
                       ((= l2-type 1)
                        ;; 64 KiB Large page (4 x 16 KiB subpages)
                        (let* ((sub (logand (ash mva -14) 3))
                               (ap (logand (ash l2 (- (+ 4 (ash sub 1)))) 3))
                               (pmask (if (= dom-acc 3) 15 (starlet-mmu-perm-mask ap sctlr)))
                               (pa (logior (logand l2 #xFFFF0000) (logand mva #x0000FFFF))))
                          (declare (type u32 sub ap pmask pa))
                          (when (or (= dom-acc 3) (= (starlet-mmu-uniform-ap-p l2) 1))
                            (setf (aref *starlet-tlb-valid* idx) 1
                                  (aref *starlet-tlb-flags* idx) (logior pmask #x30)
                                  (aref *starlet-tlb-dom* idx) domain
                                  (aref *starlet-tlb-vpage* idx) vpn
                                  (aref *starlet-tlb-ppage* idx) (ash pa -12)))
                          (if (/= (logand pmask acc-bit) 0)
                              pa
                              (starlet-mmu-fault cpu mva (logior (ash domain 4) #x0F) fetch-p))))
                       ((and fine-p (= l2-type 3))
                        ;; Fine L2 Type 3: 1 KiB Tiny page (single AP in bits [5:4]; never cached in 4 KiB TLB; UNVERIFIED live)
                        (let* ((ap (logand (ash l2 -4) 3))
                               (pmask (if (= dom-acc 3) 15 (starlet-mmu-perm-mask ap sctlr)))
                               (pa (logior (logand l2 #xFFFFFC00) (logand mva #x000003FF))))
                          (declare (type u32 ap pmask pa))
                          (if (/= (logand pmask acc-bit) 0)
                              pa
                              (starlet-mmu-fault cpu mva (logior (ash domain 4) #x0F) fetch-p))))
                       (t
                        ;; Type 2 (4 KiB Small page, 4 x 1 KiB subpages) or Coarse Type 3 (Extended Small page)
                        (let* ((ext-p (= l2-type 3))
                               (sub (if ext-p 0 (logand (ash mva -10) 3)))
                               (ap (logand (ash l2 (- (+ 4 (ash sub 1)))) 3))
                               (pmask (if (= dom-acc 3) 15 (starlet-mmu-perm-mask ap sctlr)))
                               (pa (logior (logand l2 #xFFFFF000) (logand mva #x00000FFF))))
                          (declare (type u32 sub ap pmask pa))
                          (when (or (= dom-acc 3) ext-p (= (starlet-mmu-uniform-ap-p l2) 1))
                            (setf (aref *starlet-tlb-valid* idx) 1
                                  (aref *starlet-tlb-flags* idx) (logior pmask 16)
                                  (aref *starlet-tlb-dom* idx) domain
                                  (aref *starlet-tlb-vpage* idx) vpn
                                  (aref *starlet-tlb-ppage* idx) (ash pa -12)))
                          (if (/= (logand pmask acc-bit) 0)
                              pa
                              (starlet-mmu-fault cpu mva (logior (ash domain 4) #x0F) fetch-p)))))))
                  ;; Type 0: Section Translation Fault
                  (t
                   (starlet-mmu-fault cpu mva #x05 fetch-p)))))))))

(defun starlet-mmu-translate (cpu sram va fetch-p)
  "Translate Starlet virtual address VA for read/fetch access (wrapper for STARLET-MMU-TRANSLATE-ACCESS)."
  (declare (type arm cpu)
           (type (simple-array u8 (#x18000)) sram)
           (type u32 va)
           (type u8 fetch-p))
  (starlet-mmu-translate-access cpu sram va fetch-p 0))
