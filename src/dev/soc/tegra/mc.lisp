;;;; mc.lisp - Tegra's memory controller (MC) and external memory controller (EMC) with its DRAM's mode registers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MC: the arbiter between the SoC's clients and DRAM. [HEKATE] bdk/mem/mc.c
;;;; and mc_t210.h (the T210 TRM "MC", not read here: *unverified* beyond
;;;; that use): its registers are configuration a driver writes and reads
;;;; back (the carveouts, the video protect region, the arbitration), with
;;;; these that do something:
;;;;
;;;;   10h SMMU_CONFIG: 1 turns on the SMMU's translation (TMC-TRANSLATE)
;;;;   1Ch SMMU_PTB_ASID, 20h SMMU_PTB_DATA: an ASID (6:0) chosen, then its
;;;;       page directory's entry read or written
;;;;   30h SMMU_TLB_FLUSH, 34h SMMU_PTC_FLUSH_0, 9B8h SMMU_PTC_FLUSH_1: a
;;;;       write of any value drops every translation kept (*TMC-TLB-TAG*),
;;;;       whatever ASID or address it names
;;;;   the clients' ASID registers (SDMMC1A at A94h, SDMMC2A A98h, SDMMC3A
;;;;       A9Ch, SDMMC4A AA0h, ...): bit 31 translates the client; byte T
;;;;       is the ASID of the device addresses T x 4 GiB on (only byte 0 for
;;;;       a client with 32-bit addresses). The GPU's two: GPU_ASID (AA8h),
;;;;       whose enable is hard-wired off, and GPUB_ASID (AACh), hard-wired on
;;;;       ([T210TRM] 18.11.1.135, 18.11.1.136): bit 31 reads so, whatever
;;;;       is written; the GM20B's accesses are GPUB's (gm20b.lisp)
;;;;   50h EMEM_CFG: the DRAM's size in MiB, which the machine reads to place
;;;;       its memory (MC-DRAM-MIB)
;;;;   65Ch IRAM_BOM, 660h IRAM_TOM: the window of IRAM the AHB clients
;;;;       reach (kept; every client of this model reaches all memory)
;;;;   200h CLIENT_HOTRESET_CTRL, 970h _CTRL_1: a client's FLUSH_ENABLE (kept);
;;;;   204h CLIENT_HOTRESET_STATUS, 974h _STATUS_1, read only: each
;;;;       client's bit is FLUSH_DONE (1) when its flush is done, and when
;;;;       no flush was requested ([T210TRM] 18.11.1.56, 18.11.1.57,
;;;;       18.11.1.115; the power-gating procedure, 12.2.7: software sets
;;;;       FLUSH_ENABLE and polls STATUS for 1). This MC has no pipe (each
;;;;       access is done at once), so a flush is done at once: the status
;;;;       reads FLUSH_DONE in every client's bit (the bits that the TRM
;;;;       names; the others 0)
;;;;
;;;; EMC: the DRAM's controller, [HEKATE] bdk/mem/sdram.c and emc_t210.h:
;;;; the timing and pad registers a DRAM bring-up writes are kept; these do
;;;; something:
;;;;
;;;;   28h TIMING_CONTROL: 1 latches the shadowed timings: done at once
;;;;   ECh MRR: a write (rank 31:30, mode register 23:16) reads the DRAM's
;;;;       mode register into its data (15:0) and sets MRR_DIVLD; a read
;;;;       clears it
;;;;   2B4h EMC_STATUS: MRR_DIVLD (20)
;;;;
;;;; The DRAM's mode registers (JESD209-4 LPDDR4, *unverified*): MR5 its
;;;; manufacturer (the model: 01h, Samsung), MR6 and MR7 revisions (0), MR8
;;;; its type, density and width (the model: 10h, 8 Gb per channel, x16).
;;;; Each of EMC0 and EMC1 (the two channels) is an instance of its own.

(in-package :dev.soc.tegra)

(defstruct (tegra-mc (:include dev) (:conc-name tmc-))
  (ptb (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (128)))   ; each ASID's page directory entry
  (tlb-flushes 0 :type (unsigned-byte 32))
  (ptc-flushes 0 :type (unsigned-byte 32)))

(defun tmc-update-irq (m)
  (declare (type tegra-mc m))
  (setf (dev-irq m) (if (/= (logand (dev-reg m #x00) (dev-reg m #x04)) 0) 1 0))
  nil)

;; The SMMU's TLB: 256 pages of 4 KiB (a 4 MiB page's too), direct mapped, for all clients. A driver that changes an
;; entry flushes ([AMS] kern_k_device_page_table.cpp, *unverified: from memory*), and until then the old translation is
;; used: a change in memory is not looked for. The tag has the ASID's directory entry, its number and the page, so
;; SMMU_PTB_DATA and the clients' ASID registers need no flush. A fault is never kept. The size is the model's; the PTC
;; is not described apart from the TLB, and its flushes drop the TLB too. One TLB for the one MC of a machine: TMC-RESET
;; empties it, and a load of a save state, which does not hold it (SOC-STATE-FORGET, sys/nx/soc/state.lisp)
(declaim (type (simple-array (unsigned-byte 64) (256)) *tmc-tlb-tag* *tmc-tlb-pa*)
         (type (simple-array (unsigned-byte 32) (256)) *tmc-tlb-perm* *tmc-tlb-of*)
         (type u32 *tmc-tlb-gen*))
(defparameter *tmc-tlb-tag* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *tmc-tlb-pa* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *tmc-tlb-perm* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
  "bits 31 and 30, those that the directory's and the table's entries both have")
(defparameter *tmc-tlb-of* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
  "the *TMC-TLB-GEN* of the walk; an entry of another is empty")
(defparameter *tmc-tlb-gen* 1)
(define-run-variables *tmc-tlb-tag* *tmc-tlb-pa* *tmc-tlb-perm* *tmc-tlb-of* *tmc-tlb-gen*)

(defun tmc-tlb-drop ()
  "no translation is kept any more"
  (setq *tmc-tlb-gen* (wrap 32 (+ *tmc-tlb-gen* 1)))
  (when (= *tmc-tlb-gen* 0)
    (dotimes (i 256) (setf (aref *tmc-tlb-of* i) 0))
    (setq *tmc-tlb-gen* 1))
  nil)

(defun tmc-reset (m)
  (declare (type tegra-mc m))
  (dev-reset m)
  (tmc-tlb-drop)
  (dotimes (i 128) (setf (aref (tmc-ptb m) i) 0))
  (setf (tmc-tlb-flushes m) 0 (tmc-ptc-flushes m) 0 (dev-irq m) 0)
  nil)

(defun tmc-update-tlb (m)
  (declare (type tegra-mc m))
  (tmc-tlb-drop)
  (setf (tmc-tlb-flushes m) (wrap 32 (+ (tmc-tlb-flushes m) 1))))

(defun tmc-update-ptc (m)
  (declare (type tegra-mc m))
  (tmc-tlb-drop)
  (setf (tmc-ptc-flushes m) (wrap 32 (+ (tmc-ptc-flushes m) 1))))

;; The carve-outs' locks: a REG_CTRL whose bit 0 set disables the writes to its registers ([HEKATE] bdk/mem/mc_t210.h and
;; [AMS] tegra_mc.hpp: the offsets and WRITE_ACCESS; that a set one stays set until the reset is *unverified*).
;; EMEM_CFG_ACCESS_CTRL (664h) is no lock of these; what it stops is not described
(defun tmc-locked-store (m ctrl off v mask)
  "the write of a carve-out's register at OFF, nothing while bit 0 of its REG_CTRL at CTRL is set"
  (declare (type tegra-mc m) (type u32 ctrl off v mask))
  (unless (logbitp 0 (dev-reg m ctrl))
    (dev-store m off v mask)))

(defdevice tmc :size #x4000 :order :le :lanes t :aligned t :state (tegra-mc m :declared t) :with ((ns u32))
  :rest (dev-read m off) :rest-write ((dev-store m off v mask)))

(defdevreg tmc intstatus      #x000 :place (dev-reg m #x000) :fields ((pending 0 32 :w1c)) :write ((tmc-update-irq m)))
(defdevreg tmc intmask        #x004 :place (dev-reg m #x004) :write ((tmc-update-irq m)))
(defdevreg tmc err-status     #x008 :access :ro :place (dev-reg m #x008))
(defdevreg tmc err-adr        #x00C :access :ro :place (dev-reg m #x00C))
(defdevreg tmc smmu-ptb-data  #x020 :place (aref (tmc-ptb m) (ldb (byte 7 0) (dev-reg m #x01C))))
(defdevreg tmc smmu-tlb-flush #x030 :place (dev-reg m #x030) :write ((tmc-update-tlb m)))
(defdevreg tmc smmu-ptc-flush-0 #x034 :place (dev-reg m #x034) :write ((tmc-update-ptc m)))
(defdevreg tmc smmu-ptc-flush-1 #x9B8 :place (dev-reg m #x9B8) :write ((tmc-update-ptc m)))
(defun tmc-sec-write (m ns off v mask)
  "TZDRAM configuration write: secure world only; a denied non-secure write is said once"
  (declare (type tegra-mc m) (type u32 ns off v mask))
  (if (= ns 0)
      (dev-store m off v mask)
      (when (and (>= *fmt-verbose* 1) (not (logbitp 0 (dev-refused m))))
        (setf (dev-refused m) (logior (dev-refused m) 1))
        (say 1 "tegra mc: non-secure write to " (hex off 3) "h denied")))
  nil)

;; TZDRAM: its base (SECURITY_CFG0, bits 31-20), size (CFG1) and base above 4 GiB (CFG3), the secure world's to write
(defdevreg tmc security-cfg0  #x070 :access :wo :keep 0 :write ((tmc-sec-write m ns off v mask)))
(defdevreg tmc security-cfg1  #x074 :access :wo :keep 0 :write ((tmc-sec-write m ns off v mask)))
(defdevreg tmc security-cfg3  #x9BC :access :wo :keep 0 :write ((tmc-sec-write m ns off v mask)))
;; CLIENT_HOTRESET_STATUS: bits 31-29, 22, 20-17, 15, 14, 11, 9-6, 3-0 ([T210TRM] 18.11.1.57)
(defdevreg tmc client-hotreset-status   #x204 :place (dev-reg m #x204) :read #xE05ECBCF)
;; CLIENT_HOTRESET_STATUS_1: bits 13-11, 8-5, 2-0 ([T210TRM] 18.11.1.115)
(defdevreg tmc client-hotreset-status-1 #x974 :place (dev-reg m #x974) :read #x39E7)
(defdevreg tmc gpu-asid       #xAA8 :place (dev-reg m #xAA8) :read (logand (dev-reg m #xAA8) #x7FFFFFFF))
(defdevreg tmc gpub-asid      #xAAC :place (dev-reg m #xAAC) :read (logior (dev-reg m #xAAC) #x80000000))
;; the carve-outs, each group behind its REG_CTRL
(defdevreg tmc video-protect-bom      #x648 :access :wo :keep 0 :write ((tmc-locked-store m #x650 off v mask)))
(defdevreg tmc video-protect-size-mb  #x64C :access :wo :keep 0 :write ((tmc-locked-store m #x650 off v mask)))
(defdevreg tmc video-protect-bom-adr-hi #x978 :access :wo :keep 0 :write ((tmc-locked-store m #x650 off v mask)))
(defdevreg tmc video-protect-reg-ctrl #x650 :access :wo :keep 0 :write ((tmc-locked-store m #x650 off v mask)))
(defdevreg tmc iram-bom               #x65C :access :wo :keep 0 :write ((tmc-locked-store m #x964 off v mask)))
(defdevreg tmc iram-tom               #x660 :access :wo :keep 0 :write ((tmc-locked-store m #x964 off v mask)))
(defdevreg tmc iram-reg-ctrl          #x964 :access :wo :keep 0 :write ((tmc-locked-store m #x964 off v mask)))
(defdevreg tmc sec-carveout-bom       #x670 :access :wo :keep 0 :write ((tmc-locked-store m #x678 off v mask)))
(defdevreg tmc sec-carveout-size-mb   #x674 :access :wo :keep 0 :write ((tmc-locked-store m #x678 off v mask)))
(defdevreg tmc sec-carveout-adr-hi    #x9D4 :access :wo :keep 0 :write ((tmc-locked-store m #x678 off v mask)))
(defdevreg tmc sec-carveout-reg-ctrl  #x678 :access :wo :keep 0 :write ((tmc-locked-store m #x678 off v mask)))
(defdevreg tmc mts-carveout-bom       #x9A0 :access :wo :keep 0 :write ((tmc-locked-store m #x9AC off v mask)))
(defdevreg tmc mts-carveout-size-mb   #x9A4 :access :wo :keep 0 :write ((tmc-locked-store m #x9AC off v mask)))
(defdevreg tmc mts-carveout-adr-hi    #x9A8 :access :wo :keep 0 :write ((tmc-locked-store m #x9AC off v mask)))
(defdevreg tmc mts-carveout-reg-ctrl  #x9AC :access :wo :keep 0 :write ((tmc-locked-store m #x9AC off v mask)))
(define-device-access tmc :read tmc-register-read :write tmc-register-write :reset tmc-registers-reset)

(defun tmc-read (m off)
  (declare (type tegra-mc m) (type u32 off))
  (tmc-register-read m 0 off))

(defun tmc-write-ns (m off v mask ns)
  (declare (type tegra-mc m) (type u32 off v mask ns))
  (tmc-register-write m ns off v mask)
  nil)

(defun tmc-write (m off v mask)
  (declare (type tegra-mc m) (type u32 off v mask))
  (tmc-write-ns m off v mask 0))

(defun tmc-dram-region-hit-p (pa base hi size-mb)
  "true if PA is in the SIZE-MB MiB from BASE (bits 31-20), HI the base's bits 33-32"
  (declare (type u64 pa) (type u32 base hi size-mb))
  (let ((mb (ldb (byte 13 0) size-mb)))
    (and (> mb 0)
         (let ((start (logior (ash (ldb (byte 2 0) hi) 32) (logand base #xFFF00000))))
           (and (>= pa start)
                (< (- pa start) (ash mb 20)))))))

(defun tmc-dram-denied-p (m pa ns)
  "true if non-secure access (NS /= 0) to physical DRAM address PA falls in TZDRAM or a locked carveout (UNVERIFIED)"
  (declare (type tegra-mc m) (type u64 pa) (type u32 ns))
  (and (/= ns 0)
       (or (tmc-dram-region-hit-p pa (dev-reg m #x070) (dev-reg m #x9BC) (dev-reg m #x074))
           (and (logbitp 0 (dev-reg m #x678))
                (tmc-dram-region-hit-p pa (dev-reg m #x670) (dev-reg m #x9D4) (dev-reg m #x674)))
           (and (logbitp 0 (dev-reg m #x9AC))
                (tmc-dram-region-hit-p pa (dev-reg m #x9A0) (dev-reg m #x9A8) (dev-reg m #x9A4))))))

;;; ---- the SMMU ([AMS] libmesosphere kern_k_device_page_table.cpp, the way
;;; Horizon's kernel builds its tables; the T210 TRM "SMMU" not read:
;;; *unverified* beyond that use) -----------------------------------------
;;; A device address has 34 bits. An entry is a word: bit 31 readable, 30
;;; writable, 29 non-secure, 28 a table, 21:0 a physical page number (34-bit
;;; physical addresses); valid when readable or writable. The ASID's entry
;;; (SMMU_PTB_DATA) gives its page directory: 1024 entries by device address
;;; bits 31:22, each a 4 MiB page, or a table of 1024 entries by bits 21:12,
;;; each a 4 KiB page.

(defconstant +tmc-dir-compat+ 0)
(defconstant +tmc-dir-read+   1)
(defconstant +tmc-dir-write+  2)
(defconstant +tmc-fault+      #xFFFFFFFFFFFFFFFF)

(defmacro tmc-entry-valid (e) `(/= (ldb (byte 2 30) ,e) 0))
(defmacro tmc-entry-base (e) `(ash (ldb (byte 22 0) ,e) 12))

(defun tmc-client-id (client-reg write-p)
  "Tegra210 MC client ID from tegra210-mc.h for ASID register offset CLIENT-REG and direction WRITE-P"
  (declare (type u32 client-reg))
  (cond ((= client-reg #x240) 1)                  ; display0a
        ((= client-reg #x270) (if write-p 59 29)) ; PPCS read=29 write=59
        ((= client-reg #xA94) (if write-p 100 96)) ; SDMMC1A read=96 write=100
        ;; the media engines ([LINUXFALCON] tegra210.c)
        ((= client-reg #x264) (if write-p #x2B #x1C)) ; NVENC
        ((= client-reg #x284) (if write-p #x6D #x6C)) ; VIC
        ((= client-reg #xAB4) (if write-p #x79 #x78)) ; NVDEC
        ((= client-reg #xAC0) (if write-p #x7F #x7E)) ; NVJPG
        (t (logand client-reg #xFF))))

(defun tmc-perm-ok (e dir)
  "true if SMMU entry E permits transfer direction DIR (0=compat/unchecked, 1=read bit 31, 2=write bit 30)"
  (declare (type u32 e dir))
  (cond ((= dir +tmc-dir-write+) (logbitp 30 e))
        ((= dir +tmc-dir-read+)  (logbitp 31 e))
        (t t)))

(defun tmc-record-fault (m client va &optional (dir +tmc-dir-compat+) (entry 0))
  "latch MC_ERR_ADR / MC_ERR_STATUS / MC_INTSTATUS bit 10 (invalid SMMU page) per Linux drivers/memory/tegra
   and tegra210-mc.h: ERR_STATUS bits 30:28=6 (SMMU fault), bit 27=entry R (bit 31), bit 26=entry W (bit 30),
   bit 25=entry NS (bit 29), bits 21:20=VA[33:32], bit 16=write (access direction), bits 7:0=MC client ID"
  (declare (type tegra-mc m) (type u32 client dir entry) (type u64 va))
  (let ((write-p (= dir +tmc-dir-write+)))
    (setf (dev-reg m #x0C) (ldb (byte 32 0) va)
          (dev-reg m #x08) (logior (ash 6 28)
                                   (ash (ldb (byte 3 29) entry) 25)
                                   (ash (ldb (byte 2 32) va) 20)
                                   (if write-p (ash 1 16) 0)
                                   (tmc-client-id client write-p))
          (dev-reg m #x00) (logior (dev-reg m #x00) (ash 1 10))))
  (tmc-update-irq m)
  nil)

(defmacro tmc-tlb-slot (asid va) `(logxor (ldb (byte 8 12) ,va) (ldb (byte 8 0) (ash ,asid 3))))
(defmacro tmc-tlb-tag (ptb asid va)
  `(logior (ash (the u64 ,ptb) 32) (ash (the u64 ,asid) 22) (ldb (byte 22 12) ,va)))

(defun tmc-tlb-keep (asid ptb va pa perm)
  "keep that ASID's VA, by its directory entry PTB, is at PA, with bits 31 and 30 of PERM -> PA"
  (declare (type u32 asid ptb perm) (type u64 va pa))
  (let ((i (tmc-tlb-slot asid va)))
    (declare (type u32 i))
    (setf (aref *tmc-tlb-tag* i) (tmc-tlb-tag ptb asid va)
          (aref *tmc-tlb-pa* i) (logand pa #xFFFFFFFFFFFFF000)
          (aref *tmc-tlb-perm* i) perm
          (aref *tmc-tlb-of* i) *tmc-tlb-gen*))
  pa)

(defun tmc-walk-fault (m client asid va dir entry)
  "the fault of a walk that ended at ENTRY, latched and said -> +TMC-FAULT+"
  (declare (type tegra-mc m) (type u32 client asid dir entry) (type u64 va))
  (tmc-record-fault m client va dir (if (tmc-entry-valid entry) entry 0))
  (dev-refuse m 1 "tegra mc: an SMMU fault: client " (hex client 3) " ASID " (hex asid 2)
              " device address " (hex va 9) " (said once)")
  +tmc-fault+)

(defun tmc-walk (m client asid va dir)
  "TMC-TRANSLATE-CHECKED's result from ASID's tables in memory, kept when it is no fault"
  (declare (type tegra-mc m) (type u32 client asid dir) (type u64 va))
  (let* ((ptb (aref (tmc-ptb m) asid))
         (pde (if (tmc-entry-valid ptb)
                  (dev-dma-read32 (+ (tmc-entry-base ptb) (* 4 (ldb (byte 10 22) va))))
                  0)))
    (declare (type u32 ptb pde))
    (cond ((or (not (tmc-entry-valid pde)) (not (tmc-perm-ok pde dir)))
           (tmc-walk-fault m client asid va dir pde))
          ((logbitp 28 pde)
           (let ((pte (dev-dma-read32 (+ (tmc-entry-base pde) (* 4 (ldb (byte 10 12) va))))))
             (declare (type u32 pte))
             (if (and (tmc-entry-valid pte) (tmc-perm-ok pte dir))
                 (tmc-tlb-keep asid ptb va (logior (tmc-entry-base pte) (ldb (byte 12 0) va)) (logand pde pte))
                 (tmc-walk-fault m client asid va dir pte))))
          (t (tmc-tlb-keep asid ptb va (+ (tmc-entry-base pde) (ldb (byte 22 0) va)) pde)))))

(defun tmc-translate-checked (m client va dir)
  "the physical address of client CLIENT's (its ASID register's offset) device address VA; VA itself when the
   SMMU is off or does not translate the client. DIR is 0 (+tmc-dir-compat+: no R/W check),
   1 (+tmc-dir-read+: check PDE/PTE bit 31 R), or 2 (+tmc-dir-write+: check PDE/PTE bit 30 W).
   Returns +tmc-fault+ on any SMMU fault. A page kept without DIR's permission is walked again."
  (declare (type tegra-mc m) (type u32 client dir) (type u64 va))
  (let ((reg (dev-reg m client)))
    (if (or (not (logbitp 0 (dev-reg m #x10))) (= client #xAA8) (and (not (logbitp 31 reg)) (/= client #xAAC)))
        va
        (let* ((asid (ldb (byte 7 (* 8 (ldb (byte 2 32) va))) reg))
               (i (tmc-tlb-slot asid va)))
          (declare (type u32 asid i))
          (if (and (= (aref *tmc-tlb-of* i) *tmc-tlb-gen*)
                   (= (aref *tmc-tlb-tag* i) (tmc-tlb-tag (aref (tmc-ptb m) asid) asid va))
                   (tmc-perm-ok (aref *tmc-tlb-perm* i) dir))
              (logior (aref *tmc-tlb-pa* i) (ldb (byte 12 0) va))
              (tmc-walk m client asid va dir))))))

(defun tmc-entry-address (m client va level)
  "the physical address of the entry that TMC-WALK reads for VA at LEVEL (1 the directory's, 2 the table's), 0 where
   it reads none: whose store changes the translation, once a flush drops the one kept"
  (declare (type tegra-mc m) (type u32 client level) (type u64 va))
  (let ((reg (dev-reg m client)))
    (if (or (not (logbitp 0 (dev-reg m #x10))) (= client #xAA8) (and (not (logbitp 31 reg)) (/= client #xAAC)))
        0
        (let ((ptb (aref (tmc-ptb m) (ldb (byte 7 (* 8 (ldb (byte 2 32) va))) reg))))
          (if (not (tmc-entry-valid ptb))
              0
              (let ((e1 (+ (tmc-entry-base ptb) (* 4 (ldb (byte 10 22) va)))))
                (declare (type u64 e1))
                (if (= level 1)
                    e1
                    (let ((pde (dev-dma-read32 e1)))
                      (if (and (tmc-entry-valid pde) (logbitp 28 pde))
                          (+ (tmc-entry-base pde) (* 4 (ldb (byte 10 12) va)))
                          0)))))))))

(defun tmc-translate (m client va)
  "the physical address of client CLIENT's (its ASID register's offset) device address VA; VA itself when the
   SMMU is off or does not translate the client; on a fault (said once) VA"
  (declare (type tegra-mc m) (type u32 client) (type u64 va))
  (let ((pa (tmc-translate-checked m client va +tmc-dir-compat+)))
    (if (= pa +tmc-fault+) va pa)))

;; a translation keeps the page offset (bits 11:0; a 4 MiB page's base is a 4 KiB page's) and depends on the
;; page and the tables: computed once for each page by a loop that stores nothing (the DC's fetches,
;; dc.lisp); the fault it refuses is said once
(define-paged tmc-translate 2 12)

(defun tmc-dram-mib (m)
  "the DRAM's size in MiB, as EMEM_CFG says"
  (declare (type tegra-mc m))
  (dev-reg m #x50))

(defstruct (tegra-emc (:include dev) (:conc-name temc-)))

(defun temc-update-irq (e)
  "update EMC interrupt line from INTSTATUS (00h) and INTMASK (04h) (alula/tegra_slopemu emc.c, UNVERIFIED)"
  (declare (type tegra-emc e))
  (setf (dev-irq e) (if (/= (logand (dev-reg e #x00) (dev-reg e #x04)) 0) 1 0))
  nil)

(defun temc-reset (e)
  "reset EMC registers and IRQ line (alula/tegra_slopemu emc.c, UNVERIFIED)"
  (declare (type tegra-emc e))
  (dev-reset e)
  (setf (dev-irq e) 0)
  nil)

(defun temc-mode-register (n)
  "the DRAM's mode register N, as MRR reads it (MR6=05h per alula/tegra_slopemu Erista Samsung HB-MGCH, UNVERIFIED)"
  (declare (type u32 n))
  (cond ((= n 5) #x01)
        ((= n 6) #x05)
        ((= n 8) #x10)
        (t 0)))

(defun temc-take-mrr (e)
  "a read of MRR gives its data and clears EMC_STATUS's MRR_DIVLD"
  (declare (type tegra-emc e))
  (let ((v (dev-reg e #xEC)))
    (dev-clear-bits e #x2B4 (ash 1 20))
    v))

(defun temc-do-mrr (e w)
  "a write W of MRR: the mode register it names read into its data, MRR_DIVLD set"
  (declare (type tegra-emc e) (type u32 w))
  (setf (dev-reg e #xEC) (logior (logand w #xFFFF0000) (temc-mode-register (ldb (byte 8 16) w))))
  (dev-set-bits e #x2B4 (ash 1 20)))

;; The DRAM interface is settled at once: INTSTATUS (00h) CLKCHANGE_COMPLETE (4); EMC_STATUS (2B4h) no timing update
;; stalled (23), no power-down (5:4), no self-refresh (9:8), the request FIFO empty (0); DIG_DLL_STATUS (2C4h) the DLL
;; locked (15) and its lock done (17) ([HEKATE] modules/hekate_libsys_minerva waits on these)
(defdevice temc :size #x4000 :order :le :lanes t :aligned t :state (tegra-emc e :declared t)
  :rest (dev-read e off) :rest-write ((dev-store e off v mask)))

(defdevreg temc intstatus       #x000 :place (dev-reg e #x000) :read (logior (dev-reg e #x000) #x10)
  :fields ((pending 0 32 :w1c)) :write ((temc-update-irq e)))
(defdevreg temc intmask         #x004 :place (dev-reg e #x004) :write ((temc-update-irq e)))
(defdevreg temc timing-control  #x028 :place (dev-reg e #x028) :read 0)
(defdevreg temc mrr             #x0EC :place (dev-reg e #x0EC) :read-acts t :read (temc-take-mrr e) :write ((temc-do-mrr e v)))
(defdevreg temc emc-status      #x2B4 :access :ro :place (dev-reg e #x2B4)
  :read (logior (logand (dev-reg e #x2B4) (lognot (logior (ash 1 23) #x330))) 1))
(defdevreg temc dig-dll-status  #x2C4 :place (dev-reg e #x2C4) :read (logior (dev-reg e #x2C4) #x28000))
(define-device-access temc :read temc-read :write temc-write :reset temc-registers-reset)
