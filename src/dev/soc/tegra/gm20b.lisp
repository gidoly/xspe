;;;; gm20b.lisp - Tegra X1's GPU, the GM20B: its register window (BAR0): its identity and its GPC PLL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GPU's MMIO is 5700_0000h-5FFF_FFFFh ([T210TRM] 2.1, the GART
;;;; region and its note 1); Horizon's nvservices maps two 16 MiB windows of
;;;; it, 5700_0000h (the registers, BAR0) and 5800_0000h (BAR1), seen as
;;;; its QueryIoMapping SVCs. The TRM does not describe the GPU's registers.
;;;; Every register of BAR0 holds what is written to it (kept in the wide
;;;; space at its physical address, as a block of the SoC that is not
;;;; described, sys/nx/soc), except these, by byte offset in BAR0:
;;;;
;;;;   0h       NV_PMC_BOOT_0, read only: 12B000A1h, the GM20B's identity
;;;;            as a Switch's reports itself to Linux's nouveau ([NXDMESG]:
;;;;            "57000000.gpu: NVIDIA GM20B (12b000a1)"). Horizon's
;;;;            nvservices reads it first, and with 0 there finds no GPU.
;;;;   13_7000h GPCPLL_CFG: LOCK (17) reads 1 while ENABLE (0) is set, IDDQ
;;;;            (1) clear and lock detection on (LOCK_DET_OFF, 4, clear)
;;;;   13_7014h GPCPLL_DVFS1: DFS_CAL_DONE (31) reads as EN_DFS_CAL (30)
;;;;   13_28A0h GPC_BCAST_NDIV_SLOWDOWN_DEBUG: PLL_DYNRAMP_DONE_SYNCED (24)
;;;;            reads as GPCPLL_NDIV_SLOWDOWN's (13_701Ch) EN_DYNRAMP (31)
;;;;   7_0000h  FB_FLUSH, 7_0004h L2_SYSTEM_INVALIDATE, 7_000Ch
;;;;            L2_CLEAN_COMPTAGS, 7_0010h L2_FLUSH_DIRTY: PENDING (0) and
;;;;            OUTSTANDING (1) read 0, the flush done at once (no cache
;;;;            or memory interface is modelled to flush)
;;;;   10_0CD0h MMU_VPR_INFO: FETCH (2) reads 0, the fetch done at once
;;;;            (the fields it fetches read as written)
;;;;   10_0C80h MMU_CTRL: PRI_FIFO_EMPTY (15) reads 1 and PRI_FIFO_SPACE
;;;;            (23:16) 8, the MMU's request FIFO always empty; 8 is a
;;;;            model's value *(unverified: the FIFO's depth is not known;
;;;;            a driver waits only for a non-zero space)*
;;;;
;;;; The flush and VPR registers and fields are [NVGPU]'s
;;;; hw/gm20b/hw_flush_gm20b.h and hw_fb_gm20b.h.
;;;;
;;;; PTOP, the GPU's topology, read only (writes dropped). Its values were
;;;; not read from a GM20B: they are built from the drivers *(unverified,
;;;; the maintainer's choice until a dump of a real GM20B is had)*:
;;;;
;;;;   2_2430h NUM_GPCS 1, 2_2434h TPC_PER_GPC 2 (256 CUDA cores, [T210TRM]
;;;;           1, as two Maxwell SMs of 128), 2_2438h NUM_FBPS 1, 2_2450h
;;;;           LTC_PER_FBP 1, 2_2454h NUM_LTCS 1, 2_245Ch SLICES_PER_LTC 2
;;;;           *(the FB and L2 counts unverified)*
;;;;   2_2700h DEVICE_INFO, 64 words: two engines, as [NOUVEAU]'s GM20B
;;;;           (nv12b_chipset) has them, GR and CE2, each an ENUM word
;;;;           chained to an ENGINE_TYPE word (the format of [NOUVEAU]
;;;;           top/gk104.c gk104_top_parse and [NVGPU] hw_top_gm20b.h), the
;;;;           rest NOT_VALID:
;;;;           GR:  engine 0, runlist 0, intr 12, reset 12; type 0
;;;;           CE2: engine 1, runlist 0, reset 21, no intr given; type 3
;;;;           One runlist ([NVGPU] hw_fifo_gm20b.h, ENG_RUNLIST's size 1);
;;;;           the reset bits are MC_ENABLE's PGRAPH (12) and CE2 (21)
;;;;           ([NVGPU] hw_mc_gm20b.h); GR's intr is PGRAPH's pending bit
;;;;           (12) of the GK20A and the GF100 ([NVGPU] hw_mc_gk20a.h,
;;;;           [NOUVEAU] mc/gf100.c) *(unverified on the GM20B)*; the engine
;;;;           numbers *(unverified)*. No DATA word: [NVGPU]
;;;;           (gk20a_fifo_init_engine_info) then takes fault id 0 for GR
;;;;           and 1Bh for CE2 (the copy engine on GR's runlist), and pri
;;;;           base 0. CE2's intr left out rather than guessed (nvgpu keeps
;;;;           the previous engine's)
;;;;   2390h   PBDMA_MAP(0): 1, the one PBDMA ([NVGPU] PBDMA_MAP's size 1)
;;;;
;;;; The PRI ring master ([NVGPU] hw_pri_ringmaster_gm20b.h), its stations
;;;; counted as PTOP has them *(unverified, as PTOP's)*:
;;;;
;;;;   12_004Ch COMMAND: the command (5:0) done at once (reads NO_CMD)
;;;;   12_0050h START_RESULTS: CONNECTIVITY (0) PASS
;;;;   12_006Ch ENUM_LTC 1, 12_0074h ENUM_FBP 1, 12_0078h ENUM_GPC 1 (4:0)
;;;;           serves runlist 0
;;;;
;;;; The GPC PLL's registers and bits are as [NOUVEAU] drives them
;;;; (nvkm/subdev/clk/gk20a.h, gk20a.c gk20a_pllg_enable, gm20b.c
;;;; gm20b_clk_init_dvfs and gm20b_pllg_slide), which wait up to 300 us for
;;;; the lock, 10 us for the calibration ("spec < 2us") and 500 us for the
;;;; ramp: here each is done at once, a model's choice. The VCO, its
;;;; coefficients and the calibration's ADC reading (GPCPLL_CFG3's
;;;; DFS_TESTOUT) are not described: they read as written. Pcv (the
;;;; process that serves clkrst) drives this PLL to set the GPU's clock.
;;;;
;;;; BAR1 (5800_0000h, 16 MiB): an access at offset O goes to the GPU's
;;;; virtual address O of the address space that BUS_BAR1_BLOCK (1704h)
;;;; names: MODE (31) virtual, TARGET (29:28), PTR (27:0) the instance
;;;; block's address >> 12 ([NVGPU] hw_bus_gm20b.h). The instance block's
;;;; word 128 holds the page directory's target (1:0), the big page size
;;;; (11: 0 128 KiB, 1 64 KiB) and its address 31:12, word 129 its bits
;;;; 39:32 ([NVGPU] hw_ram_gm20b.h). The walk is the GM20B GMMU's two
;;;; levels (src/dev/gpu/nvgpu/mmu.lisp, src/dev/gpu/nvgpu/gen/gmmu.lisp: an 8-byte dual PDE, its
;;;; big table's aperture 1:0 and address 31:4, its small table's 33:32
;;;; and 63:36; an 8-byte PTE, VALID 0, address 31:4, each address >> 12;
;;;; the directory's index va 39:27 with 128 KiB big pages, 39:26 with 64
;;;; KiB, the small table's down to 12, the big one's down to 17 or 16,
;;;; [NOUVEAU-VMM]); the big page's entry is read first. Every address the
;;;; GPU reads or makes is a device address of the SMMU's GPU client
;;;; (GPUB, src/dev/soc/tegra/mc.lisp). An access to an unmapped page reads 0
;;;; and drops a write (said once). The apertures (video or system memory,
;;;; coherent or not) are one memory here, as on the T210, which has no
;;;; video memory. A BAR1 block not virtual (MODE 0) is refused (said
;;;; once) and reads 0.
;;;;
;;;; The PMU Falcon (10_A000h; [NVGPU] hw_falcon_gm20b.h, falcon_gk20a.c,
;;;; acr_gm20b.c): the host loads its code through IMEMC/IMEMD (180h/184h),
;;;; sets BOOTVEC (104h) and writes CPUCTL (100h) STARTCPU (bit 1); for the
;;;; ACR's high-secure code it then waits for CPUCTL HALT_INTR (bit 4) and
;;;; reads MAILBOX0 (40h, 0 when the ACR succeeded) and MAILBOX1 (44h, its
;;;; capabilities). The firmware is not run: it is answered in HLE (the
;;;; maintainer's decision, 2026-12-07): STARTCPU leaves the Falcon halted
;;;; at once (CPUCTL 10h) with MAILBOX0 0 and MAILBOX1 as the host left it.
;;;; What the ACR would do besides (the WPR region, the light-secure Falcons'
;;;; images) is not done.
;;;;
;;;; FECS (40_9000h; [NVGPU] hw_gr_gm20b.h, gr_gk20a.c): its firmware is
;;;; answered in HLE too. Started (CPUCTL 100h or CPUCTL_ALIAS 130h
;;;; STARTCPU), it says InitComplete (1) in its ctxsw MAILBOX(0) (800h);
;;;; MAILBOX_CLEAR(i) (840h + 4i) and MAILBOX_SET(i) (8C0h + 4i) clear and
;;;; set bits of MAILBOX(i). A method (METHOD_PUSH 504h, its number 11:0;
;;;; METHOD_DATA 500h) is answered at once as nvgpu waits for it: the
;;;; discover methods (10h golden, 16h zcull, 25h pm, 30h reglist image
;;;; sizes) put a size in MAILBOX(0) (the sizes are *unverified*, the
;;;; model's choice), bind_pointer (3) sets its bit 4, halt_pipeline (4),
;;;; stop_ctxsw (38h) and start_ctxsw (39h) put pass (1) in MAILBOX(1),
;;;; set_watchdog_timeout (21h) answers nothing, any other puts pass in
;;;; MAILBOX(0). ARB_CTX_CMD (A10h) reads its command (4:0) done (0).
;;;; GPCCS (41_A000h) is started and left: nothing of it is observed.
;;;; Nothing of the context images is written.
;;;;
;;;; Not described: every engine, the memory interface.

(in-package :dev.soc.tegra)

(defconstant +gm20b-bar0+ #x57000000)
(defconstant +gm20b-boot0+ #x12B000A1)

(defmacro tgm20b-word (off) `(dev-dma-read32 (+ +gm20b-bar0+ ,off)))

(defun tgm20b-ptop (off)
  "PTOP's word at byte offset OFF (2_2400h-2_27FFh), and 2390h PBDMA_MAP(0); 0 for one not described"
  (declare (type u32 off))
  (cond ((= off #x22430) 1) ((= off #x22434) 2) ((= off #x22438) 1)
        ((= off #x22450) 1) ((= off #x22454) 1) ((= off #x2245C) 2)
        ;; GR: ENUM (chained) engine 0 runlist 0 intr 12 reset 12; ENGINE_TYPE 0
        ((= off #x22700) (logior #x80000000 (ash 0 26) (ash 0 21) (ash 12 15) (ash 12 9) #x3C 2))
        ((= off #x22704) 3)
        ;; CE2: ENUM (chained) engine 1 runlist 0 reset 21 (no intr); ENGINE_TYPE 3
        ((= off #x22708) (logior #x80000000 (ash 1 26) (ash 0 21) (ash 21 9) #x34 2))
        ((= off #x2270C) (logior (ash 3 2) 3))
        ((= off #x2390) 1)
        (t 0)))

(defun tgm20b-ptop-p (off)
  (declare (type u32 off))
  (or (and (>= off #x22400) (< off #x22800)) (= off #x2390)))

;; the PRI ring's stations (12_006Ch, 12_0074h, 12_0078h): one LTC, one FBP, one GPC, as PTOP's counts
(defconstant +gm20b-ring-ltcs+ 1)
(defconstant +gm20b-ring-fbps+ 1)
(defconstant +gm20b-ring-gpcs+ 1)

(declaim (type u64 *gm20b-timer*))
(defparameter *gm20b-timer* 0)

(defun tgm20b-read (off)
  "the word at byte offset OFF of BAR0 (24 bits, aligned)"
  (declare (type u32 off))
  (let ((v (tgm20b-word off)))
    (cond ((or (= off 0) (= off #xA8)) +gm20b-boot0+)
          ((= off #x110) (logand (tgm20b-word #x100) (tgm20b-word #x140)))
          ((or (= off #x144) (= off #x148)) (tgm20b-word #x140))
          ((= off #x9400)
           (setq *gm20b-timer* (wrap 64 (+ *gm20b-timer* 1000)))
           (ldb (byte 32 0) *gm20b-timer*))
          ((= off #x9410) (ldb (byte 32 32) *gm20b-timer*))
          ((tgm20b-ptop-p off) (tgm20b-ptop off))
          ((= off #x137000)
           (let ((lock (and (logbitp 0 v) (not (logbitp 1 v)) (not (logbitp 4 v)))))
             (logior (logand v (lognot (ash 1 17))) (if lock (ash 1 17) 0))))
          ((= off #x137014)
           (logior (logand v #x7FFFFFFF) (ash (ldb (byte 1 30) v) 31)))
          ((= off #x1328A0)
           (logior (logand v (lognot (ash 1 24))) (ash (ldb (byte 1 31) (tgm20b-word #x13701C)) 24)))
          ((or (= off #x70000) (= off #x70004) (= off #x7000C) (= off #x70010)) (logand v (lognot 3)))
          ((= off #x100CD0) (logand v (lognot 4)))
          ((= off #x100C80) (logior (logand v (lognot #xFF8000)) #x88000))
;; the PRI ring master: a command done at once, the ring connected, the stations PTOP counts
          ((= off #x12004C) (logand v (lognot #x3F)))
          ((= off #x120050) (logior v 1))
          ((= off #x12006C) +gm20b-ring-ltcs+)
          ((= off #x120074) +gm20b-ring-fbps+)
          ((= off #x120078) +gm20b-ring-gpcs+)
          ;; FECS's ARB_CTX_CMD: the arbiter's command (4:0) done at once
          ((= off #x409A10) (logand v (lognot #x1F)))
          (t v))))

;;; ---- FECS's firmware (HLE) ----------------------------------------------------------------------
;; the sizes of the context images FECS's discover methods answer: *unverified*, the model's choice (no
;; source gives the GM20B firmware's); each is a whole number of pages
(defconstant +gm20b-golden-size+ #x20000)
(defconstant +gm20b-zcull-size+ #x1000)
(defconstant +gm20b-pm-size+ #x10000)
(defconstant +gm20b-reglist-size+ #x1000)

(defmacro tgm20b-set (off v) `(dev-dma-write32 (+ +gm20b-bar0+ ,off) ,v))

;;; ---- BAR1 ----------------------------------------------------------------------------------------

(defconstant +gm20b-bar1-none+ #xFFFFFFFFFFFFFFFF)
(declaim (type u32 *gm20b-bar1-said*))
(defparameter *gm20b-bar1-said* 0)

(defun tgm20b-reset ()
  "reset the GM20B model's timer and one-shot BAR1 diagnostics"
  (setq *gm20b-timer* 0 *gm20b-bar1-said* 0)
  nil)

(defmacro tgm20b-dev-read32 (m iova) `(dev-dma-read32 (tmc-translate ,m #xAAC ,iova)))

(defun tgm20b-bar1-pa (m off)
  "the physical address of BAR1's byte offset OFF through the GMMU and the SMMU (MC M), or +GM20B-BAR1-NONE+"
  (declare (type tegra-mc m) (type u64 off))
  (let ((blk (tgm20b-word #x1704)))
    (if (not (logbitp 31 blk))
        (progn (when (= *gm20b-bar1-said* 0)
                 (setq *gm20b-bar1-said* 1)
                 (say 1 "tegra gm20b: BAR1 in physical mode is not described: reads 0"))
               +gm20b-bar1-none+)
        (let* ((inst (ash (ldb (byte 28 0) blk) 12))
               (w128 (tgm20b-dev-read32 m (+ inst #x200)))
               (w129 (tgm20b-dev-read32 m (+ inst #x204)))
               (pdb (logior (ash (ldb (byte 8 0) w129) 32) (logand w128 #xFFFFF000)))
               (big64 (logbitp 11 w128))
               (pdshift (if big64 26 27))
               (bigshift (if big64 16 17))
               (pde (+ pdb (* 8 (logand (ash off (- pdshift)) (- (ash 1 (- 40 pdshift)) 1)))))
               (pd0 (tgm20b-dev-read32 m pde))
               (pd1 (tgm20b-dev-read32 m (+ pde 4)))
               (pa +gm20b-bar1-none+))
          ;; the big page's entry first
          (when (/= (ldb (byte 2 0) pd0) 0)
            (let* ((pte (+ (ash (ldb (byte 28 4) pd0) 12)
                           (* 8 (logand (ash off (- bigshift)) (- (ash 1 (- pdshift bigshift)) 1)))))
                   (e (tgm20b-dev-read32 m pte)))
              (when (logbitp 0 e)
                (setq pa (+ (ash (ldb (byte 28 4) e) 12) (logand off (- (ash 1 bigshift) 1)))))))
          (when (and (= pa +gm20b-bar1-none+) (/= (ldb (byte 2 0) pd1) 0))
            (let* ((pte (+ (ash (ldb (byte 28 4) pd1) 12)
                           (* 8 (logand (ash off -12) (- (ash 1 (- pdshift 12)) 1)))))
                   (e (tgm20b-dev-read32 m pte)))
              (when (logbitp 0 e)
                (setq pa (+ (ash (ldb (byte 28 4) e) 12) (ldb (byte 12 0) off))))))
          (if (= pa +gm20b-bar1-none+)
              (progn (when (= (logand *gm20b-bar1-said* 2) 0)
                       (setq *gm20b-bar1-said* (logior *gm20b-bar1-said* 2))
                       (say 1 "tegra gm20b: BAR1 offset " (hex off 6) " is not mapped: reads 0 (said once)"))
                     pa)
              (tmc-translate m #xAAC pa))))))

(defun tgm20b-bar1-read (m off)
  "the word at BAR1's byte offset OFF (aligned)"
  (declare (type tegra-mc m) (type u64 off))
  (let ((pa (tgm20b-bar1-pa m off)))
    (if (= pa +gm20b-bar1-none+) 0 (dev-dma-read32 pa))))

(defun tgm20b-bar1-write (m off v mask)
  (declare (type tegra-mc m) (type u64 off) (type u32 v mask))
  (let ((pa (tgm20b-bar1-pa m off)))
    (unless (= pa +gm20b-bar1-none+) (dev-dma-write32 pa (dev-merge (dev-dma-read32 pa) v mask))))
  nil)

(defun tgm20b-write (off v mask)
  "the lanes MASK selects of V to byte offset OFF of BAR0 (NV_PMC_BOOT_0 read only)"
  (declare (type u32 off v mask))
  (cond
    ;; NV_PMC_INTR_EN_SET_0 / CLEAR_0 (144h / 148h, UNVERIFIED on GM20B)
    ((= off #x144) (tgm20b-set #x140 (logior (tgm20b-word #x140) (logand v mask))))
    ((= off #x148) (tgm20b-set #x140 (logand (tgm20b-word #x140) (lognot (logand v mask)))))
    ((not (or (= off 0) (= off #xA8) (= off #x110) (tgm20b-ptop-p off)))
     (let ((pa (+ +gm20b-bar0+ off)))
       (dev-dma-write32 pa (dev-merge (dev-dma-read32 pa) v mask)))))
  (cond
    ;; the PMU Falcon's STARTCPU: its firmware in HLE (the header): halted at once, MAILBOX0 0 (success)
    ((and (= off #x10A100) (logbitp 1 (logand v mask)))
     (say 2 "tegra gm20b: the PMU Falcon started at " (hex (tgm20b-word #x10A104) 5)
          ": its firmware answered in HLE (halted, MAILBOX0 0)")
     (tgm20b-set #x10A100 #x10)
     (tgm20b-set #x10A040 0))
    ;; FECS: MAILBOX_CLEAR(i), MAILBOX_SET(i) clear and set bits of MAILBOX(i)
    ((and (>= off #x409840) (< off #x409880))
     (tgm20b-set (- off #x40) (logand (tgm20b-word (- off #x40)) (lognot (logand v mask)))))
    ((and (>= off #x4098C0) (< off #x409900))
     (tgm20b-set (- off #xC0) (logior (tgm20b-word (- off #xC0)) (logand v mask))))
    ;; FECS started (CPUCTL or CPUCTL_ALIAS STARTCPU): its firmware's handshake, InitComplete in MAILBOX(0)
    ((and (or (= off #x409100) (= off #x409130)) (logbitp 1 (logand v mask)))
     (say 2 "tegra gm20b: FECS started: its firmware answered in HLE")
     (tgm20b-set #x409100 #x10)
     (tgm20b-set #x409130 #x10)
     (tgm20b-set #x409800 1))
    ((= off #x409504) (tgm20b-fecs-method (logand (tgm20b-word #x409504) #xFFF))))
  nil)

(defun tgm20b-fecs-method (adr)
  "FECS's firmware's answer (HLE) to the method ADR pushed (METHOD_PUSH, its data in METHOD_DATA)"
  (declare (type u32 adr))
  (cond ((= adr #x03) (tgm20b-set #x409800 (logior (tgm20b-word #x409800) #x10)))   ; bind_pointer: bit 4
        ((= adr #x10) (tgm20b-set #x409800 +gm20b-golden-size+))                    ; discover_image_size
        ((= adr #x16) (tgm20b-set #x409800 +gm20b-zcull-size+))                     ; discover_zcull_image_size
        ((= adr #x25) (tgm20b-set #x409800 +gm20b-pm-size+))                        ; discover_pm_image_size
        ((= adr #x30) (tgm20b-set #x409800 +gm20b-reglist-size+))                   ; discover_reglist_image_size
        ((= adr #x21) nil)                                                          ; set_watchdog_timeout
        ((or (= adr #x04) (= adr #x38) (= adr #x39)) (tgm20b-set #x409804 1))       ; halt, stop, start: pass
        (t (unless (or (= adr #x09) (= adr #x15) (= adr #x31) (= adr #x32))   ; golden save/restore, reglist
             (say 2 "tegra gm20b: FECS method " (hex adr 3) " answered pass in MAILBOX(0) (HLE)"))
           (tgm20b-set #x409800 1))))
