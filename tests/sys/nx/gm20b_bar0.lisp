;;;; gm20b_bar0.lisp - tests for T210 GM20B BAR0 (5700_0000h) and BAR1 (5800_0000h)
;;;; (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +bar0+ #x57000000)
(defconstant +bar1+ #x58000000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun test-gm20b-pmc ()
  ;; BOOT_0 (000h) and 0A8h are read-only GM20B ID 12B000A1h
  (check "PMC BOOT_0 and 0A8h report GM20B ID"
         (list (r32 (+ +bar0+ #x000)) (r32 (+ +bar0+ #x0A8)))
         '(#x12B000A1 #x12B000A1))
  (w32 (+ +bar0+ #x000) #xDEADBEEF)
  (w32 (+ +bar0+ #x0A8) #xCAFEBABE)
  (check "PMC BOOT_0 and 0A8h are RO"
         (list (r32 (+ +bar0+ #x000)) (r32 (+ +bar0+ #x0A8)))
         '(#x12B000A1 #x12B000A1))
  ;; PMC_ENABLE (200h) read/write and byte-masked write
  (w32 (+ +bar0+ #x200) #x00201000)
  (soc-write32 (+ +bar0+ #x200) #x000000A5 #x000000FF)
  (check "PMC_ENABLE write and byte mask"
         (r32 (+ +bar0+ #x200)) #x002010A5)
  ;; PMC_INTR_0 (100h), INTR_EN_0 (140h), SET (144h), CLR (148h), ST (110h RO)
  (w32 (+ +bar0+ #x100) #x00001050)
  (w32 (+ +bar0+ #x140) #x00000010)
  (w32 (+ +bar0+ #x144) #x00001002)
  (check "PMC_INTR_EN_SET_0 merges into 140h and 144h/148h read 140h"
         (list (r32 (+ +bar0+ #x140))
               (r32 (+ +bar0+ #x144))
               (r32 (+ +bar0+ #x148))
               (r32 (+ +bar0+ #x110)))
         '(#x00001012 #x00001012 #x00001012 #x00001010))
  (w32 (+ +bar0+ #x110) 0)
  (check "PMC_INTR_ST_0 (110h) is RO"
         (r32 (+ +bar0+ #x110)) #x00001010)
  (w32 (+ +bar0+ #x148) #x00001000)
  (check "PMC_INTR_EN_CLEAR_0 clears bits in 140h and updates 110h"
         (list (r32 (+ +bar0+ #x140)) (r32 (+ +bar0+ #x110)))
         '(#x00000012 #x00000010)))

(defun test-gm20b-timer-ptop ()
  ;; PTIMER advances by 1000 on each low read; high read returns upper 32 bits
  (check "PTIMER advances by 1000 per low read"
         (list (r32 (+ +bar0+ #x9400))
               (r32 (+ +bar0+ #x9400))
               (r32 (+ +bar0+ #x9410)))
         '(1000 2000 0))
  ;; PTOP topology counts, DEVICE_INFO entries (GR, CE2), and PBDMA_MAP(0)
  (check "PTOP topology counts and PBDMA_MAP(0)"
         (list (r32 (+ +bar0+ #x22430))
               (r32 (+ +bar0+ #x22434))
               (r32 (+ +bar0+ #x22438))
               (r32 (+ +bar0+ #x22450))
               (r32 (+ +bar0+ #x22454))
               (r32 (+ +bar0+ #x2245C))
               (r32 (+ +bar0+ #x2390)))
         '(1 2 1 1 1 2 1))
  (check "PTOP DEVICE_INFO for GR and CE2"
         (list (r32 (+ +bar0+ #x22700))
               (r32 (+ +bar0+ #x22704))
               (r32 (+ +bar0+ #x22708))
               (r32 (+ +bar0+ #x2270C)))
         '(#x8006183E 3 #x84002A36 #x0F))
  (w32 (+ +bar0+ #x22430) 99)
  (w32 (+ +bar0+ #x22700) 0)
  (w32 (+ +bar0+ #x2390) 7)
  (check "PTOP and PBDMA_MAP(0) are RO"
         (list (r32 (+ +bar0+ #x22430))
               (r32 (+ +bar0+ #x22700))
               (r32 (+ +bar0+ #x2390)))
         '(1 #x8006183E 1)))

(defun test-gm20b-pll-flush-mmu-ring ()
  ;; GPCPLL_CFG (137000h): LOCK (17) tracks ENABLE=1, IDDQ=0, LOCK_DET_OFF=0
  (w32 (+ +bar0+ #x137000) #x00000001)
  (check "GPCPLL_CFG LOCK asserted when enabled"
         (r32 (+ +bar0+ #x137000)) #x00020001)
  (w32 (+ +bar0+ #x137000) #x00000011)
  (check "GPCPLL_CFG LOCK cleared when LOCK_DET_OFF set"
         (r32 (+ +bar0+ #x137000)) #x00000011)
  ;; GPCPLL_DVFS1 (137014h): DFS_CAL_DONE (31) mirrors EN_DFS_CAL (30)
  (w32 (+ +bar0+ #x137014) #x40000000)
  (check "GPCPLL_DVFS1 DFS_CAL_DONE mirrors EN_DFS_CAL"
         (r32 (+ +bar0+ #x137014)) #xC0000000)
  ;; GPC_BCAST_NDIV_SLOWDOWN_DEBUG (1328A0h): bit 24 mirrors 13701Ch bit 31
  (w32 (+ +bar0+ #x13701C) #x80000000)
  (check "NDIV slowdown debug bit 24 mirrors EN_DYNRAMP"
         (r32 (+ +bar0+ #x1328A0)) #x01000000)
  ;; Flush/L2 and MMU status registers
  (w32 (+ +bar0+ #x70000) #x03)
  (w32 (+ +bar0+ #x70004) #x03)
  (w32 (+ +bar0+ #x7000C) #x03)
  (w32 (+ +bar0+ #x70010) #x03)
  (w32 (+ +bar0+ #x100CD0) #x14)
  (w32 (+ +bar0+ #x100C80) #x00000001)
  (check "Flush/L2 and MMU status registers complete at once"
         (list (r32 (+ +bar0+ #x70000))
               (r32 (+ +bar0+ #x70004))
               (r32 (+ +bar0+ #x7000C))
               (r32 (+ +bar0+ #x70010))
               (r32 (+ +bar0+ #x100CD0))
               (r32 (+ +bar0+ #x100C80)))
         '(0 0 0 0 #x10 #x00088001))
  ;; PRI ring master
  (w32 (+ +bar0+ #x12004C) #xFF)
  (w32 (+ +bar0+ #x120050) 0)
  (check "PRI ring master status and station counts"
         (list (r32 (+ +bar0+ #x12004C))
               (r32 (+ +bar0+ #x120050))
               (r32 (+ +bar0+ #x12006C))
               (r32 (+ +bar0+ #x120074))
               (r32 (+ +bar0+ #x120078)))
         '(#xC0 1 1 1 1)))

(defun test-gm20b-pmu-fecs ()
  ;; PMU Falcon STARTCPU halts at once with MAILBOX0=0
  (w32 (+ +bar0+ #x10A040) #x12345678)
  (w32 (+ +bar0+ #x10A104) #x00000100)
  (w32 (+ +bar0+ #x10A100) #x00000002)
  (check "PMU Falcon STARTCPU halts with MAILBOX0=0"
         (list (r32 (+ +bar0+ #x10A100)) (r32 (+ +bar0+ #x10A040)))
         '(#x10 0))
  ;; FECS STARTCPU, MAILBOX SET/CLEAR, discover methods, bind, stop/start, ARB_CTX_CMD
  (w32 (+ +bar0+ #x409100) #x00000002)
  (check "FECS STARTCPU halts both CPUCTL and alias with MAILBOX0=1"
         (list (r32 (+ +bar0+ #x409100))
               (r32 (+ +bar0+ #x409130))
               (r32 (+ +bar0+ #x409800)))
         '(#x10 #x10 1))
  (w32 (+ +bar0+ #x4098C0) #x0000000A)
  (w32 (+ +bar0+ #x409840) #x00000001)
  (check "FECS MAILBOX_SET/CLEAR update MAILBOX(0)"
         (r32 (+ +bar0+ #x409800)) #x0A)
  (w32 (+ +bar0+ #x409504) #x10)
  (check "FECS discover golden image size" (r32 (+ +bar0+ #x409800)) #x20000)
  (w32 (+ +bar0+ #x409504) #x03)
  (check "FECS bind_pointer sets bit 4" (r32 (+ +bar0+ #x409800)) #x20010)
  (w32 (+ +bar0+ #x409504) #x16)
  (check "FECS discover zcull image size" (r32 (+ +bar0+ #x409800)) #x1000)
  (w32 (+ +bar0+ #x409504) #x25)
  (check "FECS discover pm image size" (r32 (+ +bar0+ #x409800)) #x10000)
  (w32 (+ +bar0+ #x409504) #x30)
  (check "FECS discover reglist image size" (r32 (+ +bar0+ #x409800)) #x1000)
  (w32 (+ +bar0+ #x409504) #x38)
  (check "FECS stop_ctxsw answers pass in MAILBOX(1)" (r32 (+ +bar0+ #x409804)) 1)
  (w32 (+ +bar0+ #x409A10) #x7F)
  (check "FECS ARB_CTX_CMD clears command bits 4:0" (r32 (+ +bar0+ #x409A10)) #x60))

(defun test-gm20b-bar1 ()
  ;; Physical mode (BUS_BAR1_BLOCK bit 31 = 0) reads 0 and drops write (said once)
  (w32 (+ +bar0+ #x1704) 0)
  (w32 (+ +bar1+ #x100) #x11223344)
  (check "BAR1 physical mode reads 0"
         (r32 (+ +bar1+ #x100)) 0)
  ;; Virtual mode with 128 KiB big pages (big64 = 0)
  ;; Instance block at 8010_0000h, PDE table at 8010_2000h,
  ;; big PTE table at 8010_3000h, small PTE table at 8010_4000h.
  (w32 #x80100200 #x80102000)
  (w32 #x80100204 0)
  (w32 #x80102000 #x00801031)
  (w32 #x80102004 #x00801041)
  ;; Big PTE 1 (BAR1 02_0000h..03_FFFFh) -> PA 8012_0000h
  (w32 #x80103000 0)
  (w32 #x80103008 #x00801201)
  ;; Small PTE 3 (BAR1 00_3000h..00_3FFFh) -> PA 8013_0000h
  (w32 #x80104018 #x00801301)
  ;; Enable virtual BAR1 pointing at instance block 8010_0000h
  (w32 (+ +bar0+ #x1704) (logior #x80000000 (ash #x80100000 -12)))
  ;; Big page write/read/byte-mask
  (w32 (+ +bar1+ #x20010) #xAABBCCDD)
  (soc-write32 (+ +bar1+ #x20010) #x00005500 #x0000FF00)
  (check "BAR1 big-page virtual write reaches backing PA"
         (list (r32 (+ +bar1+ #x20010)) (r32 #x80120010))
         '(#xAABB55DD #xAABB55DD))
  ;; Small page write/read
  (w32 (+ +bar1+ #x03020) #x55667788)
  (check "BAR1 small-page virtual write reaches backing PA"
         (list (r32 (+ +bar1+ #x03020)) (r32 #x80130020))
         '(#x55667788 #x55667788))
  ;; Unmapped offset reads 0 (said once)
  (w32 (+ +bar1+ #x123000) #xDEADC0DE)
  (check "BAR1 unmapped offset reads 0"
         (r32 (+ +bar1+ #x123000)) 0))

(soc-reset)
(test-gm20b-pmc)
(test-gm20b-timer-ptop)
(test-gm20b-pll-flush-mmu-ring)
(test-gm20b-pmu-fecs)
(test-gm20b-bar1)
(soc-reset)
(check "PTIMER resets cleanly on soc-reset"
       (list (r32 (+ +bar0+ #x9400)) (r32 (+ +bar0+ #x9410)))
       '(1000 0))
(check "zero unmapped accesses" *soc-unmapped* 0)
