;;;; gpuchan.lisp - the GPU's channels as a driver in the guest runs them (lle): its runlist, doorbells and page tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In lle the guest's own driver has the GM20B: it writes instance blocks, page tables, a runlist and GPFIFOs into
;;;; memory and rings a doorbell (src/dev/soc/tegra/gm20b.lisp has the registers). This file reads those and gives
;;;; the work to the puller and the engines of src/dev/gpu/nvgpu, which run it as they do in hle, where nvdrv calls
;;;; them. The layouts are [NVGPU]'s hw_ram_gm20b.h, hw_pbdma_gm20b.h and hw_ccsr_gm20b.h.
;;;;
;;;; A channel runs while the runlist submitted last has it (an entry of 8 bytes: its number 11:0, 13 set for a
;;;; group's header, which is passed over), CCSR has it bound and enabled, and SCHED_DISABLE does not hold the
;;;; runlist. One that stops keeps its work and its waits, and goes on when it may run again. Its instance block has
;;;; the RAMFC first: USERD's address in words 2 (31:9) and 3 (7:0), the GPFIFO's GPU address in words 18 (31:3) and
;;;; 19 (7:0) and the log2 of its entries in 19 (20:16); the page directory in words 128 and 129. The entries from
;;;; USERD's GP_GET (word 34) to its GP_PUT (word 35) become one job of the puller, and GP_GET follows at once: the
;;;; puller has its copy *(a model's choice: the PBDMA moves GP_GET as it fetches)*.
;;;;
;;;; The board's clock calls SOC-GPU-RESET, SOC-GPU-ADVANCE and SOC-GPU-NEXT-US (sys/nx/soc/soc.lisp has them empty).
;;;; Time: the work is done in the microsecond after the doorbell, whatever it is *(a model's choice)*. It runs from
;;;; SOC-ADVANCE, so the same run gives the same machine. A channel that waits for a semaphore or a sync point is
;;;; looked at again each +GPUCHAN-POLL-US+, and the puller ends a wait that nothing ends after 2 s (it says so).
;;;;
;;;; The sync points are host1x's (*HOST1X*), the machine's only ones: the CPU, the display and the media engines move
;;;; them there. The puller has a table of its own (hle has no host1x), which is a copy here: it takes host1x's
;;;; values before each run, and its increments go to host1x as they are made (MX-SYNCPT-MOVED), which raises its
;;;; interrupts. Nothing else moves them during a run.
;;;;
;;;; Channels: the GPU has 512, the puller +CHANNELS+; a bound channel gets a free one of the puller's, and keeps it
;;;; until its instance block changes.
;;;;
;;;; Address spaces: the puller has one GMMU. The page tables of the channel that runs are read into it whole, with
;;;; each page's SMMU translation (the GPU's client, as BAR1's), and compared with it at the first work after an
;;;; invalidate: the pages that differ are mapped or unmapped, the others stay. So the driver has to invalidate after a
;;;; change of a table, as it has to for the GPU's TLB; a change of the SMMU's tables alone is not seen *(assumed: a
;;;; driver unmaps a buffer from the GPU first)*. Work of another address space loads that one, and waits (said once)
;;;; while a channel of the loaded one still waits.
;;;; Of the loaded space only what changed is compared: a directory entry whose tables, and whose pages' SMMU regions, are
;;;; what they were at its last walk is passed over (GPUCHAN-ENTER). Both are told by digests.
;;;; The permissions of a page (read only, privileged) are not kept.
;;;;
;;;; Not here: the channels' interrupts and errors, the group's and the channel's time slices, ENGINE_STATUS and
;;;; PBDMA_STATUS (they read idle), and the picture that a presenter draws, which stays with it.

(in-package :sys.nx.gpuchan)

(defconstant +gpuchan-poll-us+ 16)
(defconstant +gpuchan-no-as+ #xFFFFFFFFFFFFFFFF)

(declaim (type (simple-array (unsigned-byte 32) (128)) *gpuchan-inst*)
         (type (simple-array (unsigned-byte 16) (128)) *gpuchan-id*)
         (type (simple-array (unsigned-byte 8) (128)) *gpuchan-on*)
         (type u64 *gpuchan-as* *gpuchan-next* *gpuchan-pages*)
         (type (simple-array (unsigned-byte 8) (16384)) *gpuchan-pd-on*)
         (type u8 *gpuchan-stale* *gpuchan-loaded* *gpuchan-refused* *gpuchan-retry* *gpuchan-said*))
;; by the puller's channel: the CCSR_CHANNEL_INST it was given for (0: free), the GPU's channel, 1 while it may run
(defparameter *gpuchan-inst* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gpuchan-id* (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *gpuchan-on* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gpuchan-as* +gpuchan-no-as+)   ; the loaded page directory's words 128 (its address 31:12, 11) and 129
(defparameter *gpuchan-stale* 0)        ; 1: an invalidate since it was loaded
(defparameter *gpuchan-retry* 0)        ; 1: work found no room or another address space loaded
(defparameter *gpuchan-next* 0)         ; the time of the next look at what waits
(defparameter *gpuchan-pages* 0)        ; the pages of 4 KiB that the last load changed in the puller's GMMU
(defparameter *gpuchan-said* 0)
;; what the puller's GMMU has, which no save state holds
(defparameter *gpuchan-loaded* 0)       ; 1: the tables of *GPUCHAN-AS*, as they were at the last load
(defparameter *gpuchan-refused* 0)      ; 1: a load found the puller's GMMU full
(defparameter *gpuchan-pd-on* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)
  "1 for each entry of the loaded directory that had a table")
(defconstant +gpuchan-region-words+ 16)
(declaim (type (simple-array (unsigned-byte 64) (16384)) *gpuchan-sum*)
         (type (simple-array (unsigned-byte 64) (262144)) *gpuchan-regions*)
         (type (simple-array (unsigned-byte 64) (4096)) *gpuchan-smmu*)
         (type (simple-array (unsigned-byte 64) (16)) *gpuchan-moved*)
         (type u32 *gpuchan-entry* *gpuchan-walks*))
(defparameter *gpuchan-sum* (make-array 16384 :element-type '(unsigned-byte 64) :initial-element 0)
  "for each entry of the loaded directory a digest of its tables as they were at its last walk, 0 for none")
(defparameter *gpuchan-regions* (make-array 262144 :element-type '(unsigned-byte 64) :initial-element 0)
  "for each entry +GPUCHAN-REGION-WORDS+ words, a bit for each SMMU region (4 MiB, by address bits 31:22) that its pages
   point to")
(defparameter *gpuchan-smmu* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
  "for each 4 MiB of the GPU's 16 GiB of device addresses a digest of the SMMU's tables at the last load")
(defparameter *gpuchan-moved* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "the SMMU regions that translate otherwise than at the load before, bits as in *GPUCHAN-REGIONS*")
(defparameter *gpuchan-entry* 0)        ; the directory's entry that is walked
(defparameter *gpuchan-walks* 0)        ; how many the last load walked
(define-run-variables *gpuchan-loaded* *gpuchan-refused* *gpuchan-pd-on* *gpuchan-sum* *gpuchan-regions* *gpuchan-smmu*
  *gpuchan-moved* *gpuchan-entry* *gpuchan-walks*)

;; the puller's and the engines' part of a save state (sys/nx/main.lisp): the channels' registers and the work that
;; waits. Not the GMMU, which is read again from the guest's tables after a load, nor what a presenter keeps
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *gpuchan-nvgpu-state*
    (mapcar (lambda (n) (or (find-symbol (symbol-name n) :dev.gpu.nvgpu) (error "no ~A in DEV.GPU.NVGPU" n)))
            '(*mx-pb-mode* *mx-pb-sub* *mx-pb-method* *mx-pb-count* *mx-sub* *mx-puller* *mx-park* *mx-park-geq*
              *mx-park-val* *mx-park-addr* *mx-park-end* *mx-held* *job-chan* *job-first* *job-n* *job-incs* *job-wait-id*
              *job-wait-val* *job-entry* *job-word* *job-pb-first* *job-pb-n* *job-started* *job-sync-seen* *mx-ent*
              *mx-ent-off* *mx-pb-pool* *mx-njobs* *mx-nent* *mx-pb-used* *maxwell-ticks* *mx-methods* *mx-jobs* *mx-words*
              *mx-now* *sp-val* *sp-max* *sp-gva* *sp-used* *sp-gva-lo* *sp-gva-hi* *mx-mme-code* *mx-mme-start* *mx-r3d*
              *mx-r3d-shadow* *mx-rcomp* *mx-r2d* *mx-rdma* *mx-ri2m* *mx-mme-params* *mx-mme-upload* *mx-mme-start-ptr*
              *mx-mme-np* *mx-mme-index* *mx-mme-group* *mx-mme-collecting* *mx-mme-comp* *mx-shadow-mode* *mx-i2m-addr*
              *mx-i2m-len* *mx-i2m-pitch* *mx-i2m-size* *mx-i2m-off* *mx-i2m-linear* *mx-i2m-x* *mx-i2m-y* *mx-i2m-layer*
              *mx-i2m-width* *mx-i2m-height* *mx-i2m-blk* *mx-i2m-wlo* *mx-i2m-whi* *mx-i2m-wact* *mx-i2m-sem-addr*
              *mx-i2m-sem-val* *mx-i2m-sem-act* *mx-i2m-sem-one* *mx-i2m-pending* *mx-cb-addr* *mx-cb-size* *mx-root-3d*
              *mx-root-comp* *mx-root-tbl-3d* *mx-root-off-3d* *mx-root-tbl-comp* *mx-root-off-comp* *mx-qmd-wait-n*
              *mx-qmd-wait-ch* *mx-qmd-wait-at* *mx-xfb-reload* *mx-instance* *mx-draw-instances*))))

;;; ---- the GPU beside the CPU ----------------------------------------------------------------------
;; The channels' work is a unit (DEFUNIT, src/core/unit.lisp), so a host thread may do it while the CPUs go on. Each
;; doorbell is a batch, whose end is *GPUCHAN-DELAY* microseconds of the machine's time after it. There the machine waits
;; for the work, if it is not done, and only there it increments host1x's sync points by what the batch did: a guest that
;; waits for them sees the same on every host. What the work writes to memory, its semaphores too, is there when the thread
;; gets to it, at the batch's end at the latest: a guest that looks at them before that sees it sooner or later by the
;; host's speed, as on a console by the GPU's. So --deterministic has no such thread.
;; How long a batch takes the console's GPU nobody can say from its commands: that hangs on the pixels it draws. A
;; --gpu-delay of 1000 is a model's choice, of the size of a frame of the console's menus: 1280 x 720 pixels at 16 a clock
;; take 0.19 ms at 307.2 MHz, a handheld's clock, so it is five layers over the whole picture. A run in which the delay is
;; shorter than the host's work is not wrong, but the machine waits for the rest.
;; A sync point is what others than the GPU added to it (the batch has that number from its doorbell) and what the GPU did.

(defconstant +gpuchan-batches+ 4)       ; that may be under way
(defconstant +gpuchan-stale-bit+ 8)     ; in a batch's argument beside its slot: an invalidate came with it
(declaim (type u64 *gpuchan-delay*) (type u32 *gpuchan-first* *gpuchan-n*) (type u8 *gpuchan-waits*)
         (type (simple-array u64 (4)) *gpuchan-due* *gpuchan-list*) (type (simple-array u32 (4)) *gpuchan-list-n*) (type (simple-array u8 (4)) *gpuchan-more*)
         (type (simple-array u32 (768)) *gpuchan-others* *gpuchan-ends*)
         (type (simple-array u32 (192)) *gpuchan-did* *gpuchan-landed*))
(defparameter *gpuchan-delay* 0)        ; --gpu-delay; 0: a batch ends in the microsecond of its doorbell
(defparameter *gpuchan-first* 0)        ; the oldest batch under way
(defparameter *gpuchan-n* 0)            ; how many are
(defparameter *gpuchan-waits* 0)        ; 1: a channel has work that waits
(defparameter *gpuchan-due* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)) ; each batch's end
(defparameter *gpuchan-list* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
  "the runlist as each batch's doorbell found it, and its entries: the CPUs may submit another one meanwhile")
(defparameter *gpuchan-list-n* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gpuchan-more* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)) ; work waited at it
(defparameter *gpuchan-others* (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gpuchan-ends* (make-array 768 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gpuchan-did* (make-array 192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gpuchan-landed* (make-array 192 :element-type '(unsigned-byte 32) :initial-element 0))
(define-run-variables *gpuchan-delay*)

(declaim (notinline gpuchan-batch))
(defunit nx-gpu
  :body gpuchan-batch :items 4 :batch 1 :arity 2
  :role :compute :switches 1
  :reads (guest-memory) :writes (guest-memory fb)
  :syncs ((due :wait-ns 20000 :late-weight 3)))
(sched:define-unit-stream nx-gpu)

(defun soc-gpu-loaded ()
  "a state was loaded: the puller's GMMU is not in it, nor what the puller derived from registers and memory"
  (setq *gpuchan-loaded* 0)
  (when (/= *gpuchan-as* +gpuchan-no-as+) (setq *gpuchan-stale* 1))
  (dev.gpu.nvgpu::mx-tic-cache-reset)
  (dev.gpu.nvgpu::mx-gpu-resident-reset)
  (dev.gpu.nvgpu:mx-pool-range-reset)
  (dev.gpu.nvgpu::mx-bloom-reset)
  (dev.gpu.nvgpu::mx-async-cwb-reset)
  (dotimes (i 128) (setf (aref dev.gpu.nvgpu:*mx-3d-dirty* i) #xFFFF))
  (setq dev.gpu.nvgpu::*mx-3d-last-ch* #xFFFFFFFF
        dev.gpu.nvgpu:*mx-3d-dyn-dirty* 63
        dev.gpu.nvgpu:*mx-3d-pso-dirty* 1)
  (dev.gpu.nvgpu:mx-bump-all-gens)
  nil)

(defun soc-gpu-reset ()
  (nx-gpu-sync)
  (nx-gpu-stream-reset)
  (dotimes (i 192) (setf (aref *gpuchan-did* i) 0 (aref *gpuchan-landed* i) 0))
  (setq *gpuchan-first* 0 *gpuchan-n* 0 *gpuchan-waits* 0)
  ;; a machine that has not run a channel yet has nothing in the puller: its registers get their defaults with each
  ;; channel's binding
  (when (/= *gpuchan-as* +gpuchan-no-as+)
    ;; memory outlives a reset: what the presenter has still to write goes to where the tables had it
    (mx-flush-all-targets)
    (maxwell-reset))
  (dotimes (i 128)
    (setf (aref *gpuchan-inst* i) 0 (aref *gpuchan-id* i) 0 (aref *gpuchan-on* i) 0))
  (setq *gpuchan-as* +gpuchan-no-as+ *gpuchan-stale* 0 *gpuchan-retry* 0 *gpuchan-next* 0 *gpuchan-pages* 0
        *gpuchan-said* 0 *gpuchan-loaded* 0)
  nil)

(defun gpuchan-say-once-p (bit)
  (declare (type u32 bit))
  (if (logbitp bit *gpuchan-said*) nil (progn (setq *gpuchan-said* (logior *gpuchan-said* (ash 1 bit))) t)))

;;; ---- the puller's hooks --------------------------------------------------------------------------

(defun mx-syncpt-moved (id)
  "the puller incremented sync point ID: so does host1x at the batch's end"
  (declare (type (unsigned-byte 32) id))
  (if (< id +host1x-syncpts+)
      (setf (aref *gpuchan-did* id) (wrap 32 (+ (aref *gpuchan-did* id) 1)))
      (when (gpuchan-say-once-p 0)
        (say 0 "nx gpu: a channel increments sync point " (udec id) ", past host1x's " (udec +host1x-syncpts+))))
  nil)

(defun mx-channel-held-p (ch)
  (declare (type (unsigned-byte 32) ch))
  (if (= (aref *gpuchan-on* ch) 0) 1 0))

;;; ---- memory by the GPU's device address ----------------------------------------------------------

(defun gpuchan-read32 (iova)
  (declare (type u64 iova))
  (let ((pa (soc-gpu-iova iova)))
    (declare (type u64 pa))
    (if (= pa +tmc-fault+) 0 (dev-dma-read32 pa))))

;;; ---- the page tables -----------------------------------------------------------------------------
;; the guest's tables of the directory *GPUCHAN-AS* (their format: src/dev/gpu/nvgpu/gmmufmt.lisp), read into the
;; puller's GMMU when a channel's address space is not the loaded one, or after an invalidate. An invalidate of the
;; loaded one changes in the puller's GMMU only the pages whose memory or kind is another now, for each change there
;; drops what the presenter keeps of the page. The pages that follow each other in both spaces with one kind are mapped
;; as one range, and those that go as one too

;; the layouts by index: 0 big pages of 64 KiB, 1 of 128 KiB
(defpt gpuchan-gmmu :format (dev.gpu.nvgpu:gm20b-gmmu-64k dev.gpu.nvgpu:gm20b-gmmu-128k) :storage (:bus tgm20b-pt)
  :via (soc-gpu-iova 12) :root (logand *gpuchan-as* #xFFFFFFF000) :form :fine :fault tgm20b-no-page)

(declaim (type u64 *gpuchan-run-va* *gpuchan-run-pa* *gpuchan-run-n*) (type u32 *gpuchan-run-kind*))
(defparameter *gpuchan-run-va* 0)
(defparameter *gpuchan-run-pa* 0)       ; +TMC-FAULT+: a run of pages that go
(defparameter *gpuchan-run-n* 0)
(defparameter *gpuchan-run-kind* 0)

(defun gpuchan-run-end ()
  (when (/= *gpuchan-run-n* 0)
    (if (= *gpuchan-run-pa* +tmc-fault+)
        (gmmu-unmap *gpuchan-run-va* *gpuchan-run-n* 0 0)
        (when (= (gmmu-map *gpuchan-run-va* *gpuchan-run-pa* *gpuchan-run-n* *gpuchan-run-kind*) 0)
          (setq *gpuchan-refused* 1)))
    (setq *gpuchan-pages* (+ *gpuchan-pages* (ash *gpuchan-run-n* -12)) *gpuchan-run-n* 0))
  nil)

(defun gpuchan-page (va pa kind)
  "the 4 KiB page at GPU address VA is to show physical address PA with KIND, or nothing (PA +TMC-FAULT+, KIND 0)"
  (declare (type u64 va pa) (type u32 kind))
  ;; page 0 is a run of its own: MX-GPUOWN-ON-GMMU-CHANGE takes a range from 0 for none
  (unless (and (/= *gpuchan-run-n* 0) (/= *gpuchan-run-va* 0) (= kind *gpuchan-run-kind*)
               (= va (+ *gpuchan-run-va* *gpuchan-run-n*))
               (if (or (= pa +tmc-fault+) (= *gpuchan-run-pa* +tmc-fault+))
                   (= pa *gpuchan-run-pa*)
                   (= pa (+ *gpuchan-run-pa* *gpuchan-run-n*))))
    (gpuchan-run-end)
    (setq *gpuchan-run-va* va *gpuchan-run-pa* pa *gpuchan-run-kind* kind))
  (setq *gpuchan-run-n* (+ *gpuchan-run-n* #x1000))
  nil)

(defun gpuchan-look (va iova kind empty)
  "the guest's tables have device address IOVA with KIND at the 4 KiB page VA, or nothing (IOVA +PT-NO-ROOT+): the page
   when it differs in the puller's GMMU. EMPTY 1: that has nothing there yet"
  (declare (type u64 va iova) (type u32 kind) (type u8 empty))
  (when (/= iova +pt-no-root+)
    (let ((w (+ (* *gpuchan-entry* +gpuchan-region-words+) (ldb (byte 4 28) iova))))
      (declare (type u32 w))
      (setf (aref *gpuchan-regions* w) (logior (aref *gpuchan-regions* w) (wrap 64 (ash 1 (ldb (byte 6 22) iova)))))))
  (let ((pa (if (= iova +pt-no-root+) +tmc-fault+ (soc-gpu-iova iova))) (was (if (= empty 1) 0 (gmmu-translate va))))
    (declare (type u64 pa was))
    (if (= pa +tmc-fault+)
        (when (/= was 0) (gpuchan-page va pa 0))
        (when (or (/= was pa) (/= (gmmu-kind va) kind)) (gpuchan-page va pa kind))))
  nil)

(defun gpuchan-tables-digest (i)
  "a digest of the tables under the directory's entry I, never 0"
  (declare (type u32 i))
  (let ((h 1))
    (declare (type u64 h))
    (pt-do-tables (gpuchan-gmmu i (at bytes))
      (setq h (dev-digest-mix h bytes))
      (unless (= at +pt-no-root+) (setq h (dev-dma-digest h at bytes))))
    (if (= h 0) 1 h)))

(defun gpuchan-smmu-scan ()
  "find the SMMU's regions that translate otherwise than at the last load"
  (dotimes (w +gpuchan-region-words+) (setf (aref *gpuchan-moved* w) 0))
  (let ((any 0))
    (declare (type u8 any))
    (dotimes (r 4096)
      (let ((d (soc-gpu-region-digest (ash (the u64 r) 22))) (w (ldb (byte 4 6) r)))
        (declare (type u64 d) (type u32 w))
        (when (/= d (aref *gpuchan-smmu* r))
          (setf (aref *gpuchan-smmu* r) d
                (aref *gpuchan-moved* w) (logior (aref *gpuchan-moved* w) (wrap 64 (ash 1 (ldb (byte 6 0) r))))
                any 1))))
    ;; a translation that the channels' bank of the SMMU's TLB still has may be older than the tables just read
    (when (= any 1) (tmc-tlb-drop-bank 1)))
  nil)

(defun gpuchan-moved-p (i)
  "1 when a page under the directory's entry I pointed, at its last walk, to a region that the SMMU has elsewhere now"
  (declare (type u32 i))
  (let ((hit 0))
    (declare (type u64 hit))
    (dotimes (w +gpuchan-region-words+)
      (setq hit (logior hit (logand (aref *gpuchan-moved* w)
                                    (aref *gpuchan-regions* (+ (* i +gpuchan-region-words+) w))))))
    (if (= hit 0) 0 1)))

(defun gpuchan-forget ()
  "each entry of the directory is walked at the next load"
  (dotimes (i 16384) (setf (aref *gpuchan-sum* i) 0))
  nil)

(defun gpuchan-enter (i on)
  "the pages of the directory's entry I come next, ON 1 when it has a table -> 1 when they are to be looked at: it has
   one, or had one at the last load, and they may differ from that load's. What the entry before it changed is done first"
  (declare (type u32 i) (type u8 on))
  (gpuchan-run-end)
  (let ((was (aref *gpuchan-pd-on* i)) (sum (if (= on 1) (gpuchan-tables-digest i) 0)))
    (declare (type u8 was) (type u64 sum))
    (setf (aref *gpuchan-pd-on* i) on)
    (cond ((= (logior on was) 0) 0)
          ((and (/= sum 0) (= sum (aref *gpuchan-sum* i)) (= (gpuchan-moved-p i) 0)) 0)
          (t (setf (aref *gpuchan-sum* i) sum)
             (dotimes (w +gpuchan-region-words+) (setf (aref *gpuchan-regions* (+ (* i +gpuchan-region-words+) w)) 0))
             (setq *gpuchan-entry* i *gpuchan-walks* (+ *gpuchan-walks* 1))
             1))))

(defun gpuchan-load-directory (as empty)
  "each entry of the directory AS that has a table, or had one at the last load"
  (declare (type u64 as) (type u8 empty))
  (setq *gpuchan-as* as *gpuchan-refused* 0 *gpuchan-pages* 0 *gpuchan-run-n* 0 *gpuchan-walks* 0)
  (pt-set-layout gpuchan-gmmu (if (logbitp 11 as) 0 1))
  (when (= empty 1)
    (gmmu-reset)
    (gmmu-set-big-page (if (logbitp 11 as) 16 17))
    (dotimes (i 16384) (setf (aref *gpuchan-pd-on* i) 0))
    (gpuchan-forget))
  (gpuchan-smmu-scan)
  (pt-do-pages (gpuchan-gmmu (va iova e) :enter ((i on) (gpuchan-enter i on)))
    (gpuchan-look va iova (pt-field gpuchan-gmmu e 'kind) empty))
  (gpuchan-run-end)
  ;; what had no room is missing in the puller's GMMU, whatever the tables say
  (when (= *gpuchan-refused* 1) (gpuchan-forget))
  nil)

(defun gpuchan-load-as (as)
  "the page tables of the directory AS (words 129 and 128 of an instance block) into the puller's GMMU"
  (declare (type u64 as))
  (let ((empty (if (and (= *gpuchan-loaded* 1) (= as *gpuchan-as*)) 0 1)))
    (declare (type u8 empty))
    ;; what the presenter has still to write goes to where the tables had it, and before they are read
    (mx-flush-all-targets)
    (setq *gpuchan-stale* 0 *gpuchan-loaded* 1)
    (gpuchan-load-directory as empty)
    ;; pages that came before others went may not have had room
    (when (and (= *gpuchan-refused* 1) (= empty 0)) (gpuchan-load-directory as 1)))
  (say 3 "nx gpu: the page tables at " (hex (logand as #xFFFFFFF000) 10) ": " (udec *gpuchan-pages*) " pages changed, "
       (udec *gpuchan-walks*) " directory entries read")
  nil)

;;; ---- the channels --------------------------------------------------------------------------------

(defun gpuchan-slot (n inst)
  "the puller's channel for the GPU's channel N, bound to INST -> its number, +CHANNELS+ when none is free"
  (declare (type u32 n inst))
  (let ((free +channels+))
    (declare (type u32 free))
    (dotimes (i +channels+)
      (if (= (aref *gpuchan-inst* i) 0)
          (when (= free +channels+) (setq free i))
          (when (= (aref *gpuchan-id* i) n) (return-from gpuchan-slot i))))
    (if (= free +channels+)
        (when (gpuchan-say-once-p 1)
          (say 0 "nx gpu: more than " (udec +channels+) " channels are bound: one does not run"))
        (progn (mx-channel-reset free)
               (setf (aref *gpuchan-inst* free) inst (aref *gpuchan-id* free) n)))
    free))

(defun gpuchan-schedule (slot)
  "which of the puller's channels may run, by the runlist of the batch SLOT and the channels' registers as they are now;
   those whose binding ended are closed"
  (declare (type u32 slot))
  (dotimes (i +channels+)
    (setf (aref *gpuchan-on* i) 0)
    (when (and (/= (aref *gpuchan-inst* i) 0)
               (/= (aref *gpuchan-inst* i) (tgm20b-ccsr (aref *gpuchan-id* i) 0)))
      (maxwell-channel-close i)
      (setf (aref *gpuchan-inst* i) 0)))
  (unless (logbitp 0 (tgm20b-read #x2630))
    (dotimes (i (aref *gpuchan-list-n* slot))
      (let* ((e (gpuchan-read32 (+ (aref *gpuchan-list* slot) (* 8 (the u64 i)))))
             (n (ldb (byte 12 0) e)))
        (declare (type u32 e n))
        (when (and (not (logbitp 13 e)) (< n +gm20b-channels+)
                   (logbitp 31 (tgm20b-ccsr n 0)) (logbitp 0 (tgm20b-ccsr n 1)))
          (let ((ch (gpuchan-slot n (tgm20b-ccsr n 0))))
            (declare (type u32 ch))
            (when (< ch +channels+) (setf (aref *gpuchan-on* ch) 1)))))))
  nil)

(defun gpuchan-fetch (ch)
  "channel CH's new GPFIFO entries to the puller, its address space loaded; what cannot go now is tried again"
  (declare (type u32 ch))
  (let* ((inst (ash (the u64 (ldb (byte 28 0) (aref *gpuchan-inst* ch))) 12))
         (userd (soc-gpu-iova (logior (logand (gpuchan-read32 (+ inst 8)) #xFFFFFE00)
                                     (ash (the u64 (ldb (byte 8 0) (gpuchan-read32 (+ inst 12)))) 32)))))
    (declare (type u64 inst userd))
    (when (= userd +tmc-fault+) (return-from gpuchan-fetch nil))
    (let* ((hi (gpuchan-read32 (+ inst (* 4 19))))
           (gpfifo (logior (logand (gpuchan-read32 (+ inst (* 4 18))) #xFFFFFFF8) (ash (the u64 (ldb (byte 8 0) hi)) 32)))
           (mask (- (ash 1 (min 16 (ldb (byte 5 16) hi))) 1))
           (get (logand (dev-dma-read32 (+ userd (* 4 34))) mask))
           (put (logand (dev-dma-read32 (+ userd (* 4 35))) mask))
           (n (logand (wrap 32 (- put get)) mask))
           (as (logior (ash (the u64 (ldb (byte 8 0) (gpuchan-read32 (+ inst (* 4 129))))) 32)
                       (logand (gpuchan-read32 (+ inst (* 4 128))) #xFFFFF800))))
      (declare (type u32 hi mask get put n) (type u64 gpfifo as))
      (when (= n 0) (return-from gpuchan-fetch nil))
      (when (/= as *gpuchan-as*)
        (when (/= *mx-njobs* 0)
          (when (gpuchan-say-once-p 2)
            (say 0 "nx gpu: channel " (udec (aref *gpuchan-id* ch))
                 " waits until the work of another address space ends: one is loaded at a time"))
          (setq *gpuchan-retry* 1)
          (return-from gpuchan-fetch nil))
        (gpuchan-load-as as))
      (when (/= *gpuchan-stale* 0) (gpuchan-load-as as))
      ;; more than the puller holds: the rest at the next look, as no doorbell comes for it
      (when (> n +job-entries+) (setq n +job-entries+ *gpuchan-retry* 1))
      (unless (maxwell-submit-room-p n) (setq *gpuchan-retry* 1) (return-from gpuchan-fetch nil))
      (say 3 "nx gpu: channel " (udec (aref *gpuchan-id* ch)) " runs GPFIFO entries " (udec get) " to " (udec put))
      (maxwell-submit-begin ch n 0 +no-syncpt+ 0)
      (dotimes (i n)
        (let ((at (+ gpfifo (* 8 (the u64 (logand (+ get i) mask))))))
          (declare (type u64 at))
          (maxwell-submit-entry (logior (mx-read32 at) (ash (the u64 (mx-read32 (+ at 4))) 32)))))
      (dev-dma-write32 (+ userd (* 4 34)) (logand (+ get n) mask))))
  nil)

(defun gpuchan-batch (us arg)
  "every channel that may run runs until its work ends or waits, for the doorbell at US; ARG: the batch's slot, and
   +GPUCHAN-STALE-BIT+"
  (declare (type u64 us arg))
  (let* ((slot (ldb (byte 2 0) arg)) (at (* slot +host1x-syncpts+)))
    (declare (type u32 slot at))
    (when (logbitp +gpuchan-stale-bit+ arg) (setq *gpuchan-stale* 1))
    (setq *gpuchan-retry* 0)
    (gpuchan-schedule slot)
    (dotimes (i +host1x-syncpts+)
      (setf (aref *sp-val* i) (wrap 32 (+ (aref *gpuchan-others* (+ at i)) (aref *gpuchan-did* i)))))
    (setq *maxwell-ticks* (floor (* us 3072) 5))    ; 614.4 MHz, as nvdrv's in hle
    (dotimes (ch +channels+)
      (when (/= (aref *gpuchan-on* ch) 0)
        (gpuchan-fetch ch)
        (when (/= *mx-njobs* 0)
          ;; what waits of this address space sees its tables as they are now
          (when (/= *gpuchan-stale* 0) (gpuchan-load-as *gpuchan-as*))
          (maxwell-run us))))
    ;; a semaphore and the sync points after it may wait for the graphics chip (MX-ASYNC-CWB-TRY-DEFER-SYNCPT). They are
    ;; this batch's: none is left to a later one, else the host's speed would say which
    (loop while (> (dev.gpu.nvgpu:mx-async-cwb-pending-count) 0)
          do (dev.gpu.nvgpu:mx-async-cwb-drain-all)
             (when (/= *mx-njobs* 0) (maxwell-run us)))
    (dotimes (i +host1x-syncpts+) (setf (aref *gpuchan-ends* (+ at i)) (aref *gpuchan-did* i)))
    (setf (aref *gpuchan-more* slot) (if (or (/= *mx-njobs* 0) (/= *gpuchan-retry* 0)) 1 0)))
  nil)

(defun gpuchan-land ()
  "the end of the oldest batch: its work is done, and host1x's sync points move by what it did"
  (nx-gpu-sync)
  (let* ((slot *gpuchan-first*) (at (* slot +host1x-syncpts+)))
    (declare (type u32 slot at))
    (dotimes (i +host1x-syncpts+)
      (let ((end (aref *gpuchan-ends* (+ at i))))
        (dotimes (k (wrap 32 (- end (aref *gpuchan-landed* i)))) (th1x-incr *host1x* i))
        (setf (aref *gpuchan-landed* i) end)))
    (setq *gpuchan-waits* (aref *gpuchan-more* slot)
          *gpuchan-first* (logand (+ slot 1) (- +gpuchan-batches+ 1)) *gpuchan-n* (- *gpuchan-n* 1)))
  (setq *gpuchan-next* (+ *soc-us* +gpuchan-poll-us+)
        ;; it may have written memory and raised host1x's line
        *soc-touch-gen* (wrap 64 (+ *soc-touch-gen* 1)))
  nil)

(defun gpuchan-ring ()
  "a doorbell, or a look at work that waits: a batch"
  (when (= *gpuchan-n* +gpuchan-batches+) (gpuchan-land))
  (let* ((slot (logand (+ *gpuchan-first* *gpuchan-n*) (- +gpuchan-batches+ 1))) (at (* slot +host1x-syncpts+))
         (v (th1x-syncpt *host1x*)) (stale (if (logbitp 1 *gm20b-chan-event*) (ash 1 +gpuchan-stale-bit+) 0)))
    (declare (type u32 slot at stale))
    (dotimes (i +host1x-syncpts+)
      (setf (aref *gpuchan-others* (+ at i)) (wrap 32 (- (aref v i) (aref *gpuchan-landed* i)))))
    (setf (aref *gpuchan-due* slot) (+ *soc-us* *gpuchan-delay*)
          (aref *gpuchan-list* slot) *gm20b-runlist* (aref *gpuchan-list-n* slot) *gm20b-runlist-n*)
    (setq *gm20b-chan-event* 0 *gpuchan-n* (+ *gpuchan-n* 1) *gpuchan-waits* 0)
    (nx-gpu-push *soc-us* (logior slot stale)))
  nil)

(defun soc-gpu-advance ()
  "the GPU's part of SOC-ADVANCE"
  (when (or (logbitp 0 *gm20b-chan-event*) (and (/= *gpuchan-waits* 0) (= *gpuchan-n* 0) (>= *soc-us* *gpuchan-next*)))
    (gpuchan-ring))
  (loop while (and (/= *gpuchan-n* 0) (>= *soc-us* (aref *gpuchan-due* *gpuchan-first*))) do (gpuchan-land))
  nil)

(defun soc-gpu-next-us (us)
  "of the next US microseconds, how many can pass at once before the GPU has work: 0 after a doorbell"
  (declare (type u64 us))
  (let ((at (cond ((logbitp 0 *gm20b-chan-event*) 0)
                  ((/= *gpuchan-n* 0) (aref *gpuchan-due* *gpuchan-first*))
                  ((/= *gpuchan-waits* 0) *gpuchan-next*)
                  (t (+ *soc-us* us)))))
    (declare (type u64 at))
    (if (>= *soc-us* at) 0 (min us (- at *soc-us*)))))

(defun soc-gpu-rest () "nothing of the GPU's work is under way on a host thread" (nx-gpu-sync) nil)

(defun soc-gpu-settle ()
  "a state is about to be saved or loaded: what the GPU drew is in memory, and no page is guarded"
  (nx-gpu-sync)
  (mx-flush-all-targets)
  nil)

(defun dev.gpu.nvgpu::mx-gpuown-rest () (unless (nx-gpu-side-p) (nx-gpu-sync)) nil)

(sched:define-unit-runs)
