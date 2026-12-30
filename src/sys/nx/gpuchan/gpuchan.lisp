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
;;;; invalidate: the pages that differ are mapped or unmapped, the others stay. So the driver has to invalidate after a change of a table, as it has to for the GPU's TLB; a change
;;;; of the SMMU's tables alone is not seen *(assumed: a driver unmaps a buffer from the GPU first)*. Work of another
;;;; address space loads that one, and waits (said once) while a channel of the loaded one still waits.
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
(define-run-variables *gpuchan-loaded* *gpuchan-refused* *gpuchan-pd-on*)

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

(defun soc-gpu-loaded ()
  "a state was loaded: the puller's GMMU is not in it, nor what the puller derived from registers and memory"
  (setq *gpuchan-loaded* 0)
  (when (/= *gpuchan-as* +gpuchan-no-as+) (setq *gpuchan-stale* 1))
  (dev.gpu.nvgpu::mx-tic-cache-reset)
  (dev.gpu.nvgpu::mx-gpu-resident-reset)
  (dev.gpu.nvgpu:mx-pool-range-reset)
  (dev.gpu.nvgpu::mx-bloom-reset)
  (dotimes (i 128) (setf (aref dev.gpu.nvgpu:*mx-3d-dirty* i) #xFFFF))
  (setq dev.gpu.nvgpu::*mx-3d-last-ch* #xFFFFFFFF
        dev.gpu.nvgpu:*mx-3d-dyn-dirty* 63
        dev.gpu.nvgpu:*mx-3d-pso-dirty* 1)
  (dev.gpu.nvgpu:mx-bump-all-gens)
  nil)

(defun soc-gpu-reset ()
  ;; a machine that has not run a channel yet has nothing in the puller: its registers get their defaults with each
  ;; channel's binding
  (when (/= *gpuchan-as* +gpuchan-no-as+) (maxwell-reset))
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
  "the puller incremented sync point ID: so does host1x"
  (declare (type (unsigned-byte 32) id))
  (if (< id +host1x-syncpts+)
      (th1x-incr *host1x* id)
      (when (gpuchan-say-once-p 0)
        (say 0 "nx gpu: a channel increments sync point " (udec id) ", past host1x's " (udec +host1x-syncpts+))))
  nil)

(defun mx-channel-held-p (ch)
  (declare (type (unsigned-byte 32) ch))
  (if (= (aref *gpuchan-on* ch) 0) 1 0))

(defun gpuchan-syncpts ()
  "the puller's copy of host1x's sync points"
  (let ((v (th1x-syncpt *host1x*)))
    (dotimes (i +host1x-syncpts+) (setf (aref *sp-val* i) (aref v i))))
  nil)

;;; ---- memory by the GPU's device address ----------------------------------------------------------

(defun gpuchan-pa (iova)
  "the physical address of the GPU's device address IOVA, +TMC-FAULT+ where the SMMU has none"
  (declare (type u64 iova))
  (tmc-translate-checked *mc* #xAAC iova +tmc-dir-compat+))

(defun gpuchan-read32 (iova)
  (declare (type u64 iova))
  (let ((pa (gpuchan-pa iova)))
    (declare (type u64 pa))
    (if (= pa +tmc-fault+) 0 (dev-dma-read32 pa))))

;;; ---- the page tables -----------------------------------------------------------------------------
;; the GM20B GMMU's two levels (gm20b.lisp, BAR1), read into the puller's GMMU when a channel's address space is not
;; the loaded one, or after an invalidate. An invalidate of the loaded one changes in the puller's GMMU only the pages
;; whose memory or kind is another now, for each change there drops what the presenter keeps of the page. The pages that
;; follow each other in both spaces with one kind are mapped as one range, and those that go as one too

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

(defun gpuchan-load-tables (va e0 e1 bigshift empty)
  "the directory entry of words E0 (its big pages of 2^BIGSHIFT bytes) and E1 (its small ones), from GPU address VA on:
   each page of 4 KiB that differs in the puller's GMMU. EMPTY 1: that has nothing there yet"
  (declare (type u64 va) (type u32 e0 e1 bigshift) (type u8 empty))
  (let* ((subshift (- bigshift 12))
         ;; bits 3-2: the big pages' table is whole, a half, a quarter or an eighth
         (nbig (if (= (ldb (byte 2 0) e0) 0) 0 (ash 1024 (- (ldb (byte 2 2) e0)))))
         (bigs (ash (the u64 (ldb (byte 28 4) e0)) 12)) (smalls (ash (the u64 (ldb (byte 28 4) e1)) 12))
         (bigs-pa +tmc-fault+) (smalls-pa +tmc-fault+) (big 0) (big-kind 0))
    (declare (type u32 subshift nbig big big-kind) (type u64 bigs smalls bigs-pa smalls-pa))
    (dotimes (i (ash 1024 subshift))
      (let ((b (ash i (- subshift))) (sub (ldb (byte subshift 0) i)) (at (+ va (ash (the u64 i) 12)))
            (pa +tmc-fault+) (kind 0))
        (declare (type u32 b sub kind) (type u64 at pa))
        (when (= sub 0)
          (setq big 0)
          (when (< b nbig)
            (when (= (logand b 511) 0) (setq bigs-pa (gpuchan-pa (+ bigs (* 8 (the u64 b))))))
            (unless (= bigs-pa +tmc-fault+)
              (setq big (dev-dma-read32 (+ bigs-pa (* 8 (logand b 511)))))
              (when (logbitp 0 big)
                (setq big-kind (ldb (byte 8 4) (dev-dma-read32 (+ bigs-pa (* 8 (logand b 511)) 4))))))))
        ;; a big page is the one that the GMMU takes, the small one under it shows where there is none
        (when (logbitp 0 big)
          (setq pa (gpuchan-pa (+ (ash (the u64 (ldb (byte 28 4) big)) 12) (ash (the u64 sub) 12))) kind big-kind))
        (when (/= (ldb (byte 2 0) e1) 0)
          (when (= (logand i 511) 0) (setq smalls-pa (gpuchan-pa (+ smalls (* 8 (the u64 i))))))
          (when (and (not (logbitp 0 big)) (/= smalls-pa +tmc-fault+))
            (let ((small (dev-dma-read32 (+ smalls-pa (* 8 (logand i 511))))))
              (declare (type u32 small))
              (when (logbitp 0 small)
                (setq pa (gpuchan-pa (ash (the u64 (ldb (byte 28 4) small)) 12))
                      kind (ldb (byte 8 4) (dev-dma-read32 (+ smalls-pa (* 8 (logand i 511)) 4))))))))
        (let ((was (if (= empty 1) 0 (gmmu-translate at))))
          (declare (type u64 was))
          (if (= pa +tmc-fault+)
              (when (/= was 0) (gpuchan-page at pa 0))
              (when (or (/= was pa) (/= (gmmu-kind at) kind)) (gpuchan-page at pa kind)))))))
  (gpuchan-run-end)
  nil)

(defun gpuchan-load-directory (as empty)
  "each entry of the directory AS that has a table, or had one at the last load"
  (declare (type u64 as) (type u8 empty))
  (setq *gpuchan-refused* 0 *gpuchan-pages* 0 *gpuchan-run-n* 0)
  (let* ((bigshift (if (logbitp 11 as) 16 17))
         (pdshift (+ bigshift 10))
         (pdb (logand as #xFFFFFFF000))
         (pa 0))
    (declare (type u32 bigshift pdshift) (type u64 pdb pa))
    (when (= empty 1)
      (gmmu-reset)
      (gmmu-set-big-page bigshift)
      (dotimes (i 16384) (setf (aref *gpuchan-pd-on* i) 0)))
    (dotimes (i (ash 1 (- 40 pdshift)))
      (when (= (logand i 511) 0) (setq pa (gpuchan-pa (+ pdb (* 8 (the u64 i))))))
      (let* ((e0 (if (= pa +tmc-fault+) 0 (dev-dma-read32 (+ pa (* 8 (logand i 511))))))
             (e1 (if (= pa +tmc-fault+) 0 (dev-dma-read32 (+ pa (* 8 (logand i 511)) 4))))
             (on (if (= (logior (ldb (byte 2 0) e0) (ldb (byte 2 0) e1)) 0) 0 1)))
        (declare (type u32 e0 e1) (type u8 on))
        (when (or (= on 1) (/= (aref *gpuchan-pd-on* i) 0))
          (gpuchan-load-tables (ash (the u64 i) pdshift) e0 e1 bigshift empty)
          (setf (aref *gpuchan-pd-on* i) on)))))
  nil)

(defun gpuchan-load-as (as)
  "the page tables of the directory AS (words 129 and 128 of an instance block) into the puller's GMMU"
  (declare (type u64 as))
  (let ((empty (if (and (= *gpuchan-loaded* 1) (= as *gpuchan-as*)) 0 1)))
    (declare (type u8 empty))
    ;; what the presenter has still to write goes to where the tables had it, and before they are read
    (mx-flush-all-targets)
    (setq *gpuchan-as* as *gpuchan-stale* 0 *gpuchan-loaded* 1)
    (gpuchan-load-directory as empty)
    ;; pages that came before others went may not have had room
    (when (and (= *gpuchan-refused* 1) (= empty 0)) (gpuchan-load-directory as 1)))
  (say 3 "nx gpu: the page tables at " (hex (logand as #xFFFFFFF000) 10) ": " (udec *gpuchan-pages*) " pages changed")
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

(defun gpuchan-schedule ()
  "which of the puller's channels may run, as the registers have it now; those whose binding ended are closed"
  (dotimes (i +channels+)
    (setf (aref *gpuchan-on* i) 0)
    (when (and (/= (aref *gpuchan-inst* i) 0)
               (/= (aref *gpuchan-inst* i) (tgm20b-ccsr (aref *gpuchan-id* i) 0)))
      (maxwell-channel-close i)
      (setf (aref *gpuchan-inst* i) 0)))
  (unless (logbitp 0 (tgm20b-read #x2630))
    (dotimes (i *gm20b-runlist-n*)
      (let* ((e (gpuchan-read32 (+ *gm20b-runlist* (* 8 (the u64 i)))))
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
         (userd (gpuchan-pa (logior (logand (gpuchan-read32 (+ inst 8)) #xFFFFFE00)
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

(defun gpuchan-run ()
  "every channel that may run runs until its work ends or waits"
  (when (logbitp 1 *gm20b-chan-event*) (setq *gpuchan-stale* 1))
  (setq *gm20b-chan-event* 0 *gpuchan-retry* 0)
  (gpuchan-schedule)
  (gpuchan-syncpts)
  (setq *maxwell-ticks* (floor (* *soc-us* 3072) 5))    ; 614.4 MHz, as nvdrv's in hle
  (dotimes (ch +channels+)
    (when (/= (aref *gpuchan-on* ch) 0)
      (gpuchan-fetch ch)
      (when (/= *mx-njobs* 0)
        ;; what waits of this address space sees its tables as they are now
        (when (/= *gpuchan-stale* 0) (gpuchan-load-as *gpuchan-as*))
        (maxwell-run *soc-us*))))
  (setq *gpuchan-next* (+ *soc-us* +gpuchan-poll-us+)
        ;; it may have written memory and raised host1x's line
        *soc-touch-gen* (wrap 64 (+ *soc-touch-gen* 1)))
  nil)

(declaim (inline gpuchan-waits-p))
(defun gpuchan-waits-p () (or (/= *mx-njobs* 0) (/= *gpuchan-retry* 0)))

(defun soc-gpu-advance ()
  "the GPU's part of SOC-ADVANCE"
  (when (or (logbitp 0 *gm20b-chan-event*) (and (gpuchan-waits-p) (>= *soc-us* *gpuchan-next*)))
    (gpuchan-run))
  nil)

(defun soc-gpu-next-us (us)
  "of the next US microseconds, how many can pass at once before the GPU has work: 0 after a doorbell"
  (declare (type u64 us))
  (cond ((logbitp 0 *gm20b-chan-event*) 0)
        ((gpuchan-waits-p) (if (>= *soc-us* *gpuchan-next*) 0 (min us (- *gpuchan-next* *soc-us*))))
        (t us)))
