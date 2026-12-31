;;;; puller.lisp - the GPU's channels: GPFIFO submissions queued, their pushbuffers decoded, each method to its place.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/gpu.c (pb_decode, method_call,
;;;; puller_method, process_semaphore_trigger, process_fence_action, gpu_park,
;;;; park_over, run_job, job_end; [SCARLETNX]), which is ported from Eden
;;;; (src/video_core/dma_pusher.cpp, src/video_core/engines/puller.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2025 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2021 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: 2022 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2019 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; A channel (+CHANNELS+ of them, by number: maxwell-channel-open gives a
;;;; channel its syncpoint's id, syncpt.lisp) has the decode state of its
;;;; pushbuffer (the header whose data words are still owed: a count can
;;;; run past the end of an entry into the next), the class bound to each
;;;; of its 8 subchannels, the puller's registers, and a wait (a park).
;;;;
;;;; A submission (maxwell-submit-begin, then maxwell-submit-entry for each
;;;; GPFIFO entry) queues a job: the entries, the syncpoint increments the
;;;; host adds at its end, and a fence it waits for first (a syncpoint id
;;;; and value, or +NO-SYNCPT+). (maxwell-run now) runs the queue in its
;;;; order: a job runs when its channel has no earlier job and no wait that
;;;; holds. A job runs its entries' words (read through the GPU's address
;;;; space, mmu.lisp) until its end or a wait. The run goes on, pass after
;;;; pass, while a job ends or a stream moves. NOW is the virtual time in
;;;; microseconds.
;;;;
;;;; Each word that is a method call goes to the puller (a method below
;;;; +PULLER-METHODS+) or to the engine bound to its subchannel:
;;;; (maxwell-method ch sub class method value last), which dispatch.lisp
;;;; defines from the engines' methods (src/isa/sm53/README.md). A test
;;;; may define it again, as a sink.
;;;;
;;;; The puller's methods: BIND_OBJECT binds the class (bits 15:0) to the
;;;; subchannel. SEMAPHORED runs its operation on the semaphore at the
;;;; address SEMAPHOREA/B hold with SEMAPHOREC's payload: ACQ (equal) and
;;;; ACQ_GEQ (a wrapping compare) wait; RELEASE writes the payload (4
;;;; bytes), or 16 bytes (the payload, 0, the GPU's timestamp
;;;; *MAXWELL-TICKS*); ACQ_AND and REDUCTION are not done (counted, said
;;;; once), as in ScarletNX. SYNCPOINTB increments its syncpoint, or waits
;;;; for it to reach SYNCPOINTA (a wrapping compare), on the syncpoints of
;;;; syncpt.lisp.
;;;;
;;;; A wait that nothing ends: the console raises an interrupt; here, as in
;;;; ScarletNX, the stream goes on after 2 seconds (of virtual time),
;;;; counted (*MX-TIMEOUTS*) and said once. A word of an entry whose page
;;;; is not mapped reads as 0 (counted, *MX-UNMAPPED*, said once).
;;;;
;;;; GPFIFO entries up to the first entry with SYNC are prefetched into a
;;;; fixed word pool at submission time (matching hardware and ScarletNX) so
;;;; host-thread CPU writes to a reused command ring cannot race with the GPU
;;;; thread; entries from the first SYNC onward (or when the pool is full)
;;;; are read live when the stream reaches them. A channel starts with no
;;;; class bound to any subchannel, as the hardware does; ScarletNX binds
;;;; NVN's five classes at the start.

(in-package :dev.gpu.nvgpu)

(defconstant +jobs+ 256)                ; ScarletNX's QUEUE_ROOM
(defconstant +job-entries+ 32768)       ; the queued jobs' GPFIFO entries
(defconstant +pb-pool+ (ash 1 20))      ; prefetched non-SYNC pushbuffer words (4 MiB)
(defconstant +park-semaphore+ 1)
(defconstant +park-syncpoint+ 2)
(defconstant +park-fence+ 3)
(defconstant +wait-limit-us+ 2000000)   ; ScarletNX's WAIT_LIMIT_NS

(declaim (type (simple-array (unsigned-byte 8) (128)) *mx-pb-mode* *mx-pb-sub* *mx-park* *mx-park-geq* *mx-held*)
         (type (simple-array (unsigned-byte 32) (128)) *mx-pb-method* *mx-pb-count* *mx-park-val*)
         (type (simple-array (unsigned-byte 64) (128)) *mx-park-addr* *mx-park-end*)
         (type (simple-array (unsigned-byte 32) (1024)) *mx-sub*)
         (type (simple-array (unsigned-byte 32) (8192)) *mx-puller*)
         (type (simple-array (unsigned-byte 32) (256)) *job-chan* *job-first* *job-n* *job-incs* *job-wait-id*
               *job-wait-val* *job-entry* *job-word* *job-pb-first* *job-pb-n*)
         (type (simple-array (unsigned-byte 8) (256)) *job-started* *job-sync-seen*)
         (type (simple-array (unsigned-byte 64) (32768)) *mx-ent*)
         (type (simple-array (unsigned-byte 32) (32768)) *mx-ent-off*)
         (type (simple-array (unsigned-byte 32) (1048576)) *mx-pb-pool*)
         (type (simple-array (unsigned-byte 32) (8)) *mx-said-class*)
         (type (unsigned-byte 32) *mx-njobs* *mx-nent* *mx-pb-used* *mx-nsaid*)
         (type (unsigned-byte 64) *mx-said*)
         (type (unsigned-byte 8) *mx-running* *mx-again*)
         (type (unsigned-byte 64) *maxwell-ticks* *mx-methods* *mx-unrun* *mx-jobs* *mx-wait-gen* *mx-unmapped* *mx-timeouts*
               *mx-skipped* *mx-words* *mx-now*))
(defparameter *mx-pb-mode* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-pb-sub* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-pb-method* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-pb-count* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-sub* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-puller* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-park* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-park-geq* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-park-val* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-park-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-park-end* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-held* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *job-chan* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-first* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-n* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-incs* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-wait-id* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-wait-val* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-entry* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-word* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-pb-first* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-pb-n* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *job-started* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *job-sync-seen* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mx-ent* (make-array 32768 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-ent-off* (make-array 32768 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-pb-pool* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-said-class* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-njobs* 0)
(defparameter *mx-nent* 0)
(defparameter *mx-pb-used* 0)
(defparameter *mx-nsaid* 0)
(defparameter *mx-said* 0)              ; bit i: message i said (64 at most; their numbers by file below)
(defparameter *mx-running* 0)
(defparameter *mx-again* 0)
(defparameter *maxwell-ticks* 0)        ; the GPU's timestamp: the system sets it before a run
(defparameter *mx-methods* 0)           ; method calls decoded
(defparameter *mx-unrun* 0)             ; of them, methods that act but are not described yet (defmx.lisp)
(defparameter *mx-jobs* 0)              ; jobs that ended
(defparameter *mx-wait-gen* 0)          ; mid-job semaphore/syncpoint/fence wait barriers crossed
(defparameter *mx-unmapped* 0)          ; words read or written at a GPU page not mapped
(defparameter *mx-timeouts* 0)          ; waits that nothing ended
(defparameter *mx-skipped* 0)           ; semaphore operations not done, old-mode headers
(defparameter *mx-words* 0)             ; words the streams read
(defparameter *mx-now* 0)               ; the NOW of the run (maxwell-run): an engine's method that waits reads it

(defmacro mx-sub-class (ch sub) `(aref *mx-sub* (+ (* ,ch 8) ,sub)))
(defmacro mx-puller (ch m) `(aref *mx-puller* (+ (* ,ch 64) ,m)))
(defmacro mx-parked (ch) `(aref *mx-park* ,ch))

(defun mx-say-once (bit)
  "T the first time message BIT comes. The bits: 0 tic.lisp's, 1 to 8 the puller's, 9, 10 and 31 m3d.lisp's, 11 dma.lisp's, 12 to 16
   the refusals (MX-REFUSE-ONCE), 17 the GMMU's refused access, 18 and 19 compute.lisp's (the GA10F's), 20 to 23
   macro-mme2.lisp's, 24 to 27 report.lisp's, 28 and 29 tic.lisp's, 32 to 41, 47 and 61 draw.lisp's, 42 to 44 blit.lisp's,
   45 compute.lisp's, 46 a draw not drawn (src/sys/nx/gpudraw.lisp, gpupresent.lisp), 48 to 55 tic.lisp's, 56 to 59 a texture
   refused there (56 + its reason), 60 gpudraw.lisp's fragment units 16 to 19, 62 and 63 src/sys/nx/raster.lisp's,
   30 src/isel/mxgfx.lisp's; free: none"
  (declare (type (unsigned-byte 8) bit))
  (if (logbitp bit *mx-said*) nil (progn (setq *mx-said* (logior *mx-said* (ash 1 bit))) t)))

;;; ---- memory through the GPU's address space ------------------------------------------------------------------

(defun mx-unmapped (gva)
  (declare (type (unsigned-byte 64) gva))
  (setq *mx-unmapped* (+ *mx-unmapped* 1))
  (when (mx-say-once 1) (say 0 "maxwell: an access at GPU address 0x" (hex gva 10) ", which is not mapped"))
  nil)

;; the GMMU's hooks (mmu.lisp, src/core/pt.lisp): the fine form's fault, the sparse form's miss. An access the
;; GMMU refuses is counted and said once, and a read gives 0
(defun mx-gmmu-fault (gva access level reason)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 8) access level reason) (ignore access level))
  (if (= reason +pt-not-present+)
      (mx-unmapped gva)
      (progn (setq *mx-unmapped* (+ *mx-unmapped* 1))
             (when (mx-say-once 17)
               (say 0 "maxwell: an access at GPU address 0x" (hex gva 10) ", which its PTE does not allow"))))
  0)

(defun mx-gmmu-miss (gva access)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 8) access) (ignore access))
  (mx-unmapped gva)
  0)

(defun mx-read32 (gva)
  (declare (type (unsigned-byte 64) gva))
  (if (and (<= #x1000000 gva) (< gva #x1000300) (= (gmmu-translate gva) 0))
      (maxwell-syncpt-read (ash (- gva #x1000000) -2))
      (pt-read gmmu 32 gva)))

(defconstant +mx-sem-shadow-cap+ 64)
(declaim (type (simple-array (unsigned-byte 64) (64)) *mx-sem-shadow-gva* *mx-sem-shadow-pa* *mx-sem-shadow-wclock*)
         (type (simple-array (unsigned-byte 32) (64)) *mx-sem-shadow-val*)
         (type (simple-array (unsigned-byte 8) (64)) *mx-sem-shadow-bytes*)
         (type (unsigned-byte 32) *mx-sem-shadow-next* *mx-sem-shadow-live*)
         (type (unsigned-byte 64) *mx-sem-shadow-hits*
               *mx-sem-shadow-gva-lo* *mx-sem-shadow-gva-hi*
               *mx-sem-shadow-pa-lo* *mx-sem-shadow-pa-hi*))
(defparameter *mx-sem-shadow-gva*    (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-sem-shadow-pa*     (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-sem-shadow-wclock* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-sem-shadow-val*    (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mx-sem-shadow-bytes*  (make-array 64 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *mx-sem-shadow-next*   0)
(defparameter *mx-sem-shadow-live*   0)
(defparameter *mx-sem-shadow-hits*   0)
(defparameter *mx-sem-shadow-gva-lo* #xFFFFFFFFFFFFFFFF)
(defparameter *mx-sem-shadow-gva-hi* 0)
(defparameter *mx-sem-shadow-pa-lo*  #xFFFFFFFFFFFFFFFF)
(defparameter *mx-sem-shadow-pa-hi*  0)

(defun mx-sem-shadow-reset ()
  "Clear the Maxwell GPU-to-GPU semaphore shadow table."
  (dotimes (i +mx-sem-shadow-cap+)
    (setf (aref *mx-sem-shadow-gva* i) 0
          (aref *mx-sem-shadow-pa* i) 0
          (aref *mx-sem-shadow-wclock* i) 0
          (aref *mx-sem-shadow-val* i) 0
          (aref *mx-sem-shadow-bytes* i) 0))
  (setq *mx-sem-shadow-next* 0
        *mx-sem-shadow-live* 0
        *mx-sem-shadow-hits* 0
        *mx-sem-shadow-gva-lo* #xFFFFFFFFFFFFFFFF
        *mx-sem-shadow-gva-hi* 0
        *mx-sem-shadow-pa-lo*  #xFFFFFFFFFFFFFFFF
        *mx-sem-shadow-pa-hi*  0)
  nil)

(defun mx-sem-shadow-invalidate-pa-range (pa bytes)
  "Invalidate any GPU semaphore shadow entry overlapping wide PA span [PA, PA + BYTES)."
  (declare (type (unsigned-byte 64) pa bytes))
  (when (and (> *mx-sem-shadow-live* 0) (> pa 0) (> bytes 0))
    (let ((end (if (> bytes (- #xFFFFFFFFFFFFFFFF pa)) #xFFFFFFFFFFFFFFFF (+ pa bytes))))
      (declare (type (unsigned-byte 64) end))
      (when (and (< pa *mx-sem-shadow-pa-hi*) (> end *mx-sem-shadow-pa-lo*))
        (dotimes (i +mx-sem-shadow-cap+)
          (let ((sp (aref *mx-sem-shadow-pa* i)))
            (declare (type (unsigned-byte 64) sp))
            (when (/= sp 0)
              (let ((sb (the (unsigned-byte 64) (aref *mx-sem-shadow-bytes* i))))
                (declare (type (unsigned-byte 64) sb))
                (when (if (>= pa sp) (< (- pa sp) sb) (< (- sp pa) bytes))
                  (setf (aref *mx-sem-shadow-gva* i) 0
                        (aref *mx-sem-shadow-pa* i) 0
                        (aref *mx-sem-shadow-bytes* i) 0)
                  (when (> *mx-sem-shadow-live* 0)
                    (setq *mx-sem-shadow-live* (- *mx-sem-shadow-live* 1))))))))
        (when (= *mx-sem-shadow-live* 0)
          (setq *mx-sem-shadow-gva-lo* #xFFFFFFFFFFFFFFFF
                *mx-sem-shadow-gva-hi* 0
                *mx-sem-shadow-pa-lo*  #xFFFFFFFFFFFFFFFF
                *mx-sem-shadow-pa-hi*  0)))))
  nil)

(defun mx-sem-shadow-invalidate-range (gva bytes)
  "Invalidate any GPU semaphore shadow entry overlapping GPU VA span [GVA, GVA + BYTES) or its PA aliases."
  (declare (type (unsigned-byte 64) gva bytes))
  (when (and (> *mx-sem-shadow-live* 0) (> bytes 0))
    (let ((end (if (> bytes (- #xFFFFFFFFFFFFFFFF gva)) #xFFFFFFFFFFFFFFFF (+ gva bytes))))
      (declare (type (unsigned-byte 64) end))
      (when (and (< gva *mx-sem-shadow-gva-hi*) (> end *mx-sem-shadow-gva-lo*))
        (dotimes (i +mx-sem-shadow-cap+)
          (let ((sg (aref *mx-sem-shadow-gva* i)))
            (declare (type (unsigned-byte 64) sg))
            (when (/= sg 0)
              (let ((sb (the (unsigned-byte 64) (aref *mx-sem-shadow-bytes* i))))
                (declare (type (unsigned-byte 64) sb))
                (when (if (>= gva sg) (< (- gva sg) sb) (< (- sg gva) bytes))
                  (setf (aref *mx-sem-shadow-gva* i) 0
                        (aref *mx-sem-shadow-pa* i) 0
                        (aref *mx-sem-shadow-bytes* i) 0)
                  (when (> *mx-sem-shadow-live* 0)
                    (setq *mx-sem-shadow-live* (- *mx-sem-shadow-live* 1))))))))
        (when (= *mx-sem-shadow-live* 0)
          (setq *mx-sem-shadow-gva-lo* #xFFFFFFFFFFFFFFFF
                *mx-sem-shadow-gva-hi* 0
                *mx-sem-shadow-pa-lo*  #xFFFFFFFFFFFFFFFF
                *mx-sem-shadow-pa-hi*  0)))
      (when (and (> *mx-sem-shadow-live* 0) (> gva 0))
        (let ((cur gva))
          (declare (type (unsigned-byte 64) cur))
          (loop while (and (< cur end) (> *mx-sem-shadow-live* 0)) do
            (let* ((rem (- end cur))
                   (run (gmmu-translate-run cur rem))
                   (rpa (ldb (byte 39 0) run))
                   (rlen (ldb (byte 64 64) run))
                   (step (if (> rlen 0) (min rlen rem) (min (- #x1000 (logand cur #xFFF)) rem))))
              (declare (type (unsigned-byte 64) rem rpa rlen step) (type (unsigned-byte 128) run))
              (when (> rpa 0)
                (mx-sem-shadow-invalidate-pa-range rpa step))
              (setq cur (wrap 64 (+ cur step)))))))))
  nil)

(defun mx-sem-shadow-record (gva val bytes)
  "Record a GPU-queued semaphore release (GVA -> VAL, BYTES in {4, 16}) in the shadow table."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) val bytes))
  (let ((pa (gmmu-translate gva))
        (span (if (> bytes 4) 16 4)))
    (declare (type (unsigned-byte 64) pa) (type (unsigned-byte 8) span))
    (mx-sem-shadow-invalidate-range gva (the (unsigned-byte 64) span))
    (when (/= pa 0)
      (mx-sem-shadow-invalidate-pa-range pa (the (unsigned-byte 64) span))
      (let ((slot +mx-sem-shadow-cap+))
        (declare (type (unsigned-byte 32) slot))
        (dotimes (i +mx-sem-shadow-cap+)
          (when (= (aref *mx-sem-shadow-gva* i) 0)
            (setq slot i)
            (return)))
        (if (= slot +mx-sem-shadow-cap+)
            (setq slot (logand *mx-sem-shadow-next* 63)
                  *mx-sem-shadow-next* (logand (+ *mx-sem-shadow-next* 1) 63))
            (setq *mx-sem-shadow-live* (+ *mx-sem-shadow-live* 1)))
        (setf (aref *mx-sem-shadow-gva* slot) gva
              (aref *mx-sem-shadow-pa* slot) pa
              (aref *mx-sem-shadow-wclock* slot) (core:host-wmem-watch-clock)
              (aref *mx-sem-shadow-val* slot) val
              (aref *mx-sem-shadow-bytes* slot) span)
        (let ((gend (if (> span (- #xFFFFFFFFFFFFFFFF gva)) #xFFFFFFFFFFFFFFFF (+ gva span)))
              (pend (if (> span (- #xFFFFFFFFFFFFFFFF pa)) #xFFFFFFFFFFFFFFFF (+ pa span))))
          (declare (type (unsigned-byte 64) gend pend))
          (when (< gva *mx-sem-shadow-gva-lo*) (setq *mx-sem-shadow-gva-lo* gva))
          (when (> gend *mx-sem-shadow-gva-hi*) (setq *mx-sem-shadow-gva-hi* gend))
          (when (< pa *mx-sem-shadow-pa-lo*) (setq *mx-sem-shadow-pa-lo* pa))
          (when (> pend *mx-sem-shadow-pa-hi*) (setq *mx-sem-shadow-pa-hi* pend))))))
  nil)

(defun mx-sem-shadow-met-p (gva val geq)
  "Return T when GVA has a valid, uninvalidated GPU semaphore shadow entry satisfying (= cur val) or
   wrapping GEQ (when GEQ=1), avoiding a CPU readback stall; returns NIL otherwise."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) val) (type (unsigned-byte 8) geq))
  (when (or (= *mx-sem-shadow-live* 0) (= gva 0)
            (< gva *mx-sem-shadow-gva-lo*) (>= gva *mx-sem-shadow-gva-hi*))
    (return-from mx-sem-shadow-met-p nil))
  (dotimes (i +mx-sem-shadow-cap+ nil)
    (when (= (aref *mx-sem-shadow-gva* i) gva)
      (let ((pa (aref *mx-sem-shadow-pa* i))
            (wc (aref *mx-sem-shadow-wclock* i)))
        (declare (type (unsigned-byte 64) pa wc))
        ;; Invalidate on GMMU remap/unmap, wclock==0 (in-flight fault/saturated), or host-wmem-watch write.
        (when (or (= pa 0)
                  (= wc 0)
                  (/= (gmmu-translate gva) pa)
                  (and (/= (core:host-wmem-watch-clock) wc)
                       (/= (core:host-wmem-watch-written-since-p pa 4 wc) 0)))
          (setf (aref *mx-sem-shadow-gva* i) 0
                (aref *mx-sem-shadow-pa* i) 0
                (aref *mx-sem-shadow-bytes* i) 0)
          (when (> *mx-sem-shadow-live* 0)
            (setq *mx-sem-shadow-live* (- *mx-sem-shadow-live* 1)))
          (when (= *mx-sem-shadow-live* 0)
            (setq *mx-sem-shadow-gva-lo* #xFFFFFFFFFFFFFFFF
                  *mx-sem-shadow-gva-hi* 0
                  *mx-sem-shadow-pa-lo*  #xFFFFFFFFFFFFFFFF
                  *mx-sem-shadow-pa-hi*  0))
          (return-from mx-sem-shadow-met-p nil))
        (let ((cur (aref *mx-sem-shadow-val* i)))
          (declare (type (unsigned-byte 32) cur))
          (when (if (= geq 1) (not (logbitp 31 (wrap 32 (- cur val)))) (= cur val))
            (setq *mx-sem-shadow-hits* (wrap 64 (+ *mx-sem-shadow-hits* 1)))
            (return-from mx-sem-shadow-met-p t))
          (return-from mx-sem-shadow-met-p nil))))))

(declaim (notinline mx-wrote mx-wrote-dense mx-before-cb-write mx-before-sem-write mx-cpu-mem-will-write mx-cpu-mem-wrote mx-before-read mx-try-gpu-blit mx-try-gpu-vic mx-try-gpu-vic-multi mx-vic-slot-reset mx-vic-slot-add mx-nvdec-publish mx-nvdec-invalidate-ch mx-flush-targets mx-flush-all-targets mx-gpuown-mbox-drain mx-vk-const-word mx-invalidate-shader-cache mx-try-gpu-semaphore mx-async-cwb-poll mx-async-cwb-reset mx-async-cwb-drain-all mx-async-cwb-drain-range mx-async-cwb-before-write mx-async-cwb-try-defer-syncpt mx-async-cwb-pending-count))
(declaim (type (unsigned-byte 64) *mx-sem-gpu-writes*))
(defparameter *mx-sem-gpu-writes* 0)

(defun mx-async-cwb-pending-count ()
  "Number of pending tickets in the async CWB readback + deferred semaphore ring (overridden by NX presenter)."
  (declare (values (unsigned-byte 32)))
  0)

(defun mx-async-cwb-poll ()
  "Non-blocking poll of completed async CWB readback + deferred semaphore tickets (overridden by NX presenter)."
  nil)

(defun mx-async-cwb-reset ()
  "Reset async CWB readback + deferred semaphore ring state (overridden by NX presenter)."
  nil)

(defun mx-async-cwb-drain-all ()
  "Blocking drain of all pending async CWB readback + deferred semaphore tickets (overridden by NX presenter)."
  nil)

(defun mx-async-cwb-drain-range (gva bytes)
  "Blocking drain of any pending async CWB / deferred semaphore ticket overlapping [GVA, GVA + BYTES)."
  (declare (type (unsigned-byte 64) gva bytes) (ignore gva bytes))
  nil)

(defun mx-async-cwb-before-write (gva bytes)
  "Pre-write drain of any pending async CWB / deferred semaphore ticket overlapping [GVA, GVA + BYTES)."
  (declare (type (unsigned-byte 64) gva bytes) (ignore gva bytes))
  nil)

(defun mx-async-cwb-try-defer-syncpt (sid)
  "Defer syncpoint SID increment behind pending async CWB / semaphore tickets -> 1 if deferred, 0 to increment now."
  (declare (type (unsigned-byte 32) sid) (ignore sid))
  0)

(defun mx-try-gpu-semaphore (a lo hi four-words)
  "Host-presenter override hook for async GPU completion semaphore & timestamp release -> 1 on GPU, 0 on CPU fallback."
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) lo hi four-words)
           (ignore a lo hi four-words))
  0)
(defun mx-wrote (gva bytes &optional (pre 0))
  "BYTES bytes from GPU address GVA were written by an engine (or PRE=1 for pre-write async CWB drain).
   Here invalidates the semaphore shadow only: a consumer of the GPU's writes (src/sys/nx/gpudraw.lisp) defines it again"
  (declare (type (unsigned-byte 64) gva bytes) (type (unsigned-byte 8) pre))
  (when (= pre 1)
    (mx-async-cwb-before-write gva bytes)
    (return-from mx-wrote nil))
  (mx-sem-shadow-invalidate-range gva bytes)
  nil)

(defun mx-wrote-dense (gva bytes)
  "BYTES bytes from GPU address GVA were densely and contiguously overwritten by an engine.
   Default falls back to mx-wrote; presenters override to prune covered CWB windows before invalidation."
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-wrote gva bytes))

(defun mx-before-cb-write (gva bytes)
  "BYTES bytes from GPU address GVA are about to be written by LOAD_CONSTANT_BUFFER / mx-3d-cb-burst.
   Returns 1 if an overlapping GPU-resident writeback was pruned/flushed (forcing dirty/invalidation even
   when the written value matches WMEM), else 0. Overridden in gpudraw.lisp / gpupresent.lisp."
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-sem-shadow-invalidate-range gva bytes)
  0)

(defun mx-before-sem-write (gva bytes)
  "Prepare [GVA, GVA + BYTES) for a full CPU semaphore overwrite: invalidate semaphore shadow and prune
   completely covered CWB ranges (only reading back partial overlaps/dirty RTs). Overridden in gpudraw/gpupresent."
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-sem-shadow-invalidate-range gva bytes)
  (mx-before-read gva bytes)
  nil)

(defun mx-cpu-mem-will-write (cpu-va bytes)
  "BYTES bytes from guest CPU address CPU-VA are about to be written by a host1x engine (NVDEC/VIC). Here nothing:
   src/sys/nx/gpuwb.lisp defines it again to flush overlapping GPU writebacks before guest WMEM is overwritten."
  (declare (type (unsigned-byte 64) cpu-va bytes) (ignorable cpu-va bytes))
  nil)

(defun mx-cpu-mem-wrote (cpu-va bytes)
  "BYTES bytes from guest CPU address CPU-VA were written by a host1x engine (NVDEC/VIC). Here nothing:
   src/sys/nx/gpuwb.lisp defines it again to invalidate aliased GPU caches."
  (declare (type (unsigned-byte 64) cpu-va bytes) (ignorable cpu-va bytes))
  nil)

(defun mx-before-read (gva bytes)
  "BYTES bytes from GPU address GVA are about to be read. Here nothing: src/sys/nx/gpudraw.lisp defines it again
   to write back any dirty render target overlapping [GVA, GVA + BYTES)"
  (declare (type (unsigned-byte 64) gva bytes) (ignorable gva bytes))
  nil)

(defun mx-try-gpu-blit (sbase dbase daddr sspan dspan sfmt dfmt sp dp sbh dbh spitch dpitch sw sh dsw dsh
                        dx dy dw dh sx sy sw-r sh-r dlayer linear flip-h flip-v)
  "Try to execute a 2D engine blit directly GPU-to-GPU via core:gfx COPY-IMAGE -> 1 if handled, 0 to fall back to CPU.
   Here 0: src/sys/nx/gpuwb.lisp defines it again for GPU presenters."
  (declare (type (unsigned-byte 64) sbase dbase daddr sspan dspan)
           (type (unsigned-byte 32) sfmt dfmt sp dp sbh dbh spitch dpitch sw sh dsw dsh dx dy dw dh sx sy sw-r sh-r dlayer)
           (type (unsigned-byte 8) linear flip-h flip-v)
           (ignorable sbase dbase daddr sspan dspan sfmt dfmt sp dp sbh dbh spitch dpitch sw sh dsw dsh dx dy dw dh sx sy sw-r sh-r dlayer linear flip-h flip-v))
  0)

(declaim (type (unsigned-byte 64) *mx-vic-gpu-jobs*))
(defparameter *mx-vic-gpu-jobs* 0)

(defun mx-try-gpu-vic (w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                       y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                       sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                       m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23
                       preserve-dst)
  "Try to execute a VIC NV12/NV21 -> RGBA8/BGRA8 composition job via shared grv compute -> 1 if handled, 0 for CPU.
   Here 0: src/sys/nx/gpuwb.lisp defines it again for GPU presenters (Vulkan and DX12)."
  (declare (type (unsigned-byte 64) src-y-ea src-uv-ea dst-ea)
           (type (unsigned-byte 32) w h src-y-lim src-uv-lim dst-lim y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                 sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst)
           (ignorable w h src-y-ea src-y-lim src-uv-ea src-uv-lim dst-ea dst-lim
                      y-pitch uv-pitch dst-pitch src-bh dst-bh flags
                      sx0 sy0 dx0 dy0 mat-en msh alpha8 clo chi
                      m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23 preserve-dst))
  0)

(defun mx-vic-slot-reset ()
  "Reset staged multi-slot VIC descriptor count -> NIL. Overridden in src/sys/nx/gpuwb.lisp."
  nil)

(defun mx-vic-slot-add (dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim
                        y-pitch uv-pitch src-bh vu mat-en msh blend alpha10 clo chi
                        m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
  "Stage one VIC slot (0..7) for MX-TRY-GPU-VIC-MULTI -> slot count or 0. Overridden in src/sys/nx/gpuwb.lisp."
  (declare (type (unsigned-byte 64) y-ea uv-ea)
           (type (unsigned-byte 32) dx0 dy0 dw dh sx0 sy0 sw sh y-lim uv-lim y-pitch uv-pitch src-bh vu
                 mat-en msh blend alpha10 clo chi
                 m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23)
           (ignorable dx0 dy0 dw dh sx0 sy0 sw sh y-ea y-lim uv-ea uv-lim y-pitch uv-pitch src-bh vu
                      mat-en msh blend alpha10 clo chi
                      m00 m01 m02 m03 m10 m11 m12 m13 m20 m21 m22 m23))
  0)

(defun mx-try-gpu-vic-multi (tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim
                             dst-y-pitch dst-uv-pitch dst-bh flags
                             bg0 bg1 bg2 bg3 preserve-dst)
  "Try to execute a multi-slot (0..7) / NV12-output VIC job on GPU -> 1 if handled, 0 for CPU.
   Here 0: src/sys/nx/gpuwb.lisp defines it again for GPU presenters (Vulkan and DX12)."
  (declare (type (unsigned-byte 64) dst-y-ea dst-uv-ea)
           (type (unsigned-byte 32) tx0 ty0 tx1 ty1 dst-y-lim dst-uv-lim dst-y-pitch dst-uv-pitch dst-bh flags
                 bg0 bg1 bg2 bg3 preserve-dst)
           (ignorable tx0 ty0 tx1 ty1 dst-y-ea dst-y-lim dst-uv-ea dst-uv-lim dst-y-pitch dst-uv-pitch dst-bh flags
                      bg0 bg1 bg2 bg3 preserve-dst))
  0)

(defun mx-nvdec-publish (luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch)
  "Stage a decoded NVDEC NV12 frame in GPU VRAM for NVDEC -> VIC handoff -> slot1 or 0.
   Here 0: src/sys/nx/gpuwb.lisp defines it again for GPU presenters (Vulkan and DX12)."
  (declare (type (unsigned-byte 64) luma-ea chroma-ea)
           (type (unsigned-byte 32) luma-lim chroma-lim y-pitch uv-pitch bh ch)
           (ignorable luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch))
  0)

(defun mx-nvdec-invalidate-ch (ch)
  "Invalidate cached GPU-resident NVDEC frames belonging to channel CH. Overridden in src/sys/nx/gpuwb.lisp."
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  nil)

(declaim (notinline mx-flush-targets-needed-p))
(defun mx-flush-targets-needed-p ()
  "T when pending I2M writes, CPU-visible writebacks, dirty render targets, or zpass queries require MX-FLUSH-TARGETS.
   Here (or (/= *MX-I2M-PENDING* 0) (> *MX-ZPASS-N* 0)): src/sys/nx/gpudraw.lisp and gpupresent.lisp override it."
  (or (/= *mx-i2m-pending* 0) (> *mx-zpass-n* 0)))

(declaim (notinline mx-syncpt-bump-coherence))
(defun mx-syncpt-bump-coherence ()
  "Bump texture-cache / barrier coherence counters on syncpoint wait when MX-FLUSH-TARGETS is skipped.
   Here NIL: src/sys/nx/gpudraw.lisp and gpupresent.lisp override it for GPU presenters."
  nil)

(defun mx-flush-targets ()
  "write every CPU-uncached dirty render target back to guest memory. Here nothing: src/sys/nx/gpudraw.lisp defines it again"
  nil)

(defun mx-flush-all-targets ()
  "write every dirty render target (including GPU-resident pools) back to guest memory for software consumers"
  (mx-flush-targets)
  nil)

(declaim (notinline mx-gpuown-rest))
(defun mx-gpuown-rest ()
  "before a page's fault takes a target back: whoever works at the presenter on another thread has ended. Here nobody does"
  nil)

(defun mx-gpuown-mbox-drain ()
  "drain any pending guest-CPU wide-memory page fault posted to the GPU-thread mailbox: overridden by gpuwb.lisp"
  nil)

;; the guest's memory that the card alone sees: the pools whose flags say that the CPU has no access, or that it says when
;; it has written (src/sys/nx/nvn/pool.lisp adds and removes them as it maps)
(declaim (type gfx-ranges *mx-resident*)
         (type (unsigned-byte 64) *mx-res-last-base* *mx-res-last-end*))
(defparameter *mx-resident* (make-gfx-ranges))
(defparameter *mx-res-last-base* 0)
(defparameter *mx-res-last-end* 0)
(declaim (type u8 *mx-res-said*))
(defparameter *mx-res-said* 0)
(define-run-variables *mx-res-said*)

(defun mx-gpu-resident-reset ()
  "clear all GPU-resident pool ranges"
  (setq *mx-res-last-base* 0
        *mx-res-last-end* 0)
  (gfx-ranges-clear *mx-resident*)
  nil)

(defun mx-gpu-resident-add (gva size)
  "record [GVA, GVA + SIZE) as GPU-resident (CPU_NO_ACCESS or explicit-invalidate CPU_CACHED)"
  (declare (type (unsigned-byte 64) gva size))
  (setq *mx-res-last-base* 0
        *mx-res-last-end* 0)
  (when (and (> size 0) (/= (mx-valid-va-p gva) 0))
    (let ((end (wrap 64 (+ gva size))))
      (declare (type (unsigned-byte 64) end))
      (when (and (> end gva) (= (gfx-ranges-add *mx-resident* gva end) 0) (if (logbitp 0 *mx-res-said*) nil (progn (setq *mx-res-said* (logior *mx-res-said* 1)) t)))
        (say 0 "maxwell: the GPU-resident ranges are " (dec +gfx-ranges-max+) ", all in use: 0x" (hex gva 10) " of 0x"
             (hex size 8) " bytes is treated as CPU-visible (the first; the others are not said)"))))
  nil)

(defun mx-gpu-resident-remove (gva size)
  "remove or trim [GVA, GVA + SIZE) from the GPU-resident range table"
  (declare (type (unsigned-byte 64) gva size))
  (setq *mx-res-last-base* 0
        *mx-res-last-end* 0)
  (when (> size 0)
    (let ((end (wrap 64 (+ gva size))))
      (declare (type (unsigned-byte 64) end))
      (when (and (> end gva) (= (gfx-ranges-remove *mx-resident* gva end) 0) (if (logbitp 1 *mx-res-said*) nil (progn (setq *mx-res-said* (logior *mx-res-said* 2)) t)))
        (say 0 "maxwell: the GPU-resident ranges are " (dec +gfx-ranges-max+) ", all in use: removing 0x" (hex gva 10)
             " of 0x" (hex size 8) " cuts one in two, and the part above is dropped too (the first)"))))
  nil)

(defun mx-gpu-resident-p (gva)
  "1 when GVA falls inside a registered GPU-resident range, else 0"
  (declare (type (unsigned-byte 64) gva))
  (gfx-ranges-has *mx-resident* gva))

(defun mx-gpu-resident-span-p (gva bytes)
  "1 when the entire span [GVA, GVA + BYTES) is contained inside a registered GPU-resident range, else 0"
  (declare (type (unsigned-byte 64) gva bytes))
  (when (or (= bytes 0) (> bytes (- #xFFFFFFFFFFFFFFFF gva)))
    (return-from mx-gpu-resident-span-p 0))
  (let ((end (+ gva bytes)))
    (declare (type (unsigned-byte 64) end))
    (when (and (<= *mx-res-last-base* gva) (<= end *mx-res-last-end*))
      (return-from mx-gpu-resident-span-p 1))
    (let ((n (grs-n *mx-resident*)))
      (declare (type (unsigned-byte 32) n))
      (when (= n 0)
        (return-from mx-gpu-resident-span-p 0))
      (let ((bases (grs-base *mx-resident*))
            (ends (grs-end *mx-resident*)))
        (when (or (< gva (aref bases 0)) (> end (aref ends (- n 1))))
          (return-from mx-gpu-resident-span-p 0))
        (let ((lo 0) (hi n))
          (declare (type (unsigned-byte 32) lo hi))
          (loop while (< lo hi) do
            (let ((mid (ash (+ lo hi) -1)))
              (declare (type (unsigned-byte 32) mid))
              (if (> (aref ends mid) gva)
                  (setq hi mid)
                  (setq lo (+ mid 1)))))
          (if (and (< lo n) (<= (aref bases lo) gva) (<= end (aref ends lo)))
              (progn
                (setq *mx-res-last-base* (aref bases lo)
                      *mx-res-last-end* (aref ends lo))
                1)
              0))))))

;; Active mapped NVN memory pool GPU VA ranges (base + pool size) for indexed indirect IB span resolution.
(declaim (type gfx-ranges *mx-pool-ranges*))
(defparameter *mx-pool-ranges* (make-gfx-ranges))

(defun mx-pool-range-reset ()
  "Clear all tracked NVN memory pool GPU VA ranges."
  (gfx-ranges-clear *mx-pool-ranges*)
  nil)

(defun mx-pool-range-add (gva size)
  "Record mapped memory pool span [GVA, GVA + SIZE) for indirect index-buffer span queries."
  (declare (type (unsigned-byte 64) gva size))
  (when (and (> size 0) (/= (mx-valid-va-p gva) 0))
    (let ((end (wrap 64 (+ gva size))))
      (declare (type (unsigned-byte 64) end))
      (when (> end gva)
        (gfx-ranges-add *mx-pool-ranges* gva end))))
  nil)

(defun mx-pool-range-remove (gva size)
  "Remove or trim [GVA, GVA + SIZE) from the tracked memory pool range table."
  (declare (type (unsigned-byte 64) gva size))
  (when (> size 0)
    (let ((end (wrap 64 (+ gva size))))
      (declare (type (unsigned-byte 64) end))
      (when (> end gva)
        (gfx-ranges-remove *mx-pool-ranges* gva end))))
  nil)

(defun mx-pool-span-from (gva)
  "Remaining contiguous mapped byte span from GVA to the end of its tracked memory pool range, or 0."
  (declare (type (unsigned-byte 64) gva))
  (when (= gva 0) (return-from mx-pool-span-from 0))
  (let* ((n (grs-n *mx-pool-ranges*))
         (bases (grs-base *mx-pool-ranges*))
         (ends (grs-end *mx-pool-ranges*))
         (lo 0)
         (hi n))
    (declare (type (unsigned-byte 32) n lo hi))
    (loop while (< lo hi) do
      (let ((mid (ash (+ lo hi) -1)))
        (declare (type (unsigned-byte 32) mid))
        (if (> (aref ends mid) gva)
            (setq hi mid)
            (setq lo (+ mid 1)))))
    (if (and (< lo n) (<= (aref bases lo) gva) (< gva (aref ends lo)))
        (- (aref ends lo) gva)
        0)))

;;; ---- page-bloom filters for mx-wrote fast-path rejection ---------------------------------------------------------

(defconstant +mx-bloom-words+ 4096)
(defconstant +mx-bloom-mask+ #x3FFFF)
(defconstant +mx-bloom-shift+ 14)
(defconstant +mx-bloom-max-bytes+ (* 16 1024 1024))

(declaim (type (simple-array (unsigned-byte 64) (#.+mx-bloom-words+))
               *mx-tex-gva-bloom* *mx-tex-pa-bloom* *mx-rt-gva-bloom*)
         (type (unsigned-byte 32) *mx-tex-bloom-n* *mx-rt-bloom-n*)
         (type (unsigned-byte 8) *mx-tex-pa-bloom-dirty*)
         (type (simple-array (unsigned-byte 64) (9)) *mx-rt-last-addr* *mx-rt-last-span*))
(defparameter *mx-tex-gva-bloom* (make-array +mx-bloom-words+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-tex-pa-bloom* (make-array +mx-bloom-words+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-rt-gva-bloom* (make-array +mx-bloom-words+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-tex-bloom-n* 0)
(defparameter *mx-rt-bloom-n* 0)
(declaim (type (unsigned-byte 8) *mx-tex-apart*))
(defparameter *mx-tex-apart* 0 "1: no page of a render target touches the texture that was resolved last")
(defparameter *mx-tex-pa-bloom-dirty* 0)
(defparameter *mx-rt-last-addr* (make-array 9 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mx-rt-last-span* (make-array 9 :element-type '(unsigned-byte 64) :initial-element 0))

(defun mx-bloom-set-range (arr base bytes)
  "the pages of [BASE, BASE + BYTES) into the filter ARR -> 1 when one of them was not in it yet, else 0"
  (declare (type (simple-array (unsigned-byte 64) (#.+mx-bloom-words+)) arr)
           (type (unsigned-byte 64) base bytes))
  (let ((new 0))
    (declare (type (unsigned-byte 8) new))
    (when (> bytes 0)
      (let* ((p0 (ash base (- +mx-bloom-shift+)))
             (end (wrap 64 (+ base bytes -1)))
             (p1 (ash end (- +mx-bloom-shift+)))
             (max-pages (* +mx-bloom-words+ 64))
             (n (if (>= p1 p0)
                    (min (+ (- p1 p0) 1) max-pages)
                    max-pages)))
        (declare (type (unsigned-byte 64) p0 end p1 max-pages n))
        (dotimes (k (wrap 32 n))
          (let* ((idx (logand (+ p0 k) +mx-bloom-mask+))
                 (w (ash idx -6))
                 (b (logand idx 63)))
            (declare (type (unsigned-byte 64) idx w b))
            (unless (logbitp b (aref arr w))
              (setq new 1)
              (setf (aref arr w) (logior (aref arr w) (ash 1 b))))))))
    new))

(defun mx-bloom-test-range (arr base bytes)
  (declare (type (simple-array (unsigned-byte 64) (#.+mx-bloom-words+)) arr)
           (type (unsigned-byte 64) base bytes))
  (when (= bytes 0) (return-from mx-bloom-test-range 0))
  (when (> bytes +mx-bloom-max-bytes+) (return-from mx-bloom-test-range 1))
  (let* ((p0 (ash base (- +mx-bloom-shift+)))
         (end (wrap 64 (+ base bytes -1)))
         (p1 (ash end (- +mx-bloom-shift+))))
    (declare (type (unsigned-byte 64) p0 end p1))
    (when (< p1 p0) (return-from mx-bloom-test-range 1))
    (let ((n (+ (- p1 p0) 1)))
      (declare (type (unsigned-byte 64) n))
      (when (> n 1025) (return-from mx-bloom-test-range 1))
      (dotimes (k (wrap 32 n) 0)
        (let* ((idx (logand (+ p0 k) +mx-bloom-mask+))
               (w (ash idx -6))
               (b (logand idx 63)))
          (declare (type (unsigned-byte 64) idx w b))
          (when (logbitp b (aref arr w))
            (return 1)))))))

(defun mx-tex-pa-bloom-invalidate ()
  (when (/= *mx-tex-bloom-n* 0)
    (setq *mx-tex-pa-bloom-dirty* 1))
  nil)

(defun mx-tex-bloom-clear ()
  (dotimes (i +mx-bloom-words+)
    (setf (aref *mx-tex-gva-bloom* i) 0
          (aref *mx-tex-pa-bloom* i) 0))
  (setq *mx-tex-bloom-n* 0 *mx-tex-pa-bloom-dirty* 0)
  nil)

(defun mx-bloom-reset ()
  (dotimes (i +mx-bloom-words+)
    (setf (aref *mx-tex-gva-bloom* i) 0
          (aref *mx-tex-pa-bloom* i) 0
          (aref *mx-rt-gva-bloom* i) 0))
  (dotimes (i 9)
    (setf (aref *mx-rt-last-addr* i) 0
          (aref *mx-rt-last-span* i) 0))
  (setq *mx-tex-bloom-n* 0 *mx-rt-bloom-n* 0 *mx-tex-pa-bloom-dirty* 0)
  nil)

(defun mx-tex-bloom-add (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (when (> bytes 0)
    (mx-bloom-set-range *mx-tex-gva-bloom* gva bytes)
    (let ((tr (gmmu-translate gva)))
      (declare (type (unsigned-byte 64) tr))
      (when (/= tr 0)
        (mx-bloom-set-range *mx-tex-pa-bloom* (ldb (byte 39 0) tr) bytes)))
    (setq *mx-tex-bloom-n* (wrap 32 (+ *mx-tex-bloom-n* 1))))
  nil)

(defun mx-tex-bloom-hit-p (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (when (or (= *mx-tex-bloom-n* 0) (= bytes 0))
    (return-from mx-tex-bloom-hit-p 0))
  (when (/= *mx-tex-pa-bloom-dirty* 0)
    (return-from mx-tex-bloom-hit-p 1))
  (when (> bytes +mx-bloom-max-bytes+)
    (return-from mx-tex-bloom-hit-p 1))
  (when (/= (mx-bloom-test-range *mx-tex-gva-bloom* gva bytes) 0)
    (return-from mx-tex-bloom-hit-p 1))
  (let ((tr (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) tr))
    (if (and (/= tr 0) (/= (mx-bloom-test-range *mx-tex-pa-bloom* (ldb (byte 39 0) tr) bytes) 0))
        1
        0)))

(defun mx-rt-bloom-add (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (when (> bytes 0)
    ;; a texture that no target's page touches is remembered (MX-VK-UNIT, MX-DX12-UNIT): not when one comes to it
    (when (= (mx-bloom-set-range *mx-rt-gva-bloom* gva bytes) 1)
      (mx-bump-rt-gen)
      (mx-tex-units-forget 0))
    (setq *mx-rt-bloom-n* (wrap 32 (+ *mx-rt-bloom-n* 1))))
  nil)

(defun mx-rt-bloom-note (slot gva bytes)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) gva bytes))
  (when (and (< slot 9) (/= gva 0) (> bytes 0))
    (when (or (/= (aref *mx-rt-last-addr* slot) gva)
              (> bytes (aref *mx-rt-last-span* slot)))
      (setf (aref *mx-rt-last-addr* slot) gva
            (aref *mx-rt-last-span* slot) bytes)
      (mx-rt-bloom-add gva bytes)))
  nil)

(defun mx-rt-bloom-hit-p (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (if (or (= *mx-rt-bloom-n* 0) (= bytes 0))
      0
      (mx-bloom-test-range *mx-rt-gva-bloom* gva bytes)))

(defun mx-vk-const-word (stage bank word-off)
  "read 32-bit constant word WORD-OFF of BANK for STAGE -> u64 (0..#xFFFFFFFF, or #xFFFFFFFFFFFFFFFF if unavailable)"
  (declare (type (unsigned-byte 8) stage) (type (unsigned-byte 32) bank word-off) (ignorable stage bank word-off))
  #xFFFFFFFFFFFFFFFF)

(defun mx-write32-raw (gva v)
  "Write 32-bit word V to GPU address GVA without issuing per-word mx-wrote (bulk writers invalidate once)."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (let ((sid (mx-syncpt-shim-find gva)))
    (declare (type (unsigned-byte 32) sid))
    (if (/= sid +no-syncpt+)
        (when (= (logand gva #xFFF) 0) (maxwell-syncpt-incr sid))
        (pt-write gmmu 32 gva v)))
  nil)

(defun mx-write32-cpu (gva v)
  "Write 32-bit word V to GPU address GVA from CPU/HLE context (notifies mx-wrote, no GPU-thread ZPASS flush)."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (let ((sid (mx-syncpt-shim-find gva)))
    (declare (type (unsigned-byte 32) sid))
    (if (/= sid +no-syncpt+)
        (when (= (logand gva #xFFF) 0) (maxwell-syncpt-incr sid))
        (progn
          (mx-wrote gva 4 1)
          (let ((refused *mx-unmapped*))
            (declare (type (unsigned-byte 64) refused))
            (pt-write gmmu 32 gva v)
            (when (= refused *mx-unmapped*) (mx-wrote gva 4))))))
  nil)

(defun mx-write32 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (let ((sid (mx-syncpt-shim-find gva)))
    (declare (type (unsigned-byte 32) sid))
    (if (/= sid +no-syncpt+)
        (when (and (= (logand gva #xFFF) 0) (= (mx-async-cwb-try-defer-syncpt sid) 0))
          (maxwell-syncpt-incr sid))
        (progn
          (mx-async-cwb-before-write gva 4)
          (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p gva 4) 0))
            (mx-zpass-flush))
          (let ((refused *mx-unmapped*))
            (declare (type (unsigned-byte 64) refused))
            (pt-write gmmu 32 gva v)
            (when (= refused *mx-unmapped*) (mx-wrote gva 4))))))
  nil)

(defun mx-read8 (gva)
  (declare (type (unsigned-byte 64) gva))
  (pt-read gmmu 8 gva))

(defun mx-write8-raw (gva v)
  "Write byte V to GPU address GVA without issuing per-byte mx-wrote (bulk writers invalidate once)."
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 8) v))
  (pt-write gmmu 8 gva v)
  nil)

(defun mx-write8 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 8) v))
  (mx-async-cwb-before-write gva 1)
  (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p gva 1) 0))
    (mx-zpass-flush))
  (let ((refused *mx-unmapped*))
    (declare (type (unsigned-byte 64) refused))
    (pt-write gmmu 8 gva v)
    (when (= refused *mx-unmapped*) (mx-wrote gva 1)))
  nil)

;;; ---- engine / dispatch hooks (defined later by the engine layer, or stubbed here for standalone nvgpu) ------

(declaim (notinline mx-engines-reset mx-3d-reset mx-launch-channel-reset mx-macro-channel-reset
                    mx-counts-reset mx-draw-reset mx-report-reset mx-blit-reset mx-launch-reset
                    mx-i2m-flush-all mx-tic-cache-reset mx-tic-tsc-bounds-reset mx-tic-tsc-pool-note-3d
                    mx-bump-prog-gen mx-bump-cb-bind-gen mx-bump-cb-mem-gen mx-bump-tex-pool-gen
                    mx-bump-tex-barrier-gen mx-bump-rt-gen mx-bump-all-gens
                    maxwell-method mx-burst-pool mx-burst-pa))

(defun mx-engines-reset (ch)
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  nil)

(defun mx-3d-reset (ch)
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  nil)

(defun mx-launch-channel-reset (ch)
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  nil)

(defun mx-macro-channel-reset (ch)
  (declare (type (unsigned-byte 32) ch) (ignorable ch))
  nil)

(defun mx-counts-reset () nil)
(defun mx-draw-reset () nil)
(defun mx-report-reset () nil)
(defun mx-blit-reset () nil)
(defun mx-launch-reset () nil)
(defun mx-i2m-flush-all () nil)
(defun mx-tic-cache-reset () nil)
(defun mx-tic-tsc-bounds-reset () nil)
(defun mx-tic-tsc-pool-note-3d (ch) (declare (type (unsigned-byte 32) ch) (ignore ch)) nil)
(defun mx-bump-prog-gen () nil)
(defun mx-bump-cb-bind-gen () nil)
(defun mx-bump-cb-mem-gen () nil)
(defun mx-bump-tex-pool-gen () nil)
(defun mx-bump-tex-barrier-gen () nil)
(defun mx-bump-rt-gen () nil)
(defun mx-bump-all-gens () nil)

(defun maxwell-method (ch sub class method value last)
  (declare (type (unsigned-byte 32) ch sub class method value) (type (unsigned-byte 8) last)
           (ignorable ch sub class method value last))
  nil)

(defun mx-burst-pool (ch cls m mode pool-idx n ends-header)
  (declare (type (unsigned-byte 32) ch cls m pool-idx n) (type (unsigned-byte 8) mode ends-header)
           (ignorable ch cls m mode pool-idx n ends-header))
  0)

(defun mx-burst-pa (ch cls m mode src-pa n ends-header)
  (declare (type (unsigned-byte 32) ch cls m n) (type (unsigned-byte 8) mode ends-header)
           (type (unsigned-byte 64) src-pa) (ignorable ch cls m mode src-pa n ends-header))
  0)

;;; ---- channels ------------------------------------------------------------------------------------------------

(defun mx-channel-reset (ch)
  (declare (type (unsigned-byte 32) ch))
  (setf (aref *mx-pb-mode* ch) 0 (aref *mx-pb-sub* ch) 0 (aref *mx-pb-method* ch) 0 (aref *mx-pb-count* ch) 0
        (aref *mx-park* ch) 0)
  (dotimes (i +subchannels+) (setf (mx-sub-class ch i) 0))
  (dotimes (i +puller-methods+) (setf (mx-puller ch i) 0))
  (mx-engines-reset ch)
  (mx-3d-reset ch)                      ; m3d.lisp: the registers' defaults
  (mx-launch-channel-reset ch)          ; compute.lisp: pending QMDs of this channel
  (mx-macro-channel-reset ch)           ; the model's macro unit (macro-<unit>.lisp)
  nil)

(defun maxwell-reset ()
  "every channel as at power on, no job queued, nothing mapped"
  (dotimes (ch +channels+) (mx-channel-reset ch))
  (mx-syncpt-reset)
  (gmmu-reset)
  (setq *mx-njobs* 0 *mx-nent* 0 *mx-pb-used* 0 *mx-nsaid* 0 *mx-said* 0 *mx-running* 0 *mx-again* 0 *mx-methods* 0
        *mx-unrun* 0 *mx-jobs* 0 *mx-wait-gen* 0 *mx-unmapped* 0 *mx-timeouts* 0 *mx-skipped* 0 *mx-words* 0 *mx-now* 0)
  (mx-counts-reset)
  (mx-draw-reset)
  (mx-report-reset)
  (mx-blit-reset)
  (mx-launch-reset)
  (mx-tic-tsc-bounds-reset)
  (mx-stream-reset)
  (mx-gpu-resident-reset)
  (mx-pool-range-reset)
  (mx-bloom-reset)
  (mx-sem-shadow-reset)
  (mx-async-cwb-reset)
  nil)

;;; ---- waits (ScarletNX's gpu_park, park_met, park_over) --------------------------------------------------------

(defun mx-park-met (ch)
  (declare (type (unsigned-byte 32) ch))
  (let ((val (aref *mx-park-val* ch)))
    (declare (type (unsigned-byte 32) val))
    (if (= (aref *mx-park* ch) +park-semaphore+)
        (let ((pa (aref *mx-park-addr* ch))
              (geq (aref *mx-park-geq* ch)))
          (declare (type (unsigned-byte 64) pa) (type (unsigned-byte 8) geq))
          (when (mx-sem-shadow-met-p pa val geq)
            (return-from mx-park-met t))
          (mx-before-read pa 4)
          (let ((cur (mx-read32 pa)))
            (declare (type (unsigned-byte 32) cur))
            (if (= geq 1) (not (logbitp 31 (wrap 32 (- cur val)))) (= cur val))))
        (not (logbitp 31 (wrap 32 (- (maxwell-syncpt-read (wrap 32 (aref *mx-park-addr* ch))) val)))))))

(defun mx-park (ch kind addr val geq now)
  "channel CH waits for KIND at ADDR (a semaphore's GPU address, a syncpoint's id) to be or reach VAL; a wait
   already met is none"
  (declare (type (unsigned-byte 32) ch val) (type (unsigned-byte 8) kind geq) (type (unsigned-byte 64) addr now))
  (if (and (/= kind +park-semaphore+) (>= addr +syncpt-ids+))
      (when (mx-say-once 2)
        (say 0 "maxwell: a wait for syncpoint " (udec addr) ", past the " (udec +syncpt-ids+)
             " there are, does not wait"))
      (progn
        (setf (aref *mx-park* ch) kind (aref *mx-park-addr* ch) addr (aref *mx-park-val* ch) val
              (aref *mx-park-geq* ch) geq)
        (setq *mx-wait-gen* (wrap 64 (+ *mx-wait-gen* 1)))
        (mx-bump-cb-mem-gen)
        (mx-tex-units-forget 0)
        (if (mx-park-met ch)
            (setf (aref *mx-park* ch) 0)
            (setf (aref *mx-park-end* ch) (+ now +wait-limit-us+)))))
  nil)

(defun mx-park-over (ch now)
  "T when channel CH's wait is over: met, or timed out (said once, counted)"
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) now))
  (cond ((mx-park-met ch)
         (setf (aref *mx-park* ch) 0)
         (setq *mx-wait-gen* (wrap 64 (+ *mx-wait-gen* 1)))
         (mx-bump-cb-mem-gen)
         (mx-tex-units-forget 0)
         t)
        ((>= now (aref *mx-park-end* ch))
         (setq *mx-timeouts* (+ *mx-timeouts* 1))
         (when (mx-say-once 3)
           (say 0 "maxwell: channel " (udec ch) " waited 2 s for a value that did not come ("
                (udec (aref *mx-park-val* ch)) "), and goes on"))
         (setf (aref *mx-park* ch) 0)
         (setq *mx-wait-gen* (wrap 64 (+ *mx-wait-gen* 1)))
         (mx-bump-cb-mem-gen)
         (mx-tex-units-forget 0)
         t)
        (t nil)))

;;; ---- the puller's methods (Eden's CallPullerMethod) -----------------------------------------------------------

(defun mx-semaphore (ch v now)
  "SEMAPHORED: the operation V on the semaphore of SEMAPHOREA/B with SEMAPHOREC's payload"
  (declare (type (unsigned-byte 32) ch v) (type (unsigned-byte 64) now))
  (let ((a (logior (ash (logand (mx-puller ch +p-semaphore-a+) #xFF) 32) (mx-puller ch +p-semaphore-b+)))
        (payload (mx-puller ch +p-semaphore-c+)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) payload))
    (case (logand v #x1F)
      (1 (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p a 4) 0))
           (mx-zpass-flush))
         (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-gva a) payload)
         (unless (mx-sem-shadow-met-p a payload 0)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a payload 0 now)))       ; ACQUIRE
      (4 (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p a 4) 0))
           (mx-zpass-flush))
         (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-gva a) payload)
         (unless (mx-sem-shadow-met-p a payload 1)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a payload 1 now)))       ; ACQ_GEQ
      (2                                                        ; RELEASE
       (let ((four (if (logbitp 24 v) 0 1)))
         (declare (type (unsigned-byte 32) four))
         (mx-zpass-flush)
         (mx-i2m-flush-all)
         (unless (and (= (mx-syncpt-shim-find a) +no-syncpt+)
                      (/= (mx-try-gpu-semaphore a payload 0 four) 0))
           (mx-flush-targets)
           (mx-before-sem-write a (if (= four 1) 16 4))
           (mx-write32 a payload)
           (when (= four 1)              ; 16 bytes: the payload, 0, the timestamp
             (mx-write32 (+ a 4) 0)
             (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
             (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*))))
         (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-gva a) payload)))
      ((8 #x10)                                                 ; ACQ_AND, REDUCTION
       (setq *mx-skipped* (+ *mx-skipped* 1))
       (when (mx-say-once 4)
         (say 0 "maxwell: semaphore operation 0x" (hex (logand v #x1F) 2) " is not done: the stream goes on")))
      (otherwise
       (setq *mx-skipped* (+ *mx-skipped* 1))
       (when (mx-say-once 5) (say 0 "maxwell: semaphore operation 0x" (hex v 8) " is unknown")))))
  nil)

(mx-model-case
 (:ga10f
  (defun mx-sem-execute (ch v now)
    "NVC76F SEM_EXECUTE (0x1B): Ampere host semaphore op V on SEM_ADDR_HI/LO with SEM_PAYLOAD_HI/LO"
    (declare (type (unsigned-byte 32) ch v) (type (unsigned-byte 64) now))
    (let ((a (logior (ash (logand (mx-puller ch +p-sem-addr-hi+) #xFF) 32)
                     (logand (mx-puller ch +p-sem-addr-lo+) #xFFFFFFFC)))
          (lo (mx-puller ch +p-sem-payload-lo+))
          (hi (mx-puller ch +p-sem-payload-hi+))
          (op (ldb (byte 3 0) v))
          (p64 (ldb (byte 1 24) v))
          (ts (ldb (byte 1 25) v)))
      (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) lo hi op p64 ts))
      (case op
        (0                                                      ; ACQUIRE
         (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p a 4) 0))
           (mx-zpass-flush))
         (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-gva a) lo)
         (unless (mx-sem-shadow-met-p a lo 0)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a lo 0 now)))
        (1                                                      ; RELEASE
         (let ((four (if (/= ts 0) 1 0)))
           (declare (type (unsigned-byte 32) four))
           (mx-zpass-flush)
           (mx-i2m-flush-all)
           (unless (and (or (/= ts 0) (= p64 0))
                        (= (mx-syncpt-shim-find a) +no-syncpt+)
                        (/= (mx-try-gpu-semaphore a lo hi four) 0))
             (mx-flush-targets)
             (mx-before-sem-write a (if (/= ts 0) 16 (if (/= p64 0) 8 4)))
             (mx-write32 a lo)
             (when (or (/= p64 0) (/= ts 0))
               (mx-write32 (+ a 4) hi))
             (when (/= ts 0)
               (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
               (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*))))
           (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-gva a) lo)))
        ((2 3)                                                  ; ACQ_STRICT_GEQ / ACQ_CIRC_GEQ
         (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p a 4) 0))
           (mx-zpass-flush))
         (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-gva a) lo)
         (unless (mx-sem-shadow-met-p a lo 1)
           (mx-before-read a 4)
           (mx-park ch +park-semaphore+ a lo 1 now)))
        (6                                                      ; REDUCTION
         (mx-zpass-flush)
         (mx-i2m-flush-all)
         (mx-flush-targets)
         (mx-before-read a 4)
         (let* ((old (mx-read32 a))
                (rop (ldb (byte 4 27) v))
                (signed (logbitp 31 v))
                (res (case rop
                       (0 (if signed (if (< (sext 32 old) (sext 32 lo)) old lo) (min old lo)))
                       (1 (if signed (if (> (sext 32 old) (sext 32 lo)) old lo) (max old lo)))
                       (2 (logxor old lo))
                       (3 (logand old lo))
                       (4 (logior old lo))
                       (5 (wrap 32 (+ old lo)))
                       (6 (if (>= old lo) 0 (wrap 32 (+ old 1))))
                       (7 (if (or (= old 0) (> old lo)) lo (- old 1)))
                       (otherwise lo))))
           (declare (type (unsigned-byte 32) old rop res))
           (mx-write32 a res)
           (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-gva a) res)))
        (otherwise
         (setq *mx-skipped* (+ *mx-skipped* 1))
         (when (mx-say-once 5) (say 0 "maxwell: semaphore operation 0x" (hex v 8) " is unknown")))))
    nil)))

(defun mx-puller-method (ch sub m v now)
  (declare (type (unsigned-byte 32) ch sub m v) (type (unsigned-byte 64) now))
  (setf (mx-puller ch m) v)
  (cond ((= m +p-bind-object+) (setf (mx-sub-class ch sub) (logand v #xFFFF)))
        ((= m +p-semaphore-d+) (mx-semaphore ch v now))
        ((= m +p-sem-execute+) (mx-model-case (:ga10f (mx-sem-execute ch v now))))
        ((= m +p-syncpoint-b+)
         (let ((sid (syncpointb-id v)))
           (declare (type (unsigned-byte 32) sid))
           (if (syncpointb-increment-p v)
               (progn (mx-zpass-flush)
                      (mx-i2m-flush-all)
                      (when (= (mx-async-cwb-try-defer-syncpt sid) 0)
                        (maxwell-syncpt-incr sid)
                        (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-sp sid) (maxwell-syncpt-read sid))))
               (let ((wval (mx-puller ch +p-syncpoint-a+)))
                 (declare (type (unsigned-byte 32) wval))
                 (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-sp sid) wval)
                 (mx-park ch +park-syncpoint+ sid wval 1 now))))))
  nil)

;;; ---- the pushbuffer (Eden's DmaPusher) -------------------------------------------------------------------------

(defun mx-word (ch w now)
  "word W of channel CH's stream: a header starts owing words, or (inline) is a call; a data word is a call"
  (declare (type (unsigned-byte 32) ch w) (type (unsigned-byte 64) now))
  (let ((sub 0) (m 0) (v w) (last 0) (call nil))
    (declare (type (unsigned-byte 32) sub m v) (type (unsigned-byte 8) last))
    (if (> (aref *mx-pb-count* ch) 0)
        (let ((mode (aref *mx-pb-mode* ch)))
          (setq sub (aref *mx-pb-sub* ch) m (aref *mx-pb-method* ch) call t
                last (if (= (aref *mx-pb-count* ch) 1) 1 0))
          (setf (aref *mx-pb-count* ch) (- (aref *mx-pb-count* ch) 1))
          (cond ((= mode +pb-increasing+) (setf (aref *mx-pb-method* ch) (+ m 1)))
                ((= mode +pb-increase-once+)
                 (setf (aref *mx-pb-method* ch) (+ m 1) (aref *mx-pb-mode* ch) +pb-non-increasing+))))
        (let ((mode (pb-header-mode w)))
          (setq sub (pb-header-subchannel w) m (pb-header-method w))
          (cond ((or (= mode +pb-increasing+) (= mode +pb-non-increasing+) (= mode +pb-increase-once+))
                 (setf (aref *mx-pb-mode* ch) mode (aref *mx-pb-sub* ch) sub (aref *mx-pb-method* ch) m
                       (aref *mx-pb-count* ch) (pb-header-count w)))
                ((= mode +pb-inline+) (setq v (pb-header-count w) last 1 call t))
                ((/= w 0)
                 (setq *mx-skipped* (+ *mx-skipped* 1))
                 (when (mx-say-once 6)
                   (say 0 "maxwell: a pushbuffer header 0x" (hex w 8) " of an old mode is skipped"))))))
    (when call
      (setq *mx-methods* (+ *mx-methods* 1))
      (if (< m +puller-methods+)
          (progn (mx-mme-flush ch)
                 (mx-puller-method ch sub m v now))
          (let ((cls (mx-sub-class ch sub)))
            (declare (type (unsigned-byte 32) cls))
            (mx-mme-before-method ch cls m)
            (maxwell-method ch sub cls m v last)))))
  nil)

;;; ---- the queue ---------------------------------------------------------------------------------------------------

(defun maxwell-submit-room-p (n)
  "T when the Maxwell queue has room for one job of N GPFIFO entries."
  (declare (type (unsigned-byte 32) n))
  (and (< *mx-njobs* +jobs+) (<= (+ *mx-nent* n) +job-entries+)))

(defun maxwell-submit-begin (ch n incs wait-id wait-val)
  "a job of N entries on channel CH, INCS host increments of syncpoint CH at its end, a wait first for syncpoint
   WAIT-ID (+NO-SYNCPT+: none) to reach WAIT-VAL -> 1, or 0 when the queue has no room (said once)"
  (declare (type (unsigned-byte 32) ch n incs wait-id wait-val))
  (if (or (>= ch +channels+) (>= *mx-njobs* +jobs+) (> (+ *mx-nent* n) +job-entries+))
      (progn (when (mx-say-once 7)
               (say 0 "maxwell: a submission of " (udec n) " entries on channel " (udec ch)
                    " is refused: the queue has no room (" (udec *mx-njobs*) " jobs waiting)"))
             0)
      (let ((j *mx-njobs*))
        (declare (type (unsigned-byte 32) j))
        (setf (aref *job-chan* j) ch (aref *job-first* j) *mx-nent* (aref *job-n* j) 0 (aref *job-incs* j) incs
              (aref *job-wait-id* j) wait-id (aref *job-wait-val* j) wait-val (aref *job-entry* j) 0
              (aref *job-word* j) 0 (aref *job-started* j) 0
              (aref *job-pb-first* j) *mx-pb-used* (aref *job-pb-n* j) 0 (aref *job-sync-seen* j) 0)
        (setq *mx-njobs* (+ j 1))
        1)))

(defun maxwell-submit-entry (e)
  "GPFIFO entry E of the job maxwell-submit-begin queued last; prefetches words up to the first SYNC entry"
  (declare (type (unsigned-byte 64) e))
  (let* ((j (- *mx-njobs* 1))
         (idx *mx-nent*)
         (len (gpfifo-size e))
         (at (gpfifo-addr e)))
    (declare (type (unsigned-byte 32) j idx len) (type (unsigned-byte 64) at))
    (setf (aref *mx-ent* idx) e (aref *mx-ent-off* idx) 0
          (aref *job-n* j) (+ (aref *job-n* j) 1))
    (when (/= (gpfifo-sync e) 0)
      (setf (aref *job-sync-seen* j) 1))
    (when (and (= (aref *job-sync-seen* j) 0) (> len 0) (<= (+ *mx-pb-used* len) +pb-pool+))
      (let ((base *mx-pb-used*))
        (declare (type (unsigned-byte 32) base))
        (setf (aref *mx-ent-off* idx) (+ base 1))
        (let ((w 0))
          (declare (type (unsigned-byte 32) w))
          (loop while (< w len) do
            (let ((cur (wrap 64 (+ at (* 4 (the (unsigned-byte 64) w))))))
              (declare (type (unsigned-byte 64) cur))
              (if (and (= (logand cur 3) 0)
                       (not (and (<= #x1000000 cur) (< cur #x1000300))))
                  (let* ((page-words (ash (- 4096 (logand cur #xFFF)) -2))
                         (chunk (min (- len w) page-words))
                         (tr (gmmu-translate cur)))
                    (declare (type (unsigned-byte 32) page-words chunk)
                             (type (unsigned-byte 64) tr))
                    (if (/= tr 0)
                        (let ((pa (ldb (byte 39 0) tr)))
                          (declare (type (unsigned-byte 64) pa))
                          (dotimes (k chunk)
                            (setf (aref *mx-pb-pool* (+ base w k))
                                  (wmem-read 32 (+ pa (* 4 (the (unsigned-byte 64) k))))))
                          (setq w (+ w chunk)))
                        (progn
                          (setf (aref *mx-pb-pool* (+ base w)) (mx-read32 cur))
                          (setq w (+ w 1)))))
                  (progn
                    (setf (aref *mx-pb-pool* (+ base w)) (mx-read32 cur))
                    (setq w (+ w 1)))))))
        (setq *mx-pb-used* (+ base len))
        (setf (aref *job-pb-n* j) (+ (aref *job-pb-n* j) len))))
    (setq *mx-nent* (+ idx 1)))
  nil)

(defun mx-job-drop (k)
  "job K out of the queue, its entries and prefetched pushbuffer words out of their pools"
  (declare (type (unsigned-byte 32) k))
  (let ((first (aref *job-first* k)) (n (aref *job-n* k))
        (pf (aref *job-pb-first* k)) (pn (aref *job-pb-n* k)))
    (declare (type (unsigned-byte 32) first n pf pn))
    (dotimes (i (- *mx-nent* (+ first n)))
      (setf (aref *mx-ent* (+ first i)) (aref *mx-ent* (+ first n i))
            (aref *mx-ent-off* (+ first i)) (aref *mx-ent-off* (+ first n i))))
    (setq *mx-nent* (- *mx-nent* n))
    (when (> pn 0)
      (dotimes (i (- *mx-pb-used* (+ pf pn)))
        (setf (aref *mx-pb-pool* (+ pf i)) (aref *mx-pb-pool* (+ pf pn i))))
      (setq *mx-pb-used* (- *mx-pb-used* pn))
      (dotimes (ei *mx-nent*)
        (let ((off (aref *mx-ent-off* ei)))
          (declare (type (unsigned-byte 32) off))
          (when (> off pf)
            (setf (aref *mx-ent-off* ei) (- off pn))))))
    (dotimes (i (- *mx-njobs* (+ k 1)))
      (let ((a (+ k i)) (b (+ k i 1)))
        (declare (type (unsigned-byte 32) a b))
        (setf (aref *job-chan* a) (aref *job-chan* b)
              (aref *job-first* a) (if (> (aref *job-first* b) first) (- (aref *job-first* b) n) (aref *job-first* b))
              (aref *job-n* a) (aref *job-n* b) (aref *job-incs* a) (aref *job-incs* b)
              (aref *job-wait-id* a) (aref *job-wait-id* b) (aref *job-wait-val* a) (aref *job-wait-val* b)
              (aref *job-entry* a) (aref *job-entry* b) (aref *job-word* a) (aref *job-word* b)
              (aref *job-started* a) (aref *job-started* b)
              (aref *job-pb-first* a) (if (> (aref *job-pb-first* b) pf) (- (aref *job-pb-first* b) pn) (aref *job-pb-first* b))
              (aref *job-pb-n* a) (aref *job-pb-n* b)
              (aref *job-sync-seen* a) (aref *job-sync-seen* b))))
    (setq *mx-njobs* (- *mx-njobs* 1)))
  nil)

(defun mx-run-entries (k now)
  "job K's entries' words, from where it stopped, until their end (-> T) or a wait of its channel (-> NIL)"
  (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) now))
  (let ((ch (aref *job-chan* k)))
    (declare (type (unsigned-byte 32) ch))
    (loop
      (when (>= (aref *job-entry* k) (aref *job-n* k))
        (mx-mme-flush ch)
        (return-from mx-run-entries t))
      (let* ((ei (+ (aref *job-first* k) (aref *job-entry* k)))
             (e (aref *mx-ent* ei))
             (off (aref *mx-ent-off* ei))
             (len (gpfifo-size e))
             (at (gpfifo-addr e))
             (pb-base (if (/= off 0) (- off 1) 0))
             (wi (aref *job-word* k))
             (pb-cnt (aref *mx-pb-count* ch))
             (pb-mode (aref *mx-pb-mode* ch))
             (pb-sub (aref *mx-pb-sub* ch))
             (pb-m (aref *mx-pb-method* ch))
             (cached-sub #xFFFFFFFF)
             (cached-cls 0)
             (words-done 0)
             (methods-done 0)
             (cur-vpn #xFFFFFFFFFFFFFFFF)
             (cur-pa 0))
        (declare (type (unsigned-byte 64) e at cur-vpn cur-pa words-done methods-done)
                 (type (unsigned-byte 32) ei off len pb-base wi pb-cnt pb-m cached-sub cached-cls)
                 (type (unsigned-byte 8) pb-mode pb-sub))
        (macrolet ((sync-puller ()
                     `(progn
                        (setf (aref *job-word* k) wi
                              (aref *mx-pb-count* ch) pb-cnt
                              (aref *mx-pb-mode* ch) pb-mode
                              (aref *mx-pb-sub* ch) pb-sub
                              (aref *mx-pb-method* ch) pb-m)
                        (setq *mx-words* (+ *mx-words* words-done)
                              *mx-methods* (+ *mx-methods* methods-done)
                              words-done 0
                              methods-done 0)))
                   (dispatch-one (sub-v m-v val-v last-v)
                     `(progn
                        (setq methods-done (+ methods-done 1))
                        (if (< ,m-v +puller-methods+)
                            (progn
                              (when (/= (aref *mx-mme-collecting* ch) 0)
                                (mx-mme-flush ch))
                              (sync-puller)
                              (mx-puller-method ch ,sub-v ,m-v ,val-v now)
                              (setq cached-sub #xFFFFFFFF)
                              (when (/= (aref *mx-park* ch) 0)
                                (return-from mx-run-entries nil)))
                            (progn
                              (unless (= ,sub-v cached-sub)
                                (setq cached-sub ,sub-v
                                      cached-cls (mx-sub-class ch ,sub-v)))
                              (when (/= (aref *mx-mme-collecting* ch) 0)
                                (mx-mme-before-method ch cached-cls ,m-v))
                              (maxwell-method ch ,sub-v cached-cls ,m-v ,val-v ,last-v)
                              (when (/= (aref *mx-park* ch) 0)
                                (sync-puller)
                                (return-from mx-run-entries nil))))))
                   (step-word (w-expr)
                     `(let ((w ,w-expr))
                        (declare (type (unsigned-byte 32) w))
                        (setq wi (+ wi 1)
                              words-done (+ words-done 1))
                        (if (> pb-cnt 0)
                            (let ((sub pb-sub)
                                  (m pb-m)
                                  (last (if (= pb-cnt 1) 1 0)))
                              (declare (type (unsigned-byte 32) sub m) (type (unsigned-byte 8) last))
                              (setq pb-cnt (- pb-cnt 1))
                              (cond ((= pb-mode +pb-increasing+) (setq pb-m (+ m 1)))
                                    ((= pb-mode +pb-increase-once+)
                                     (setq pb-m (+ m 1) pb-mode +pb-non-increasing+)))
                              (dispatch-one sub m w last))
                            (let ((mode (pb-header-mode w))
                                  (sub (pb-header-subchannel w))
                                  (m (pb-header-method w)))
                              (declare (type (unsigned-byte 8) mode sub) (type (unsigned-byte 32) m))
                              (cond ((or (= mode +pb-increasing+) (= mode +pb-non-increasing+) (= mode +pb-increase-once+))
                                     (setq pb-mode mode pb-sub sub pb-m m pb-cnt (pb-header-count w)))
                                    ((= mode +pb-inline+)
                                     (dispatch-one sub m (pb-header-count w) 1))
                                    ((/= w 0)
                                     (setq *mx-skipped* (+ *mx-skipped* 1))
                                     (when (mx-say-once 6)
                                       (say 0 "maxwell: a pushbuffer header 0x" (hex w 8) " of an old mode is skipped")))))))))
          (if (/= off 0)
              (loop
                (when (>= wi len) (return))
                (let ((burst-done 0))
                  (declare (type (unsigned-byte 32) burst-done))
                  (when (and (> pb-cnt 1)
                             (>= pb-m +puller-methods+)
                             (or (= pb-mode +pb-non-increasing+) (= pb-mode +pb-increasing+)))
                    (let* ((rem (- len wi))
                           (avail (if (< pb-cnt rem) pb-cnt rem)))
                      (declare (type (unsigned-byte 32) rem avail))
                      (when (>= avail 2)
                        (unless (= pb-sub cached-sub)
                          (setq cached-sub pb-sub
                                cached-cls (mx-sub-class ch pb-sub)))
                        (setq burst-done
                              (mx-burst-pool ch cached-cls pb-m pb-mode (+ pb-base wi) avail
                                             (if (= avail pb-cnt) 1 0)))
                        (when (> burst-done 0)
                          (setq wi (+ wi burst-done)
                                pb-cnt (- pb-cnt burst-done)
                                words-done (+ words-done burst-done)
                                methods-done (+ methods-done burst-done))
                          (when (= pb-mode +pb-increasing+)
                            (setq pb-m (+ pb-m burst-done)))
                          (when (/= (aref *mx-park* ch) 0)
                            (sync-puller)
                            (return-from mx-run-entries nil))))))
                  (when (= burst-done 0)
                    (when (/= (aref *mx-park* ch) 0)
                      (sync-puller)
                      (return-from mx-run-entries nil))
                    (step-word (aref *mx-pb-pool* (+ pb-base wi))))))
              (loop
                (when (>= wi len) (return))
                (let ((burst-done 0))
                  (declare (type (unsigned-byte 32) burst-done))
                  (when (and (> pb-cnt 1)
                             (>= pb-m +puller-methods+)
                             (or (= pb-mode +pb-non-increasing+) (= pb-mode +pb-increasing+)))
                    (let* ((rem (- len wi))
                           (avail (if (< pb-cnt rem) pb-cnt rem)))
                      (declare (type (unsigned-byte 32) rem avail))
                      (when (>= avail 2)
                        (let ((cur (wrap 64 (+ at (* 4 (the (unsigned-byte 64) wi))))))
                          (declare (type (unsigned-byte 64) cur))
                          (when (and (= (logand cur 3) 0)
                                     (not (and (<= #x1000000 cur) (< cur #x1000300))))
                            (let ((vpn (ash cur -12))
                                  (poff (logand cur #xFFF)))
                              (declare (type (unsigned-byte 64) vpn) (type (unsigned-byte 32) poff))
                              (unless (= vpn cur-vpn)
                                (let ((sp (pt-span gmmu cur 4 +pt-read+)))
                                  (declare (type (unsigned-byte 128) sp))
                                  (when (>= (ldb (byte 64 64) sp) 4)
                                    (setq cur-vpn vpn
                                          cur-pa (logand (ldb (byte 39 0) sp) (lognot #xFFF))))))
                              (when (= vpn cur-vpn)
                                (let* ((pg-words (ash (- 4096 poff) -2))
                                       (n (if (< avail pg-words) avail pg-words)))
                                  (declare (type (unsigned-byte 32) pg-words n))
                                  (when (>= n 2)
                                    (unless (= pb-sub cached-sub)
                                      (setq cached-sub pb-sub
                                            cached-cls (mx-sub-class ch pb-sub)))
                                    (setq burst-done
                                          (mx-burst-pa ch cached-cls pb-m pb-mode (+ cur-pa poff) n
                                                       (if (= n pb-cnt) 1 0)))
                                    (when (> burst-done 0)
                                      (setq wi (+ wi burst-done)
                                            pb-cnt (- pb-cnt burst-done)
                                            words-done (+ words-done burst-done)
                                            methods-done (+ methods-done burst-done))
                                      (when (= pb-mode +pb-increasing+)
                                        (setq pb-m (+ pb-m burst-done)))
                                      (when (/= (aref *mx-park* ch) 0)
                                        (sync-puller)
                                        (return-from mx-run-entries nil))))))))))))
                  (when (= burst-done 0)
                    (when (/= (aref *mx-park* ch) 0)
                      (sync-puller)
                      (return-from mx-run-entries nil))
                    (step-word
                     (let ((cur (wrap 64 (+ at (* 4 (the (unsigned-byte 64) wi))))))
                       (declare (type (unsigned-byte 64) cur))
                       (if (and (= (logand cur 3) 0)
                                (not (and (<= #x1000000 cur) (< cur #x1000300))))
                           (let ((vpn (ash cur -12))
                                 (poff (logand cur #xFFF)))
                             (declare (type (unsigned-byte 64) vpn) (type (unsigned-byte 32) poff))
                             (if (= vpn cur-vpn)
                                 (wmem-read 32 (+ cur-pa poff))
                                 (let ((sp (pt-span gmmu cur 4 +pt-read+)))
                                   (declare (type (unsigned-byte 128) sp))
                                   (if (>= (ldb (byte 64 64) sp) 4)
                                       (progn
                                         (setq cur-vpn vpn
                                               cur-pa (logand (ldb (byte 39 0) sp) (lognot #xFFF)))
                                         (wmem-read 32 (+ cur-pa poff)))
                                       (mx-read32 cur)))))
                           (mx-read32 cur))))))))
          (sync-puller))
        (setf (aref *job-entry* k) (+ (aref *job-entry* k) 1)
              (aref *job-word* k) 0)))))

(defun mx-run-job (k now)
  "job K runs until its end (-> T: its increments made) or a wait of its channel (-> NIL)"
  (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) now))
  (let ((ch (aref *job-chan* k)))
    (declare (type (unsigned-byte 32) ch))
    (when (= (aref *job-started* k) 0)
      (setf (aref *job-started* k) 1)
      (unless (= (aref *job-wait-id* k) +no-syncpt+)    ; the fence first, as nvgpu puts a syncpoint wait first
        (mx-stream-note-wait +mx-q-sync+ (mx-stream-sync-id-sp (aref *job-wait-id* k)) (aref *job-wait-val* k))
        (mx-park ch +park-fence+ (aref *job-wait-id* k) (aref *job-wait-val* k) 1 now)))
    (if (and (= (aref *mx-park* ch) 0) (mx-run-entries k now))
        (progn (dotimes (i (aref *job-incs* k))
                 (when (= (mx-async-cwb-try-defer-syncpt ch) 0)
                   (maxwell-syncpt-incr ch)
                   (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-sp ch) (maxwell-syncpt-read ch))))
               (setq *mx-jobs* (+ *mx-jobs* 1))
               t)
        nil)))

(declaim (notinline mx-channel-held-p))
(defun mx-channel-held-p (ch)
  "1 when the scheduler does not let channel CH run now, whose jobs then stay where they are. Here never: a machine
   whose driver has the GPU's own runlist defines it again (src/sys/nx/gpuchan)"
  (declare (type (unsigned-byte 32) ch) (ignore ch))
  0)

(defun maxwell-run (now)
  "the queue runs (see the header) -> nil. A call while it runs (a syncpoint the run moved) makes it look again"
  (declare (type (unsigned-byte 64) now))
  (if (= *mx-running* 1)
      (setq *mx-again* 1)
      (progn
        (when (< now *mx-now*) (setq now *mx-now*))
        (setq *mx-running* 1 *mx-now* now)
        (mx-async-cwb-poll)
        (loop
          (let ((words *mx-words*) (jobs *mx-njobs*) (k 0))
            (declare (type (unsigned-byte 64) words) (type (unsigned-byte 32) jobs k))
            (setq *mx-again* 0)
            (dotimes (ch +channels+) (setf (aref *mx-held* ch) 0))
            (loop
              (when (>= k *mx-njobs*) (return))
              (let ((ch (aref *job-chan* k)))
                (declare (type (unsigned-byte 32) ch))
                (cond ((= (aref *mx-held* ch) 1) (setq k (+ k 1)))
                      ((= (mx-channel-held-p ch) 1) (setf (aref *mx-held* ch) 1) (setq k (+ k 1)))
                      ((and (/= (aref *mx-park* ch) 0) (not (mx-park-over ch now)))
                       (setf (aref *mx-held* ch) 1)
                       (setq k (+ k 1)))
                      ((mx-run-job k now) (mx-job-drop k))
                      (t (setf (aref *mx-held* ch) 1) (setq k (+ k 1))))))
            (when (and (= words *mx-words*) (= jobs *mx-njobs*) (= *mx-again* 0)) (return))))
        (mx-stream-flush)
        (mx-async-cwb-poll)
        (setq *mx-running* 0)))
  nil)

(defun maxwell-channel-close (ch)
  "channel CH closes: its jobs still queued go (counted, said once), its state is reset, its syncpoint is free"
  (declare (type (unsigned-byte 32) ch))
  (when (< ch +channels+)
    (let ((k 0))
      (declare (type (unsigned-byte 32) k))
      (loop
        (when (>= k *mx-njobs*) (return))
        (if (= (aref *job-chan* k) ch)
            (progn (setq *mx-skipped* (+ *mx-skipped* 1))
                   (when (mx-say-once 8)
                     (say 0 "maxwell: channel " (udec ch) " closed with a job still waiting: it goes"))
                   (mx-job-drop k))
            (setq k (+ k 1)))))
    (mx-channel-reset ch)
    (when (>= ch +syncpt-first+)
      (setf (aref *sp-used* ch) 0)
      (maxwell-syncpt-set-gva ch 0)))
  nil)
