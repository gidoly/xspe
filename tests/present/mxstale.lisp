;;;; mxstale.lisp - what the Switch's draw path remembers, and what has to make it forget (src/core/gfx/common.lisp, texcache.lisp, src/sys/nx).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each case is a way in which an old picture, or none, could come out of a cache: a texture that the processor writes without
;;;; a word, a pool of texture headers that changes, a render target that comes to lie on a texture, memory that is mapped anew,
;;;; an index buffer that is filled again in the next frame, a render target in the memory between two stores of a compute
;;;; program, an array of which not every slice is a target, and a depth target that a draw writes, or only tests. On the reference device: "vkp read-image" is a target written back.

(in-package :dev.gpu.nvgpu)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))
(defvar *failed* 0)
(defvar *tcb-hash-calls* 0)
(defun present::present-guest-bytes-hash (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes) (ignore gva bytes))
  (setq *tcb-hash-calls* (+ *tcb-hash-calls* 1))
  1)
(defun check (what got want)
  (unless (equal got want) (incf *failed*))
  (format t "~A ~A: ~A~@[, wanted ~A~]~%" (if (equal got want) "ok  " "FAIL") what got (if (equal got want) nil want)))

(defun target (gva w h)
  "a pitch-linear target of 32-bit pixels at GVA, cleared: the card alone has its picture"
  (mxm (mxi set-ct-select) 1)
  (loop for (m v) in `((#x200 ,(ldb (byte 8 32) gva)) (#x201 ,(ldb (byte 32 0) gva)) (#x202 ,(* 4 w)) (#x203 ,h) (#x204 #xD5)
                       (#x205 ,(ash 1 12)) (#x206 1) (#x3F8 0) (#x3F9 0) (#x3FA 0) (#x3FB 0) (#x48A ,w) (#x48B ,h) (#x48C 1) (#x54E 0)
                       (#x3FD ,(ash w 16)) (#x3FE ,(ash h 16)) (#x43E 0) (#x674 #x3C))
        do (mxm m v)))

(defun surface-code (gva)
  "the presenter's code for the format of the target at GVA"
  (aref (present:pr-target-format present:*present*) (- (present:present-target-at present:*present* gva) 1)))

(defun epoch () (present:texcache-submit-epoch 1 *mx-jobs*))
(defun remember (h) (present:present-tmemo-store h 7 (epoch) #x111 #x222))
(defun remembered (h) (values (present:present-tmemo-lookup h 7 (epoch))))
(defmacro kept-over (what want &body body)
  `(progn (remember 5) ,@body (check ,what (remembered 5) ,want)))

(defun stale-texture ()
  (present::texcache-reset)
  (let ((i (present::texcache-find #x180000 #x18116 64 64 1 1 10 2 256 16384)) (last 1) (most 0) (jobs 0))
    (flet ((now (frame) (present:texcache-look-gen frame jobs)))
      ;; memory was mapped before this began: every texture is due once for that
      (present::texcache-needs-recheck-p i (now 1))
      (present::texcache-set-image i 100) (present::texcache-uploaded i) (present::texcache-reset-clean i (now 1))
      (check "a new texture, looked at again at once" (present::texcache-needs-recheck-p i (now 1)) 0)
      (present:texcache-signal)
      (check "after a signal" (present::texcache-needs-recheck-p i (now 1)) 1)
      (present::texcache-note-clean i (now 1))
      (incf jobs)
      (check "after a job" (present::texcache-needs-recheck-p i (now 1)) 1)
      ;; a thousand frames of three jobs in which it does not change: the longest time without a look at it
      (loop for frame from 2 to 1000 do
        (dotimes (k 3)
          (incf jobs)
          (when (= (present::texcache-needs-recheck-p i (now frame)) 1)
            (setq most (max most (- frame last)) last frame)
            (present::texcache-note-clean i (now frame)))))
      (check "frames between two looks at a texture that does not change, at most" most 8)
      (gmmu-map #x700000 #x2000700000 #x10000 0)
      (check "and in the frame after new memory was mapped" (present::texcache-needs-recheck-p i (now (+ last 1))) 1))))

(defun stale-units ()
  (kept-over "a unit, nothing happened" 1)
  (progn
    (present:present-rt-tmemo-store 5 7 (epoch) #x111 #x222)
    (mx-flush-targets)
    (check "a signal" (values (present:present-rt-tmemo-lookup 5 7 (epoch))) 0))
  (kept-over "a job's end" 0 (incf *mx-jobs*))
  (kept-over "the header cache invalidated" 0 (mxm (mxi invalidate-texture-header-cache-no-wfi) 0))
  (kept-over "the sampler cache invalidated" 0 (mxm (mxi invalidate-sampler-cache-no-wfi) 0))
  (kept-over "another header pool" 0 (mxm (mxi set-tex-header-pool-b) #x40000))
  (kept-over "the same header pool again" 1 (mxm (mxi set-tex-header-pool-b) #x40000))
  (kept-over "another sampler pool" 0 (mxm (mxi set-tex-sampler-pool-b) #x50000))
  (kept-over "memory mapped" 0 (gmmu-map #x710000 #x2000710000 #x10000 0))
  (kept-over "memory unmapped" 0 (gmmu-unmap #x710000 #x10000 0 0))
  (kept-over "a target on pages that had none" 0 (mx-rt-bloom-add #x3000000 #x4000))
  (kept-over "the same target again" 1 (mx-rt-bloom-add #x3000000 #x4000))
  (target #x380000 16 16)
  (let ((code (surface-code #x380000)))
    (kept-over "a target made" 0 (present:present-target present:*present* #x3100000 64 64 code))))

(defun stale-indices ()
  (let ((p present:*present*))
    (present::present-ibmax-lookup p #x190000 6 2)
    (present::present-ibmax-store #x190000 6 2 99)
    (check "an index buffer's largest vertex, in the same frame" (present::present-ibmax-lookup p #x190000 6 2) 99)
    (setf (present:pr-uploads p) (wrap 32 (+ (present:pr-uploads p) 1)))
    (check "and in the next" (present::present-ibmax-lookup p #x190000 6 2) #xFFFFFFFF)))

(defun traced (what thunk)
  (format t "~A:~%" what)
  (setq present::*present-trace* t) (funcall thunk) (setq present::*present-trace* nil))

(defun compute-stores ()
  ;; two stores, a target in the memory between them
  (target #x100000 16 16)
  (traced "stores before and behind a target"
          (lambda () (mx-comp-clean-reset) (mx-comp-gmmu-write32 #x0E0000 1) (mx-comp-gmmu-write32 #x140000 1) (mx-comp-wrote #x0E0000 #x140004)))
  ;; a store into it: its other pixels are its own
  (target #x100000 16 16)
  (traced "a store into a target" (lambda () (mx-comp-clean-reset) (mx-comp-gmmu-write32 #x100040 1)))
  ;; a read by another address of the same memory
  (gmmu-map #x900000 #x2000100000 #x10000 0)
  (target #x100000 16 16)
  (traced "a read of a target by another mapping" (lambda () (mx-comp-clean-reset) (mx-comp-gmmu-read32 #x900080)))
  (target #x100000 16 16)
  (traced "a read beside it" (lambda () (mx-comp-clean-reset) (mx-comp-gmmu-read32 #x160000)))
  (mx-flush-targets))

(defun slices ()
  "an array of 16 x 16 slices, 1024 bytes each: its first is a target, then also its second"
  (target #x200000 16 16)
  (let ((p present:*present*) (g (make-gfx)) (vkf (present::present-surface-vk-format (surface-code #x200000))))
    (flet ((hit (layers levels)
             (values (present:present-tex-rt-lookup p g #x200000 (gfx-code texture-kind d2-array) 16 16 1 layers levels vkf 4 0 0 1024))))
      (check "an array of two slices, one of them a target" (hit 2 1) 0)
      (target #x200400 16 16)
      (check "both of them targets" (hit 2 1) 1)
      (check "with four levels, of which a target has one" (hit 2 4) 0))))

(defun depth-target ()
  "a Z24S8 target at #x240000 beside a colour target: written back once, it is the card's alone again after what writes it, and
   only then. A draw is here what MX-VK-DRAW does with the targets: the state, the pass, the note of what was written"
  (target #x220000 16 16)
  (loop for (m v) in '((#x3F8 0) (#x3F9 #x240000) (#x3FA #x14) (#x3FB 0) (#x54E 1)) do (mxm m v))
  (mxm (mxi set-depth-test) 1)
  (let ((p present:*present*))
    (labels ((state (write stencil) (mxm (mxi set-depth-write) write) (mxm (mxi set-stencil-test) stencil))
             (draw () (mx-3d-derive 0 (gfx-ref *mx-gfx* primitive topology)) (present::present-pass p *mx-gfx*) (mx-vk-note-target-writes p 0))
             (dirty () (aref (present:rtc-dirty present:*rtcache*) (present:rtcache-slot-of (present:rtcache-at #x240000)))))
      (macrolet ((after (what want &body body) `(progn (mx-flush-targets) ,@body (check ,what (dirty) ,want))))
        (state 1 0)
        (draw)
        (after "a depth target, written back" 0)
        (after "a draw that only tests it" 0 (state 0 0) (draw))
        (after "a draw that writes depth" 1 (state 1 0) (draw))
        (after "and one that only tests it, before it is written back" 1 (state 1 0) (draw) (state 0 0) (draw))
        (after "a draw with a stencil test" 1 (state 0 1) (draw))
        ;; CLEAR_SURFACE takes its aspects from its own word: depth write and the stencil test have no say in it
        (state 0 0)
        (after "a clear of its depth, depth write off" 1 (mxm (mxi clear-surface) 1))
        (after "a clear of its stencil, stencil test off" 1 (mxm (mxi clear-surface) 2))
        (after "a clear of the colour beside it" 0 (mxm (mxi clear-surface) #x3C))))))

(defun cb-table-and-wpg ()
  "dedicated Vulkan binding 3 for the frame-persistent CB table (#4466) and 4 KiB written-page tracking"
  ;; 1. SPIR-V rebinding: an SM53 shader reading a constant bank declares both set 1 binding 2 and set 1 binding 3
  (let* ((x (isel::make-mxspv-xl))
         (words (isa.nvsass::sm53-program '((mov-c :rd 0 :bank 0 :imm 0) (exit))))
         (b2 0) (b3 0))
    (dotimes (i 20) (setf (aref *mx-sph* i) 0))
    (setf (aref *mx-sph* 0) (logior 2 (ash 5 10)) (aref *mx-sph* 18) #xF)
    (setf (isel::mxspv-stage x) (gfx-code shade-stage fragment)
          (isel::mxspv-array-base x) 72
          (isel::mxspv-unit-base x) 0 (isel::mxspv-unit-count x) 16 (isel::mxspv-corner-slots x) 0)
    (mx-sph-iface *mx-sph* (gfx-code shade-stage fragment) (isel::mxspv-iface x)
                  (isel::mxspv-in-map x) (isel::mxspv-in-scale x)
                  (isel::mxspv-out-word x) (isel::mxspv-out-reg x))
    (loop for w across words for i from 0 do (setf (aref (isel::mxspv-code x) i) w))
    (let ((n (isel::mxspv-translate x (length words) 0 0)))
      (when (> n 0)
        (setq n (present:present-spv-rebind-table (isel::mxspv-sh x) (isel::mxspv-words x) n)))
      (let ((last-s1 0))
        (loop with at = 5 while (< at n)
              for w = (aref (isel::mxspv-words x) at)
              for len = (ash w -16) for op = (logand w #xFFFF)
              do (when (and (= op 71) (= len 4))
                   (let ((vid (aref (isel::mxspv-words x) (+ at 1)))
                         (dec (aref (isel::mxspv-words x) (+ at 2)))
                         (val (aref (isel::mxspv-words x) (+ at 3))))
                     (cond ((and (= dec 34) (= val 1)) (setq last-s1 vid))
                           ((and (= dec 33) (= vid last-s1) (= val 2)) (incf b2))
                           ((and (= dec 33) (= vid last-s1) (= val 3)) (incf b3)))))
                 (incf at len)))
      (check "cb shader translated" (if (> n 0) 1 0) 1)
      (check "cb shader set 1 binding 2 count" b2 1)
      (check "cb shader set 1 binding 3 count" b3 1)))
  ;; 2. Frame-persistent CB table on the reference device (32 MiB upload -> 16 MiB CB table)
  (let ((p present:*present*)
        (cc present:*present-cbufcache*)
        (g *mx-gfx*))
    (check "reference device CB table bytes" (present:present-cb-table-bytes (present:host-vkp-upload-size) (present:host-vkp-upload-chunk)) (* 16 1024 1024))
    (present:present-wpg-set-tracked 0)
    (present:present-reset-caches)
    (setf (present:pr-upload p) 1024)
    (setf (gfx-ref g constant-buffer 0 address) #x180000
          (gfx-ref g constant-buffer 0 size) 256
          (gfx-ref g constant-buffer 1 address) #x184000
          (gfx-ref g constant-buffer 1 size) 256)
    (let ((h0 (present:pcb-tcb-hits cc)))
      (setq *tcb-hash-calls* 0)
      (multiple-value-bind (ok at0)
          (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 1 0 0 0 0 0 0 0)
        (declare (ignore at0))
        (check "tcb first draw staged" ok 1)
        (check "tcb active after bank 0" (present:pcb-tcb-active cc) 1)
        (check "tcb used after bank 0" (present:pcb-tcb-used cc) 256))
      (multiple-value-bind (ok at1)
          (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 3 0 0 0 0 0 0 0)
        (declare (ignore at1))
        (check "tcb second draw staged" ok 1)
        (check "tcb reused bank 0 across draws" (- (present:pcb-tcb-hits cc) h0) 1)
        (check "tcb active after bank 0+1" (present:pcb-tcb-active cc) 2)
        (check "tcb used after bank 0+1" (present:pcb-tcb-used cc) 512))
      (unless (= *tcb-hash-calls* 0)
        (error "mxstale: present-stage-cbufs should not call present-guest-bytes-hash when wpg-on=0 (got ~D)"
               *tcb-hash-calls*)))
    (present:present-cbuf-invalidate-range #x180000 64)
    (check "tcb range invalidation drops bank 0 only" (present:pcb-tcb-active cc) 1)
    ;; Untracked signal/job end drops both TCB and staged buffer entries (#4453)
    (present::present-bufcache-store p #x190000 128 256 0)
    (incf *mx-jobs*)
    (mx-stage-look)
    (check "untracked job end drops tcb" (present:pcb-tcb-active cc) 0)
    (check "untracked job end drops bufcache" (present:pbc-active present:*present-bufcache*) 0)
    ;; 3. ScarletNX-style 4 KiB written-page tracking: unwritten copies outlive signals/job ends
    (present:present-wpg-set-tracked 1)
    (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 3 0 0 0 0 0 0 0)
    (multiple-value-bind (off slot) (present::present-bufcache-lookup p #x190000 128)
      (declare (ignore off))
      (present::present-bufcache-store p #x190000 128 256 slot))
    (present::present-ibmax-lookup p #x198000 6 2)
    (present::present-ibmax-store #x198000 6 2 77)
    (mx-flush-targets)
    (incf *mx-jobs*)
    (mx-stage-look)
    (check "tracked signal/job keeps tcb" (present:pcb-tcb-active cc) 2)
    (check "tracked signal/job keeps vb" (if (/= (present::present-bufcache-lookup p #x190000 128) #xFFFFFFFF) 1 0) 1)
    (check "tracked signal/job keeps ibmax" (present::present-ibmax-lookup p #x198000 6 2) 77)
    ;; Write only bank 0's page (#x180000): bank 0 re-stages, bank 1 (#x184000) still hits!
    (let ((h1 (present:pcb-tcb-hits cc))
          (u1 (present:pcb-tcb-used cc)))
      (present:present-wpg-mark-range #x180000 16)
      (incf *mx-jobs*)
      (mx-stage-look)
      (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 3 0 0 0 0 0 0 0)
      (check "written page invalidates bank 0 (tcb-used grew)" (if (> (present:pcb-tcb-used cc) u1) 1 0) 1)
      (check "unwritten bank 1 still hits tcb" (- (present:pcb-tcb-hits cc) h1) 1))
    ;; Write VB page (#x190000): VB misses, IB on #x198000 still hits
    (present:present-wpg-mark-range #x190000 16)
    (check "written VB page misses bufcache" (if (= (present::present-bufcache-lookup p #x190000 128) #xFFFFFFFF) 1 0) 1)
    (check "unwritten IB page still hits ibmax" (present::present-ibmax-lookup p #x198000 6 2) 77)
    ;; Clock wrap / reset: any entry stamped before reset (including wseen-clock == post-reset clock) is stale
    (let ((old-wseen (present:present-wpg-now)))
      (present:present-wpg-reset)
      (check "wpg reset treats pre-reset wseen as stale"
             (present:present-wpg-written-since-p #x198000 16 old-wseen) 1)
      (check "wpg reset invalidates pre-reset ibmax"
             (if (= (present::present-ibmax-lookup p #x198000 6 2) #xFFFFFFFF) 1 0) 1))
    (let ((eq-clock-wseen (present:present-wpg-now)))
      (present:present-wpg-reset)
      (check "wpg reset with equal clock treats pre-reset wseen as stale"
             (present:present-wpg-written-since-p #x198000 16 eq-clock-wseen) 1))
    ;; Two-stamp TCB invariant across mid-frame present-flush vs frame boundary:
    ;; - Mid-frame present-flush keeps pr-slot and *present-vk-slot-epoch* unchanged, advances
    ;;   pr-upload and pcb-tcb-used monotonically, and clears TCB tags so in-flight GPU reads
    ;;   in the active upload half are never overwritten.
    ;; - present-frame-end flips pr-slot, bumps *present-vk-slot-epoch*, and rewinds pcb-tcb-used.
    (let ((old-inf (present::pr-in-flight p))
          (old-slot (present::pr-slot p))
          (old-lim (present::pr-upload-limit p)))
      (setf (present::pr-in-flight p) 2
            (present::pr-slot p) 0)
      (present::present-frame p)
      (let ((f0 (present:pr-frames p))
            (s0 (present::pr-slot p))
            (ep0 present::*present-vk-slot-epoch*)
            (tcb-cap (ash (present:present-cb-table-bytes (present:host-vkp-upload-size) (present:host-vkp-upload-chunk)) -1)))
        (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 1 0 0 0 0 0 0 0)
        (let ((u-pre (present:pcb-tcb-used cc))
              (up-pre (present::pr-upload p)))
          (present::present-flush p)
          (present::present-frame p)
          (let ((h-pre (present:pcb-tcb-hits cc)))
            (multiple-value-bind (ok at-post)
                (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 1 0 0 0 0 0 0 0)
              (declare (ignore at-post))
              (let ((new-off 0))
                (dotimes (i 512)
                  (when (= (aref (present::pcb-tcb-valid cc) i) 1)
                    (setq new-off (aref (present::pcb-tcb-off cc) i))
                    (return)))
                (check "present-flush keeps pr-frames unchanged" (= (present:pr-frames p) f0) t)
                (check "present-flush keeps pr-slot unchanged" (= (present::pr-slot p) s0) t)
                (check "present-flush keeps slot epoch unchanged" (= present::*present-vk-slot-epoch* ep0) t)
                (check "present-flush advances pr-upload monotonically" (>= (present::pr-upload p) up-pre) t)
                (check "post-flush CB staged" ok 1)
                (check "post-flush TCB reset (no stale hit)" (- (present:pcb-tcb-hits cc) h-pre) 0)
                (check "post-flush TCB used advances monotonically" (= (present:pcb-tcb-used cc) (+ u-pre 256)) t)
                (check "post-flush TCB stays in current slot half"
                       (if (/= (present::pr-slot p) 0) (>= new-off tcb-cap) (< new-off tcb-cap)) t)))))
        (present:present-frame-end p 0)
        (present::present-frame p)
        (multiple-value-bind (ok2 at-end)
            (present:present-stage-cbufs p g +gmmu-va-limit+ #x10000 1 0 0 0 0 0 0 0)
          (declare (ignore at-end))
          (let ((end-off 0))
            (dotimes (i 512)
              (when (= (aref (present::pcb-tcb-valid cc) i) 1)
                (setq end-off (aref (present::pcb-tcb-off cc) i))
                (return)))
            (check "frame-end flips pr-slot" (/= (present::pr-slot p) s0) t)
            (check "frame-end bumps slot epoch" (/= present::*present-vk-slot-epoch* ep0) t)
            (check "post-frame-end CB staged" ok2 1)
            (check "post-frame-end TCB used rewound to 256" (present:pcb-tcb-used cc) 256)
            (check "post-frame-end TCB uses new slot half"
                   (if (/= (present::pr-slot p) 0) (>= end-off tcb-cap) (< end-off tcb-cap)) t)))
        (present::present-flush p))
      (setf (present::pr-in-flight p) old-inf
            (present::pr-slot p) old-slot
            (present::pr-upload-limit p) old-lim))
    (present:present-wpg-set-tracked 0)))

(host-wmem-reserve 39)
(maxwell-reset)
(mx-3d-reset 0)
(gmmu-map #x0E0000 #x20000E0000 #x300000 0)
(let ((model (isa.vk:make-vk-model)))
  (setq present:*present-arena* (isa.vk:vkm-arena model) isa.vk:*vk-reference-model* model present::*present-trace* nil))
(unless (= (present:present-open 64 32 2) 0) (error "no reference device"))
(defun stale-tmemo-coherency ()
  "Silent-on-pass checks for submit-epoch static tmemo, mx-wrote pool overlap, mx-park/park-over, and compute invalidation."
  ;; 1. Intra-submit signal keeps static tmemo hot
  (remember 5)
  (mx-flush-targets)
  (unless (= (remembered 5) 1)
    (error "mxstale: static tmemo should stay hot across intra-submit mx-flush-targets"))
  ;; 2. mx-wrote overlapping 3D TIC pool (#x40000 from stale-units) invalidates; disjoint write keeps
  (mxm (mxi set-tex-header-pool-a) 0)
  (mxm (mxi set-tex-header-pool-b) #x40000)
  (mxm (mxi set-tex-header-pool-c) 63)
  (remember 5)
  (mx-wrote #x900000 64)
  (unless (= (remembered 5) 1)
    (error "mxstale: disjoint mx-wrote should not invalidate tmemo"))
  (mx-wrote #x40040 32)
  (unless (= (remembered 5) 0)
    (error "mxstale: mx-wrote overlapping active 3D TIC pool must invalidate tmemo"))
  ;; 3. mx-park (met immediately & parked) and mx-park-over (met & timeout) invalidate tmemo
  (let ((sp 20)
        (saved-said *mx-said*))
    (setf (aref *sp-val* sp) 10)
    (remember 5)
    (mx-park 0 +park-syncpoint+ sp 5 1 1000)
    (unless (= (remembered 5) 0)
      (error "mxstale: mx-park (immediately met) must invalidate tmemo"))
    (remember 5)
    (mx-park 0 +park-syncpoint+ sp 20 1 1000)
    (unless (= (remembered 5) 0)
      (error "mxstale: mx-park (parked) must invalidate tmemo"))
    (remember 5)
    (setf (aref *sp-val* sp) 25)
    (mx-park-over 0 1000)
    (unless (= (remembered 5) 0)
      (error "mxstale: mx-park-over (met) must invalidate tmemo"))
    (mx-park 0 +park-syncpoint+ sp 99 1 1000)
    (remember 5)
    (setq *mx-said* (logior *mx-said* (ash 1 3)))
    (mx-park-over 0 (+ 1000 +wait-limit-us+))
    (setq *mx-said* saved-said)
    (unless (= (remembered 5) 0)
      (error "mxstale: mx-park-over (timeout) must invalidate tmemo")))
  ;; 4. Compute cache-invalidation methods invalidate tmemo
  (remember 5)
  (mx-compute-method 0 (mx-method-index :compute 'invalidate-texture-header-cache-no-wfi) 0 1)
  (unless (= (remembered 5) 0)
    (error "mxstale: compute invalidate-texture-header-cache-no-wfi must invalidate tmemo"))
  (remember 5)
  (mx-compute-method 0 (mx-method-index :compute 'invalidate-sampler-cache-no-wfi) 0 1)
  (unless (= (remembered 5) 0)
    (error "mxstale: compute invalidate-sampler-cache-no-wfi must invalidate tmemo"))
  ;; 5. mx-launch-at invalidates tmemo on QMD invalidate-texture-header-cache bit even with unchanged pools
  (let ((qmd #x200000)
        (saved-said *mx-said*)
        (saved-cpu *mx-comp-cpu-launches*))
    (setq *mx-said* (logior *mx-said* (ash 1 45))
          *mx-comp-cpu-launches* 1)
    (dotimes (k 64) (mx-write32 (+ qmd (* k 4)) 0))
    (mx-launch-at 0 qmd)
    (remember 5)
    ;; Set QMD bit 250 (word 7, bit 26) = invalidate-texture-header-cache
    (mx-write32 (+ qmd (* 7 4)) (ash 1 26))
    (mx-launch-at 0 qmd)
    (setq *mx-said* saved-said
          *mx-comp-cpu-launches* saved-cpu)
    (unless (= (remembered 5) 0)
      (error "mxstale: mx-launch-at QMD invalidate-texture-header-cache bit must invalidate tmemo")))
  nil)

(defun vb-wb-alias-cache-coherency ()
  "Silent-on-pass checks for cached GFX-WIN-WB PA spans and 64-entry non-aliasing VB memo."
  (let ((orig-contig (symbol-function 'mx-gpuown-contiguous-pa))
        (contig-calls 0)
        (saved-cap *mx-uma-cap*))
    (unwind-protect
        (progn
          (setq *mx-uma-cap* 0)
          (gmmu-map #x400000 #x2000400000 #x10000 0)
          (gmmu-map #x410000 #x2000410000 #x10000 0)
          (gmmu-map #x420000 #x2000400000 #x10000 0) ; alias of #x400000 -> same PA!
          (gmmu-map #x430000 #x2000430000 #x1000 0)
          (gmmu-map #x431000 #x2000450000 #x1000 0)  ; fragmented 2-page span
          (setf (symbol-function 'mx-gpuown-contiguous-pa)
                (lambda (gva span)
                  (setq contig-calls (+ contig-calls 1))
                  (funcall orig-contig gva span)))
          (mx-vb-wb-alias-reset)
          (present:gfx-win-wb-reset)
          (present:gfx-win-wb-record #x400000 256 0)
          ;; (a) First non-aliasing VB populates WB-PA cache + VB memo; second call hits memo with 0 contig walks
          (setq contig-calls 0)
          (present::present-import-vb #x410000 4096)
          (let ((c1 contig-calls))
            (present::present-import-vb #x410000 4096)
            (present::present-import-vb #x410000 2048)
            (unless (and (> c1 0) (= contig-calls c1) (= (present:gfx-win-wb-count) 1))
              (error "mxstale: non-aliasing VB memo should skip contig walks (c1=~D c2=~D wb=~D)"
                     c1 contig-calls (present:gfx-win-wb-count))))
          ;; (b) Aliased VA->PA VB (#x420000 -> same PA as WB #x400000) triggers flush
          (present::present-import-vb #x420000 256)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: aliased VA->PA VB must flush pending gfx-win-wb"))
          ;; (c) New gfx-win-wb-record or gmmu-map invalidates memo and catches newly aliased VB
          (present:gfx-win-wb-record #x400000 256 0)
          (present::present-import-vb #x410000 256)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: non-aliasing VB #x410000 should not flush"))
          (gmmu-map #x410000 #x2000400000 #x1000 0)
          (present::present-import-vb #x410000 256)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: gmmu-map alias must invalidate VB memo and flush"))
          (gmmu-map #x410000 #x2000410000 #x10000 0)
          ;; (d) Non-overlapping non-contiguous VB (#x430000 -> PA #x2000430000 + #x2000450000) does NOT flush
          ;;     against WB #x400000 (PA #x2000400000), and is memoized across repeated calls
          (present:gfx-win-wb-record #x400000 256 0)
          (setq contig-calls 0)
          (present::present-import-vb #x430000 8192)
          (let ((c1 contig-calls))
            (present::present-import-vb #x430000 8192)
            (unless (and (> c1 0) (= contig-calls c1) (= (present:gfx-win-wb-count) 1))
              (error "mxstale: non-overlapping non-contiguous VB must not flush and should memoize (c1=~D c2=~D wb=~D)"
                     c1 contig-calls (present:gfx-win-wb-count))))
          (present:gfx-win-wb-reset)
          ;; (e) Warm-memo invalidation via gfx-win-wb-record: adding a new aliased WB AND growing an existing WB
          (present:gfx-win-wb-record #x400000 256 0)
          (present::present-import-vb #x410000 256)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: warm-memo seed #x410000 should not flush"))
          ;; Add new WB at #x421000 (mapped to PA #x2000410000) to alias #x410000
          (gmmu-map #x421000 #x2000410000 #x1000 0)
          (present::present-import-vb #x410000 256) ; re-warm memo after gmmu-map
          (present:gfx-win-wb-record #x421000 256 0)
          (present::present-import-vb #x410000 256)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: new aliased gfx-win-wb-record must invalidate warm VB memo and flush"))
          (gmmu-map #x421000 #x2000401000 #x1000 0)
          ;; Grow existing WB at #x420000 (PA #x2000400000) from 256 to 8192 to reach #x401000 (PA #x2000401000)
          (present:gfx-win-wb-record #x420000 256 0)
          (present::present-import-vb #x401000 256)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: warm-memo seed #x401000 should not flush before WB grows"))
          (present:gfx-win-wb-record #x420000 8192 0)
          (present::present-import-vb #x401000 256)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: growing existing gfx-win-wb-record must invalidate warm VB memo and flush"))
          ;; (f) gmmu-unmap of a warm-memoized VB invalidates memo without false-positive flush
          (present:gfx-win-wb-record #x400000 256 0)
          (present::present-import-vb #x410000 256)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: warm-memo seed #x410000 before unmap should not flush"))
          (gmmu-unmap #x410000 #x10000 0 0)
          (setq contig-calls 0)
          (present::present-import-vb #x410000 256)
          (unless (and (> contig-calls 0) (= (present:gfx-win-wb-count) 1))
            (error "mxstale: gmmu-unmap must invalidate VB memo without false flush (c=~D wb=~D)"
                   contig-calls (present:gfx-win-wb-count)))
          (gmmu-map #x410000 #x2000410000 #x10000 0)
          (present:gfx-win-wb-reset)
          ;; (g) Non-contiguous WB (#x430000 8192B -> PA #x2000430000 + #x2000450000):
          ;;     - non-overlapping contiguous VB #x410000 -> no flush
          ;;     - non-overlapping non-contiguous VB #x440000 -> no flush
          ;;     - same-translation VA overlap (#x430000 8192B and #x431000 256B) -> no flush
          ;;     - true PA-aliasing non-contiguous VB (#x450000 -> PA #x2000470000 + #x2000450000) -> flushes
          (gmmu-map #x440000 #x2000460000 #x1000 0)
          (gmmu-map #x441000 #x2000480000 #x1000 0)
          (gmmu-map #x450000 #x2000470000 #x1000 0)
          (gmmu-map #x451000 #x2000450000 #x1000 0) ; aliases second page of #x430000 at a different VA
          (present:gfx-win-wb-record #x430000 8192 0)
          (unless (= (mx-vb-wb-alias-check-p #x410000 256) 0)
            (error "mxstale: non-overlapping contiguous VB vs non-contiguous WB must return 0"))
          (unless (= (mx-vb-wb-alias-check-p #x440000 8192) 0)
            (error "mxstale: non-overlapping non-contiguous VB vs non-contiguous WB must return 0"))
          (unless (= (mx-vb-wb-alias-check-p #x430000 8192) 0)
            (error "mxstale: same-translation VA overlap on non-contiguous pages must return 0"))
          (unless (= (mx-vb-wb-alias-check-p #x431000 256) 0)
            (error "mxstale: partial same-translation VA overlap on second non-contiguous page must return 0"))
          (unless (= (mx-vb-wb-alias-check-p #x450000 8192) 1)
            (error "mxstale: PA-aliasing non-contiguous VB vs non-contiguous WB must return 1"))
          (present::present-import-vb #x440000 8192)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: non-overlapping non-contiguous VB must not flush non-contiguous WB"))
          (present::present-import-vb #x430000 8192)
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: same-translation non-contiguous VB must not flush non-contiguous WB"))
          (present::present-import-vb #x450000 8192)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: PA-aliasing non-contiguous VB must flush non-contiguous WB"))
          ;; (h) Larger bytes > cached-bytes miss extending into an aliasing second page flushes
          (present:gfx-win-wb-record #x451000 256 0) ; PA #x2000450000 at VA #x451000
          (present::present-import-vb #x430000 256) ; first page (#x2000430000) non-aliasing -> memoized for 256B
          (unless (= (present:gfx-win-wb-count) 1)
            (error "mxstale: 256B non-aliasing prefix of #x430000 should not flush"))
          (present::present-import-vb #x430000 8192) ; extends into #x431000 -> PA #x2000450000 (aliases #x451000)
          (unless (= (present:gfx-win-wb-count) 0)
            (error "mxstale: larger bytes > cached-bytes extending into aliasing second page must flush")))
      (gmmu-unmap #x400000 #x52000 0 0)
      (setf (symbol-function 'mx-gpuown-contiguous-pa) orig-contig)
      (setq *mx-uma-cap* saved-cap)
      (present:gfx-win-wb-reset)
      (mx-vb-wb-alias-reset)))
  nil)

(defun data-and-units ()
  "a draw's data block and units are made again while a texture's upload ends the frame, and no more than 4 times"
  (let ((p present:*present*) (data (symbol-function 'mx-vk-data)) (units (symbol-function 'mx-vk-units))
        (forget (symbol-function 'present:present-texpart-invalidate)) (log nil))
    (flet ((run (flushes why room)
             (setq log nil)
             (setf (symbol-function 'mx-vk-data) (lambda (p) (declare (ignore p)) (push :data log) room)
                   (symbol-function 'present:present-texpart-invalidate) (lambda () (push :forget log) nil)
                   (symbol-function 'mx-vk-units)
                   (lambda (p ch)
                     (declare (ignore ch))
                     (push :units log)
                     (when (> flushes 0) (decf flushes) (setf (present:pr-uploads p) (wrap 32 (+ (present:pr-uploads p) 1))))
                     why))
             (let ((r (mx-vk-data-and-units p 0))) (cons r (reverse log)))))
      (unwind-protect
           (progn
             (setf (aref *mx-vk-mask* 1) 0)
             (check "a draw whose textures are there: once" (run 0 0 1) '(0 :data :units))
             (check "a texture ends the frame twice" (run 2 0 1) '(0 :data :units :forget :data :units :forget :data :units))
             (check "a refused texture: its reason" (run 1 7 1) '(7 :data :units))
             (check "no room for the data" (run 0 0 0) '(5 :data))
             (check "each time again: not drawn" (first (run 9 0 1)) 5)
             (check "after 4 times" (count :data log) 4))
        (setf (symbol-function 'mx-vk-data) data (symbol-function 'mx-vk-units) units
              (symbol-function 'present:present-texpart-invalidate) forget))))
  nil)

(defun draw-state-dirty-skip-coherency ()
  "Verify widened u16 *mx-3d-dirty* bits, all 6 generation counters, shared stage/unit-key/cb-bind/unit-bind
   continuations, and VK present-cbuf-match-p O(1) fast-hit invalidate on every state mutation with zero stale state."
  (let ((p present:*present*) (gfx *mx-gfx*))
    (mx-3d-reset 0)
    (mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
    ;; (a) u16 dirty bits: program (#x080), vformat (#x100), vbuf/index (#x200), strip-cut (#x400)
    (setf (aref *mx-3d-dirty* 0) 0)
    (mxm (mxi set-pipeline-program 1) #x200)
    (check "dirty bit #x080 set on program change" (/= (logand (aref *mx-3d-dirty* 0) #x080) 0) t)
    (mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
    (check "program address derived after #x080" (gs program (gfx-code shade-stage vertex) identity) #x200)
    (setf (aref *mx-3d-dirty* 0) 0)
    (mxm (mxi set-vertex-stream-a-frequency 0) 3)
    (check "dirty bit #x100 set on vformat change" (/= (logand (aref *mx-3d-dirty* 0) #x100) 0) t)
    (mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
    (check "vformat divisor derived after #x100" (gs vertex-binding 0 divisor) 3)
    (setf (aref *mx-3d-dirty* 0) 0)
    (mxm (mxi set-index-buffer-b) #x1234)
    (check "dirty bit #x200 set on index buffer change" (/= (logand (aref *mx-3d-dirty* 0) #x200) 0) t)
    (mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
    (check "index address derived after #x200" (gs index address) #x1234)
    ;; Consecutive draw with no method writes leaves dirty=0 and keeps derived state intact
    (mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
    (check "clean consecutive draw preserves program/vformat/index"
           (list (aref *mx-3d-dirty* 0) (gs program (gfx-code shade-stage vertex) identity)
                 (gs vertex-binding 0 divisor) (gs index address))
           '(0 #x200 3 #x1234))
    ;; (b) Shared stage + unit-key + DX12 unit-bind + CB-bind continuations across all 6 invalidation domains
    (present:gfx-win-wb-reset)
    (mx-cont-invalidate-all)
    (let* ((sgen 11) (pk #x55AA) (pgen (present:progs-gen)) (wpg (present:present-wpg-now))
           (cb #x1001) (ups 7) (tnow 9) (tev 2))
      (flet ((seed ()
               (mx-stage-cont-commit 0 0 #x11 sgen pk pgen wpg #xABCD 3 #x5 #x22 0 0)
               (mx-unit-key-cont-commit 1 0 3 0 cb ups tnow tev pk wpg #x777)
               (mx-unit-bind-cont-commit 0 cb ups sgen pk tnow tev pgen 5 1 2 3 wpg 0 0)
               (mx-cb-bind-cont-commit 0 cb ups 5 #x1 #x1 0 wpg))
             (all-hit ()
               (list (mx-stage-cont-hit-p 0 0 #x11 sgen pk pgen wpg)
                     (mx-unit-key-cont-hit-p 1 0 3 0 cb ups tnow tev pk wpg)
                     (mx-unit-bind-cont-hit-p 0 cb ups sgen pk tnow tev pgen 5 1 2 3 wpg 0)
                     (mx-cb-bind-cont-hit-p 0 cb ups 5 #x1 #x1 0 wpg))))
        ;; Unchanged draw -> all 4 continuations hit
        (seed)
        (check "unchanged draw hits all shared continuations" (all-hit) '(1 1 1 1))
        ;; 1. TIC/TSC pool write -> *mx-tex-pool-gen* bumps -> stage/unit-key/unit-bind miss
        (seed)
        (let ((g0 *mx-tex-pool-gen*))
          (mxm (mxi set-tex-header-pool-b) #x80000)
          (check "TIC pool write bumps *mx-tex-pool-gen*" (> *mx-tex-pool-gen* g0) t)
          (check "TIC pool write invalidates stage/unit-key/unit-bind"
                 (subseq (all-hit) 0 3) '(0 0 0)))
        ;; 2. Inline CB0 handle update -> *mx-cb-mem-gen* bumps -> all 4 miss
        (seed)
        (let ((g0 *mx-cb-mem-gen*))
          (gmmu-map #x780000 #x2000780000 #x1000 0)
          (mxm (mxi set-constant-buffer-selector-a) #x100)
          (mxm (mxi set-constant-buffer-selector-b) 0)
          (mxm (mxi set-constant-buffer-selector-c) #x780000)
          (mxm (mxi load-constant-buffer-offset) 0)
          (mxm (mxi load-constant-buffer 0) #xDEADBEEF)
          (check "inline CB0 write bumps *mx-cb-mem-gen*" (> *mx-cb-mem-gen* g0) t)
          (check "inline CB0 write invalidates all 4 continuations" (all-hit) '(0 0 0 0))
          (gmmu-unmap #x780000 #x1000 0 0))
        ;; 3. CB0-15 rebind -> *mx-cb-bind-gen* bumps -> all 4 miss
        (seed)
        (let ((g0 *mx-cb-bind-gen*))
          (mxm (mxi set-constant-buffer-selector-a) #x200)
          (mxm (mxi set-constant-buffer-selector-b) 0)
          (mxm (mxi set-constant-buffer-selector-c) #x790000)
          (mxm (mxi bind-group-constant-buffer 0) (mxw :3d bind-group-constant-buffer (valid true) (shader-slot 2)))
          (check "CB rebind bumps *mx-cb-bind-gen*" (> *mx-cb-bind-gen* g0) t)
          (check "CB rebind invalidates all 4 continuations" (all-hit) '(0 0 0 0)))
        ;; 4. Shader stage swap -> *mx-prog-gen* bumps -> stage/unit-key/unit-bind miss
        (seed)
        (let ((g0 *mx-prog-gen*))
          (mxm (mxi set-pipeline-program 1) #x400)
          (check "shader swap bumps *mx-prog-gen*" (> *mx-prog-gen* g0) t)
          (check "shader swap invalidates stage/unit-key/unit-bind"
                 (subseq (all-hit) 0 3) '(0 0 0)))
        ;; 5. Texture barrier -> *mx-tex-barrier-gen* bumps -> stage/unit-key/unit-bind miss
        (seed)
        (let ((g0 *mx-tex-barrier-gen*))
          (mxm (mxi invalidate-texture-data-cache-no-wfi) 0)
          (check "texture barrier bumps *mx-tex-barrier-gen*" (> *mx-tex-barrier-gen* g0) t)
          (check "texture barrier invalidates stage/unit-key/unit-bind"
                 (subseq (all-hit) 0 3) '(0 0 0)))
        ;; 6. RT aliasing / eviction -> *mx-rt-gen* bumps -> stage/unit-key/unit-bind miss
        (seed)
        (let ((g0 *mx-rt-gen*))
          (mxm (mxi set-color-target-b 0) #x500000)
          (check "RT target change bumps *mx-rt-gen*" (> *mx-rt-gen* g0) t)
          (check "RT target change invalidates stage/unit-key/unit-bind"
                 (subseq (all-hit) 0 3) '(0 0 0)))
        (seed)
        (let ((g0 *mx-rt-gen*))
          (present::present-target-evicted p 0 #x9999000)
          (check "RT eviction bumps *mx-rt-gen*" (> *mx-rt-gen* g0) t)
          (check "RT eviction invalidates stage/unit-key/unit-bind"
                 (subseq (all-hit) 0 3) '(0 0 0)))))
    ;; (c) VK present-cbuf-match-p O(1) fast-hit + invalidation on cb-bind-gen / cb-mem-gen
    (let ((cc present::*present-cbufcache*)
          (old-cb (present:pr-cb p))
          (old-up (present:pr-uploads p))
          (old-u (present:pr-upload p)))
      (unwind-protect
           (progn
             (setf (present:pr-cb p) #x2222
                   (present:pr-uploads p) 12
                   (present:pr-upload p) 1024
                   (present::pcb-valid cc) 1
                   (present::pcb-cb cc) #x2222
                   (present::pcb-uploads cc) 12
                   (present::pcb-last-upload cc) 512
                   (present::pcb-mask0 cc) 1
                   (present::pcb-mask1 cc) 1
                   (present::pcb-fixed-data cc) 0
                   (present::pcb-corner-mask cc) 0
                   (present::pcb-win-used cc) 0
                   (present::pcb-bank-count cc) 2
                   (present::pcb-wseen cc) (max 1 (present:present-wpg-now))
                   (present::pcb-fast-bind-gen cc) *mx-cb-bind-gen*
                   (present::pcb-fast-mem-gen cc) (mx-cb-mem-stamp))
             (let ((wnow (present:present-wpg-now)))
               (when (= wnow 0)
                 (present:present-wpg-mark-range #x1000 4)
                 (setf (present::pcb-wseen cc) (present:present-wpg-now))))
             (present:present-cbuf-gen-hint-set *mx-cb-bind-gen* (mx-cb-mem-stamp))
             (check "VK present-cbuf-match-p O(1) fast-hit when gens match"
                    (present::present-cbuf-match-p cc p *mx-gfx* +gmmu-va-limit+ #x10000 1 1 0 0 0 0 0)
                    1)
             (mx-bump-cb-mem-gen)
             (present:present-cbuf-gen-hint-set *mx-cb-bind-gen* (mx-cb-mem-stamp))
             (check "VK present-cbuf-match-p misses fast-hit when *mx-cb-mem-gen* bumps"
                    (present::present-cbuf-match-p cc p *mx-gfx* +gmmu-va-limit+ #x10000 1 1 0 0 0 0 0)
                    0)
             (present:present-cbuf-gen-hint-reset))
        (present:present-cbuf-gen-hint-reset)
        (setf (present::pcb-valid cc) 0
              (present:pr-cb p) old-cb
              (present:pr-uploads p) old-up
              (present:pr-upload p) old-u)))
    ;; (d) PR #6166 review regression checks: set-patch -> #x200|#x400 + pso-dirty,
    ;;     gmmu-map/unmap + mx-park -> *mx-cb-mem-gen*, mx-invalidate-shader-cache -> #x100
    (setf (aref *mx-3d-dirty* 0) 0 *mx-3d-pso-dirty* 0)
    (mxm (mxi set-patch) 4)
    (check "set-patch sets #x200|#x400 dirty bits"
           (= (logand (aref *mx-3d-dirty* 0) (logior #x200 #x400)) (logior #x200 #x400)) t)
    (mx-3d-derive-dirty 0 (gfx-code topology patch-list))
    (check "set-patch marks *mx-3d-pso-dirty*" *mx-3d-pso-dirty* 1)
    (setf (aref *mx-3d-dirty* 0) 0)
    (mx-invalidate-shader-cache)
    (check "mx-invalidate-shader-cache marks #x100 vformat dirty"
           (/= (logand (aref *mx-3d-dirty* 0) #x100) 0) t)
    (let ((g0 *mx-cb-mem-gen*) (r0 *mx-rt-gen*))
      (gmmu-map #x7A0000 #x20007A0000 #x1000 0)
      (check "gmmu-map bumps *mx-cb-mem-gen* and *mx-rt-gen*"
             (list (> *mx-cb-mem-gen* g0) (> *mx-rt-gen* r0)) '(t t))
      (let ((g1 *mx-cb-mem-gen*) (r1 *mx-rt-gen*))
        (gmmu-unmap #x7A0000 #x1000 0 0)
        (check "gmmu-unmap bumps *mx-cb-mem-gen* and *mx-rt-gen*"
               (list (> *mx-cb-mem-gen* g1) (> *mx-rt-gen* r1)) '(t t))))
    (let ((g0 *mx-cb-mem-gen*) (st0 (mx-cb-mem-stamp)) (wpg (present:present-wpg-now)))
      (mx-cb-bind-cont-commit 0 #x1001 7 5 #x1 #x1 0 wpg)
      (mx-park 0 +park-syncpoint+ 0 0 1 0)
      (check "mx-park bumps *mx-cb-mem-gen*, stamp, and invalidates cb-bind-cont"
             (list (> *mx-cb-mem-gen* g0) (/= (mx-cb-mem-stamp) st0)
                   (mx-cb-bind-cont-hit-p 0 #x1001 7 5 #x1 #x1 0 wpg))
             '(t t 0)))
    (mx-cont-invalidate-all))
  nil)

(defun no-fs-and-fs-skip-units ()
  "no-fs draw (e1 = +progs-entries+) does not OOB in mx-vk-stage-unit-key or mx-vk-units, and TCS/TES/GS re-resolution honors fs-skip."
  (let ((p present:*present*)
        (none (present::+progs-entries+))
        (orig-unit (symbol-function 'mx-vk-unit))
        (orig-bind (symbol-function 'present:present-vkcache-bind))
        (orig-alive (symbol-function 'present:present-vkcache-stage-alive-p)))
    (present:present-frame p)
    (present:progs-reset)
    (present:present-texpart-invalidate)
    (mx-cont-invalidate-all)
    (mxm (mxi set-tex-header-pool-b) 0)
    ;; 1. mx-vk-stage-unit-key on out-of-range entry (+progs-entries+) returns 1 without OOB.
    (check "no-fs mx-vk-stage-unit-key returns 1"
           (mx-vk-stage-unit-key p 0 (gfx-code shade-stage fragment) none) 1)
    ;; 2. mx-vk-units on a no-fs draw (e1 = +progs-entries+) succeeds without OOB.
    (let ((e0 (present:progs-store #x81000 0 (gfx-code shade-stage vertex) 0 1 #x81000 16 #xA101 0 4)))
      (setf (aref *mx-vk-entry* 0) e0
            (aref *mx-vk-entry* 1) none
            (aref *mx-vk-entry* 2) none
            (aref *mx-vk-entry* 3) none
            (aref *mx-vk-entry* 4) none
            (aref *mx-vk-mask* 0) 0
            (aref *mx-vk-mask* 1) 0
            (gfx-ref *mx-gfx* program (gfx-code shade-stage fragment) identity) 0)
      (check "no-fs mx-vk-units succeeds" (mx-vk-units p 0) 0))
    ;; 3. TCS/TES/GS base-mask re-resolution must skip fs-skip (storage-only) slots.
    (let* ((e0 (present:progs-store #x82000 0 (gfx-code shade-stage vertex) 0 2 #x82000 16 #xA201 0 4))
           (e1 (present:progs-store #x83000 0 (gfx-code shade-stage fragment) 0 3 #x83000 16 #xA202 0 4))
           (e2 (present:progs-store #x84000 0 (gfx-code shade-stage tess-control) 0 4 #x84000 16 #xA203 0 4))
           (fs-u2-seen 0))
      (present::progs-set-unit e0 2 #x20)
      (present::progs-set-unit e1 0 #x21)
      (present::progs-set-unit e1 2 #x22)
      (present::progs-set-unit e2 28 #x23)
      (setf (aref *mx-vk-entry* 0) e0
            (aref *mx-vk-entry* 1) e1
            (aref *mx-vk-entry* 2) e2
            (aref *mx-vk-entry* 3) none
            (aref *mx-vk-entry* 4) none
            (aref *mx-vk-mask* 0) 0
            ;; fs-su bit 2 set (shift 26), fs-tu bit 0 set (shift 18) -> fs-skip = #b100 (unit 2).
            (aref *mx-vk-mask* 1) (logior (ash #b001 18) (ash #b100 26))
            (gfx-ref *mx-gfx* program (gfx-code shade-stage fragment) identity) #x83000)
      (unwind-protect
          (progn
            (setf (symbol-function 'mx-vk-unit)
                  (lambda (pp ch st ent u w)
                    (declare (ignore pp ch ent w))
                    (when (and (= st (gfx-code shade-stage fragment)) (= u 2))
                      (setq fs-u2-seen (+ fs-u2-seen 1)))
                    (when (= st (gfx-code shade-stage tess-control))
                      (setf (present:pr-uploads p) (wrap 32 (+ (present:pr-uploads p) 1))))
                    (present:present-tex-set-unit u (+ #x9000 u) (+ #x9100 u) 0)
                    0)
                  (symbol-function 'present:present-vkcache-bind) (lambda (pp m) (declare (ignore pp m)) 1)
                  (symbol-function 'present:present-vkcache-stage-alive-p) (lambda (m) (declare (ignore m)) t))
            (present:present-texpart-invalidate)
            (check "tcs+fs-skip re-resolve succeeds" (mx-vk-units p 0) 0)
            (check "tcs+fs-skip never resolves fs storage-only slot 2" fs-u2-seen 0))
        (setf (symbol-function 'mx-vk-unit) orig-unit
              (symbol-function 'present:present-vkcache-bind) orig-bind
              (symbol-function 'present:present-vkcache-stage-alive-p) orig-alive)
        (present:present-texpart-invalidate)
        (mx-cont-invalidate-all))))
  nil)

(stale-texture)
(stale-units)
(stale-tmemo-coherency)
(vb-wb-alias-cache-coherency)
(stale-indices)
(compute-stores)
(slices)
(depth-target)
(cb-table-and-wpg)
(data-and-units)
(draw-state-dirty-skip-coherency)
(no-fs-and-fs-skip-units)
(format t "~D failed~%" *failed*)
(unless (= *failed* 0) (error "something old stays"))
