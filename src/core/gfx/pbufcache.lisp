;;;; pbufcache.lisp - host-neutral persistent GPU buffer cache surviving upload-ring wrap with 4 KiB dirty-page patching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tier 1 persistent device-local buffer cache layered above Tier 0 (*PRESENT-BUFCACHE* in common.lisp).
;;;; Entries survive upload-ring wrap (PRESENT-BUFCACHE-RESET-RING) and frame rotation while 4 KiB CPU
;;;; write-tracking (PRESENT-WPG-TRACKED-P) is active. When a cached guest buffer is partially modified,
;;;; only the dirty 4 KiB pages are coalesced into contiguous runs (PRESENT-WPG-DIRTY-RUNS), staged into
;;;; the upload ring, and patched onto the GPU via host-neutral PRESENT-PBUF-PATCH.
;;;;
;;;; Linearizability invariant:
;;;;   1. PRESENT-WPG-ARM-AND-NOW is always called BEFORE scanning dirty runs and BEFORE reading guest RAM
;;;;      via PRESENT-GUEST-PUT, capturing SCAN-TOK prior to any read so concurrent CPU writes either land
;;;;      before arming (visible in RAM + dirty scan) or fault after arming with generation > SCAN-TOK.
;;;;   2. An entry is one READING of its guest range: HOW is 0 when the bytes were copied as they are, else the caller's
;;;;      word for what it made of them (stride, element, byte swap, restart index, packed so that two readings never
;;;;      have the same word). A lookup finds its own reading alone. Only bytes copied as they are can be patched or
;;;;      serve a shorter request: another reading is dropped when it was written, and its caller makes it again.
;;;;   3. An entry that the frame being made or the one before it used is never put out for another (PRESENT-PBUF-RECENT-P):
;;;;      draws come in the same order each frame, so the entry used least recently is the one that is needed next, and where
;;;;      a frame asks for more than there is room for, each would put out the next. Where such entries have all the places
;;;;      of a reading, and a quarter of all, the cache takes twice as many (PRESENT-PBUFCACHE-GROW), up to the arrays'
;;;;      length: how many a scene needs, only the scene knows. What has no room then goes to the ring.
;;;;   4. Host backends opt in by overriding the five NOTINLINE hooks below; non-GPU / SW backends keep
;;;;      the zero-cost default stubs.

(in-package :present)

(defconstant +present-pbuf-most+ 16384) ; the arrays' length: a battle frame of BLUS31197 asks for about 1,490 ranges
(defmacro +present-pbuf-max-runs+ () 64)
(defconstant +present-pbuf-default-budget+ (* 256 1024 1024))

(declaim (notinline present-pbuf-supported-p present-pbuf-alloc present-pbuf-free
                    present-pbuf-patch present-pbuf-gpu-va present-pbuf-stage-bytes))

(defun present-pbuf-stage-bytes (p address bytes)
  "Staging hook: allocate BYTES in upload ring and copy guest ADDRESS into it -> upload offset or #xFFFFFFFF."
  (declare (type present p) (type u64 address) (type u32 bytes) (ignorable p address bytes))
  #xFFFFFFFF)

(defun present-pbuf-supported-p ()
  "Backend hook: 1 when persistent device-local buffer cache hooks are active, else 0."
  0)

(defun present-pbuf-alloc (bytes)
  "Backend hook: allocate a persistent device-local buffer of BYTES -> opaque non-zero handle, or 0."
  (declare (type u32 bytes) (ignorable bytes))
  0)

(defun present-pbuf-free (handle)
  "Backend hook: retire/free persistent buffer HANDLE. Frames in flight may still read it: the backend gives its memory
   away only when they are done."
  (declare (type u64 handle) (ignorable handle))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  "Backend hook: copy BYTES from upload ring UPLOAD-OFF into persistent buffer HANDLE at DST-OFF -> 1/0. Draws recorded
   before read the old bytes and draws after it the new ones: the backend copies outside a render pass, between barriers
   against the reads before and after."
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignorable handle dst-off upload-off bytes))
  0)

(defun present-pbuf-gpu-va (handle)
  "Backend hook: GPU virtual address of persistent buffer HANDLE (for VA-addressed backends) -> u64 or 0."
  (declare (type u64 handle) (ignorable handle))
  0)

(define-present-soa-struct present-pbufcache pbc1-
  (cap 256 :type u32)     ; the entries in use, a power of two (PRESENT-PBUFCACHE-OPEN, -GROW)
  (least 8192 :type u32)  ; a buffer of fewer bytes is not kept
  (active 0 :type u32)
  (pbm-all 0 :type u8)
  (live-bytes 0 :type u64)
  (budget +present-pbuf-default-budget+ :type u64) ; the most bytes of all buffers; the machine sets its own
  (use-clock 0 :type u64)
  (:arr pbm 64 (unsigned-byte 64))
  (:arr valid 16384 (unsigned-byte 8))
  (:arr address 16384 (unsigned-byte 64))
  (:arr how 16384 (unsigned-byte 64))
  (:arr bytes 16384 (unsigned-byte 32))   ; the guest range that was read: what is watched, invalidated and looked up
  (:arr room 16384 (unsigned-byte 32))    ; what the reading takes in its buffer: what is allocated and counted
  (:arr handle 16384 (unsigned-byte 64))
  (:arr wseen 16384 (unsigned-byte 64))
  (:arr last-use 16384 (unsigned-byte 64))
  (:arr last-up-gen 16384 (unsigned-byte 32))
  (:arr run-offs 64 (unsigned-byte 32))
  (:arr run-lens 64 (unsigned-byte 32))
  (hits 0 :type u64)
  (ring-survivals 0 :type u64)
  (patches 0 :type u64)
  (patch-bytes 0 :type u64)
  (saved-bytes 0 :type u64)
  (promotes 0 :type u64)
  (evicts 0 :type u64)
  (refused 0 :type u64)        ; readings that found no room among recent ones
  (full-gen 0 :type u32)       ; the upload epoch + 1 in which the budget had no entry to give up: nobody looks again in it
  (invalidated 0 :type u64))

(declaim (type present-pbufcache *present-pbufcache*))
(defparameter *present-pbufcache* (make-present-pbufcache))

(defun present-pbuf-slot (pb address how)
  "Hash slot in [0, PBC1-CAP) for the reading HOW of guest buffer ADDRESS."
  (declare (type present-pbufcache pb) (type u64 address how))
  ;; scattered: where neighbours lie in a row, another range that comes upon the row finds its four places taken
  (logand (wrap 32 (ash (wrap 64 (* (logxor address (wrap 64 (* how #xC2B2AE3D27D4EB4F))) #x9E3779B97F4A7C15)) -32))
          (- (pbc1-cap pb) 1)))

(defun present-pbufcache-drop-slot (pb s)
  "Free and clear valid slot S in PB."
  (declare (type present-pbufcache pb) (type u32 s))
  (when (= (aref (pbc1-valid pb) s) 1)
    (let ((h (aref (pbc1-handle pb) s))
          (room (the u64 (aref (pbc1-room pb) s))))
      (declare (type u64 h room))
      (when (/= h 0)
        (present-pbuf-free h))
      (setf (aref (pbc1-valid pb) s) 0
            (aref (pbc1-handle pb) s) 0
            (aref (pbc1-bytes pb) s) 0
            (aref (pbc1-room pb) s) 0
            (pbc1-active pb) (if (> (pbc1-active pb) 0) (- (pbc1-active pb) 1) 0)
            (pbc1-live-bytes pb) (if (>= (pbc1-live-bytes pb) room) (- (pbc1-live-bytes pb) room) 0))))
  nil)

(defun present-pbufcache-reset ()
  "Free all persistent buffer entries in *PRESENT-PBUFCACHE* and reset page-hash bitmap."
  (let ((pb *present-pbufcache*))
    (when (> (pbc1-active pb) 0)
      (dotimes (i (pbc1-cap pb))
        (when (= (aref (pbc1-valid pb) i) 1)
          (present-pbufcache-drop-slot pb i))))
    (setf (pbc1-active pb) 0
          (pbc1-live-bytes pb) 0
          (pbc1-pbm-all pb) 0)
    (present-pbm-clear (pbc1-pbm pb)))
  nil)

(defun present-pbufcache-open (entries least)
  "Drop all entries, then make room for ENTRIES buffers, and keep none of fewer than LEAST bytes -> the number of
   entries there are now, the next power of two; 0 when ENTRIES is 0 or over +PRESENT-PBUF-MOST+, and nothing changes."
  (declare (type u32 entries least))
  (when (or (= entries 0) (> entries +present-pbuf-most+)) (return-from present-pbufcache-open 0))
  (present-pbufcache-reset)
  (let ((cap 4))    ; what a lookup probes
    (declare (type u32 cap))
    (loop while (< cap entries) do (setq cap (* 2 cap)))
    (setf (pbc1-cap *present-pbufcache*) cap
          (pbc1-least *present-pbufcache*) least)
    cap))

(defun present-pbufcache-invalidate-all ()
  "Override common.lisp hook: drop all persistent buffers on WPG reset or full stage invalidation."
  (present-pbufcache-reset)
  nil)

(defun present-pbufcache-invalidate-range (address bytes)
  "Override common.lisp hook: drop persistent buffers overlapping [ADDRESS, ADDRESS + BYTES)."
  (declare (type u64 address bytes))
  (when (= bytes 0)
    (return-from present-pbufcache-invalidate-range nil))
  (let ((pb *present-pbufcache*))
    (when (and (> (pbc1-active pb) 0)
               (/= (present-pbm-hit-p (pbc1-pbm pb) (pbc1-pbm-all pb) address bytes) 0))
      (let ((end (present-u64-end address bytes)))
        (declare (type u64 end))
        (dotimes (i (pbc1-cap pb))
          (when (= (aref (pbc1-valid pb) i) 1)
            (let* ((ea (aref (pbc1-address pb) i))
                   (eb (aref (pbc1-bytes pb) i))
                   (ee (present-u64-end ea (the u64 eb))))
              (declare (type u64 ea ee) (type u32 eb))
              (when (and (< ea end) (< address ee))
                (present-pbufcache-drop-slot pb i)
                (setf (pbc1-invalidated pb) (+ (pbc1-invalidated pb) 1)))))))
      (when (= (pbc1-active pb) 0)
        (present-pbm-clear (pbc1-pbm pb))
        (setf (pbc1-pbm-all pb) 0))))
  nil)

(defun present-pbuf-recent-p (pb s up-gen)
  "1 when slot S of PB was used in the upload epoch UP-GEN or the one before it, else 0"
  (declare (type present-pbufcache pb) (type u32 s up-gen))
  (if (<= (wrap 32 (- up-gen (aref (pbc1-last-up-gen pb) s))) 1) 1 0))

(defun present-pbufcache-evict-lru (pb up-gen)
  "Evict the least-recently-used valid entry in PB -> 1 if evicted, 0 if there is none that is not recent in UP-GEN. It looks
   at all PBC1-CAP entries."
  (declare (type present-pbufcache pb) (type u32 up-gen))
  (let ((best #xFFFFFFFF)
        (best-use #xFFFFFFFFFFFFFFFF))
    (declare (type u32 best) (type u64 best-use))
    (dotimes (i (pbc1-cap pb))
      (when (= (aref (pbc1-valid pb) i) 1)
        (let ((u (aref (pbc1-last-use pb) i)))
          (declare (type u64 u))
          (when (or (= best #xFFFFFFFF) (< u best-use))
            (setq best i best-use u)))))
    (when (or (= best #xFFFFFFFF) (= (present-pbuf-recent-p pb best up-gen) 1))
      (return-from present-pbufcache-evict-lru 0))
    (present-pbufcache-drop-slot pb best)
    (setf (pbc1-evicts pb) (+ (pbc1-evicts pb) 1))
    (when (= (pbc1-active pb) 0)
      (present-pbm-clear (pbc1-pbm pb))
      (setf (pbc1-pbm-all pb) 0))
    1))

(defun present-pbufcache-lookup-or-patch (p address bytes how)
  "Look up persistent buffer for the reading HOW of the guest range (ADDRESS, BYTES), 0: the bytes as they are.
   If clean, returns (values handle 0) with zero copies even across upload-ring wraps.
   If dirty, arms WPG and captures SCAN-TOK BEFORE scanning dirty 4 KiB runs and reading guest RAM,
   patches only the dirty runs via PRESENT-PBUF-PATCH, and returns (values handle 0).
   Returns (values 0 0) on miss, writeback overlap or patch failure. A patch is of the entry's whole range, which may be
   longer than BYTES, so a writeback that is still to come anywhere in it refuses it. An entry of another reading that is
   dirty is dropped, a miss."
  (declare (type present p) (type u64 address how) (type u32 bytes))
  (when (or (= (present-pbuf-supported-p) 0)
            (= (present-wpg-tracked-p) 0)
            (= bytes 0)
            (/= (gfx-win-wb-overlaps-p address bytes) 0))
    (return-from present-pbufcache-lookup-or-patch (values 0 0)))
  (let ((pb *present-pbufcache*))
    (when (= (pbc1-active pb) 0)
      (return-from present-pbufcache-lookup-or-patch (values 0 0)))
    (let ((base (present-pbuf-slot pb address how))
          (up-gen (pr-uploads p)))
      (declare (type u32 base up-gen))
      (dotimes (k 4)
        (let ((s (logand (+ base k) (- (pbc1-cap pb) 1))))
          (declare (type u32 s))
          (when (and (= (aref (pbc1-valid pb) s) 1)
                     (= (aref (pbc1-address pb) s) address)
                     (= (aref (pbc1-how pb) s) how)
                     (if (= how 0) (>= (aref (pbc1-bytes pb) s) bytes) (= (aref (pbc1-bytes pb) s) bytes)))
            (let* ((eb (aref (pbc1-bytes pb) s))
                   (h (aref (pbc1-handle pb) s))
                   (old-wseen (aref (pbc1-wseen pb) s))
                   (dirty (present-wpg-written-since-p address (the u64 eb) old-wseen)))
              (declare (type u32 eb dirty) (type u64 h old-wseen))
              (when (= dirty 0)
                (setf (pbc1-use-clock pb) (+ (pbc1-use-clock pb) 1)
                      (aref (pbc1-last-use pb) s) (pbc1-use-clock pb)
                      (pbc1-hits pb) (+ (pbc1-hits pb) 1))
                (when (/= (aref (pbc1-last-up-gen pb) s) up-gen)
                  (setf (aref (pbc1-last-up-gen pb) s) up-gen
                        (pbc1-ring-survivals pb) (+ (pbc1-ring-survivals pb) 1)))
                (return-from present-pbufcache-lookup-or-patch (values h 0)))
              (when (/= how 0)
                (present-pbufcache-drop-slot pb s)
                (return-from present-pbufcache-lookup-or-patch (values 0 0)))
              (when (/= (gfx-win-wb-overlaps-p address (the u64 eb)) 0)
                (return-from present-pbufcache-lookup-or-patch (values 0 0)))
              ;; Dirty: linearizable sequence — arm WPG & capture scan-tok BEFORE scanning runs & reading RAM.
              (let ((scan-tok (present-wpg-arm-and-now address (the u64 eb))))
                (declare (type u64 scan-tok))
                (when (= scan-tok 0)
                  (present-pbufcache-drop-slot pb s)
                  (return-from present-pbufcache-lookup-or-patch (values 0 0)))
                (let ((roffs (pbc1-run-offs pb))
                      (rlens (pbc1-run-lens pb)))
                  (multiple-value-bind (nruns dbytes)
                      (present-wpg-dirty-runs address (the u64 eb) old-wseen roffs rlens (+present-pbuf-max-runs+))
                    (declare (type u32 nruns dbytes))
                    (when (= nruns #xFFFFFFFF)
                      (setf (aref roffs 0) 0
                            (aref rlens 0) eb)
                      (setq nruns 1 dbytes eb))
                    (when (> nruns 0)
                      (dotimes (r nruns)
                        (let* ((roff (aref roffs r))
                               (rlen (aref rlens r))
                               (up-at (present-pbuf-stage-bytes p (wrap 64 (+ address (the u64 roff))) rlen)))
                          (declare (type u32 roff rlen up-at))
                          (when (or (= up-at #xFFFFFFFF)
                                    (= (present-pbuf-patch h roff up-at rlen) 0))
                            (present-pbufcache-drop-slot pb s)
                            (return-from present-pbufcache-lookup-or-patch (values 0 0)))))
                      (setf (pbc1-patches pb) (+ (pbc1-patches pb) 1)
                            (pbc1-patch-bytes pb) (+ (pbc1-patch-bytes pb) (the u64 dbytes)))
                      (when (< dbytes eb)
                        (setf (pbc1-saved-bytes pb) (+ (pbc1-saved-bytes pb) (the u64 (- eb dbytes))))))
                    (setf (aref (pbc1-wseen pb) s) scan-tok
                          (pbc1-use-clock pb) (+ (pbc1-use-clock pb) 1)
                          (aref (pbc1-last-use pb) s) (pbc1-use-clock pb))
                    (when (/= (aref (pbc1-last-up-gen pb) s) up-gen)
                      (setf (aref (pbc1-last-up-gen pb) s) up-gen
                            (pbc1-ring-survivals pb) (+ (pbc1-ring-survivals pb) 1)))
                    (return-from present-pbufcache-lookup-or-patch (values h 0)))))))))))
  (values 0 0))

(defun present-pbufcache-move (pb from to)
  "the entry at slot FROM of PB goes to the free slot TO"
  (declare (type present-pbufcache pb) (type u32 from to))
  (macrolet ((move (&rest columns)
               `(progn ,@(loop for c in columns collect `(setf (aref (,c pb) to) (aref (,c pb) from))))))
    (move pbc1-valid pbc1-address pbc1-how pbc1-bytes pbc1-room pbc1-handle pbc1-wseen pbc1-last-use pbc1-last-up-gen))
  (setf (aref (pbc1-valid pb) from) 0)
  nil)

(defun present-pbufcache-grow (pb)
  "twice as many entries, each where a lookup finds it -> 1, or 0 at the arrays' length. A slot's hash gets one more bit, so
   the entry at slot S, K after its hash's slot, belongs at S or at S + the old number, and no two at the same one"
  (declare (type present-pbufcache pb))
  (let* ((old (pbc1-cap pb)) (cap (* 2 old)))
    (declare (type u32 old cap))
    (when (> cap +present-pbuf-most+) (return-from present-pbufcache-grow 0))
    (setf (pbc1-cap pb) cap)
    (dotimes (s old)
      (when (= (aref (pbc1-valid pb) s) 1)
        (let* ((base (present-pbuf-slot pb (aref (pbc1-address pb) s) (aref (pbc1-how pb) s)))
               (k (logand (- s base) (- old 1)))
               (to (logand (+ base k) (- cap 1))))
          (declare (type u32 base k to))
          (unless (= to s) (present-pbufcache-move pb s to)))))
    1))

(defun present-pbufcache-promote (p address bytes up-at wseen how room)
  "Promote an already-staged guest buffer at upload offset UP-AT (with WSEEN captured before PRESENT-GUEST-PUT)
   into *PRESENT-PBUFCACHE* as the reading HOW of the guest range (ADDRESS, BYTES), which takes ROOM bytes at UP-AT:
   BYTES for the bytes as they are, any number for another reading -> persistent handle, or 0 if not promoted."
  (declare (type present p) (type u64 address wseen how) (type u32 bytes up-at room))
  (let ((pb *present-pbufcache*) (up-gen (pr-uploads p)))
    (declare (type u32 up-gen))
    (when (or (= (present-pbuf-supported-p) 0)
              (= (present-wpg-tracked-p) 0)
              (= wseen 0)
              (present-wseen-intrajob-p wseen)
              (= up-at #xFFFFFFFF)
              (= bytes 0)
              (= room 0)
              (and (= how 0) (/= room bytes))
              (< room (pbc1-least pb))
              (> (the u64 room) (pbc1-budget pb))
              (/= (gfx-win-wb-overlaps-p address bytes) 0))
      (return-from present-pbufcache-promote 0))
    ;; Ensure VRAM budget headroom via LRU eviction.
    (loop while (and (> (+ (pbc1-live-bytes pb) (the u64 room)) (pbc1-budget pb))
                     (> (pbc1-active pb) 0))
          do (when (or (= (pbc1-full-gen pb) (wrap 32 (1+ up-gen))) (= (present-pbufcache-evict-lru pb up-gen) 0))
               (setf (pbc1-full-gen pb) (wrap 32 (1+ up-gen))
                     (pbc1-refused pb) (+ (pbc1-refused pb) 1))
               (return-from present-pbufcache-promote 0)))
    (when (> (+ (pbc1-live-bytes pb) (the u64 room)) (pbc1-budget pb))
      (return-from present-pbufcache-promote 0))
    ;; Find slot in 4-way probe window (the slot that a lookup of this reading looks at, an empty one, or the LRU one unless it is recent).
    (let ((base (present-pbuf-slot pb address how))
          (slot #xFFFFFFFF)
          (best-lru #xFFFFFFFF)
          (best-use #xFFFFFFFFFFFFFFFF))
      (declare (type u32 base slot best-lru) (type u64 best-use))
      (dotimes (k 4)
        (let ((s (logand (+ base k) (- (pbc1-cap pb) 1))))
          (declare (type u32 s))
          (cond
            ((= (aref (pbc1-valid pb) s) 0) (when (= slot #xFFFFFFFF) (setq slot s)))
            ((and (= (aref (pbc1-address pb) s) address) (= (aref (pbc1-how pb) s) how)
                  (or (= how 0) (= (aref (pbc1-bytes pb) s) bytes)))
              (setq slot s)
              (return))
            (t
              (let ((u (aref (pbc1-last-use pb) s)))
                (declare (type u64 u))
                (when (or (= best-lru #xFFFFFFFF) (< u best-use))
                  (setq best-lru s best-use u)))))))
      (when (= slot #xFFFFFFFF)
        (when (= (present-pbuf-recent-p pb best-lru up-gen) 1)
          ;; (four places fill by chance, too: at a quarter of the entries it is one range in some hundreds)
          (when (and (>= (* 4 (the u64 (pbc1-active pb))) (pbc1-cap pb)) (= (present-pbufcache-grow pb) 1))
            (return-from present-pbufcache-promote
              (present-pbufcache-promote p address bytes up-at wseen how room)))
          (setf (pbc1-refused pb) (+ (pbc1-refused pb) 1))
          (return-from present-pbufcache-promote 0))
        (setq slot best-lru))
      (when (= (aref (pbc1-valid pb) slot) 1)
        (present-pbufcache-drop-slot pb slot)
        (setf (pbc1-evicts pb) (+ (pbc1-evicts pb) 1)))
      (let ((h (present-pbuf-alloc room)))
        (declare (type u64 h))
        (when (= h 0)
          (return-from present-pbufcache-promote 0))
        (when (= (present-pbuf-patch h 0 up-at room) 0)
          (present-pbuf-free h)
          (return-from present-pbufcache-promote 0))
        (setf (pbc1-use-clock pb) (+ (pbc1-use-clock pb) 1)
              (aref (pbc1-valid pb) slot) 1
              (aref (pbc1-address pb) slot) address
              (aref (pbc1-how pb) slot) how
              (aref (pbc1-bytes pb) slot) bytes
              (aref (pbc1-room pb) slot) room
              (aref (pbc1-handle pb) slot) h
              (aref (pbc1-wseen pb) slot) wseen
              (aref (pbc1-last-use pb) slot) (pbc1-use-clock pb)
              (aref (pbc1-last-up-gen pb) slot) up-gen
              (pbc1-active pb) (+ (pbc1-active pb) 1)
              (pbc1-live-bytes pb) (+ (pbc1-live-bytes pb) (the u64 room))
              (pbc1-promotes pb) (+ (pbc1-promotes pb) 1))
        (when (/= (present-pbm-add (pbc1-pbm pb) address (the u64 bytes)) 0)
          (setf (pbc1-pbm-all pb) 1))
        h))))

;;; ---- readings that stay in the upload space ----
;;; A draw's vertices and indices are asked for here first. kept.lisp answers for the machines that load it.

(declaim (notinline present-kept-wanted present-kept-open present-kept-end present-kept-turn present-kept-find
                    present-kept-note present-kept-set-note))

(defun present-kept-wanted ()
  "the machine's: 1 when its draws' vertices and indices are to be kept, and the host tells what is written"
  0)
(defun present-kept-open (base end turns)
  "the upload space's [BASE, END) keeps what is made there, TURNS frames may be in flight -> 1; END 0 closes it -> 0"
  (declare (type u32 base end turns) (ignorable base end turns))
  0)
(defun present-kept-end () "the end of the part, 0: closed" 0)
(defun present-kept-turn () "a frame begins in the place of one that is done" nil)
(defun present-kept-find (p address bytes how room)
  "The reading HOW of the guest BYTES at ADDRESS, ROOM bytes long -> (values what at place). WHAT 1: it is at the upload
   offset AT. 2: it is to be made at AT, now. 0: it goes to the ring. PLACE is for PRESENT-KEPT-NOTE."
  (declare (type present p) (type u32 address bytes room) (type u64 how) (ignorable p address bytes how room))
  (values 0 0 0))
(defun present-kept-note (place)
  "the caller's word of what is at PLACE"
  (declare (type u32 place) (ignorable place))
  0)
(defun present-kept-set-note (place note)
  (declare (type u32 place) (type u64 note) (ignorable place note))
  nil)

(defun present-kept-vertices (stride gbytes hbytes format)
  "the word for COUNT elements of FORMAT, GBYTES each and STRIDE apart, made HBYTES each; 0: they are not kept"
  (declare (type u32 stride gbytes hbytes format))
  (if (or (>= stride 16384) (>= gbytes 128) (>= hbytes 128))
      0
      (the u64 (logior 1 (ash stride 2) (ash gbytes 16) (ash hbytes 23) (ash (the u64 format) 30)))))

(defun present-kept-indices (wide restart restart-index)
  "the word for big-endian indices of 32 bits (WIDE) or 16 made native ones of 32"
  (declare (type u1 wide restart) (type u32 restart-index))
  (the u64 (logior 2 (ash wide 2) (ash restart 3) (if (= restart 1) (ash (the u64 restart-index) 4) 0))))
