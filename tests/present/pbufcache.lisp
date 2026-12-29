;;;; pbufcache.lisp - unit tests for host-neutral persistent dirty-page GPU buffer cache (src/core/gfx/pbufcache.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The backend's hooks are stand-ins that count; STAGE below is what a draw does with the cache.

(in-package :present)

(defparameter *test-put-calls* 0)
(defparameter *test-put-bytes* 0)
(defparameter *test-pbuf-next* #x5000)
(defparameter *test-pbuf-allocs* 0)
(defparameter *test-pbuf-alloc-bytes* 0)
(defparameter *test-pbuf-frees* 0)
(defparameter *test-pbuf-patches* 0)
(defparameter *test-pbuf-last-dst* 0)
(defparameter *test-pbuf-last-len* 0)
(defparameter *test-pbuf-patch-bytes* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *test-put-calls* (+ *test-put-calls* 1)
        *test-put-bytes* (+ *test-put-bytes* bytes))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-pbuf-supported-p () 1)

(defun present-pbuf-alloc (bytes)
  (declare (type u32 bytes))
  (when (= bytes 0) (return-from present-pbuf-alloc 0))
  (setq *test-pbuf-allocs* (+ *test-pbuf-allocs* 1)
        *test-pbuf-alloc-bytes* bytes
        *test-pbuf-next* (+ *test-pbuf-next* #x10))
  *test-pbuf-next*)

(defun present-pbuf-free (handle)
  (declare (type u64 handle))
  (when (/= handle 0)
    (setq *test-pbuf-frees* (+ *test-pbuf-frees* 1)))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignorable upload-off))
  (when (or (= handle 0) (= bytes 0))
    (return-from present-pbuf-patch 0))
  (setq *test-pbuf-patches* (+ *test-pbuf-patches* 1)
        *test-pbuf-last-dst* dst-off
        *test-pbuf-last-len* bytes
        *test-pbuf-patch-bytes* (+ *test-pbuf-patch-bytes* bytes))
  1)

(defun present-pbuf-stage-bytes (p address bytes)
  (declare (type present p) (type u64 address) (type u32 bytes))
  (let ((at (present-upload-block p bytes)))
    (declare (type u32 at))
    (if (or (= at #xFFFFFFFF) (= (present-guest-put at address bytes) 0)) #xFFFFFFFF at)))

(defun stage (p address bytes &optional (how 0) (room bytes))
  "the persistent buffer of the reading HOW of BYTES of guest memory at ADDRESS -> its handle, or 0: the cache's own,
   else the ROOM bytes that the reading makes of them are staged and given to the cache"
  (declare (type present p) (type u64 address how) (type u32 bytes room))
  (let ((h (present-pbufcache-lookup-or-patch p address bytes how)))
    (declare (type u64 h))
    (if (/= h 0)
        h
        (let* ((wseen (present-wpg-arm-and-now address bytes)) (at (present-pbuf-stage-bytes p address room)))
          (declare (type u64 wseen) (type u32 at))
          (present-pbufcache-promote p address bytes at wseen how room)))))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun readings (p)
  "two draws read one range in two ways, the bytes as they are and as vertices: each has its own entry, though both
   are looked for in the same place"
  (let* ((pb *present-pbufcache*) (ea #x1300000)
         (vertices (loop for how from 1 when (= (present-pbuf-slot pb ea how) (present-pbuf-slot pb ea 0)) return how))
         (h0 (stage p ea 65536)) (h1 (stage p ea 65536 vertices)))
    (check "two readings, two entries" (list (pbc1-active pb) (/= h0 h1)) '(2 t))
    (let ((puts *test-put-calls*))
      (check "each finds its own" (list (stage p ea 65536) (stage p ea 65536 vertices)) (list h0 h1))
      (check "a shorter request of the bytes as they are finds it" (stage p ea 32768) h0)
      (check "and nothing was copied" (- *test-put-calls* puts) 0))
    (check "a shorter request of the vertices does not" (present-pbufcache-lookup-or-patch p ea 32768 vertices) 0)
    (present-wpg-mark-range (+ ea #x2000) 64)
    (let ((bytes *test-put-bytes*) (frees *test-pbuf-frees*))
      (check "written: the bytes as they are get one page"
             (list (stage p ea 65536) (- *test-put-bytes* bytes)) (list h0 4096))
      (check "written: the vertices are made again, whole, in a new place"
             (list (/= (stage p ea 65536 vertices) h1) (- *test-put-bytes* bytes) (- *test-pbuf-frees* frees))
             (list t (+ 4096 65536) 1)))))

(defun spans (p)
  "a reading takes another number of bytes than the guest range that it was made of: the range is what is watched, the
   buffer's size what is allocated and counted"
  (let ((pb *present-pbufcache*) (small #x1500000) (large #x1600000))
    (present-pbufcache-reset)
    ;; 64 KiB of the guest's become 16, as one attribute of a wide vertex
    (let ((h (stage p small 65536 5 16384)))
      (check "the buffer has the reading's size"
             (list *test-pbuf-alloc-bytes* *test-pbuf-last-len* (pbc1-live-bytes pb)) '(16384 16384 16384))
      (check "it is found by the guest's range" (stage p small 65536 5 16384) h)
      (present-wpg-mark-range (+ small 49152) 4)
      (check "a write in the range, past the buffer's size: made again" (/= (stage p small 65536 5 16384) h) t)
      (present-stage-invalidate-range (+ small 49152) 4)
      (check "and invalidated there: dropped" (list (pbc1-active pb) (pbc1-live-bytes pb)) '(0 0)))
    ;; 4 KiB of the guest's become 12, as indices of 16 bits made triangles of 32
    (let ((h (stage p large 4096 9 12288)))
      (present-wpg-mark-range (+ large 8192) 4)
      (check "a write past the range, inside the buffer's size: still good" (stage p large 4096 9 12288) h)
      (present-stage-invalidate-range (+ large 8192) 4)
      (check "and invalidated there: still good" (list (pbc1-active pb) (stage p large 4096 9 12288)) (list 1 h))
      (check "the bytes as they are take what they are: another size is refused" (stage p #x1700000 65536 0 16384) 0)
      ;; one reading of two lengths: neither takes the other's place
      (let ((longer (stage p large 8192 9 24576)))
        (check "two lengths of one reading, two entries"
               (list (pbc1-active pb) (stage p large 4096 9 12288) (stage p large 8192 9 24576))
               (list 2 h longer)))
      (present-stage-invalidate-range (+ large 4096) 4)
      (check "the longer one dropped, its buffer's size given back" (list (pbc1-active pb) (pbc1-live-bytes pb)) '(1 12288)))))

(defun nothing-asked (p)
  "no bytes make no entry and put none out, even where no size is too small"
  (let ((pb *present-pbufcache*))
    (present-pbufcache-open 4 0)
    (dotimes (k 4) (stage p (+ #x1800000 (* 65536 k)) 256))
    (let ((frees *test-pbuf-frees*) (seen (present-wpg-arm-and-now #x1900000 256)))
      (check "no bytes" (list (present-pbufcache-promote p #x1900000 0 0 seen 0 0)
                              (present-pbufcache-promote p #x1900000 0 0 seen 3 256)
                              (present-pbufcache-promote p #x1900000 256 0 seen 3 0))
             '(0 0 0))
      (check "and the four entries stay" (list (pbc1-active pb) (- *test-pbuf-frees* frees)) '(4 0)))
    (present-pbufcache-open 256 8192)))

(defun coming-writes (p)
  "a card's write that is still to come lies in the end of an entry, past what a draw asks for"
  (let* ((pb *present-pbufcache*) (ea #x1A00000) (h (stage p ea 65536)))
    (setf (aref *gfx-win-wb-addr* 0) (+ ea 61440) (aref *gfx-win-wb-size* 0) 4096 *gfx-win-wb-count* 1)
    (check "clean: the front is good" (present-pbufcache-lookup-or-patch p ea 32768 0) h)
    (check "but not the whole" (present-pbufcache-lookup-or-patch p ea 65536 0) 0)
    (present-wpg-mark-range ea 65536)
    (let ((patches *test-pbuf-patches*))
      (check "written: a patch would take the end as it was before the card's write, so there is none"
             (list (present-pbufcache-lookup-or-patch p ea 32768 0) (- *test-pbuf-patches* patches)) '(0 0))
      (setf *gfx-win-wb-count* 0)
      (check "the card's write is in memory: all of it is patched"
             (list (present-pbufcache-lookup-or-patch p ea 32768 0) (- *test-pbuf-patches* patches)
                   *test-pbuf-last-len* (pbc1-active pb))
             (list h 1 65536 1)))))

(defun found-again (p ranges)
  "RANGES different ranges of 256 bytes asked for in the same order in two frames -> how many the second found"
  (let ((pb *present-pbufcache*))
    (dotimes (k ranges) (stage p (+ #x2000000 (* 512 k)) 256))
    (let ((hits (pbc1-hits pb)))
      (dotimes (k ranges) (stage p (+ #x2000000 (* 512 k)) 256))
      (- (pbc1-hits pb) hits))))

(defun rooms (p)
  "the number of entries and the least size are the machine's"
  (let ((pb *present-pbufcache*))
    (check "as it comes: 256 entries, 8 KiB" (list (pbc1-cap pb) (pbc1-least pb)) '(256 8192))
    (check "8191 bytes are not kept" (stage p #x1400000 8191) 0)
    (check "more entries than there is storage: refused, nothing changed"
           (list (present-pbufcache-open 16385 256) (pbc1-cap pb) (pbc1-least pb) (> (pbc1-active pb) 0))
           '(0 256 8192 t))
    (check "256 entries, asked for by name" (present-pbufcache-open 256 256) 256)
    (check "the old entries are gone" (pbc1-active pb) 0)
    (setf (pbc1-budget pb) (* 1024 1024))
    (check "1490 ranges a frame, 256 entries: none is found in the next" (found-again p 1490) 0)
    (check "room for 1490: the next power of two" (present-pbufcache-open 1490 256) 2048)
    (check "1490 ranges a frame, 2048 entries: every one is" (found-again p 1490) 1490)
    (check "255 bytes are not kept" (stage p #x1400000 255) 0)))

(defun pbufcache-main ()
  (let ((p *present*))
    (present-open 64 64 0)
    (present-wpg-set-tracked 1)
    (present-frame p)
    (present-reset-caches)
    (present-pbufcache-reset)
    (let ((pb *present-pbufcache*))
      (setf (pbc1-hits pb) 0
            (pbc1-ring-survivals pb) 0
            (pbc1-patches pb) 0
            (pbc1-patch-bytes pb) 0
            (pbc1-saved-bytes pb) 0
            (pbc1-promotes pb) 0
            (pbc1-evicts pb) 0
            (pbc1-invalidated pb) 0
            (pbc1-budget pb) (* 128 1024)))
    (setq *test-put-calls* 0 *test-put-bytes* 0
          *test-pbuf-allocs* 0 *test-pbuf-frees* 0
          *test-pbuf-patches* 0 *test-pbuf-patch-bytes* 0)

    ;; 1. Promote a 64 KiB vertex buffer into the persistent cache
    (let ((h0 (stage p #x1000000 65536)))
      (check "VB promoted to persistent handle" (> h0 #x5000) t)
      (check "pbufcache active = 1" (pbc1-active *present-pbufcache*) 1)
      (check "pbufcache live-bytes = 65536" (pbc1-live-bytes *present-pbufcache*) 65536)
      (check "initial promote copied 64K once" *test-put-bytes* 65536)

      ;; 2. Upload-ring wrap (PR-UPLOADS bump + reset-ring): the entry SURVIVES with 0 copies
      (setf (pr-uploads p) (+ (pr-uploads p) 1))
      (present-bufcache-reset-ring)
      (check "the cache survives ring wrap" (pbc1-active *present-pbufcache*) 1)
      (let ((puts-before *test-put-calls*))
        (check "draw 2 reuses exact persistent handle" (stage p #x1000000 65536) h0)
        (check "draw 2 copied 0 bytes across ring wrap" *test-put-calls* puts-before)
        (check "ring-survivals incremented" (pbc1-ring-survivals *present-pbufcache*) 1))

      ;; 3. Non-overlapping CPU write keeps the cache clean (0 patches, 0 copies)
      (present-wpg-mark-range #x2000000 4096)
      (let ((puts-before *test-put-calls*)
            (patches-before *test-pbuf-patches*))
        (check "draw 3 non-overlapping reused handle" (stage p #x1000000 65536) h0)
        (check "non-overlapping write did 0 copies" *test-put-calls* puts-before)
        (check "non-overlapping write did 0 patches" *test-pbuf-patches* patches-before))

      ;; 4. Single 4 KiB page write inside 64 KiB VB -> patches ONLY 4 KiB (saves 60 KiB!)
      (present-wpg-mark-range (+ #x1000000 #x4000) 128)
      (let ((bytes-before *test-put-bytes*)
            (patches-before *test-pbuf-patches*))
        (check "single-page dirty reused handle" (stage p #x1000000 65536) h0)
        (check "single-page dirty issued 1 patch" (- *test-pbuf-patches* patches-before) 1)
        (check "single-page patch dst = #x4000" *test-pbuf-last-dst* #x4000)
        (check "single-page patch len = 4096" *test-pbuf-last-len* 4096)
        (check "single-page copied only 4096 bytes" (- *test-put-bytes* bytes-before) 4096)
        (check "saved-bytes = 61440" (pbc1-saved-bytes *present-pbufcache*) 61440))

      ;; 5. Multi-run coalescing: pages 1+2 (8 KiB) and page 10 (4 KiB) -> 2 patches = 12 KiB total
      (present-wpg-mark-range (+ #x1000000 #x1000) 8192)
      (present-wpg-mark-range (+ #x1000000 #xA000) 64)
      (let ((bytes-before *test-put-bytes*)
            (patches-before *test-pbuf-patches*))
        (check "draw 5 multi-run dirty reused handle" (stage p #x1000000 65536) h0)
        (check "multi-run issued 2 coalesced patches" (- *test-pbuf-patches* patches-before) 2)
        (check "multi-run copied 12288 bytes" (- *test-put-bytes* bytes-before) 12288))

      ;; 6. Budget LRU eviction (budget = 128 KiB: add two more 64 KiB VBs -> evicts oldest)
      (check "draw 6 promotes second 64K VB" (> (stage p #x1100000 65536) h0) t)
      (check "live-bytes = 131072 at cap" (pbc1-live-bytes *present-pbufcache*) 131072)
      (check "draw 7 promotes third 64K VB via LRU evict" (> (stage p #x1200000 65536) h0) t)
      (check "LRU eviction count = 1" (pbc1-evicts *present-pbufcache*) 1)
      (check "LRU eviction freed 1 handle" *test-pbuf-frees* 1)
      (check "live-bytes stays within 128K budget" (pbc1-live-bytes *present-pbufcache*) 131072)

      ;; 7. Surgical range invalidation and WPG reset drop persistent entries cleanly
      (present-stage-invalidate-range #x1100000 4096)
      (check "surgical invalidate drops #x1100000" (pbc1-active *present-pbufcache*) 1)
      (present-wpg-reset)
      (check "wpg reset drops all persistent entries" (pbc1-active *present-pbufcache*) 0)
      (check "wpg reset live-bytes = 0" (pbc1-live-bytes *present-pbufcache*) 0)))
  (readings *present*)
  (setf (pbc1-budget *present-pbufcache*) (* 1024 1024))
  (spans *present*)
  (nothing-asked *present*)
  (coming-writes *present*)
  (setf (pbc1-budget *present-pbufcache*) (* 128 1024))
  (rooms *present*)
  (format t "pbufcache tests passed~%"))

(defun stage-vertices-tests (p)
  "Exercise PRESENT-STAGE-VERTICES promotion/hit/patch, intra-job non-promotion,
   early-return *PRESENT-LAST-STAGE-WSEEN* reset, and PRESENT-KEPT-END coexistence guard."
  (present-pbufcache-open 256 8192)
  (setf (pbc1-budget *present-pbufcache*) (* 256 1024)
        (pr-upload p) 0
        (pr-upload-size p) (* 4 1024 1024))
  (present-wpg-reset)
  (present-wpg-set-tracked 1)
  (present-bufcache-reset-ring)
  (let ((gfx (make-gfx)))
    (setf (gfx-ref gfx vertex-binding count) 1
          (gfx-ref gfx vertex-binding 0 stride) 16
          (gfx-ref gfx vertex-buffer 0 address) #x3000000
          (gfx-ref gfx vertex-buffer 0 size) 65536)
    ;; 1. PRESENT-STAGE-VERTICES promotes 64 KiB VB -> hit across ring wrap -> 4 KiB dirty-page patch
    (let ((n (present-stage-vertices p gfx)))
      (let ((h1 (gfx-ref gfx vertex-buffer 0 buffer))
            (o1 (gfx-ref gfx vertex-buffer 0 offset)))
        (check "stage-vertices staged 1 VB" n 1)
        (check "stage-vertices promoted persistent handle" (> h1 #x5000) t)
        (check "stage-vertices promoted offset = 0" o1 0)
        (check "stage-vertices pbufcache active = 1" (pbc1-active *present-pbufcache*) 1)
        (setf (pr-uploads p) (+ (pr-uploads p) 1))
        (present-bufcache-reset-ring)
        (let ((puts0 *test-put-calls*))
          (check "stage-vertices hit across ring wrap"
                 (list (present-stage-vertices p gfx) (gfx-ref gfx vertex-buffer 0 buffer) (- *test-put-calls* puts0))
                 (list 1 h1 0)))
        (present-wpg-mark-range (+ #x3000000 #x3000) 64)
        (let ((bytes0 *test-put-bytes*) (patches0 *test-pbuf-patches*))
          (check "stage-vertices dirty patch reuses handle"
                 (list (present-stage-vertices p gfx)
                       (gfx-ref gfx vertex-buffer 0 buffer)
                       (- *test-pbuf-patches* patches0)
                       *test-pbuf-last-dst*
                       *test-pbuf-last-len*
                       (- *test-put-bytes* bytes0))
                 (list 1 h1 1 #x3000 4096 4096)))))
    ;; 2. Intra-job token (bit 63 set) must NOT promote in PRESENT-PBUFCACHE-PROMOTE or PRESENT-STAGE-VERTICES
    (let ((ij-tok (logior (+present-wseen-intrajob+) (present-wpg-now))))
      (check "promote rejects intrajob token directly"
             (present-pbufcache-promote p #x3100000 65536 0 ij-tok 0 65536) 0))
    (let ((orig-arm (symbol-function 'present-wpg-arm-or-intrajob))
          (act0 (pbc1-active *present-pbufcache*)))
      (unwind-protect
          (progn
            (setf (symbol-function 'present-wpg-arm-or-intrajob)
                  (lambda (addr bytes)
                    (declare (ignore addr bytes))
                    (logior (+present-wseen-intrajob+) (present-wpg-now))))
            (setf (gfx-ref gfx vertex-buffer 0 address) #x3200000
                  (gfx-ref gfx vertex-buffer 0 size) 65536)
            (check "stage-vertices intrajob stages without promoting"
                   (list (present-stage-vertices p gfx)
                         (pbc1-active *present-pbufcache*)
                         *present-last-stage-wseen*)
                   (list 1 act0 0)))
        (setf (symbol-function 'present-wpg-arm-or-intrajob) orig-arm)))
    ;; 3. Early returns in PRESENT-STAGE (gfx-win-wb-locate and gfx-win-wb-overlaps-p) must clear *PRESENT-LAST-STAGE-WSEEN*
    (let ((orig-loc (symbol-function 'gfx-win-wb-locate))
          (orig-ov  (symbol-function 'gfx-win-wb-overlaps-p)))
      (unwind-protect
          (progn
            (setq *present-last-stage-wseen* 42)
            (setf (symbol-function 'gfx-win-wb-locate) (lambda (a b) (declare (ignore a b)) #x400))
            (check "stage early-return locate clears last-stage-wseen"
                   (list (present-stage p #x3300000 65536 4) *present-last-stage-wseen*)
                   (list #x400 0))
            (setf (symbol-function 'gfx-win-wb-locate) orig-loc)
            (setq *present-last-stage-wseen* 43)
            (setf (symbol-function 'gfx-win-wb-overlaps-p) (lambda (a b) (declare (ignore a b)) 1))
            (present-stage p #x3300000 65536 4)
            (check "stage early-return overlaps clears last-stage-wseen"
                   *present-last-stage-wseen* 0))
        (setf (symbol-function 'gfx-win-wb-locate) orig-loc
              (symbol-function 'gfx-win-wb-overlaps-p) orig-ov)))
    ;; 4. PRESENT-KEPT-END /= 0 coexistence guard skips pbufcache lookup and promotion
    (let ((orig-kept-end (symbol-function 'present-kept-end)))
      (present-pbufcache-reset)
      (present-bufcache-reset-ring)
      (unwind-protect
          (progn
            (setf (symbol-function 'present-kept-end) (lambda () 65536))
            (setf (gfx-ref gfx vertex-buffer 0 address) #x3400000
                  (gfx-ref gfx vertex-buffer 0 size) 65536)
            (check "kept-end nonzero skips pbufcache promotion"
                   (list (present-stage-vertices p gfx) (pbc1-active *present-pbufcache*))
                   (list 1 0)))
        (setf (symbol-function 'present-kept-end) orig-kept-end)))))

(pbufcache-main)
(stage-vertices-tests *present*)
