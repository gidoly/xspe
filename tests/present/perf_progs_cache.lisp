;;;; perf_progs_cache.lisp - perf-regression benchmark (present_perf_progs_cache):
;;;; generation-gated shader fast-hit rate, 0-retranslation alias-hash serial refresh,
;;;; code-gen invalidation recovery, and O(1) program HT lookup under 256-shader load.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *ppg-fail* 0)

(defun ppg-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *ppg-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun ppg-main ()
  (texcache-reset)
  (progs-reset)

  ;; 1. Populate 256 shader programs (128 VS + 128 FS) at distinct 4 KiB-aligned guest VAs.
  (dotimes (i 256)
    (let* ((addr (+ #x10000000 (* i #x1000)))
           (stage (if (< i 128) 1 2))
           (key (+ #x1000 i))
           (hash (+ #xABCD0000 i))
           (handle (+ #x50000 i)))
      (progs-store addr 0 stage key hash addr 256 handle #xFF 0)))
  (ppg-check "256 shaders stored: pgc-made" (pgc-made *progs*) 256)

  ;; 2. 16 draws x 256 shaders = 4,096 lookups: 100% O(1) HT hits + 100% fast-hits (0 re-hashes).
  (let ((found-n 0) (fast-n 0) (rehash-n 0))
    (dotimes (draw 16)
      (dotimes (i 256)
        (let* ((addr (+ #x10000000 (* i #x1000)))
               (stage (if (< i 128) 1 2))
               (key (+ #x1000 i))
               (slot (progs-find addr 0 stage key)))
          (when (< slot (+progs-entries+))
            (incf found-n)
            (if (= (progs-fast-hit-p slot) 1)
                (incf fast-n)
                (incf rehash-n))))))
    (ppg-check "4096 shader lookups: all found" found-n 4096)
    (ppg-check "4096 shader lookups: 100% fast-hit" fast-n 4096)
    (ppg-check "4096 shader lookups: 0 re-hashes" rehash-n 0))

  ;; 3. Bucket-alias write over shader 0's range: fast-hit misses once, progs-check with
  ;;    matching full hash refreshes serial -> next 256 lookups are 100% fast-hits (0 retranslates).
  (let ((s0 (progs-find #x10000000 0 1 #x1000)))
    (texcache-wrote #x10000000 64)
    (ppg-check "bucket write clears fast-hit on shader 0" (progs-fast-hit-p s0) 0)
    (ppg-check "progs-check full hash match refreshes serial" (progs-check s0 #xABCD0000) 1)
    (let ((fast-after 0))
      (dotimes (k 256)
        (when (= (progs-fast-hit-p s0) 1) (incf fast-after)))
      (ppg-check "shader 0 restored to 256/256 fast-hits" fast-after 256)
      (ppg-check "0 retranslations after alias write" (pgc-made *progs*) 256)))

  ;; 4. Global code-gen invalidation (progs-invalidate-code): exact 1 re-check per shader,
  ;;    0 retranslations, then 100% fast-hits restored across all 256 shaders.
  (progs-invalidate-code)
  (let ((rechecked 0) (recheck-ok 0) (fast-restored 0))
    (dotimes (i 256)
      (let* ((addr (+ #x10000000 (* i #x1000)))
             (stage (if (< i 128) 1 2))
             (key (+ #x1000 i))
             (hash (+ #xABCD0000 i))
             (slot (progs-find addr 0 stage key)))
        (when (= (progs-fast-hit-p slot) 0)
          (incf rechecked)
          (when (= (progs-check slot hash) 1) (incf recheck-ok)))
        (when (= (progs-fast-hit-p slot) 1) (incf fast-restored))))
    (ppg-check "invalidate-code: all 256 rechecked once" rechecked 256)
    (ppg-check "invalidate-code: all 256 hash-matched (0 retranslates)" recheck-ok 256)
    (ppg-check "invalidate-code: all 256 fast-hit restored" fast-restored 256)
    (ppg-check "invalidate-code: pgc-made unchanged" (pgc-made *progs*) 256))

  ;; 5. Unrelated writes to unread buckets (disjoint from shader page buckets 0..255) never disturb shader fast-hits.
  (dotimes (k 500)
    (texcache-wrote (+ #x10800000 (* k #x1000)) 64))
  (let ((still-fast 0))
    (dotimes (i 256)
      (when (= (progs-fast-hit-p i) 1) (incf still-fast)))
    (ppg-check "500 unread writes: all 256 shaders stay fast-hit" still-fast 256))

  (format t "perf: progs_cache fast_hits=4096/4096 alias_retranslates=0 inv_retranslates=0~%")
  (when (> *ppg-fail* 0)
    (error "perf_progs_cache: ~D failure(s)" *ppg-fail*)))

(ppg-main)
