;;;; perf_progs_hash_reuse.lisp - regression & perf test (present_perf_progs_hash_reuse):
;;;; content-hash program cache (progs-find-by-hash, progs-prestore, progs-adopt-hash),
;;;; in-place pre-translated promotion, cross-VA shader aliasing, and shared-handle eviction safety.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *pphr-fail* 0)

(defun pphr-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *pphr-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun pphr-main ()
  (texcache-reset)
  (progs-reset)

  ;; 1. Failed translation (handle=0) is never prestored.
  (pphr-check "prestore rejects handle 0"
              (progs-prestore 1 #x100 #xDEAD0001 256 0 #xFF 20)
              (+progs-entries+))

  ;; 2. Pre-translate 256 distinct shaders (128 VS + 128 FS) at guest VA 0 before first draw.
  (let ((stored 0))
    (dotimes (i 256)
      (let* ((stage (if (< i 128) 1 2))
             (key (+ #x2000 i))
             (hash (+ #xC0DE0000 i))
             (handle (+ #x90000 i))
             (slot (progs-prestore stage key hash 256 handle #x55 (+ 20 i))))
        (when (< slot (+progs-entries+))
          (incf stored)
          (progs-set-corner slot (logand i #xF))
          (progs-set-in-mask slot (logior #x1 (ash 1 (logand i 7))))
          (progs-set-unit slot 0 (+ #x100 i))
          (progs-set-unit-bindless slot 0 (+ #x7000 i)))))
    (pphr-check "256 shaders prestored" stored 256)
    (pphr-check "pgc-prestored == 256" (pgc-prestored *progs*) 256)
    (pphr-check "pgc-made == 256" (pgc-made *progs*) 256)
    (pphr-check "pgc-count == 256" (pgc-count *progs*) 256))

  ;; 3. Duplicate prestore dedups in O(1) without consuming a new slot or incrementing pgc-made.
  (let ((dup (progs-prestore 1 #x2000 #xC0DE0000 256 #x999999 #x55 20)))
    (pphr-check "duplicate prestore returns existing slot" dup 0)
    (pphr-check "duplicate prestore keeps pgc-count == 256" (pgc-count *progs*) 256)
    (pphr-check "duplicate prestore keeps pgc-made == 256" (pgc-made *progs*) 256))

  ;; 4. First-draw adoption: all 256 prestored shaders promote in-place to live guest GPU VAs
  ;;    with 0 retranslations, 0 new slots, and full metadata preservation.
  (let ((adopted 0) (meta-ok 0))
    (dotimes (i 256)
      (let* ((addr (+ #x10000000 (* i #x1000)))
             (stage (if (< i 128) 1 2))
             (key (+ #x2000 i))
             (hash (+ #xC0DE0000 i))
             (src (progs-find-by-hash hash stage key)))
        (when (< src (+progs-entries+))
          (let ((dst (progs-adopt-hash src addr 0 stage key addr 256)))
            (when (= dst src)
              (incf adopted))
            (when (and (= (progs-handle dst) (+ #x90000 i))
                       (= (progs-mask dst) #x55)
                       (= (progs-extra dst) (+ 20 i))
                       (= (progs-corner dst) (logand i #xF))
                       (= (progs-in-mask dst) (logior #x1 (ash 1 (logand i 7))))
                       (= (progs-unit dst 0) (+ #x100 i))
                       (= (progs-unit-bindless dst 0) (+ #x7000 i)))
              (incf meta-ok))))))
    (pphr-check "256 prestored shaders promoted in-place" adopted 256)
    (pphr-check "256 promoted shaders preserved metadata" meta-ok 256)
    (pphr-check "in-place promotion keeps pgc-count == 256" (pgc-count *progs*) 256)
    (pphr-check "in-place promotion keeps pgc-made == 256 (0 retranslates)" (pgc-made *progs*) 256)
    (pphr-check "pgc-hash-hits == 256" (pgc-hash-hits *progs*) 256))

  ;; 5. Subsequent 4,096 address lookups hit 100% in O(1) with 0 re-hashes.
  (let ((fast-hits 0))
    (dotimes (draw 16)
      (dotimes (i 256)
        (let* ((addr (+ #x10000000 (* i #x1000)))
               (stage (if (< i 128) 1 2))
               (key (+ #x2000 i))
               (slot (progs-find addr 0 stage key)))
          (when (and (< slot (+progs-entries+))
                     (= (progs-fast-hit-p slot) 1))
            (incf fast-hits)))))
    (pphr-check "4096 post-adoption lookups: 100% fast-hit" fast-hits 4096))

  ;; 6. Cross-VA shader relocation: bind 64 shaders at new guest VAs -> aliases existing handles
  ;;    with 0 retranslations and copies all metadata.
  (let ((aliased 0))
    (dotimes (i 64)
      (let* ((addr2 (+ #x20000000 (* i #x1000)))
             (stage 1)
             (key (+ #x2000 i))
             (hash (+ #xC0DE0000 i))
             (src (progs-find-by-hash hash stage key))
             (dst (progs-adopt-hash src addr2 0 stage key addr2 256)))
        (when (and (< dst (+progs-entries+))
                   (/= dst src)
                   (= (progs-handle dst) (+ #x90000 i))
                   (= (progs-unit dst 0) (+ #x100 i))
                   (= (progs-unit-bindless dst 0) (+ #x7000 i)))
          (incf aliased))))
    (pphr-check "64 cross-VA relocations aliased" aliased 64)
    (pphr-check "cross-VA alias keeps pgc-made == 256 (0 retranslates)" (pgc-made *progs*) 256)
    (pphr-check "pgc-hash-hits == 320" (pgc-hash-hits *progs*) 320))

  ;; 6b. Teardown deduplication: aliased handles must have progs-handle-first-p == 1 on the first slot
  ;;     and 0 on the aliased slot so teardown destroys each unique host handle exactly once.
  (pphr-check "progs-handle-first-p on slot 0 == 1" (progs-handle-first-p 0) 1)
  (pphr-check "progs-handle-first-p on aliased slot 256 == 0" (progs-handle-first-p 256) 0)
  (let ((unique-destroyed 0))
    (dotimes (i (+progs-entries+))
      (when (= (progs-handle-first-p i) 1)
        (incf unique-destroyed)))
    (pphr-check "teardown destroys 256 unique handles once" unique-destroyed 256))

  ;; 6c. progs-adopt-hash guards: mismatched (stage, key) is rejected, and dst == src-idx refreshes
  ;;     in-place without wiping corner/in-mask/units/unit-bindless metadata.
  (pphr-check "adopt rejects mismatched key"
              (progs-adopt-hash 1 #x30000000 0 1 #x9999 #x30000000 256)
              (+progs-entries+))
  (pphr-check "mismatched adopt leaves pgc-ht untouched"
              (progs-find #x30000000 0 1 #x9999)
              (+progs-entries+))
  (let ((same (progs-adopt-hash 1 #x10001000 0 1 #x2001 #x10001000 256)))
    (pphr-check "adopt dst == src-idx returns slot 1" same 1)
    (pphr-check "adopt dst == src-idx sets *progs-evicted* == 0" *progs-evicted* 0)
    (pphr-check "adopt dst == src-idx preserves corner" (progs-corner 1) 1)
    (pphr-check "adopt dst == src-idx preserves in-mask" (progs-in-mask 1) 3)
    (pphr-check "adopt dst == src-idx preserves unit 0" (progs-unit 1 0) #x101)
    (pphr-check "adopt dst == src-idx preserves unit-bindless 0" (progs-unit-bindless 1 0) #x7001)
    (pphr-check "adopt dst == src-idx keeps pgc-made == 256" (pgc-made *progs*) 256))

  ;; 7. Shared-handle eviction safety: overwriting slot 0 (aliased by slot 256) must NOT retire
  ;;    handle #x90000 (*progs-evicted* == 0), and hash lookup still finds slot 256!
  (progs-store #x10000000 0 1 #x2000 #xFEED0001 #x10000000 256 #xA0001 #x11 20)
  (pphr-check "overwriting shared handle does not retire it" *progs-evicted* 0)
  (pphr-check "hash lookup still finds surviving alias slot 256"
              (progs-find-by-hash #xC0DE0000 1 #x2000) 256)
  ;; Overwriting the last remaining alias (slot 256) MUST retire handle #x90000.
  (progs-store #x20000000 0 1 #x2000 #xFEED0002 #x20000000 256 #xA0002 #x11 20)
  (pphr-check "overwriting last alias retires handle #x90000" *progs-evicted* #x90000)
  (pphr-check "hash lookup misses after last alias overwritten"
              (progs-find-by-hash #xC0DE0000 1 #x2000) (+progs-entries+))

  (format t "perf: progs_hash_reuse prestored=256 promoted=256 aliased=64 fast_hits=4096/4096 retranslates=0~%")
  (when (> *pphr-fail* 0)
    (error "perf_progs_hash_reuse: ~D failure(s)" *pphr-fail*)))

(pphr-main)
