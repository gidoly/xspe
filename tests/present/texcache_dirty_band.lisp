;;;; texcache_dirty_band.lisp - dirty byte-range to 2D Y-row band calculation and fallback tests (texcache.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun band-pair (dlo dhi level-gva level-bytes lrows bl lwb bh lpitch)
  (multiple-value-bind (r0 r1)
      (texcache-dirty-row-band dlo dhi level-gva level-bytes lrows bl lwb bh lpitch)
    (list r0 r1)))

(defun dirty-band-main ()
  ;; 1. Block-linear 2048x4096 R8_UNORM (8 MiB atlas): bh=4 -> 128 rows/strip, 256 KiB/strip
  (let ((base #x10000000)
        (size (* 8 1024 1024))
        (strip-bytes (* 32 (ash 512 4)))) ; 32 GOBs across * 8 KiB/block = 256 KiB
    (check "bl 2048x4096 bh=4 single glyph in strip 4"
           (band-pair (+ base (* 4 strip-bytes) #x1000) (+ base (* 4 strip-bytes) #x2000)
                      base size 4096 1 2048 4 0)
           '(512 640))
    (check "bl 2048x4096 bh=4 straddling strips 4..5"
           (band-pair (+ base (* 5 strip-bytes) -16) (+ base (* 5 strip-bytes) 16)
                      base size 4096 1 2048 4 0)
           '(512 768))
    ;; bh=2 -> 32 rows/strip, 64 KiB/strip
    (let ((strip2 (* 32 (ash 512 2))))
      (check "bl 2048x4096 bh=2 single glyph in strip 5"
             (band-pair (+ base (* 5 strip2) 64) (+ base (* 5 strip2) 4096)
                        base size 4096 1 2048 2 0)
             '(160 192)))
    ;; bh=0 -> 8 rows/strip, 16 KiB/strip
    (check "bl 2048x4096 bh=0 first byte"
           (band-pair base (+ base 1) base size 4096 1 2048 0 0)
           '(0 8))
    ;; Non-block-aligned height clamp: lrows=200, bh=4 -> strip 1 clamps to [128, 200)
    (check "bl non-aligned height clamps row1 to lrows"
           (band-pair (+ base strip-bytes 4096) (+ base strip-bytes 8192)
                      base (* 2 strip-bytes) 200 1 2048 4 0)
           '(128 200))
    ;; Write past last real row in extra padding clamps to empty (0 0)
    (check "bl padding past lrows yields empty band"
           (band-pair (+ base (* 2 strip-bytes)) (+ base (* 2 strip-bytes) 4096)
                      base (* 3 strip-bytes) 200 1 2048 4 0)
           '(0 0)))

  ;; 2. Pitch-linear 1024x512 RGBA8 (pitch=4096)
  (let ((base #x20000000)
        (size (* 512 4096)))
    (check "pitch single row"
           (band-pair (+ base (* 10 4096) 128) (+ base (* 10 4096) 256)
                      base size 512 0 4096 0 4096)
           '(10 11))
    (check "pitch multi-row straddle"
           (band-pair (+ base (* 10 4096) 4095) (+ base (* 12 4096) 1)
                      base size 512 0 4096 0 4096)
           '(10 13))
    (check "pitch=0 safe fallback to full level"
           (band-pair (+ base 64) (+ base 128) base size 512 0 4096 0 0)
           '(0 512)))

  ;; 3. Compressed non-4-aligned height (lh=6, fmt-bh=4 -> lrows=2)
  (let ((base #x30000000))
    (check "compressed block-row 1 of 2"
           (band-pair (+ base 256) (+ base 300) base 512 2 0 256 0 256)
           '(1 2)))

  ;; 4. Disjoint, empty, and full-dirty sentinel
  (let ((base #x40000000) (size #x10000))
    (check "disjoint before level"
           (band-pair (- base #x1000) base base size 64 1 1024 0 0)
           '(0 0))
    (check "disjoint after level"
           (band-pair (+ base size) (+ base size #x1000) base size 64 1 1024 0 0)
           '(0 0))
    (check "empty dirty range dlo >= dhi"
           (band-pair #xFFFFFFFFFFFFFFFF 0 base size 64 1 1024 0 0)
           '(0 0))
    (check "full-dirty sentinel returns full level"
           (band-pair 0 #xFFFFFFFFFFFFFFFF base size 64 1 1024 0 0)
           '(0 64))
    (check "zero lrows returns empty"
           (band-pair 0 #xFFFFFFFFFFFFFFFF base size 0 1 1024 0 0)
           '(0 0)))

  ;; 5. texcache-mark-dirty-range union, clear, and texcache-recheck-hash full-dirty fallback
  (texcache-reset)
  (let* ((base #x50000000)
         (size (* 2 1024 1024))
         (slot (texcache-find base #x18116 512 1024 1 1 1 4 0 size)))
    (texcache-set-image slot 42)
    (texcache-set-hash slot #x1111)
    (texcache-set-check-serial slot 1)
    (texcache-uploaded slot)
    (texcache-clear-dirty slot)
    ;; Two tight writes accumulate [lo, hi)
    (texcache-mark-dirty-range (+ base #x10000) #x1000)
    (texcache-mark-dirty-range (+ base #x20000) #x2000)
    (check "dirty range unions two writes"
           (list (texcache-dirty-lo slot) (texcache-dirty-hi slot))
           (list (+ base #x10000) (+ base #x22000)))
    (texcache-clear-dirty slot)
    (check "clear resets dirty range"
           (list (texcache-dirty-lo slot) (texcache-dirty-hi slot))
           '(#xFFFFFFFFFFFFFFFF 0))
    ;; Re-find to set *texcache-fresh* = 0, then trigger hash mismatch via texcache-recheck-hash
    (texcache-uploaded slot)
    (texcache-find base #x18116 512 1024 1 1 1 4 0 size)
    (check "hit before recheck" *texcache-fresh* 0)
    (texcache-recheck-hash slot size 2 #x2222)
    (check "recheck-hash mismatch invalidates and marks full dirty"
           (list *texcache-fresh* (texcache-dirty-lo slot) (texcache-dirty-hi slot))
           '(1 0 #xFFFFFFFFFFFFFFFF)))

  ;; 6. rtcache-finish-writeback marks overlapping texcache slot dirty
  (texcache-reset)
  (rtcache-reset)
  (let* ((base #x60000000)
         (size #x10000)
         (tslot (texcache-find base #x18116 64 64 1 1 0 0 256 size)))
    (rtcache-record 0 99 1 base 64 64 0 #x18116 0 256 0 size 0)
    (texcache-set-image tslot 77)
    (texcache-uploaded tslot)
    (texcache-clear-dirty tslot)
    (rtcache-mark-dirty 0)
    (rtcache-finish-writeback 0 base)
    (check "rtcache writeback marks texcache dirty range"
           (list (texcache-dirty-lo tslot) (texcache-dirty-hi tslot))
           (list base (+ base size))))

  ;; 7. rtcache-finish-writeback with mark-dirty nil clears rtc-dirty without re-marking texcache
  (texcache-reset)
  (rtcache-reset)
  (let* ((base #x61000000)
         (size #x10000)
         (tslot (texcache-find base #x18116 64 64 1 1 0 0 256 size)))
    (rtcache-record 0 100 1 base 64 64 0 #x18116 0 256 0 size 0)
    (texcache-set-image tslot 78)
    (texcache-uploaded tslot)
    (texcache-clear-dirty tslot)
    (rtcache-mark-dirty 0)
    (rtcache-finish-writeback 0 base nil)
    (check "rtcache writeback mark-dirty nil skips redundant mark"
           (list (rtcache-dirty-p) (texcache-dirty-lo tslot) (texcache-dirty-hi tslot))
           (list 0 #xFFFFFFFFFFFFFFFF 0)))

  ;; 8. wmem-watch partial-band dirty-span recheck (clean skip, pre-scan clock, <= 50% partial, > 50% full, hw=0/unsupported)
  (let ((mock-dlo 0) (mock-dhi 0) (mock-dp 0) (mock-tp 0) (mock-clk 10) (mock-bump 0) (mock-arm-tok 20))
    (let ((orig-span (symbol-function 'present-wpg-guest-dirty-span))
          (orig-clk (symbol-function 'present-wpg-hw-clock))
          (orig-arm (symbol-function 'present-wpg-arm-and-now))
          (orig-hw (pwpg-hw *present-wpg*)))
      (unwind-protect
           (progn
             (setf (pwpg-hw *present-wpg*) 1
                   (symbol-function 'present-wpg-guest-dirty-span)
                   (lambda (addr bytes wseen)
                     (declare (ignore addr bytes wseen))
                     (when (/= mock-bump 0) (setq mock-clk (+ mock-clk mock-bump)))
                     (values mock-dlo mock-dhi mock-dp mock-tp))
                   (symbol-function 'present-wpg-hw-clock)
                   (lambda () mock-clk)
                   (symbol-function 'present-wpg-arm-and-now)
                   (lambda (addr bytes)
                     (declare (ignore addr bytes))
                     mock-arm-tok))
             (texcache-reset)
             (let* ((base #x70000000)
                    (size (* 64 1024)) ; 16 pages
                    (slot (texcache-find base #x18116 128 128 1 1 0 0 512 size)))
               (texcache-set-image slot 88)
               (texcache-set-hash slot #xAAAA)
               (texcache-uploaded slot)
               (texcache-clear-dirty slot)
               ;; (a) 0 dirty pages -> clean skip (returns 1, stays fresh=0), watch-seen uses pre-scan clock (11, NOT 12)
               (texcache-set-watch-seen slot 5)
               (setq mock-dlo 0 mock-dhi 0 mock-dp 0 mock-tp 16 mock-clk 11 mock-bump 1)
               (texcache-find base #x18116 128 128 1 1 0 0 512 size)
               (let ((r (texcache-wmem-recheck slot base size 2)))
                 (check "wmem clean returns 1 and skips upload"
                        (list r *texcache-fresh* (texcache-watch-seen slot))
                        '(1 0 11)))
               (setq mock-bump 0)
               ;; (b) 2 of 16 pages dirty (<= 50%) -> partial [dlo, dhi) band (returns 2)
               (setq mock-dlo (+ base #x2000) mock-dhi (+ base #x4000) mock-dp 2 mock-tp 16)
               (texcache-find base #x18116 128 128 1 1 0 0 512 size)
               (let ((r (texcache-wmem-recheck slot base size 3)))
                 (check "wmem <=50% dirty narrows to [dlo, dhi)"
                        (list r *texcache-fresh* (texcache-dirty-lo slot) (texcache-dirty-hi slot))
                        (list 2 1 (+ base #x2000) (+ base #x4000))))
               ;; (c) 10 of 16 pages dirty (> 50%) -> full upload fallback (returns 3)
               (texcache-uploaded slot)
               (texcache-clear-dirty slot)
               (texcache-set-watch-seen slot 11)
               (setq mock-dlo (+ base #x1000) mock-dhi (+ base #xB000) mock-dp 10 mock-tp 16)
               (texcache-find base #x18116 128 128 1 1 0 0 512 size)
               (let ((r (texcache-wmem-recheck slot base size 4)))
                 (check "wmem >50% dirty falls back to full sentinel"
                        (list r *texcache-fresh* (texcache-dirty-lo slot) (texcache-dirty-hi slot))
                        '(3 1 0 #xFFFFFFFFFFFFFFFF)))
               ;; (d) total-pages = 0 (unmapped/unsupported) -> clears watch-seen and returns 0
               (texcache-uploaded slot)
               (texcache-clear-dirty slot)
               (texcache-set-watch-seen slot 11)
               (setq mock-dlo 0 mock-dhi #xFFFFFFFFFFFFFFFF mock-dp 0 mock-tp 0)
               (texcache-find base #x18116 128 128 1 1 0 0 512 size)
               (let ((r (texcache-wmem-recheck slot base size 5)))
                 (check "wmem unsupported clears watch-seen and returns 0"
                        (list r (texcache-watch-seen slot))
                        '(0 0)))
               ;; (e) pwpg-hw = 0 -> arm-range returns 0 and recheck clears watch-seen & returns 0
               (setf (pwpg-hw *present-wpg*) 0)
               (texcache-set-watch-seen slot 11)
               (let ((a0 (texcache-wmem-arm-range base size))
                     (r0 (texcache-wmem-recheck slot base size 6)))
                 (assert (= a0 0))
                 (assert (= r0 0))
                 (assert (= (texcache-watch-seen slot) 0)))
               ;; (f) texcache-wmem-prepare-upload partial-upload safety (with *texcache-fresh* = 1)
               (setf (pwpg-hw *present-wpg*) 1)
               ;; f1: full upload returns pre-read arm token
               (setq mock-arm-tok 25 mock-clk 20)
               (assert (= (texcache-wmem-prepare-upload slot base size nil) 25))
               ;; f2: partial upload when *texcache-fresh* = 1 (e.g. RT writeback) unions CPU-dirty pages
               ;;     and returns min(scan-tok, pre-wseen) so concurrent writes outside [dlo, dhi) are never hidden
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 11)
               (setq *texcache-fresh* 1
                     mock-clk 15 mock-arm-tok 22
                     mock-dlo (+ base #x8000) mock-dhi (+ base #x9000) mock-dp 1 mock-tp 16)
               (let ((tok (texcache-wmem-prepare-upload slot base size t)))
                 (assert (= tok 15))
                 (assert (= (texcache-dirty-lo slot) (+ base #x1000)))
                 (assert (= (texcache-dirty-hi slot) (+ base #x9000))))
               ;; f3: partial upload with 0 CPU-dirty pages still caps token at scan-tok (16 < 22)
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 15)
               (setq mock-clk 16 mock-arm-tok 22 mock-dlo 0 mock-dhi 0 mock-dp 0 mock-tp 16)
               (assert (= (texcache-wmem-prepare-upload slot base size t) 16))
               ;; f4: partial upload with >50% CPU-dirty promotes to full upload and returns arm token (23)
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 15)
               (setq mock-clk 17 mock-arm-tok 23 mock-dlo base mock-dhi (+ base #xA000) mock-dp 10 mock-tp 16)
               (let ((tok (texcache-wmem-prepare-upload slot base size t)))
                 (assert (= tok 23))
                 (assert (= (texcache-dirty-lo slot) 0))
                 (assert (= (texcache-dirty-hi slot) #xFFFFFFFFFFFFFFFF)))
               ;; f5: partial upload with unsupported (tpages=0) promotes to full upload
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 15)
               (setq mock-clk 18 mock-arm-tok 24 mock-dlo 0 mock-dhi #xFFFFFFFFFFFFFFFF mock-dp 0 mock-tp 0)
               (let ((tok (texcache-wmem-prepare-upload slot base size t)))
                 (assert (= tok 24))
                 (assert (= (texcache-dirty-lo slot) 0))
                 (assert (= (texcache-dirty-hi slot) #xFFFFFFFFFFFFFFFF)))
               ;; f6: partial upload when watch-seen = 0 promotes to full upload and arms (never hides unscanned pages behind tcx-hash)
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 0)
               (setq mock-clk 19 mock-arm-tok 26)
               (let ((tok (texcache-wmem-prepare-upload slot base size t)))
                 (assert (= tok 26))
                 (assert (= (texcache-dirty-lo slot) 0))
                 (assert (= (texcache-dirty-hi slot) #xFFFFFFFFFFFFFFFF)))
               ;; f7: *texcache-all-due* = 1 promotes partial upload to full and re-arms
               (texcache-clear-dirty slot)
               (texcache-mark-dirty slot (+ base #x1000) (+ base #x2000))
               (texcache-set-watch-seen slot 15)
               (setq *texcache-all-due* 1 mock-arm-tok 27)
               (let ((tok (texcache-wmem-prepare-upload slot base size t)))
                 (setq *texcache-all-due* 0)
                 (assert (= tok 27))
                 (assert (= (texcache-dirty-lo slot) 0))
                 (assert (= (texcache-dirty-hi slot) #xFFFFFFFFFFFFFFFF)))))
        (setf (pwpg-hw *present-wpg*) orig-hw
              (symbol-function 'present-wpg-guest-dirty-span) orig-span
              (symbol-function 'present-wpg-hw-clock) orig-clk
              (symbol-function 'present-wpg-arm-and-now) orig-arm))))

  ;; 9. texcache-recheck-hash covers 8 MiB textures (<= +texcache-recheck-max-bytes+) and skips > 16 MiB
  (texcache-reset)
  (let* ((base #x70000000)
         (sz8 (* 8 1024 1024))
         (slot (texcache-find base #x18105 2048 4096 1 1 0 0 2048 sz8)))
    (texcache-set-image slot 51)
    (texcache-set-hash slot #xAAAA)
    (texcache-set-check-serial slot 1)
    (texcache-uploaded slot)
    (texcache-clear-dirty slot)
    (texcache-find base #x18105 2048 4096 1 1 0 0 2048 sz8)
    (texcache-recheck-hash slot sz8 2 #xBBBB)
    (check "8 MiB recheck-hash mismatch invalidates and marks full dirty"
           (list *texcache-fresh* (texcache-dirty-lo slot) (texcache-dirty-hi slot))
           '(1 0 #xFFFFFFFFFFFFFFFF)))
  (let* ((base2 #x72000000)
         (sz20 (* 20 1024 1024))
         (slot2 (texcache-find base2 #x18105 4096 5120 1 1 0 0 4096 sz20)))
    (texcache-set-image slot2 52)
    (texcache-set-hash slot2 #xCCCC)
    (texcache-set-check-serial slot2 1)
    (texcache-uploaded slot2)
    (texcache-clear-dirty slot2)
    (texcache-find base2 #x18105 4096 5120 1 1 0 0 4096 sz20)
    (texcache-recheck-hash slot2 sz20 2 #xDDDD)
    (check "20 MiB (> +texcache-recheck-max-bytes+) skips whole-texture hash recheck"
           *texcache-fresh* 0))

  ;; 10. pitch-band hash slot alloc, seed, lookup, and 4-slot round-robin eviction
  (texcache-reset)
  (let ((ps0 (texcache-pitch-alloc 10 16)))
    (texcache-set-pitch-hash ps0 0 #x1111)
    (texcache-set-pitch-hash ps0 15 #x2222)
    (check "pitch slot lookup and seeded band hashes"
           (list (texcache-pitch-find 10) (texcache-pitch-nbands ps0)
                 (texcache-pitch-hash ps0 0) (texcache-pitch-hash ps0 15))
           (list ps0 16 #x1111 #x2222))
    (texcache-pitch-alloc 11 16)
    (texcache-pitch-alloc 12 16)
    (texcache-pitch-alloc 13 16)
    (texcache-pitch-alloc 14 16)
    (check "5th pitch-band texture evicts oldest slot cleanly"
           (texcache-pitch-find 10) 4)))

(dirty-band-main)
