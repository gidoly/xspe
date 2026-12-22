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
           (list 0 #xFFFFFFFFFFFFFFFF 0))))

(dirty-band-main)
