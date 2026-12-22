;;;; wii_hle_batch11.lisp - Wii HLE batch 11: RVZ hash-block boundary, zero-sector junk, and chunk/work bounds guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)
(ref-hid-reset)
(gc-write32 #x0C003000 #xFFFFFFFF)

;; Use a small MEM1 scratch region via stage-alloc? No, write directly to safe MEM1 buffers.
(let ((src #x00100000)
      (dst #x00101000))
  ;; Clear test region
  (dotimes (i #x2000) (mem-write 8 (+ src i) 0))

  ;; 1. rvz-apply-exceptions rejects 20-byte exception crossing the #x400 sector hash-block boundary
  (mem-write 16 src 1)                  ; count = 1
  (mem-write 16 (+ src 2) #x3ED)        ; #x3ED..#x400 crosses #x400 boundary
  (mem-write 32 (+ src 4) #xAABBCCDD)
  (let ((cross (rvz-apply-exceptions src 24 dst #x800))
        (cross-byte (mem-read 8 (+ dst #x3ED))))
    (mem-write 16 (+ src 2) #x3EC)      ; #x3EC..#x3FF stays inside first #x400 block
    (let ((ok (rvz-apply-exceptions src 24 dst #x800))
          (ok-word (mem-read 32 (+ dst #x3EC))))
      (format t "rvz-exc: cross ~D byte ~2,'0X ok ~D word ~8,'0X~%"
              cross cross-byte ok ok-word)))

  ;; 2. rvz-apply-exceptions rejects count > 3328 and short buffer
  (mem-write 16 src 3329)
  (let ((too-many (rvz-apply-exceptions src 24 dst #x800)))
    (mem-write 16 src 1)
    (let ((short (rvz-apply-exceptions src 23 dst #x800)))
      (format t "rvz-exc-bounds: many ~D short ~D~%" too-many short)))

  ;; 3. rvz-unpack rejects junk run when sector-size is 0 (no divide-by-zero)
  (mem-write 32 src #x80000010)        ; junk tag (bit 31 set), len = 16
  (let ((junk0 (rvz-unpack src 72 dst 16 0)))
    (format t "rvz-unpack-sec0: ~A~%" junk0))

  ;; 4. rvz-junk returns nil immediately when sector-size is 0
  (let ((j0 (rvz-junk src dst 16 0 0)))
    (format t "rvz-junk-sec0: ~A~%" j0))

  ;; 5. rvz-fetch / rvz-fetch-part reject uninitialized *rvz-work*, zero size, and > +rvz-chunk-max+
  (let ((saved-work *rvz-work*))
    (setq *rvz-work* 0)
    (let ((f-no-work (rvz-fetch 0 0 #x8000))
          (p-no-work (rvz-fetch-part 0 0 1 0)))
      (setq *rvz-work* #x00200000)
      (let ((f-zero (rvz-fetch 0 0 0))
            (f-big (rvz-fetch 0 0 (+ +rvz-chunk-max+ 1)))
            (p-zero (rvz-fetch-part 0 0 0 0))
            (p-big (rvz-fetch-part 0 0 (+ (ash +rvz-chunk-max+ -15) 1) 0)))
        (setq *rvz-work* saved-work)
        (format t "rvz-fetch-guards: f ~A/~A/~A p ~A/~A/~A~%"
                f-no-work f-zero f-big p-no-work p-zero p-big)))))

(format t "hle-batch11: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
