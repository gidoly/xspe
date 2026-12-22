;;;; mirror.lisp - 64 KiB coarse-granule VRAM mirror dirty tracker and
;;;; descriptor-table page release policy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks dirty 64 KiB granules across a 256 MiB mirror window using 64 u64
;;;; bitmap words (+GFX-MIRROR-MAX-GRANULES+ = 4096) with ctz-based contiguous
;;;; dirty-run coalescing so upload paths issue minimal bulk copies across any
;;;; host graphics backend (DX12, Vulkan, Metal, raw amdgpu).
;;;;
;;;; Also provides a backend-neutral descriptor-table page release predicate
;;;; (GFX-DESC-PAGE-RELEASE-P) to drop write-protect tracking on hot descriptor
;;;; pages until the next submit sync, eliminating page-fault storms.

(in-package :core)

(defconstant +gfx-mirror-granule+      65536 "Dirty-tracking granule size in bytes (64 KiB).")
(defconstant +gfx-mirror-granule-shift+ 16   "log2(+GFX-MIRROR-GRANULE+).")
(defconstant +gfx-mirror-max-granules+ 4096  "Total granules per 256 MiB mirror window.")
(defconstant +gfx-mirror-words+        64    "Number of u64 bitmap words (4096 / 64).")

(defvar *gfx-mirror-bits*
  (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *gfx-mirror-run-start* 0)
(defvar *gfx-mirror-run-len*   0)

(defun gfx-mirror-ctz64 (x)
  "Count trailing zero bits in a non-zero 64-bit unsigned integer."
  (let ((v (logand x #xFFFFFFFFFFFFFFFF))
        (n 0))
    (if (= v 0)
        64
        (progn
          (when (= (logand v #xFFFFFFFF) 0)
            (setf n (+ n 32) v (ash v -32)))
          (when (= (logand v #xFFFF) 0)
            (setf n (+ n 16) v (ash v -16)))
          (when (= (logand v #xFF) 0)
            (setf n (+ n 8) v (ash v -8)))
          (when (= (logand v #xF) 0)
            (setf n (+ n 4) v (ash v -4)))
          (when (= (logand v #x3) 0)
            (setf n (+ n 2) v (ash v -2)))
          (when (= (logand v 1) 0)
            (setf n (+ n 1)))
          n))))

(defun gfx-mirror-popcount64 (x)
  "Count set bits in a 64-bit unsigned integer."
  (let ((v (logand x #xFFFFFFFFFFFFFFFF))
        (c 0))
    (loop while (/= v 0) do
      (setf v (logand v (- v 1)))
      (incf c))
    c))

(defun gfx-mirror-reset ()
  "Clear all dirty bitmap words and reset the last discovered run."
  (dotimes (i +gfx-mirror-words+)
    (setf (aref *gfx-mirror-bits* i) 0))
  (setf *gfx-mirror-run-start* 0
        *gfx-mirror-run-len*   0)
  0)

(defun gfx-mirror-run-start ()
  "Return the starting granule index of the most recent GFX-MIRROR-NEXT-DIRTY-RUN."
  *gfx-mirror-run-start*)

(defun gfx-mirror-run-len ()
  "Return the granule length of the most recent GFX-MIRROR-NEXT-DIRTY-RUN."
  *gfx-mirror-run-len*)

(defun gfx-mirror-dirty-count ()
  "Return the total number of dirty 64 KiB granules in the mirror."
  (let ((total 0))
    (dotimes (i +gfx-mirror-words+ total)
      (incf total (gfx-mirror-popcount64 (aref *gfx-mirror-bits* i))))))

(defun gfx-mirror-mark-dirty (offset size)
  "Mark all 64 KiB granules touched by [OFFSET, OFFSET + SIZE) as dirty.
Offsets beyond the 256 MiB window are clamped to +GFX-MIRROR-MAX-GRANULES+."
  (when (and (> size 0) (>= offset 0))
    (let* ((max-bytes (* +gfx-mirror-max-granules+ +gfx-mirror-granule+))
           (end-byte  (+ offset size)))
      (when (< offset max-bytes)
        (let* ((clamped-end (if (> end-byte max-bytes) max-bytes end-byte))
               (g0 (ash offset (- +gfx-mirror-granule-shift+)))
               (g1 (ash (- clamped-end 1) (- +gfx-mirror-granule-shift+))))
          (when (>= g1 +gfx-mirror-max-granules+)
            (setf g1 (- +gfx-mirror-max-granules+ 1)))
          (let ((w0 (ash g0 -6))
                (b0 (logand g0 63))
                (w1 (ash g1 -6))
                (b1 (logand g1 63)))
            (if (= w0 w1)
                (let* ((width (+ (- b1 b0) 1))
                       (mask  (if (= width 64)
                                  #xFFFFFFFFFFFFFFFF
                                  (logand (ash (- (ash 1 width) 1) b0)
                                          #xFFFFFFFFFFFFFFFF))))
                  (setf (aref *gfx-mirror-bits* w0)
                        (logior (aref *gfx-mirror-bits* w0) mask)))
                (progn
                  ;; First partial word [b0..63]
                  (let ((lo-mask (logand (ash #xFFFFFFFFFFFFFFFF b0)
                                         #xFFFFFFFFFFFFFFFF)))
                    (setf (aref *gfx-mirror-bits* w0)
                          (logior (aref *gfx-mirror-bits* w0) lo-mask)))
                  ;; Full middle words
                  (do ((w (+ w0 1) (+ w 1)))
                      ((>= w w1))
                    (setf (aref *gfx-mirror-bits* w) #xFFFFFFFFFFFFFFFF))
                  ;; Last partial word [0..b1]
                  (let ((hi-mask (if (= b1 63)
                                     #xFFFFFFFFFFFFFFFF
                                     (- (ash 1 (+ b1 1)) 1))))
                    (setf (aref *gfx-mirror-bits* w1)
                          (logior (aref *gfx-mirror-bits* w1) hi-mask))))))))))
  0)

(defun gfx-mirror-next-dirty-run (start-granule)
  "Find the first contiguous dirty granule run at or after START-GRANULE using
ctz bit scans. Updates GFX-MIRROR-RUN-START and GFX-MIRROR-RUN-LEN and returns
the coalesced run length in granules (0 if no dirty granules remain)."
  (let ((g-start (if (< start-granule 0) 0 start-granule)))
    (if (>= g-start +gfx-mirror-max-granules+)
        (progn
          (setf *gfx-mirror-run-start* 0
                *gfx-mirror-run-len*   0)
          0)
        (let* ((w-idx (ash g-start -6))
               (b-off (logand g-start 63))
               (found -1))
          ;; Phase 1: locate the first set bit >= g-start
          (do ((w w-idx (+ w 1)))
              ((or (>= w +gfx-mirror-words+) (>= found 0)))
            (let ((word (aref *gfx-mirror-bits* w)))
              (when (and (= w w-idx) (> b-off 0))
                (setf word (logand word (ash #xFFFFFFFFFFFFFFFF b-off))))
              (when (/= word 0)
                (setf found (+ (ash w 6) (gfx-mirror-ctz64 word))))))
          (if (< found 0)
              (progn
                (setf *gfx-mirror-run-start* 0
                      *gfx-mirror-run-len*   0)
                0)
              ;; Phase 2: measure contiguous run of set bits from found
              (let ((cur found)
                    (run-end found))
                (loop while (< cur +gfx-mirror-max-granules+) do
                  (let* ((w    (ash cur -6))
                         (b    (logand cur 63))
                         (word (ash (aref *gfx-mirror-bits* w) (- b)))
                         (inv  (logand (lognot word)
                                       (ash #xFFFFFFFFFFFFFFFF (- b))))
                         (rem  (- 64 b)))
                    (if (= inv 0)
                        (setf cur     (+ cur rem)
                              run-end cur)
                        (let ((ones (gfx-mirror-ctz64 inv)))
                          (setf run-end (+ cur (if (< ones rem) ones rem)))
                          (return)))))
                (when (> run-end +gfx-mirror-max-granules+)
                  (setf run-end +gfx-mirror-max-granules+))
                (let ((len (- run-end found)))
                  (setf *gfx-mirror-run-start* found
                        *gfx-mirror-run-len*   len)
                  len)))))))

(defun gfx-mirror-clear-run (start-granule count)
  "Clear dirty bits for COUNT contiguous granules starting at START-GRANULE."
  (when (and (> count 0) (>= start-granule 0) (< start-granule +gfx-mirror-max-granules+))
    (let* ((g0 start-granule)
           (end (+ start-granule count))
           (g1 (if (> end +gfx-mirror-max-granules+)
                   (- +gfx-mirror-max-granules+ 1)
                   (- end 1)))
           (w0 (ash g0 -6))
           (b0 (logand g0 63))
           (w1 (ash g1 -6))
           (b1 (logand g1 63)))
      (if (= w0 w1)
          (let* ((width (+ (- b1 b0) 1))
                 (mask  (if (= width 64)
                            #xFFFFFFFFFFFFFFFF
                            (logand (ash (- (ash 1 width) 1) b0)
                                    #xFFFFFFFFFFFFFFFF)))
                 (keep  (logand (lognot mask) #xFFFFFFFFFFFFFFFF)))
            (setf (aref *gfx-mirror-bits* w0)
                  (logand (aref *gfx-mirror-bits* w0) keep)))
          (progn
            (let* ((lo-mask (logand (ash #xFFFFFFFFFFFFFFFF b0) #xFFFFFFFFFFFFFFFF))
                   (lo-keep (logand (lognot lo-mask) #xFFFFFFFFFFFFFFFF)))
              (setf (aref *gfx-mirror-bits* w0)
                    (logand (aref *gfx-mirror-bits* w0) lo-keep)))
            (do ((w (+ w0 1) (+ w 1)))
                ((>= w w1))
              (setf (aref *gfx-mirror-bits* w) 0))
            (let* ((hi-mask (if (= b1 63)
                                #xFFFFFFFFFFFFFFFF
                                (- (ash 1 (+ b1 1)) 1)))
                   (hi-keep (logand (lognot hi-mask) #xFFFFFFFFFFFFFFFF)))
              (setf (aref *gfx-mirror-bits* w1)
                    (logand (aref *gfx-mirror-bits* w1) hi-keep)))))))
  0)

(defun gfx-desc-page-release-p (mod-count threshold)
  "Return T when a hot descriptor-table page has reached THRESHOLD modifications
since the last submit sync and should temporarily release write-protection to
prevent page-fault storms."
  (and (> threshold 0)
       (>= mod-count threshold)))
