;;;; swring.lisp - GPU-free test (sw_raster_ring): swgrvraster.lisp over gputrack.lisp verifying
;;;; N=2 and N=3 in-flight ring slot rotation, disjoint upload & output slices, pipelined
;;;; deferred FNV-1a RGB hashing (strict FIFO, duplicate refusal, sync hash-rgb flush,
;;;; poll-complete, settle), and 4 KiB dirty-chunk upload hash-skip, contiguous coalescing,
;;;; and post-GPU-write invalidation on grvrun.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun present-pair-summary () nil)

(defparameter *ring-fail* 0)

(defun ring-check (label got want)
  (if (= got want)
      (format t "ok ~A (~D)~%" label got)
      (progn
        (incf *ring-fail*)
        (format t "FAIL ~A got=~D want=~D~%" label got want))))

;; Shader 1: write unique RGB picture out(x, y) from param(5) = frame seed
(defun build-pic-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (m (sx-when-begin inv)))
    (let* ((v (sx (+ (param 5) (+ (* y 257) (* x 17)))))
           (r (sx (logand v 255)))
           (g (sx (logand (lsr v 8) 255)))
           (b (sx (logand (lsr v 16) 255))))
      (sx-out-write x y r g b))
    (sx-when-end m))
  (sx-end))

;; Shader 2: XOR local memory at (x, y) with param(5)
(defun build-vram-xor-shader ()
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (m (sx-when-begin inv)))
    (sx-mem-write x y (sx (logxor (mem x y) (param 5))))
    (sx-when-end m))
  (sx-end))

(defun cpu-pic-hash (seed w h)
  (let ((hash #xCBF29CE484222325))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((v (wrap 32 (+ seed (* y 257) (* x 17))))
               (rgb (logior (ash (ldb (byte 8 0) v) 16)
                            (ash (ldb (byte 8 8) v) 8)
                            (ldb (byte 8 16) v))))
          (setq hash (wrap 64 (* (logxor hash rgb) #x100000001B3))))))
    hash))

(defun render-pic-frame (pipe seed w h)
  (let ((img (present-raster-output w h))
        (blk (present-raster-block)))
    (present-raster-put32 (+ blk (* 5 4)) seed)
    (present-raster-dispatch pipe blk w h)
    img))

;;; ---- Setup compact ring caps ---------------------------------------------------------------------

(setq *swg-up-bytes*  65536
      *swg-out-bytes* 24576)

;;; ---- Test 1: N=2 ring + gshashlater-style deferred FIFO RGB hashing ------------------------------

(format t "--- Test 1: N=2 ring & deferred FIFO RGB hashing ---~%")
(setq *swg-ring-slots* 2)
(present-open 32 16 2)
(ring-check "n2 open" (present-raster-memory 64 64 32) 0)
(ring-check "n2 slot-count" (gputrack:gt-slot-count gputrack:*gputrack*) 2)
(ring-check "n2 disjoint up-off" (if (/= (gputrack:gputrack-slot-up-off gputrack:*gputrack* 0)
                                         (gputrack:gputrack-slot-up-off gputrack:*gputrack* 1)) 1 0) 1)
(ring-check "n2 disjoint pic-off" (if (/= (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 0)
                                          (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 1)) 1 0) 1)

(build-pic-shader)
(let* ((pipe (present-raster-module-pipeline))
       (w 16) (h 8)
       (want (make-array 8 :element-type 'u64 :initial-element 0))
       (asked (make-array 8 :element-type 'u32 :initial-element 0))
       (asked-n 0) (taken 0) (hash-bad 0))
  (dotimes (k 8)
    (let* ((seed (wrap 32 (+ #x010203 (* k #x13579B))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (cond
        ((= k 5)
         ;; Synchronous hash-rgb: retires Frames 3 & 4 in FIFO before returning Frame 5's hash
         (let ((h5 (present-raster-hash-rgb img w h)))
           (unless (= h5 (aref want 5)) (incf hash-bad))
           (ring-check "n2 f5 sync ready-before-take" (present-raster-hashes) 2)
           (loop while (> (present-raster-hashes) 0) do
             (let ((got (present-raster-hash-take))
                   (fk (aref asked taken)))
               (unless (= got (aref want fk)) (incf hash-bad))
               (incf taken)))))
        (t
         (let ((r (present-raster-hash-later img w h)))
           (unless (= r 0) (incf *ring-fail*))
           (setf (aref asked asked-n) k)
           (incf asked-n)
           (when (= k 6)
             ;; Duplicate hash-later in same frame must be refused (-1)
             (ring-check "n2 f6 dup hash-later refused" (if (= (present-raster-hash-later img w h) -1) 1 0) 1)))))
      (present-frame-end *present* img)
      (when (= k 0) (ring-check "n2 f0 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0))
      (when (= k 0) (ring-check "n2 f0 ready==0" (present-raster-hashes) 0))
      (when (= k 1) (ring-check "n2 f1 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0))
      (when (= k 1) (ring-check "n2 f1 ready==0" (present-raster-hashes) 0))
      (when (= k 2) (ring-check "n2 f2 waited oldest (1)" (gputrack:gt-waits gputrack:*gputrack*) 1))
      (when (= k 2) (ring-check "n2 f2 ready==1" (present-raster-hashes) 1))
      (loop while (> (present-raster-hashes) 0) do
        (let ((got (present-raster-hash-take))
              (fk (aref asked taken)))
          (unless (= got (aref want fk)) (incf hash-bad))
          (incf taken)))))
  (ring-check "n2 pre-settle in-flight" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 2)
  (present-raster-hashes-settle)
  (ring-check "n2 post-settle ready==2" (present-raster-hashes) 2)
  (loop while (> (present-raster-hashes) 0) do
    (let ((got (present-raster-hash-take))
          (fk (aref asked taken)))
      (unless (= got (aref want fk)) (incf hash-bad))
      (incf taken)))
  (ring-check "n2 all 7 deferred taken" taken 7)
  (ring-check "n2 all 8 hashes exact" hash-bad 0)
  (ring-check "n2 outputs shown" *swg-outputs* 8)
  (present-raster-status))
(present-close)

;;; ---- Test 2: N=3 ring rotation + non-blocking swg-poll-complete ----------------------------------

(format t "--- Test 2: N=3 ring & swg-poll-complete ---~%")
(setq *swg-ring-slots* 3)
(present-open 32 16 2)
(ring-check "n3 open" (present-raster-memory 64 64 32) 0)
(ring-check "n3 slot-count" (gputrack:gt-slot-count gputrack:*gputrack*) 3)
(ring-check "n3 3 distinct pic-off"
            (if (and (/= (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 0)
                         (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 1))
                     (/= (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 1)
                         (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 2))
                     (/= (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 0)
                         (gputrack:gputrack-slot-pic-off gputrack:*gputrack* 2)))
                1 0)
            1)

(build-pic-shader)
(let* ((pipe (present-raster-module-pipeline))
       (w 16) (h 8)
       (want (make-array 6 :element-type 'u64 :initial-element 0))
       (taken 0) (hash-bad 0))
  ;; Frames 0, 1, 2 -> 3 in flight with ZERO waits
  (dotimes (k 3)
    (let* ((seed (wrap 32 (+ #x200000 (* k #x24681))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (present-raster-hash-later img w h)
      (present-frame-end *present* img)))
  (ring-check "n3 f0..2 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 f0..2 in-flight==3" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 3)
  (ring-check "n3 f0..2 ready==0" (present-raster-hashes) 0)

  ;; Non-blocking poll retires fences 1 & 2 with ZERO waits
  (swg-poll-complete 2)
  (ring-check "n3 poll-complete 2 zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 poll-complete 2 in-flight==1" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 1)
  (ring-check "n3 poll-complete 2 ready==2" (present-raster-hashes) 2)
  (loop while (> (present-raster-hashes) 0) do
    (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
    (incf taken))

  ;; Frames 3, 4 fit in freed slots 0, 1 with ZERO extra waits
  (dotimes (j 2)
    (let* ((k (+ 3 j))
           (seed (wrap 32 (+ #x200000 (* k #x24681))))
           (img (render-pic-frame pipe seed w h)))
      (setf (aref want k) (cpu-pic-hash seed w h))
      (present-raster-hash-later img w h)
      (present-frame-end *present* img)))
  (ring-check "n3 f3..4 still zero waits" (gputrack:gt-waits gputrack:*gputrack*) 0)
  (ring-check "n3 f3..4 in-flight==3" (gputrack:gt-slot-in-flight gputrack:*gputrack*) 3)

  ;; Frame 5 wraps ring -> waits ONLY for oldest fence 3 (1 wait total)
  (let* ((seed (wrap 32 (+ #x200000 (* 5 #x24681))))
         (img (render-pic-frame pipe seed w h)))
    (setf (aref want 5) (cpu-pic-hash seed w h))
    (present-raster-hash-later img w h)
    (present-frame-end *present* img))
  (ring-check "n3 f5 waits==1" (gputrack:gt-waits gputrack:*gputrack*) 1)
  (ring-check "n3 f5 ready==1" (present-raster-hashes) 1)

  ;; Settle remaining -> strict FIFO order across all 6 frames
  (present-raster-hashes-settle)
  (loop while (> (present-raster-hashes) 0) do
    (unless (= (present-raster-hash-take) (aref want taken)) (incf hash-bad))
    (incf taken))
  (ring-check "n3 all 6 deferred taken" taken 6)
  (ring-check "n3 all 6 hashes exact" hash-bad 0)
  (ring-check "n3 outputs shown" *swg-outputs* 6)
  (present-raster-status))
(present-close)

;;; ---- Test 3: 4 KiB dirty-chunk hash-skip, contiguous coalescing & GPU-write invalidation ---------

(format t "--- Test 3: 4 KiB dirty-chunk upload hash-skip & coalescing ---~%")
;; 1024 x 16 x 32-bit local memory = 64 KiB = 16 x 4 KiB chunks (1 row == 1 chunk)
(setq *swg-ring-slots* 2
      *swg-up-bytes* 65536
      *swg-out-bytes* 16384)
(present-open 32 16 2)
(ring-check "4k open 1024x16x32" (present-raster-memory 1024 16 32) 0)

(build-vram-xor-shader)
(let ((xor-pipe (present-raster-module-pipeline)))
  (flet ((upload-4rows (p0 p1 p2 p3)
           (let ((at (present-raster-upload-begin 1024 4))
                 (pats (vector p0 p1 p2 p3)))
             (dotimes (r 4)
               (let ((base (+ at (* r 4096)))
                     (pat (aref pats r)))
                 (dotimes (x 1024)
                   (present-raster-put32 (+ base (* x 4)) (wrap 32 (+ pat x))))))
             (present-raster-upload 0 0 1024 4 at)))
         (verify-4rows (p0 p1 p2 p3)
           (present-raster-read 0 0 1024 4)
           (let ((pats (vector p0 p1 p2 p3)) (bad 0))
             (dotimes (r 4)
               (let ((pat (aref pats r)))
                 (dotimes (x 1024)
                   (unless (= (present-raster-get (* (+ (* r 1024) x) 4) 4) (wrap 32 (+ pat x)))
                     (incf bad)))))
             bad)))
    ;; 1. Cold upload of 4 rows -> 1 coalesced upload, 0 hash-skips
    (upload-4rows #x1000 #x2000 #x3000 #x4000)
    (ring-check "4k cold uploads==1" *swg-uploads* 1)
    (ring-check "4k cold hash-skips==0" (gputrack:gt-hash-skips gputrack:*gputrack*) 0)
    (ring-check "4k cold readback apart" (verify-4rows #x1000 #x2000 #x3000 #x4000) 0)

    ;; 2. Rows 0 & 2 unchanged, rows 1 & 3 changed -> 2 hash-skips, 2 disjoint uploads
    (upload-4rows #x1000 #x2222 #x3000 #x4444)
    (ring-check "4k split uploads==3" *swg-uploads* 3)
    (ring-check "4k split hash-skips==2" (gputrack:gt-hash-skips gputrack:*gputrack*) 2)
    (ring-check "4k split readback apart" (verify-4rows #x1000 #x2222 #x3000 #x4444) 0)

    ;; 3. Rows 0 & 3 unchanged, contiguous rows 1 & 2 changed -> 2 more hash-skips, 1 coalesced upload
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k coal uploads==4" *swg-uploads* 4)
    (ring-check "4k coal hash-skips==4" (gputrack:gt-hash-skips gputrack:*gputrack*) 4)
    (ring-check "4k coal readback apart" (verify-4rows #x1000 #x5555 #x6666 #x4444) 0)

    ;; 4. All 4 rows unchanged -> 4 more hash-skips, ZERO uploads
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k noop uploads==4" *swg-uploads* 4)
    (ring-check "4k noop hash-skips==8" (gputrack:gt-hash-skips gputrack:*gputrack*) 8)

    ;; 5. Compute dispatch mutates row 0, then CPU re-uploads OLD row 0 data -> MUST NOT falsely skip
    (let ((blk (present-raster-block)))
      (present-raster-put32 (+ blk (* 5 4)) #x5A5A5A5A)
      (present-raster-dispatch xor-pipe blk 4 1))
    (upload-4rows #x1000 #x5555 #x6666 #x4444)
    (ring-check "4k post-gpu-write re-uploaded (uploads==5)" *swg-uploads* 5)
    (ring-check "4k post-gpu-write readback restored" (verify-4rows #x1000 #x5555 #x6666 #x4444) 0)
    (present-raster-status)))
(present-close)

;;; ---- Test 4: unified rastring.lisp block-data, put16/put-words/put-span64 & block-room -----------

(format t "--- Test 4: unified rastring.lisp block-data & put/get ops ---~%")
(setq *swg-ring-slots* 2
      *swg-up-bytes* 65536
      *swg-out-bytes* 16384)
(present-open 32 16 2)
(ring-check "ops open" (present-raster-memory 64 64 32) 0)
(ring-check "ops int64-p" (present-raster-int64-p) 1)
(ring-check "ops block-room fits" (present-raster-block-room 2048) 1)
(let ((blk (present-raster-block-data 64)))
  (ring-check "ops block-data ok" (if (/= blk #xFFFFFFFF) 1 0) 1)
  (ring-check "ops data-word" (present-raster-data-word blk) (ash (+ blk 1024) -2))
  ;; put16 low + high halfwords into one u32 slot
  (present-raster-put32 blk 0)
  (present-raster-put16 blk #x1234)
  (present-raster-put16 (+ blk 2) #xABCD)
  (ring-check "ops put16 combined" (aref *swg-up* (ash blk -2)) #xABCD1234)
  ;; put-words (256-word array)
  (let ((w256 (make-array 256 :element-type 'u32 :initial-element 0)))
    (setf (aref w256 3) #xDEADBEEF
          (aref w256 4) #xCAFEBABE)
    (present-raster-put-words (+ blk 1024) w256 3 2)
    (ring-check "ops put-words[0]" (aref *swg-up* (ash (+ blk 1024) -2)) #xDEADBEEF)
    (ring-check "ops put-words[1]" (aref *swg-up* (+ (ash (+ blk 1024) -2) 1)) #xCAFEBABE))
  ;; put-span64 (524288-element u64 array)
  (let ((w64 (make-array 524288 :element-type 'u64 :initial-element 0)))
    (setf (aref w64 5) #x0123456789ABCDEF)
    (present-raster-put-span64 (+ blk 1032) w64 5 1)
    (ring-check "ops put-span64 lo" (aref *swg-up* (ash (+ blk 1032) -2)) #x89ABCDEF)
    (ring-check "ops put-span64 hi" (aref *swg-up* (+ (ash (+ blk 1032) -2) 1)) #x01234567))
  ;; u64 bounds checks: #xFFFFFFFF wraparound must not clobber *swg-up*[0], oversized allocs refuse cleanly
  (setf (aref *swg-up* 0) #x55AA55AA)
  (let ((w256 (make-array 256 :element-type 'u32 :initial-element #x11223344))
        (w64  (make-array 524288 :element-type 'u64 :initial-element #x9988776655443322))
        (dst  (make-array 1048576 :element-type 'u32 :initial-element #x33333333)))
    (present-raster-put-words #xFFFFFFFF w256 0 2)
    (present-raster-put-span64 #xFFFFFFFF w64 0 2)
    (ring-check "ops put wraparound guarded" (aref *swg-up* 0) #x55AA55AA)
    (ring-check "ops get zero-bytes at end" (present-raster-get +swg-rb-bytes+ 0) 0)
    (present-raster-get-span 0 dst 1048575 2)
    (ring-check "ops get-span dst bounds guarded" (aref dst 1048575) #x33333333)
    (ring-check "ops block-data u32 overflow refused"
                (if (= (present-raster-block-data #xFFFFF800) #xFFFFFFFF) 1 0) 1)
    (ring-check "ops upload-begin u32 overflow refused"
                (if (= (present-raster-upload-begin 65536 65536) #xFFFFFFFF) 1 0) 1)))
(present-close)

(ring-check "total failures" *ring-fail* 0)
(when (/= *ring-fail* 0) (error "sw_raster_ring: ~D checks failed" *ring-fail*))
