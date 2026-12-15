;;;; texcache_unread.lisp - unread bucket write-bump skipping and soundness (src/core/gfx/texcache.lisp, progs.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun lcg (seed)
  (logand (+ (* seed 6364136223846793005) 1442695040888963407) #xFFFFFFFFFFFFFFFF))

(defun sound-case ()
  (texcache-reset)
  (let* ((readers 64)
         (r-addr (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
         (r-bytes (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
         (r-serial (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
         (r-written (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
         (wb (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)) ; each bucket's last write
         (wstamp 0)
         (seed #x243F6A8885A308D3)
         (stale 0) (moved 0))
    (dotimes (i readers)
      (let* ((s1 (setq seed (lcg seed))) (g (mod (ash s1 -33) 4096))
             (s2 (setq seed (lcg seed))) (in-page (mod (ash s2 -33) 4096))
             (s3 (setq seed (lcg seed))) (len (+ 1 (mod (ash s3 -33) 12288)))
             (a (+ (* g 4096) in-page)))
        (setf (aref r-addr i) a
              (aref r-bytes i) len
              (aref r-serial i) (texcache-range-now a len)
              (aref r-written i) 0)))
    (dotimes (step 20000)
      (let* ((s1 (setq seed (lcg seed))) (i (mod (ash s1 -33) readers))
             (s2 (setq seed (lcg seed))) (do-write (/= (mod (ash s2 -33) 4) 0)))
        (cond
          (do-write
           (let* ((s3 (setq seed (lcg seed))) (near (= (logand (ash s3 -33) 1) 0))
                  (s4 (setq seed (lcg seed))) (where (ash s4 -33))
                  (s5 (setq seed (lcg seed))) (len (+ 1 (mod (ash s5 -33) 8192)))
                  (a (if near (+ (aref r-addr i) (mod where (aref r-bytes i))) (* (mod where 4096) 4096)))
                  (wf (ash a -12))
                  (wl (ash (+ a len -1) -12)))
             (texcache-wrote a len)
             ;; written by bucket, as the cache keeps it: pages that share one are written together
             (incf wstamp)
             (loop for p from wf to wl do (setf (aref wb (logand p 4095)) wstamp))
             (dotimes (k readers)
               (let ((rf (ash (aref r-addr k) -12))
                     (rl (ash (+ (aref r-addr k) (aref r-bytes k) -1) -12)))
                 (loop for p from rf to rl
                       do (when (= (aref wb (logand p 4095)) wstamp) (setf (aref r-written k) 1)))))))
          (t
           (let* ((a (aref r-addr i))
                  (len (aref r-bytes i))
                  (valid (texcache-range-valid a len (aref r-serial i))))
             (when (and (/= (aref r-written i) 0) (= valid 1))
               (error "FAIL sound-case step ~D: stale read undetected on ~X+~X" step a len))
             ;; a skipped bump changes no answer: a copy no write reached since its serial stays good
             (when (and (= (aref r-written i) 0) (= valid 0))
               (error "FAIL sound-case step ~D: ~X+~X made invalid with no write over its buckets" step a len))
             (when (/= (aref r-written i) 0) (incf stale))
             (when (= valid 0)
               (incf moved)
               (setf (aref r-serial i) (texcache-range-now a len)
                     (aref r-written i) 0)))))))
    (unless (and (> stale 0) (= moved stale) (> (tcx-skipped *texcache*) 0))
      (error "FAIL sound-case stats: stale=~D moved=~D skipped=~D" stale moved (tcx-skipped *texcache*)))
    (format t "ok randomized: ~D stale reads caught, none made invalid without a write, skipped > 0~%" stale)))

(defun unread-main ()
  (let ((c *texcache*))
    (texcache-reset)
    ;; 1. 1000 writes to an unread range skip bumps completely and keep now at 1
    (dotimes (k 1000) (texcache-wrote #x500000 64))
    (check "unread 1000: now, bumped, skipped"
           (list (texcache-now) (tcx-bumped c) (tcx-skipped c))
           '(1 0 1000))

    ;; 2. Upload texture entry, first write bumps once, repeat writes before read skip
    (let ((e (texcache-find #x10000 #x18116 32 32 1 1 10 2 128 4096)))
      (check "tex fresh before upload" *texcache-fresh* 1)
      (texcache-set-image e 100)
      (texcache-uploaded e)
      (texcache-wrote #x10000 64)
      (dotimes (k 10) (texcache-wrote #x10000 64))
      (check "tex 1st write bumped, 10 repeat skipped"
             (list (texcache-now) (tcx-bumped c) (tcx-skipped c))
             '(2 1 1010))
      (texcache-find #x10000 #x18116 32 32 1 1 10 2 128 4096)
      (check "tex invalidated after skipped repeat writes" *texcache-fresh* 1))

    ;; 3. Program cache stores serial via texcache-range-now; subsequent write invalidates
    (progs-reset)
    (let ((p (progs-store #x20000 0 1 7 #xABCD #x20000 64 55 0 0)))
      (texcache-wrote #x20000 16)
      (dotimes (k 5) (texcache-wrote #x20000 16))
      (check "progs check invalidated" (progs-check p #xABCD) 0)
      (check "progs counts"
             (list (texcache-now) (tcx-bumped c) (tcx-skipped c))
             '(3 2 1015)))

    ;; 4. Partial span: 4 pages where only page #x31 is read -> 1 bumped, 3 skipped
    (texcache-range-now #x31000 64)
    (texcache-wrote #x30000 16384)
    (check "partial 4-page write: +1 bumped, +3 skipped"
           (list (texcache-now) (tcx-bumped c) (tcx-skipped c))
           '(4 3 1018)))

  ;; 5. Randomized stress over 64 readers and 20,000 steps
  (sound-case)

  ;; 6. Hash / check-serial / invalidate helpers, readback tiling, textured-quad alpha SPIR-V, shader retirement
  (let ((c *texcache*))
    (texcache-reset)
    (let ((e (texcache-find #x40000 #x18116 16 16 1 1 10 2 64 1024)))
      (texcache-uploaded e)
      (texcache-set-hash e #x123456789ABCDEF0)
      (texcache-set-check-serial e 77)
      (check "texcache hash & serial" (list (texcache-hash e) (texcache-check-serial e)) '(#x123456789ABCDEF0 77))
      (setq *texcache-fresh* 0)
      (texcache-invalidate e)
      (check "texcache invalidate marks fresh and written"
             (list *texcache-fresh* (tcx-written c)) '(1 1))))
  (check "tile size <=16MiB kept whole" (list (present-read-tile-w 16 16 4) (present-read-tile-h 16 16 4)) '(16 16))
  (check "tile size 8192x4096x8" (list (present-read-tile-w 8192 4096 8) (present-read-tile-h 8192 4096 8)) '(8192 128))
  (check "tile size 8192x8192x8" (list (present-read-tile-w 8192 8192 8) (present-read-tile-h 8192 8192 8)) '(8192 128))
  (flet ((count-op (words n opcode)
           (let ((hits 0))
             (loop with at = 5 while (< at n)
                   for w = (aref words at)
                   for len = (ash w -16) for op = (logand w #xFFFF)
                   do (when (= op opcode) (incf hits))
                      (incf at len))
             hits)))
    (present-texture-fragment-shader *present-spv* 0 7)
    (let ((n0 (isa.spirv:spv-finish *present-spv* *present-spv-words* #x00010000)))
      (check "tex frag no-alpha has no OpKill" (list (> n0 0) (count-op *present-spv-words* n0 252)) '(t 0)))
    (present-texture-fragment-shader *present-spv* 1 4)
    (let ((n1 (isa.spirv:spv-finish *present-spv* *present-spv-words* #x00010000)))
      (check "tex frag alpha-greater emits OpKill & OpFOrdGreaterThan"
             (list (> n1 0) (count-op *present-spv-words* n1 252) (count-op *present-spv-words* n1 186))
             '(t 1 1))))
  (let ((p (make-present)))
    (present-reset-common p)
    (present-pipeline-store p #x111 #xA001 #xBEEF #xCAFE)
    (present-pipeline-store p #x222 #xA002 #xBEEF #xFEED)
    (setf (pr-kept-valid p) 1 (pr-kept-vs p) #xBEEF (pr-kept-fs p) #xCAFE (pr-kept-pipeline p) #xA001)
    (present-retire-shader p #xCAFE)
    (check "retire shader clears kept & matching pipeline"
           (list (pr-kept-valid p) (aref (pr-pipe-handle p) 0) (aref (pr-pipe-handle p) 1)
                 (pr-pipe-retired-count p) (aref (pr-pipe-retired p) 0)
                 (pr-mod-retired-count p) (aref (pr-mod-retired p) 0))
           '(0 0 #xA002 1 #xA001 1 #xCAFE)))
  nil)

(unread-main)
