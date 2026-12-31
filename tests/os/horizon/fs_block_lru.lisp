;;;; Regression test for 32-slot LRU compressed block caches (comp-read LZ4 & ncz-block-load)
;;;; and 4-slot AES-128-CTR key-schedule cache (nca-ctr-decrypt).
(in-package :os.horizon)

(defun put-u64 (ea v)
  (dotimes (i 8) (mem-write 8 (+ ea i) (ldb (byte 8 (* 8 i)) v))))

(defun put-u32 (ea v)
  (dotimes (i 4) (mem-write 8 (+ ea i) (ldb (byte 8 (* 8 i)) v))))

(defun open-test-file (path bytes)
  (ref-host-file-put path bytes)
  (let ((p (stage-alloc (length path))))
    (dotimes (i (length path)) (mem-write 8 (+ p i) (char-code (char path i))))
    (host-file-open p (length path))))

(defun test-pat-byte (blk idx)
  (logand (+ (* blk 13) idx) #xFF))

(defun comp-lru-occupied ()
  (loop for s below comp-lru-slots count (/= (aref *comp-lru-tbl* s) 0)))

(defun ncz-lru-occupied (k)
  (let ((base (* k ncz-lru-slots)))
    (loop for s below ncz-lru-slots
          count (/= (aref *nca-ncz-blk-id* (+ base s)) #xFFFFFFFFFFFFFFFF))))

(defun check-block (buf blk len)
  (let ((ok 1))
    (dotimes (j len ok)
      (when (/= (mem-read 8 (+ buf j)) (test-pat-byte blk j))
        (setq ok 0)))))

;; 1. 32-slot LRU LZ4 compressed block cache (comp-read)
(stage-reset)
(dump-reset)

(let* ((nblk 34)
       (blk-sz 32)
       (pblk 34) ; token #xF0 (15 literal len) + extra len 17 + 32 literal bytes
       (sec-bytes
         (let ((acc '()))
           (dotimes (i nblk (nreverse acc))
             (push #xF0 acc)
             (push (- blk-sz 15) acc)
             (dotimes (j blk-sz)
               (push (test-pat-byte i j) acc)))))
       (h (open-test-file "/test/comp_lru.bin" sec-bytes))
       (tbl (stage-alloc (* nblk bk-comp-bytes)))
       (out (stage-alloc blk-sz)))
  (setf (aref *nca-h* 0) h
        (aref *nca-at* 0) 0
        (aref *nca-plain* 0) 0)
  ;; Section 1: [0, 0x800), crypt=1 (none), plain host-file-backed section
  (guest-zero (aref *nca-hdr* 0) nca-header-bytes)
  (put-u32 (+ (aref *nca-hdr* 0) #x250) 0)
  (put-u32 (+ (aref *nca-hdr* 0) #x254) 4)
  (mem-write 8 (+ (nca-fsh 0 1) 4) 1)
  (dotimes (i nblk)
    (let ((e (+ tbl (* i bk-comp-bytes))))
      (put-u64 (+ e 0) (* i blk-sz))
      (put-u64 (+ e 8) (* i pblk))
      (mem-write 8 (+ e #x10) 3)
      (put-u32 (+ e #x14) pblk)))

  ;; 1a. Interleaved 4 blocks x 3 rounds -> 4 misses, 8 hits
  (let ((ok 1))
    (dotimes (round 3)
      (declare (ignore round))
      (dotimes (b 4)
        (when (/= (comp-read 0 1 0 tbl nblk (* nblk blk-sz) (* b blk-sz) out blk-sz) 0)
          (setq ok 0))
        (when (= (check-block out b blk-sz) 0) (setq ok 0))))
    (format t "comp_interleave4 ok=~D misses=~D hits=~D occ=~D~%"
            ok *comp-lru-misses* *comp-lru-hits* (comp-lru-occupied)))

  ;; 1b. Expand to all 32 slots x 2 rounds -> 32 misses, 44 hits
  (let ((ok 1))
    (dotimes (round 2)
      (declare (ignore round))
      (dotimes (b 32)
        (when (/= (comp-read 0 1 0 tbl nblk (* nblk blk-sz) (* b blk-sz) out blk-sz) 0)
          (setq ok 0))
        (when (= (check-block out b blk-sz) 0) (setq ok 0))))
    (format t "comp_interleave32 ok=~D misses=~D hits=~D occ=~D~%"
            ok *comp-lru-misses* *comp-lru-hits* (comp-lru-occupied)))

  ;; 1c. Read 32,33 (evict 0,1), then 2..31 (30 hits), then 0 (miss, evict 32)
  (let ((ok 1))
    (dolist (b '(32 33 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 0))
      (when (/= (comp-read 0 1 0 tbl nblk (* nblk blk-sz) (* b blk-sz) out blk-sz) 0)
        (setq ok 0))
      (when (= (check-block out b blk-sz) 0) (setq ok 0)))
    (format t "comp_evict ok=~D misses=~D hits=~D occ=~D~%"
            ok *comp-lru-misses* *comp-lru-hits* (comp-lru-occupied)))

  (host-file-close (wrap 32 h))
  ;; 1d. Rewind safety: stage-reset + comp-cache-sync invalidates all 32 slots
  (stage-reset)
  (comp-cache-sync)
  (format t "comp_sync occ=~D~%" (comp-lru-occupied)))

;; 2. 32-slot LRU NCZ block cache (ncz-block-load)
(stage-reset)
(nca-reset)

(let* ((nblk 34)
       (blk-sz 32)
       (ncz-bytes
         (let ((acc '()))
           (dotimes (i nblk (nreverse acc))
             (dotimes (j blk-sz)
               (push (test-pat-byte i j) acc)))))
       (h (open-test-file "/test/ncz_lru.bin" ncz-bytes))
       (boff (stage-alloc (* (+ nblk 1) 8))))
  (dotimes (i (+ nblk 1))
    (put-u64 (+ boff (* i 8)) (* i blk-sz)))
  (setf (aref *nca-h* 0) h
        (aref *nca-at* 0) 0
        (aref *nca-ncz* 0) ncz-block
        (aref *nca-ncz-stream* 0) (* nblk blk-sz)
        (aref *nca-ncz-exp* 0) 5
        (aref *nca-ncz-blocks* 0) nblk
        (aref *nca-ncz-boff* 0) boff)

  ;; 2a. Interleaved 4 blocks x 3 rounds -> 4 misses, 8 hits
  (let ((ok 1))
    (dotimes (round 3)
      (declare (ignore round))
      (dotimes (b 4)
        (when (/= (ncz-block-load 0 b) 0) (setq ok 0))
        (when (= (check-block (aref *nca-ncz-cache* 0) b blk-sz) 0) (setq ok 0))))
    (format t "ncz_interleave4 ok=~D misses=~D hits=~D occ=~D~%"
            ok *nca-ncz-blk-misses* *nca-ncz-blk-hits* (ncz-lru-occupied 0)))

  ;; 2b. Load 4..31 then read 0..31 -> 32 misses, 40 hits
  (let ((ok 1))
    (dotimes (i 28)
      (let ((b (+ i 4)))
        (when (/= (ncz-block-load 0 b) 0) (setq ok 0))
        (when (= (check-block (aref *nca-ncz-cache* 0) b blk-sz) 0) (setq ok 0))))
    (dotimes (b 32)
      (when (/= (ncz-block-load 0 b) 0) (setq ok 0))
      (when (= (check-block (aref *nca-ncz-cache* 0) b blk-sz) 0) (setq ok 0)))
    (format t "ncz_interleave32 ok=~D misses=~D hits=~D occ=~D~%"
            ok *nca-ncz-blk-misses* *nca-ncz-blk-hits* (ncz-lru-occupied 0)))

  ;; 2c. Load 32,33 (evict 0,1), then 2..31 (30 hits), then 0 (miss, evict 32)
  (let ((ok 1))
    (dolist (b '(32 33 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 0))
      (when (/= (ncz-block-load 0 b) 0) (setq ok 0))
      (when (= (check-block (aref *nca-ncz-cache* 0) b blk-sz) 0) (setq ok 0)))
    (format t "ncz_evict ok=~D misses=~D hits=~D occ=~D~%"
            ok *nca-ncz-blk-misses* *nca-ncz-blk-hits* (ncz-lru-occupied 0)))

  (host-file-close (wrap 32 h))
  ;; 2d. Reset clears all slots and counters
  (nca-reset)
  (format t "ncz_reset occ=~D misses=~D hits=~D~%"
          (ncz-lru-occupied 0) *nca-ncz-blk-misses* *nca-ncz-blk-hits*))

;; 3. 4-slot AES-128-CTR key-schedule cache (nca-ctr-decrypt)
(stage-reset)
(nca-reset)

(let ((plain (stage-alloc 32))
      (ct0 (stage-alloc 32))
      (ct1 (stage-alloc 32))
      (tmp (stage-alloc 32))
      (fsh0 (stage-alloc #x200))
      (fsh1 (stage-alloc #x200)))
  (dotimes (i 16)
    (setf (aref *nca-key* i) (logand (+ #x10 (* i 3)) #xFF))
    (setf (aref *nca-key* (+ 16 i)) (logand (+ #x80 (* i 5)) #xFF))
    (setf (aref *nca-key* (+ 32 i)) (logand (+ #x40 (* i 7)) #xFF)))
  (dotimes (i 8)
    (mem-write 8 (+ fsh0 #x140 i) (+ #x01 i))
    (mem-write 8 (+ fsh1 #x140 i) (+ #xA1 i)))
  (dotimes (i 32)
    (let ((b (logand (+ #x21 (* i 11)) #xFF)))
      (mem-write 8 (+ plain i) b)
      (mem-write 8 (+ ct0 i) b)
      (mem-write 8 (+ ct1 i) b)))

  ;; Encrypt with slot 0 key and slot 1 key (2 initial misses)
  (nca-ctr-decrypt 0 fsh0 7 ct0 32 0 0)
  (nca-ctr-decrypt 1 fsh1 9 ct1 32 1 #x12345678)

  ;; Alternate decrypting slot 0 and slot 1 for 4 rounds (8 calls -> 8 hits, 0 extra misses)
  (let ((ok 1))
    (dotimes (round 4)
      (declare (ignore round))
      (guest-move tmp ct0 32)
      (nca-ctr-decrypt 0 fsh0 7 tmp 32 0 0)
      (dotimes (i 32)
        (when (/= (mem-read 8 (+ tmp i)) (mem-read 8 (+ plain i))) (setq ok 0)))
      (guest-move tmp ct1 32)
      (nca-ctr-decrypt 1 fsh1 9 tmp 32 1 #x12345678)
      (dotimes (i 32)
        (when (/= (mem-read 8 (+ tmp i)) (mem-read 8 (+ plain i))) (setq ok 0))))
    (format t "aes_alt2 ok=~D misses=~D hits=~D~%" ok *nca-aes-misses* *nca-aes-hits*))

  ;; Add 2 more keys (fills all 4 slots), then re-hit all 4 keys
  (nca-ctr-decrypt 2 fsh0 3 tmp 32 0 0)
  (dotimes (i 16)
    (setf (aref *nca-key* (+ 32 i)) (logand (+ #xC0 (* i 9)) #xFF)))
  (nca-ctr-decrypt 2 fsh1 5 tmp 32 0 0)
  (let ((hits-before *nca-aes-hits*)
        (misses-before *nca-aes-misses*))
    (nca-ctr-decrypt 0 fsh0 7 tmp 32 0 0)
    (nca-ctr-decrypt 1 fsh1 9 tmp 32 1 #x12345678)
    (nca-ctr-decrypt 2 fsh1 5 tmp 32 0 0)
    (dotimes (i 16)
      (setf (aref *nca-key* (+ 32 i)) (logand (+ #x40 (* i 7)) #xFF)))
    (nca-ctr-decrypt 2 fsh0 3 tmp 32 0 0)
    (format t "aes_cap4 ok=~D misses=~D hits=~D~%"
            (if (and (= *nca-aes-misses* misses-before)
                     (= (- *nca-aes-hits* hits-before) 4)) 1 0)
            *nca-aes-misses* *nca-aes-hits*))

  (nca-reset)
  (format t "aes_reset misses=~D hits=~D~%" *nca-aes-misses* *nca-aes-hits*))
