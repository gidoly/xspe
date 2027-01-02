;;;; fpl.lisp - the kernel's fixed-size memory pools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pool takes a number of blocks of one size, each rounded up to its alignment
;;;; (4 bytes, or a power of two its options give), in one piece of a user partition.
;;;; A block is taken from where the last search stopped, the next free one after it;
;;;; a thread that finds none waits, its waiters served in the order of their waits,
;;;; or by priority with attribute 100h. Checks, errors and costs [PPSSPP]
;;;; sceKernelMemory.cpp, read for facts ([PSPAUTOTESTS] threads/fpl).

(in-package :sys.psp)

(defconstant +fpl-attr-priority+ #x100)
(defconstant +fpl-attr-highmem+ #x4000)
(defconstant +fpl-info-size+ 56)

;; which blocks are taken: a byte a block, a pool's run of them from its value 3's upper half; every
;; pool's together hold no more than this many
(defconstant +fpl-flags-max+ 1048576)
(def-th-array *fpl-flags* (unsigned-byte 8) 1048576)

(defmacro fpl-bsize (k) `(logand (ko-v ,k 0) #xFFFFFFFF))
(defmacro fpl-next (k) `(ash (ko-v ,k 0) -32))
(defmacro fpl-count (k) `(ko-v ,k 1))
(defmacro fpl-addr (k) `(wrap 32 (ko-v ,k 2)))
(defmacro fpl-asize (k) `(logand (ko-v ,k 3) #xFFFFFFFF))
(defmacro fpl-flag0 (k) `(ash (ko-v ,k 3) -32))

;; a run of N flags no live pool holds -> its start, or -1
(defun fpl-flags-take (n)
  (declare (type (signed-byte 64) n))
  (let ((start 0) (found -1) (moved 1))
    (declare (type (signed-byte 64) start found) (type u8 moved))
    ;; move past every pool's run that overlaps the candidate, until none does
    (loop
      (when (or (= moved 0) (> (+ start n) +fpl-flags-max+)) (return))
      (setq moved 0)
      (dotimes (k +ko-max+)
        (when (and (= (aref *ko-type* k) +tmid-fpl+)
                   (< (fpl-flag0 k) (+ start n)) (> (+ (fpl-flag0 k) (fpl-count k)) start))
          (setq start (+ (fpl-flag0 k) (fpl-count k)) moved 1))))
    (when (and (= moved 0) (<= (+ start n) +fpl-flags-max+)) (setq found start))
    found))

;; a free block of pool K taken, the search going on from the next -> its number, or -1
(defun fpl-take (k)
  (declare (type u32 k))
  (let ((n (fpl-count k)) (b -1) (next (fpl-next k)))
    (declare (type (signed-byte 64) b next))
    (dotimes (i n)
      (when (< b 0)
        (let ((c (mod next n)))
          (setq next (1+ c))
          (when (= (aref *fpl-flags* (+ (fpl-flag0 k) c)) 0) (setq b c)))))
    (setf (ko-v k 0) (logior (ash next 32) (fpl-bsize k)))
    (when (>= b 0) (setf (aref *fpl-flags* (+ (fpl-flag0 k) b)) 1))
    b))

;; a block of pool K for the address at OUT -> 1, or 0 when none is free
(defun fpl-give (k out)
  (declare (type u32 k out))
  (let ((b (fpl-take k)))
    (if (< b 0)
        0
        (progn (when (mpp-word-p out)
                 (put32 (logand out #x1FFFFFFF) (wrap 32 (+ (fpl-addr k) (* (fpl-asize k) b)))))
               1))))

(defmacro fpl-prio (k) `(if (= (logand (aref *ko-attr* ,k) +fpl-attr-priority+) 0) 0 1))

(defphle #xC07BB470 "sceKernelCreateFpl" (name part attr bsize n opt)
  (let ((pt (sext 32 part)) (align 4))
    (declare (type (signed-byte 64) align))
    (when (guest-range-p opt 8)
      (when (>= (mem-read 32 (logand opt #x1FFFFFFF) :le) 4)
        (setq align (sext 32 (mem-read 32 (+ (logand opt #x1FFFFFFF) 4) :le)))))
    (cond ((= name 0) +sce-error-no-memory+)
          ((or (< pt 1) (> pt 6)) +sce-error-illegal-argument+)
          ((not (or (= pt 2) (= pt 5) (= pt 6))) +sce-error-illegal-perm+)
          ((/= (logand attr (wrap 32 (lognot (logior +fpl-attr-priority+ +fpl-attr-highmem+ #xFF)))) 0)
           +sce-error-illegal-attr+)
          ;; a size or count of 0, or whose product does not fit 32 bits with each block's word
          ((or (= bsize 0) (= n 0) (> bsize (- (floor #x100000000 n) 4))
               (>= n (floor #x100000000 (logand (+ bsize 3) (lognot 3)))))
           +sce-error-illegal-memsize+)
          ;; a power of two, as a 32-bit word (80000000h passes, and then counts as below 4)
          ((/= (logand (wrap 32 align) (wrap 32 (1- align))) 0) +sce-error-illegal-argument+)
          (t (let* ((al (max align 4)) (asize (logand (+ bsize al -1) (wrap 32 (- al)))))
               (if (> (* asize n) #xFFFFFFFF)
                   +sce-error-illegal-memsize+
                   (let ((base (user-alloc (wrap 32 (* asize n)) (if (= (logand attr +fpl-attr-highmem+) 0) 1 0)))
                         (f (fpl-flags-take n)))
                     (cond ((= base 0) +sce-error-no-memory+)
                           ((< f 0)
                            (say 0 "psp: the fixed pools' blocks would pass " (udec +fpl-flags-max+)
                                 " in all, the most the HLE keeps: " (udec n) " more refused")
                            +sce-error-no-memory+)
                           (t (let ((k (ko-new +tmid-fpl+ name attr)))
                                (if (< k 0)
                                    +sce-error-no-memory+
                                    (progn
                                      (setf (ko-v k 0) bsize (fpl-count k) n (ko-v k 2) base
                                            (ko-v k 3) (logior (ash f 32) asize))
                                      (dotimes (i n) (setf (aref *fpl-flags* (+ f i)) 0))
                                      (aref *ko-uid* k)))))))))))))
(defphle #xED1410E0 "sceKernelDeleteFpl" (uid)
  (hle-eat 600)                         ; [PPSSPP] sceKernelDeleteFpl
  (let ((k (ko-slot uid +tmid-fpl+)))
    (if (< k 0)
        +sce-error-unknown-fplid+
        (progn (kcore-release-ordered +wt-fpl+ uid +sce-error-wait-delete+ (fpl-prio k))
               (user-free (fpl-addr k))
               (setf (aref *ko-type* k) 0)
               0))))
(defun fpl-allocate (uid out timeout)
  (declare (type u32 uid out timeout))
  (let ((k (ko-slot uid +tmid-fpl+)))
    (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
          ((< k 0) +sce-error-unknown-fplid+)
          ((= (fpl-give k out) 1) 0)
          (t (kcore-wait +wt-fpl+ uid out timeout)))))
(defphle #xD979E9BF "sceKernelAllocateFpl" (uid out timeout) (fpl-allocate uid out timeout))
(defphle #xE7282CB6 "sceKernelAllocateFplCB" (uid out timeout) (fpl-allocate uid out timeout))
(defphle #x623AE665 "sceKernelTryAllocateFpl" (uid out)
  (let ((k (ko-slot uid +tmid-fpl+)))
    (cond ((< k 0) +sce-error-unknown-fplid+)
          ((= (fpl-give k out) 1) 0)
          (t +sce-error-no-memory+))))
;; a block freed goes to the first waiter in order, while blocks and waiters last
(defphle #xF6414A71 "sceKernelFreeFpl" (uid p)
  (let ((k (ko-slot uid +tmid-fpl+)))
    (cond ((> p +ram-end+) +sce-error-illegal-addr+)
          ((< k 0) +sce-error-unknown-fplid+)
          (t (let ((b (sext 32 (floor (wrap 32 (- p (fpl-addr k))) (fpl-asize k)))))
               (cond ((or (< b 0) (>= b (fpl-count k))) +sce-error-illegal-memblock+)
                     ((= (aref *fpl-flags* (+ (fpl-flag0 k) b)) 0) +sce-error-illegal-memblock+)
                     (t (setf (aref *fpl-flags* (+ (fpl-flag0 k) b)) 0)
                        (loop
                          (let ((n (kcore-first +wt-fpl+ uid (fpl-prio k))))
                            (when (or (< n 0) (= (fpl-give k (wrap 32 (aref *th-wait-val* n))) 0)) (return))
                            (kcore-resume n 0)))
                        0)))))))
(defphle #xA8AA591F "sceKernelCancelFpl" (uid numptr)
  (hle-eat 600)                         ; [PPSSPP] sceKernelCancelFpl
  (let ((k (ko-slot uid +tmid-fpl+)))
    (if (< k 0)
        +sce-error-unknown-fplid+
        (progn (when (mpp-word-p numptr) (put32 (logand numptr #x1FFFFFFF) (kcore-waiters +wt-fpl+ uid)))
               (kcore-release-ordered +wt-fpl+ uid +sce-error-wait-cancel+ (fpl-prio k))
               0))))
(defphle #xD8199E4C "sceKernelReferFplStatus" (uid info)
  (let ((k (ko-slot uid +tmid-fpl+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +sce-error-unknown-fplid+)
          ((or (not (guest-range-p info +fpl-info-size+)) (= (mem-read 32 p :le) 0)) 0)
          (t (let ((free 0))
               (dotimes (i (fpl-count k)) (when (= (aref *fpl-flags* (+ (fpl-flag0 k) i)) 0) (setq free (1+ free))))
               (put32 p +fpl-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
               (put32 (+ p 40) (wrap 32 (fpl-bsize k))) (put32 (+ p 44) (wrap 32 (fpl-count k)))
               (put32 (+ p 48) free) (put32 (+ p 52) (kcore-waiters +wt-fpl+ uid))
               0)))))
