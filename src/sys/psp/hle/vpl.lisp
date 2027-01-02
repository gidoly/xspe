;;;; vpl.lisp - the kernel's variable-size memory pools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pool keeps its own header in the guest's memory, at its piece's start, as the
;;;; console does: its start (twice), a sentinel word, its size less 8, the 8-byte
;;;; units given out and the free block to search from, then its blocks. A block is
;;;; a next pointer and a size in 8-byte units, both counted in; the free ones form a
;;;; ring in address order through the last block (size 0, at the end), a block given
;;;; out points at the sentinel. An allocation of N bytes takes N/8 rounded up plus one
;;;; unit from the end of the first free block that holds them, from the search's
;;;; start; a free links the block back in order, merged with free neighbours. The
;;;; program may read and break the header: each step reads it as it is. Waiters wait
;;;; in order (attribute 300h 0: one that does not fit holds those after it), or by
;;;; priority (100h). Layout, steps, checks and errors [PPSSPP] sceKernelMemory.cpp
;;;; and .h (SceKernelVplHeader), read for facts ([PSPAUTOTESTS] threads/vpl).

(in-package :sys.psp)

(defconstant +vpl-attr-priority+ #x100)
(defconstant +vpl-attr-order+ #x300)
(defconstant +vpl-attr-highmem+ #x4000)
(defconstant +vpl-info-size+ 52)

(defmacro vpl-pool (k) `(ko-v ,k 0))
(defmacro vpl-header (k) `(wrap 32 (ko-v ,k 2)))
(defmacro vpl-fifo-p (k) `(= (logand (aref *ko-attr* ,k) +vpl-attr-order+) 0))
(defmacro vpl-prio (k) `(if (= (logand (aref *ko-attr* ,k) +vpl-attr-priority+) 0) 0 1))

(defmacro vw (a) `(mem-read 32 (logand ,a #x1FFFFFFF) :le))
(defmacro vw-set (a v) `(put32 (logand ,a #x1FFFFFFF) (wrap 32 ,v)))
(defmacro vb-next (b) `(vw ,b))
(defmacro vb-size (b) `(vw (+ ,b 4)))
(defmacro vb-after (b) `(wrap 32 (+ ,b (* 8 (vb-size ,b)))))
(defun vpl-valid-p (a) (declare (type u32 a)) (and (/= a 0) (/= (psp-map a) #xFFFFFFFF)))

;; the header of a pool of SIZE bytes at P
(defun vpl-init (p size)
  (declare (type u32 p size))
  (let ((first (+ p #x18)) (last (+ p (- size 8))))
    (vw-set p p) (vw-set (+ p 4) p) (vw-set (+ p 8) (+ p 7)) (vw-set (+ p 12) (- size 8)) (vw-set (+ p 16) 0)
    (vw-set (+ p 20) first) (vw-set first last) (vw-set (+ first 4) (+ (floor (- size #x28) 8) 1))
    (vw-set last first) (vw-set (+ last 4) 0))
  nil)

;; SIZE bytes from the pool whose header is at H -> their address, or FFFFFFFFh
(defun vpl-alloc (h size)
  (declare (type u32 h size))
  (let ((units (+ (floor (+ size 7) 8) 1)) (start (vw (+ h 20))) (r #xFFFFFFFF))
    (declare (type u32 r))
    (when (vpl-valid-p start)
      (let ((prev start))
        (declare (type u32 prev))
        (loop
          (let ((b (vb-next prev)))
            (declare (type u32 b))
            (unless (vpl-valid-p b) (return))
            ;; the units from the block's end, split off as a block of their own pointing back at it
            (when (> (vb-size b) units)
              (let ((rest (- (vb-size b) units)) (whole b))
                (vw-set (+ b 4) rest)
                (setq b (wrap 32 (+ b (* 8 rest))))
                (vw-set (+ b 4) units) (vw-set b whole)))
            (when (= (vb-size b) units)
              (vw-set (+ h 16) (+ (vw (+ h 16)) units))
              (vw-set prev (vb-next b)) (vw-set (+ h 20) prev) (vw-set b (+ (vw h) 8))
              (setq r (wrap 32 (+ b 8)))
              (return))
            (setq prev b)
            (when (or (not (vpl-valid-p prev)) (= prev start)) (return))))))
    r))

;; the block given out at P back into the pool whose header is at H -> 1, or 0 when P is none of its own
(defun vpl-release (h p)
  (declare (type u32 h p))
  (let* ((start (vw h)) (b (wrap 32 (- p 8))) (last (wrap 32 (+ start (vw (+ h 12))))) (r 0))
    (declare (type u32 r))
    (when (and (vpl-valid-p b) (>= p (+ start #x18)) (< p last)
               (= (vb-next b) (+ start 8)) (<= (vb-size b) (vw (+ h 16))))
      (let ((prev last))
        (declare (type u32 prev))
        (loop
          (let ((next (vb-next prev)))
            (declare (type u32 next))
            (when (= next b) (return))
            (when (> next b)
              ;; linked between PREV and NEXT, merged with either when it touches it
              (vw-set (+ h 16) (- (vw (+ h 16)) (vb-size b)))
              (vw-set (+ h 20) prev)
              (vw-set b next)
              (when (and (= (vb-after b) next) (/= (vb-size next) 0))
                (vw-set (+ b 4) (+ (vb-size b) (vb-size next))) (vw-set b (vb-next next)))
              (if (= (vb-after prev) b)
                  (progn (vw-set (+ prev 4) (+ (vb-size prev) (vb-size b))) (vw-set prev (vb-next b)))
                  (vw-set prev b))
              (setq r 1)
              (return))
            (setq prev next)
            (when (or (not (vpl-valid-p prev)) (= prev last)) (return))))))
    r))

;; the waiter after waiter LAST (-1: the first) in pool UID's order, or -1
(defun vpl-after (uid prio last)
  (declare (type u32 uid) (type u8 prio) (type (signed-byte 32) last))
  (let ((n -1))
    (declare (type (signed-byte 32) n))
    (dotimes (i +max-threads+)
      (when (and (kcore-waits-for i +wt-vpl+ uid) (or (< last 0) (kcore-before last i prio))
                 (or (< n 0) (kcore-before i n prio)))
        (setq n i)))
    n))
;; the waiters given what they wait for, in order: in a FIFO pool up to the first that does not fit,
;; else past it, from the first again after each one served
(defun vpl-serve (k uid)
  (declare (type u32 k uid))
  (let ((last -1))
    (declare (type (signed-byte 32) last))
    (loop
      (let ((n (vpl-after uid (vpl-prio k) last)))
        (when (< n 0) (return))
        (let ((a (vpl-alloc (vpl-header k) (wrap 32 (aref *th-wait-val* n)))))
          (if (/= a #xFFFFFFFF)
              (progn (when (vpl-valid-p (aref *th-wait-out* n)) (vw-set (aref *th-wait-out* n) a))
                     (kcore-resume n 0)
                     (setq last -1))
              (if (vpl-fifo-p k) (return) (setq last n)))))))
  nil)
;; a FIFO pool's waiter that timed out lets the ones after it try (last.lisp's TH-TIMEOUT)
(defun vpl-timed-out (uid)
  (declare (type u32 uid))
  (let ((k (ko-slot uid +tmid-vpl+)))
    (when (and (>= k 0) (vpl-fifo-p k)) (vpl-serve k uid)))
  nil)

(defphle #x56C039B5 "sceKernelCreateVpl" (name part attr size opt)
  (let ((pt (sext 32 part)))
    (cond ((= name 0) +sce-error-error+)
          ((or (< pt 1) (> pt 6)) +sce-error-illegal-argument+)
          ((not (or (= pt 2) (= pt 5) (= pt 6))) +sce-error-illegal-perm+)
          ((/= (logand attr (wrap 32 (lognot (logior +vpl-attr-order+ +vpl-attr-highmem+ #xFF)))) 0)
           +sce-error-illegal-attr+)
          ((= size 0) +sce-error-illegal-memsize+)
          ((>= size #x80000000) +sce-error-no-memory+)
          ;; up to 30h bytes take a 4 KiB pool; a size rounds up to 8
          (t (let* ((sz (logand (+ (if (<= size #x30) #x1000 size) 7) (lognot 7)))
                    (p (user-alloc sz (if (= (logand attr +vpl-attr-highmem+) 0) 1 0))))
               (if (= p 0)
                   +sce-error-no-memory+
                   (let ((k (ko-new +tmid-vpl+ name attr)))
                     (if (< k 0)
                         +sce-error-no-memory+
                         (progn (setf (vpl-pool k) (- sz #x20) (ko-v k 2) p)
                                (vpl-init p sz)
                                (aref *ko-uid* k))))))))))
(defphle #x89B3D48C "sceKernelDeleteVpl" (uid)
  (let ((k (ko-slot uid +tmid-vpl+)))
    (if (< k 0)
        +sce-error-unknown-vplid+
        (progn (kcore-release-ordered +wt-vpl+ uid +sce-error-wait-delete+ (vpl-prio k))
               (user-free (vpl-header k))
               (setf (aref *ko-type* k) 0)
               0))))
;; an allocation -> 0 (its address at OUT), an error, or 1 when it must wait (TRY 1: never)
(defun vpl-try (k uid size out try)
  (declare (type u32 k uid size out try))
  (cond ((or (= size 0) (> size (vpl-pool k))) +sce-error-illegal-memsize+)
        ;; a FIFO pool's waiters come first
        ((and (= try 0) (vpl-fifo-p k) (> (kcore-waiters +wt-vpl+ uid) 0)) 1)
        (t (let ((a (vpl-alloc (vpl-header k) size)))
             (if (= a #xFFFFFFFF)
                 (if (= try 1) +sce-error-no-memory+ 1)
                 (progn (when (vpl-valid-p out) (vw-set out a)) 0))))))
(defun vpl-allocate (uid size out timeout)
  (declare (type u32 uid size out timeout))
  (if (> *ge-cb-depth* 0)
      +sce-error-illegal-context+
      (let ((k (ko-slot uid +tmid-vpl+)))
        (if (< k 0)
            +sce-error-unknown-vplid+
            (let ((r (vpl-try k uid size out 0)))
              (cond ((= r 1)
                     (setf (aref *th-wait-out* *th-cur*) out)
                     ;; a short timeout ends this wait at once more often than the others' [PPSSPP]
                     (kcore-wait-n +wt-vpl+ uid size timeout 117 17))
                    ;; served while others wait: the result comes 50 us later [PPSSPP] sceKernelAllocateVpl
                    ((and (= r 0) (> (kcore-waiters +wt-vpl+ uid) 0))
                     (kcore-wait-until +wt-delay+ (aref *th-uid* *th-cur*) (+ (now-usec) 50)))
                    (t r)))))))
(defphle #xBED27435 "sceKernelAllocateVpl" (uid size out timeout) (vpl-allocate uid size out timeout))
(defphle #xEC0A693F "sceKernelAllocateVplCB" (uid size out timeout) (vpl-allocate uid size out timeout))
(defphle #xAF36D708 "sceKernelTryAllocateVpl" (uid size out)
  (let ((k (ko-slot uid +tmid-vpl+)))
    (if (< k 0) +sce-error-unknown-vplid+ (vpl-try k uid size out 1))))
(defphle #xB736E9FF "sceKernelFreeVpl" (uid p)
  (let ((k (ko-slot uid +tmid-vpl+)))
    (cond ((and (/= p 0) (= (psp-map p) #xFFFFFFFF)) +sce-error-illegal-addr+)
          ((< k 0) +sce-error-unknown-vplid+)
          ((= (vpl-release (vpl-header k) p) 0) +sce-error-illegal-memblock+)
          (t (vpl-serve k uid) 0))))
(defphle #x1D371B8A "sceKernelCancelVpl" (uid numptr)
  (let ((k (ko-slot uid +tmid-vpl+)))
    (if (< k 0)
        +sce-error-unknown-vplid+
        (progn (when (mpp-word-p numptr) (put32 (logand numptr #x1FFFFFFF) (kcore-waiters +wt-vpl+ uid)))
               (kcore-release-ordered +wt-vpl+ uid +sce-error-wait-cancel+ (vpl-prio k))
               0))))
(defphle #x39810265 "sceKernelReferVplStatus" (uid info)
  (let ((k (ko-slot uid +tmid-vpl+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +sce-error-unknown-vplid+)
          ((or (not (guest-range-p info +vpl-info-size+)) (= (mem-read 32 p :le) 0)) 0)
          (t (let ((h (vpl-header k)))
               (put32 p +vpl-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
               (put32 (+ p 40) (wrap 32 (vpl-pool k)))
               ;; the header's size less 18h and the units given out
               (put32 (+ p 44) (wrap 32 (- (+ (vw (+ h 12)) 8) #x20 (* 8 (vw (+ h 16))))))
               (put32 (+ p 48) (kcore-waiters +wt-vpl+ uid))
               0)))))
