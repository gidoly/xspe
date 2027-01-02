;;;; tls.lisp - the kernel's thread-local storage pools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pool holds a number of blocks of one size (each rounded to its alignment, 4
;;;; or a power of two its options give), one per thread that asks: a thread asking
;;;; again gets its own block, a new one is taken from where the last search stopped
;;;; and zeroed. A thread that finds none waits (in order, or by priority with
;;;; attribute 100h); a block given back, or its thread's end, zeroes it and hands it
;;;; to the first waiter. At most 16 pools live at once. Checks, errors and steps
;;;; [PPSSPP] sceKernelMemory.cpp, read for facts ([PSPAUTOTESTS] threads/tls).

(in-package :sys.psp)

(defconstant +tls-attr-priority+ #x100)
(defconstant +tls-attr-highmem+ #x4000)
(defconstant +tls-info-size+ 60)
(defconstant +tls-error-unknown+ #x800201D0)
(defconstant +tls-error-too-many+ #x800201D1)
(defconstant +tls-error-in-use+ #x800201D2)
;; a waiter of sceKernelGetTlsAddr takes the address as its result; _sceKernelAllocateTlspl's has it written
(defconstant +tls-wait-return+ 1)

;; each block's thread (its UID, 0 none): a pool's run of them from its value 3; every pool's together
;; hold no more than this many
(defconstant +tls-usage-max+ 65536)
(def-th-array *tls-usage* (unsigned-byte 32) 65536)
(declaim (type u32 *tls-indexes*))
(defparameter *tls-indexes* 0)          ; the 16 indexes taken, a bit each

(defmacro tls-bsize (k) `(logand (ko-v ,k 0) #xFFFFFFFF))
(defmacro tls-align (k) `(ash (ko-v ,k 0) -32))
(defmacro tls-count (k) `(logand (ko-v ,k 1) #xFFFFFFFF))
(defmacro tls-next (k) `(ash (ko-v ,k 1) -32))
(defmacro tls-addr (k) `(logand (ko-v ,k 2) #xFFFFFFFF))
(defmacro tls-index (k) `(ash (ko-v ,k 2) -32))
(defmacro tls-run (k) `(ko-v ,k 3))
(defmacro tls-owner (k b) `(aref *tls-usage* (+ (tls-run ,k) ,b)))
(defmacro tls-prio (k) `(if (= (logand (aref *ko-attr* ,k) +tls-attr-priority+) 0) 0 1))
(defun tls-block-addr (k b)
  (declare (type u32 k b))
  (wrap 32 (+ (tls-addr k) (* b (logand (+ (tls-bsize k) (tls-align k) -1) (wrap 32 (- (tls-align k))))))))

;; a run of N usage words no live pool holds -> its start, or -1
(defun tls-usage-take (n)
  (declare (type (signed-byte 64) n))
  (let ((start 0) (moved 1))
    (declare (type (signed-byte 64) start) (type u8 moved))
    (loop
      (when (or (= moved 0) (> (+ start n) +tls-usage-max+)) (return))
      (setq moved 0)
      (dotimes (k +ko-max+)
        (when (and (= (aref *ko-type* k) +tmid-tlspl+)
                   (< (tls-run k) (+ start n)) (> (+ (tls-run k) (tls-count k)) start))
          (setq start (+ (tls-run k) (tls-count k)) moved 1))))
    (if (and (= moved 0) (<= (+ start n) +tls-usage-max+)) start -1)))

;; the current thread's block of pool K, a free one taken and zeroed when it has none -> its address, 0 none
(defun tls-take (k)
  (declare (type u32 k))
  (let ((me (aref *th-uid* *th-cur*)) (b -1) (n (tls-count k)))
    (declare (type (signed-byte 64) b))
    (dotimes (i n) (when (and (< b 0) (= (tls-owner k i) me)) (setq b i)))
    (if (>= b 0)
        (tls-block-addr k b)
        (let ((next (tls-next k)))
          (declare (type (signed-byte 64) next))
          (dotimes (i n)
            (when (< b 0)
              (when (= (tls-owner k next) 0) (setq b next))
              (setq next (mod (1+ next) n))))
          (setf (ko-v k 1) (logior (ash next 32) n))
          (if (< b 0)
              0
              (progn (setf (tls-owner k b) me)
                     (guest-zero (logand (tls-block-addr k b) #x1FFFFFFF) (tls-bsize k))
                     (tls-block-addr k b)))))))

;; thread UID's block of pool K zeroed and handed to the first waiter, or freed
(defun tls-give-back (k uid)
  (declare (type u32 k uid))
  (let ((b -1))
    (declare (type (signed-byte 64) b))
    (dotimes (i (tls-count k)) (when (and (< b 0) (= (tls-owner k i) uid)) (setq b i)))
    (when (>= b 0)
      (let ((a (tls-block-addr k b)) (n (kcore-first +wt-tlspl+ (aref *ko-uid* k) (tls-prio k))))
        (guest-zero (logand a #x1FFFFFFF) (tls-bsize k))
        (if (< n 0)
            (setf (tls-owner k b) 0)
            (let ((v (wrap 32 (aref *th-wait-val* n))))
              (setf (tls-owner k b) (aref *th-uid* n))
              (if (= v +tls-wait-return+)
                  (kcore-resume n a)
                  (progn (put32 (logand v #x1FFFFFFF) a) (kcore-resume n 0))))))))
  nil)

;; a thread's end gives back its blocks (thread.lisp's TH-STOP)
(defun tls-thread-end (uid)
  (declare (type u32 uid))
  (dotimes (k +ko-max+) (when (= (aref *ko-type* k) +tmid-tlspl+) (tls-give-back k uid)))
  nil)

(defphle #x8DAFF657 "sceKernelCreateTlspl" (name part attr bsize n opt)
  (let ((pt (sext 32 part)) (align 4) (index -1))
    (declare (type (signed-byte 64) align index))
    (dotimes (i 16) (when (and (< index 0) (= (logand *tls-indexes* (ash 1 i)) 0)) (setq index i)))
    (when (and (guest-range-p opt 8) (>= (mem-read 32 (logand opt #x1FFFFFFF) :le) 8))
      (setq align (mem-read 32 (+ (logand opt #x1FFFFFFF) 4) :le)))
    (cond ((= name 0) +sce-error-no-memory+)
          ((>= (logand attr (wrap 32 (lognot (logior +tls-attr-priority+ +tls-attr-highmem+)))) #x100)
           +sce-error-illegal-attr+)
          ((or (< pt 1) (> pt 6)) +sce-error-illegal-argument+)
          ((not (or (= pt 2) (= pt 5) (= pt 6))) +sce-error-illegal-perm+)
          ((or (= bsize 0) (= n 0) (> bsize (- (floor #x100000000 n) 4))
               (>= n (floor #x100000000 (logand (+ bsize 3) (lognot 3)))))
           +sce-error-illegal-memsize+)
          ((< index 0) +tls-error-too-many+)
          ((/= (logand align (wrap 32 (1- align))) 0) +sce-error-illegal-argument+)
          (t (let* ((al (max align 4)) (asize (logand (+ bsize al -1) (wrap 32 (- al)))))
               (if (> (* asize n) #xFFFFFFFF)
                   +sce-error-illegal-memsize+
                   (let ((base (user-alloc (wrap 32 (* asize n)) (if (= (logand attr +tls-attr-highmem+) 0) 1 0)))
                         (run (tls-usage-take n)))
                     (cond ((= base 0) +sce-error-no-memory+)
                           ((< run 0)
                            (say 0 "psp: the TLS pools' blocks would pass " (udec +tls-usage-max+)
                                 " in all, the most the HLE keeps: " (udec n) " more refused")
                            (user-free base)
                            +sce-error-no-memory+)
                           (t (let ((k (ko-new +tmid-tlspl+ name attr)))
                                (if (< k 0)
                                    (progn (user-free base) +sce-error-no-memory+)
                                    (progn
                                      (setf (ko-v k 0) (logior (ash al 32) bsize) (ko-v k 1) n
                                            (ko-v k 2) (logior (ash index 32) base) (ko-v k 3) run)
                                      (dotimes (i n) (setf (aref *tls-usage* (+ run i)) 0))
                                      (setq *tls-indexes* (logior *tls-indexes* (ash 1 index)))
                                      (aref *ko-uid* k)))))))))))))
(defphle #x32BF938E "sceKernelDeleteTlspl" (uid)
  (let ((k (ko-slot uid +tmid-tlspl+)) (busy 0))
    (if (< k 0)
        +tls-error-unknown+
        (progn
          (dotimes (i (tls-count k))
            (let ((o (tls-owner k i))) (when (and (/= o 0) (/= o (aref *th-uid* *th-cur*))) (setq busy 1))))
          (if (= busy 1)
              +tls-error-in-use+
              (progn
                ;; its waiters let go: sceKernelGetTlsAddr's with 0, the others with WAIT_DELETE
                (loop
                  (let ((n (kcore-first +wt-tlspl+ uid (tls-prio k))))
                    (when (< n 0) (return))
                    (kcore-resume n (if (= (aref *th-wait-val* n) +tls-wait-return+) 0 +sce-error-wait-delete+))))
                (setq *hle-resched* 1)
                (user-free (tls-addr k))
                (setq *tls-indexes* (logand *tls-indexes* (lognot (ash 1 (tls-index k)))))
                (setf (aref *ko-type* k) 0)
                0))))))
;; the pool of UID, or for a UID no pool has (not negative), the pool whose index is its bits 3 to 6
;; ([PPSSPP] __KernelFindTlspl; [PSPAUTOTESTS] threads/tls/get: 0 finds index 0's) -> its slot, or -1
(defun tls-find (uid)
  (declare (type u32 uid))
  (let ((k (ko-slot uid +tmid-tlspl+)))
    (declare (type (signed-byte 32) k))
    (when (and (< k 0) (< uid #x80000000) (/= (logand *tls-indexes* (ash 1 (logand (ash uid -3) 15))) 0))
      (dotimes (i +ko-max+)
        (when (and (= (aref *ko-type* i) +tmid-tlspl+) (= (tls-index i) (logand (ash uid -3) 15))) (setq k i))))
    k))
(defphle #xFA835CDE "sceKernelGetTlsAddr" (uid)
  (let ((k (tls-find uid)))
    (if (< k 0)
        0
        (let ((a (tls-take k)))
          (if (/= a 0) a (kcore-wait +wt-tlspl+ (aref *ko-uid* k) +tls-wait-return+ 0))))))
;; the system call behind sceKernelGetTlsAddr: the address written at P [PPSSPP]
(defphle #x65F54FFB "_sceKernelAllocateTlspl" (uid p timeout)
  (let ((k (ko-slot uid +tmid-tlspl+)))
    (cond ((> *ge-cb-depth* 0) +sce-error-illegal-context+)
          ((or (= p 0) (/= (logand (logior p (+ p 4)) #x80000000) 0) (not (guest-range-p p 4))
               (/= (logand (logior timeout (+ timeout 4)) #x80000000) 0)
               (and (/= timeout 0) (not (guest-range-p timeout 4))))
           +sce-error-illegal-addr+)
          ((< k 0) +tls-error-unknown+)
          (t (let ((a (tls-take k)))
               (if (/= a 0)
                   (progn (put32 (logand p #x1FFFFFFF) a) 0)
                   (kcore-wait +wt-tlspl+ uid p timeout)))))))
(defphle #x4A719FB2 "sceKernelFreeTlspl" (uid)
  (let ((k (ko-slot uid +tmid-tlspl+)))
    (if (< k 0) +tls-error-unknown+ (progn (tls-give-back k (aref *th-uid* *th-cur*)) 0))))
(defphle #x721067F3 "sceKernelReferTlsplStatus" (uid info)
  (let ((k (ko-slot uid +tmid-tlspl+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +tls-error-unknown+)
          ((or (not (guest-range-p info +tls-info-size+)) (= (mem-read 32 p :le) 0)) 0)
          (t (let ((free 0))
               (dotimes (i (tls-count k)) (when (= (tls-owner k i) 0) (setq free (1+ free))))
               (put32 p +tls-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
               (put32 (+ p 40) (wrap 32 (tls-index k))) (put32 (+ p 44) (wrap 32 (tls-bsize k)))
               (put32 (+ p 48) (wrap 32 (tls-count k))) (put32 (+ p 52) free)
               (put32 (+ p 56) (kcore-waiters +wt-tlspl+ uid))
               0)))))
