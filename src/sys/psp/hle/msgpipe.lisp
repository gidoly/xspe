;;;; msgpipe.lisp - the kernel's message pipes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A message pipe moves bytes from senders to receivers through a buffer of the
;;;; size it is made with, taken from a user partition; with none, from sender to
;;;; receiver directly. A transfer waits for all its bytes (mode 0) or for any
;;;; (mode 1, ASAP); the waiters of each side are served in the order of their
;;;; waits, or by priority with attribute 100h (senders) or 1000h (receivers),
;;;; each one's progress counted in the guest's word it names. When bytes enter the
;;;; buffer the receivers take them, and the room they leave lets senders in, until
;;;; neither moves. Checks, errors, orders and costs [PPSSPP] sceKernelMsgPipe.cpp,
;;;; read for facts ([PSPAUTOTESTS] threads/msgpipe).

(in-package :sys.psp)

(defconstant +mpp-attr-thpri-s+ #x100)
(defconstant +mpp-attr-thpri-r+ #x1000)
(defconstant +mpp-attr-highmem+ #x4000)
(defconstant +mpp-asap+ 1)
(defconstant +mpp-info-size+ 56)

;; a waiter's transfer: the next byte's address, the bytes left, its mode (its side, 0 sending and 1
;; receiving, is its wait's value; the word counting its bytes, its wait's out)
(def-th-array *mpp-wpos* (unsigned-byte 32) 64)
(def-th-array *mpp-wleft* (unsigned-byte 32) 64)
(def-th-array *mpp-wmode* (unsigned-byte 8) 64)

(defmacro mpp-size (k) `(ko-v ,k 0))
(defmacro mpp-free (k) `(ko-v ,k 1))
(defmacro mpp-buf (k) `(wrap 32 (ko-v ,k 2)))
(defmacro mpp-used (k) `(- (mpp-size ,k) (mpp-free ,k)))

;; a word of memory the bus answers at an aligned A
(defun mpp-word-p (a) (declare (type u32 a)) (and (= (logand a 3) 0) (guest-range-p a 4)))

;; N bytes from SRC to DST, upward (a move down a buffer included)
(defun mpp-copy (dst src n)
  (declare (type u32 dst src n))
  (dotimes (i n) (hle-write 8 (+ (logand dst #x1FFFFFFF) i) (mem-read 8 (+ (logand src #x1FFFFFFF) i))))
  nil)

;; the first waiter of pipe UID's side SIDE (0 senders, 1 receivers) in its order, or -1
(defun mpp-first (k uid side)
  (declare (type u32 k uid side))
  (let ((n -1)
        (prio (if (= (logand (aref *ko-attr* k) (if (= side 0) +mpp-attr-thpri-s+ +mpp-attr-thpri-r+)) 0) 0 1)))
    (declare (type (signed-byte 32) n))
    (dotimes (i +max-threads+)
      (when (and (kcore-waits-for i +wt-msgpipe+ uid) (= (aref *th-wait-val* i) side)
                 (or (< n 0) (kcore-before i n prio)))
        (setq n i)))
    n))

;; waiter I's transfer moved by N bytes: its word counts them
(defun mpp-advance (i n)
  (declare (type u32 i n))
  (setf (aref *mpp-wpos* i) (wrap 32 (+ (aref *mpp-wpos* i) n)) (aref *mpp-wleft* i) (- (aref *mpp-wleft* i) n))
  (let ((w (aref *th-wait-out* i)))
    (when (mpp-word-p w) (put32 (logand w #x1FFFFFFF) (wrap 32 (+ (mem-read 32 (logand w #x1FFFFFFF) :le) n)))))
  nil)

;; waiter I let go when its transfer is done, or at once in ASAP mode -> 1 when let go
(defun mpp-done-p (i)
  (declare (type u32 i))
  (if (or (= (aref *mpp-wleft* i) 0) (= (aref *mpp-wmode* i) +mpp-asap+))
      (progn (kcore-resume i 0) 1)
      0))

;; waiting senders fill the buffer's room -> 1 when bytes went in
(defun mpp-pump-senders (k uid)
  (declare (type u32 k uid))
  (let ((moved 0))
    (loop
      (let ((n (mpp-first k uid 0)))
        (when (or (< n 0) (<= (mpp-free k) 0)) (return))
        (let ((b (min (aref *mpp-wleft* n) (mpp-free k))))
          (mpp-copy (+ (mpp-buf k) (mpp-used k)) (aref *mpp-wpos* n) b)
          (mpp-advance n b)
          (setf (mpp-free k) (- (mpp-free k) b))
          (setq moved 1)
          (when (= (mpp-done-p n) 0) (return)))))
    moved))
;; waiting receivers empty the buffer -> 1 when bytes went out
(defun mpp-pump-receivers (k uid)
  (declare (type u32 k uid))
  (let ((moved 0))
    (loop
      (let ((n (mpp-first k uid 1)))
        (when (or (< n 0) (<= (mpp-used k) 0)) (return))
        (let ((b (min (aref *mpp-wleft* n) (mpp-used k))))
          (mpp-copy (aref *mpp-wpos* n) (mpp-buf k) b)
          (mpp-advance n b)
          (setf (mpp-free k) (+ (mpp-free k) b))
          (mpp-copy (mpp-buf k) (+ (mpp-buf k) b) (mpp-used k))
          (setq moved 1)
          (when (= (mpp-done-p n) 0) (return)))))
    moved))
;; the two sides served in turn, from SIDE, while each moves bytes
(defun mpp-pump (k uid side)
  (declare (type u32 k uid side))
  (let ((s side))
    (declare (type u32 s))
    (loop
      (when (= (if (= s 0) (mpp-pump-senders k uid) (mpp-pump-receivers k uid)) 0) (return))
      (setq s (- 1 s))))
  nil)

;; the current thread waits on side SIDE of pipe UID for SIZE bytes from POS, its count at XFER (set to 0)
(defun mpp-wait (uid side pos size mode xfer timeout)
  (declare (type u32 uid side pos size mode xfer timeout))
  (when (mpp-word-p xfer) (put32 (logand xfer #x1FFFFFFF) 0))
  (setf (aref *mpp-wpos* *th-cur*) pos (aref *mpp-wleft* *th-cur*) size (aref *mpp-wmode* *th-cur*) mode
        (aref *th-wait-out* *th-cur*) xfer)
  ;; a timeout up to 2 us ends a pipe's wait at once [PPSSPP] __KernelSetMsgPipeTimeout
  (kcore-wait-n +wt-msgpipe+ uid side timeout 210 55))

;; a transfer's count written where it is asked, aligned
(defun mpp-result (xfer n)
  (declare (type u32 xfer n))
  (when (mpp-word-p xfer) (put32 (logand xfer #x1FFFFFFF) n))
  nil)

;; a send of SIZE bytes at P (POLL 1: never waits)
(defun mpp-send (k uid p size mode xfer timeout poll)
  (declare (type u32 k uid p size mode xfer timeout poll))
  (let ((cur p) (left size))
    (declare (type u32 cur left))
    (if (= (mpp-size k) 0)
        (progn
          (loop
            (let ((n (mpp-first k uid 1)))
              (when (or (< n 0) (= left 0)) (return))
              (let ((b (min (aref *mpp-wleft* n) left)))
                (when (= b 0) (return))
                (mpp-copy (aref *mpp-wpos* n) cur b)
                (mpp-advance n b)
                (setq left (- left b) cur (wrap 32 (+ cur b)))
                (mpp-done-p n))))
          (if (and (/= left 0) (or (/= mode +mpp-asap+) (= cur p)))
              (if (= poll 1)
                  (progn (when (= mode +mpp-asap+) (mpp-result xfer (wrap 32 (- cur p)))) +sce-error-mpp-full+)
                  (mpp-wait uid 0 cur left mode xfer timeout))
              (progn (mpp-result xfer (wrap 32 (- cur p))) 0)))
        (if (> size (mpp-size k))
            +sce-error-illegal-size+
            (let ((b 0))
              (declare (type u32 b))
              (when (< (mpp-first k uid 0) 0)
                (cond ((<= size (mpp-free k)) (setq b size))
                      ((= mode +mpp-asap+) (setq b (wrap 32 (mpp-free k))))))
              (cond ((/= b 0)
                     (mpp-copy (+ (mpp-buf k) (mpp-used k)) p b)
                     (setf (mpp-free k) (- (mpp-free k) b))
                     (setq cur (wrap 32 (+ cur b)) left (- left b))
                     (mpp-pump k uid 1)
                     (mpp-result xfer (wrap 32 (- cur p)))
                     0)
                    ((/= left 0)
                     (if (= poll 1) +sce-error-mpp-full+ (mpp-wait uid 0 cur left mode xfer timeout)))
                    (t (mpp-result xfer 0) 0)))))))

;; a receive of SIZE bytes to P (POLL 1: never waits)
(defun mpp-receive (k uid p size mode xfer timeout poll)
  (declare (type u32 k uid p size mode xfer timeout poll))
  (let ((cur p) (left size))
    (declare (type u32 cur left))
    (if (= (mpp-size k) 0)
        (progn
          (loop
            (let ((n (mpp-first k uid 0)))
              (when (or (< n 0) (= left 0)) (return))
              (let ((b (min (aref *mpp-wleft* n) left)))
                (when (= b 0) (return))
                (mpp-copy cur (aref *mpp-wpos* n) b)
                (mpp-advance n b)
                (setq left (- left b) cur (wrap 32 (+ cur b)))
                (mpp-done-p n))))
          (if (and (/= left 0) (or (/= mode +mpp-asap+) (= cur p)))
              (if (= poll 1)
                  (progn (when (= mode +mpp-asap+) (mpp-result xfer (wrap 32 (- cur p)))) +sce-error-mpp-empty+)
                  (mpp-wait uid 1 cur left mode xfer timeout))
              (progn (mpp-result xfer (wrap 32 (- cur p))) 0)))
        (if (> size (mpp-size k))
            +sce-error-illegal-size+
            (progn
              (loop
                (let ((b (min left (mpp-used k))))
                  (when (<= b 0) (return))
                  (mpp-copy cur (mpp-buf k) b)
                  (setf (mpp-free k) (+ (mpp-free k) b))
                  (mpp-copy (mpp-buf k) (+ (mpp-buf k) b) (mpp-used k))
                  (setq cur (wrap 32 (+ cur b)) left (- left b))
                  (mpp-pump k uid 0)))
              (if (and (/= left 0) (or (/= mode +mpp-asap+) (= cur p)))
                  (if (= poll 1) +sce-error-mpp-empty+ (mpp-wait uid 1 cur left mode xfer timeout))
                  (progn (mpp-result xfer (wrap 32 (- cur p))) 0)))))))

;; the checks of a transfer's arguments -> 0 or an error
(defun mpp-check (p size mode)
  (declare (type u32 p size mode))
  (cond ((/= (logand size #x80000000) 0) +sce-error-illegal-addr+)
        ((and (/= size 0) (= (psp-map p) #xFFFFFFFF)) +sce-error-illegal-addr+)
        ((> mode 1) +sce-error-illegal-mode+)
        (t 0)))

(defun mpp-transfer (uid p size mode xfer timeout poll side)
  (declare (type u32 uid p size mode xfer timeout poll side))
  (let ((e (mpp-check p size mode)) (k (ko-slot uid +tmid-mpipe+)))
    (cond ((and (= poll 0) (> *ge-cb-depth* 0)) +sce-error-illegal-context+)
          ((/= e 0) e)
          ((< k 0) +sce-error-unknown-mppid+)
          ((= side 0) (hle-eat 2400) (mpp-send k uid p size mode xfer timeout poll))   ; [PPSSPP] the send's cost
          (t (mpp-receive k uid p size mode xfer timeout poll)))))

(defphle #x7C0DC2A0 "sceKernelCreateMsgPipe" (name part attr size opt)
  (let ((pt (sext 32 part)))
    (cond ((= name 0) +sce-error-no-memory+)
          ((or (< pt 1) (> pt 6)) +sce-error-illegal-argument+)
          ;; user mode reaches the user partitions 2 and 6 (and the volatile 5, *unverified*: shared here)
          ((not (or (= pt 2) (= pt 5) (= pt 6))) +sce-error-illegal-perm+)
          ((>= (logand attr (wrap 32 (lognot (logior +mpp-attr-thpri-s+ +mpp-attr-thpri-r+ +mpp-attr-highmem+)))) #x100)
           +sce-error-illegal-attr+)
          (t (let ((buf (if (= size 0) 0 (if (>= size #x80000000) 0 (user-alloc size (if (= (logand attr +mpp-attr-highmem+) 0) 1 0))))))
               (if (and (/= size 0) (= buf 0))
                   +sce-error-no-memory+
                   (let ((k (ko-new +tmid-mpipe+ name attr)))
                     (if (< k 0)
                         +sce-error-no-memory+
                         (progn (setf (mpp-size k) size (mpp-free k) size (ko-v k 2) buf) (aref *ko-uid* k))))))))))
;; the waiters of each side let go with RESULT, the senders first, each side in its order
(defun mpp-release (k uid result)
  (declare (type u32 k uid result))
  (dotimes (side 2)
    (loop (let ((n (mpp-first k uid side))) (when (< n 0) (return)) (kcore-resume n result))))
  nil)
(defphle #xF0B7DA1C "sceKernelDeleteMsgPipe" (uid)
  (hle-eat 900)
  (let ((k (ko-slot uid +tmid-mpipe+)))
    (if (< k 0)
        +sce-error-unknown-mppid+
        (progn
          ;; 3100 cycles, 4000 more with waiters [PPSSPP] sceKernelDeleteMsgPipe
          (hle-eat (if (> (kcore-waiters +wt-msgpipe+ uid) 0) 7100 3100))
          (mpp-release k uid +sce-error-wait-delete+)
          (when (/= (mpp-buf k) 0) (user-free (mpp-buf k)))
          (setf (aref *ko-type* k) 0)
          0))))
(defphle #x876DBFAD "sceKernelSendMsgPipe" (uid p size mode xfer timeout) (mpp-transfer uid p size mode xfer timeout 0 0))
(defphle #x7C41F2C2 "sceKernelSendMsgPipeCB" (uid p size mode xfer timeout) (mpp-transfer uid p size mode xfer timeout 0 0))
(defphle #x884C9F90 "sceKernelTrySendMsgPipe" (uid p size mode xfer) (mpp-transfer uid p size mode xfer 0 1 0))
(defphle #x74829B76 "sceKernelReceiveMsgPipe" (uid p size mode xfer timeout) (mpp-transfer uid p size mode xfer timeout 0 1))
(defphle #xFBFA697D "sceKernelReceiveMsgPipeCB" (uid p size mode xfer timeout) (mpp-transfer uid p size mode xfer timeout 0 1))
(defphle #xDF52098F "sceKernelTryReceiveMsgPipe" (uid p size mode xfer) (mpp-transfer uid p size mode xfer 0 1 1))
(defphle #x349B864D "sceKernelCancelMsgPipe" (uid sendp recvp)
  (hle-eat 900)
  (let ((k (ko-slot uid +tmid-mpipe+)))
    (if (< k 0)
        +sce-error-unknown-mppid+
        (let ((ns 0) (nr 0))
          (dotimes (i +max-threads+)
            (when (kcore-waits-for i +wt-msgpipe+ uid)
              (if (= (aref *th-wait-val* i) 0) (setq ns (1+ ns)) (setq nr (1+ nr)))))
          ;; 1100 cycles, 4000 more with waiters [PPSSPP] sceKernelCancelMsgPipe
          (hle-eat (if (> (+ ns nr) 0) 5100 1100))
          (mpp-result sendp ns) (mpp-result recvp nr)
          (mpp-release k uid +sce-error-wait-cancel+)
          (setf (mpp-free k) (mpp-size k))
          0))))
(defphle #x33BE4024 "sceKernelReferMsgPipeStatus" (uid info)
  (let ((k (ko-slot uid +tmid-mpipe+)) (p (logand info #x1FFFFFFF)))
    (cond ((< k 0) +sce-error-unknown-mppid+)
          ((not (guest-range-p info +mpp-info-size+)) #xFFFFFFFF)
          ((= (mem-read 32 p :le) 0) 0)
          (t (let ((ns 0) (nr 0))
               (dotimes (i +max-threads+)
                 (when (kcore-waits-for i +wt-msgpipe+ uid)
                   (if (= (aref *th-wait-val* i) 0) (setq ns (1+ ns)) (setq nr (1+ nr)))))
               (put32 p +mpp-info-size+) (ko-put-name k (+ p 4)) (put32 (+ p 36) (aref *ko-attr* k))
               (put32 (+ p 40) (wrap 32 (mpp-size k))) (put32 (+ p 44) (wrap 32 (mpp-free k)))
               (put32 (+ p 48) ns) (put32 (+ p 52) nr)
               0)))))
