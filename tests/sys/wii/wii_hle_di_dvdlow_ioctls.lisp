;;;; wii_hle_di_dvdlow_ioctls.lisp - Wii HLE batch 3 Slice 1: /dev/di DVD-low IOS ioctls and bounds guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun write-cstr (pa s)
  (dotimes (i (length s))
    (w8 (+ pa i) (char-code (char s i))))
  (w8 (+ pa (length s)) 0))

(defun set-vec (vec-pa idx ptr len)
  (w32 (+ vec-pa (* idx 8)) ptr)
  (w32 (+ vec-pa (* idx 8) 4) len))

(defun ipc-ack ()
  (w32 #x0D000004 #x16)
  (w32 #x0D000030 +hw-irq-ipc+))

(defun ipc-sync (req-pa)
  (w32 #x0D000000 req-pa)
  (w32 #x0D000004 #x11)
  (let ((res (r32 (+ req-pa 4))))
    (ipc-ack)
    res))

(defun ipc-open (req-pa path-pa path mode)
  (write-cstr path-pa path)
  (w32 req-pa 1)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) 0)
  (w32 (+ req-pa 12) path-pa)
  (w32 (+ req-pa 16) mode)
  (ipc-sync req-pa))

(defun ipc-close (req-pa fd)
  (w32 req-pa 2)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (ipc-sync req-pa))

(defun ipc-ioctl (req-pa fd ioctl in-pa in-len out-pa out-len)
  (w32 req-pa 6)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-pa)
  (w32 (+ req-pa 20) in-len)
  (w32 (+ req-pa 24) out-pa)
  (w32 (+ req-pa 28) out-len)
  (ipc-sync req-pa))

(defun ipc-ioctlv (req-pa fd ioctl in-cnt out-cnt vec-pa)
  (w32 req-pa 7)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-cnt)
  (w32 (+ req-pa 20) out-cnt)
  (w32 (+ req-pa 24) vec-pa)
  (ipc-sync req-pa))

(defun make-di-batch3-disc ()
  (let ((iso (make-array #x68000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be32 iso #x0000 #x524D4345)        ; GameID "RMCE"
    (put-be32 iso #x0004 #x30310000)        ; maker "01"
    (put-be32 iso #x0018 #x5D1C9EA3)        ; Wii magic
    (setf (aref iso #x61) 1)                ; no-crypt flag
    ;; Partition table at #x40000 -> GAME partition at #x50000
    (put-be32 iso #x40000 1)
    (put-be32 iso #x40004 (ash #x40020 -2))
    (put-be32 iso #x40020 (ash #x50000 -2))
    (put-be32 iso #x40024 0)
    ;; Minimal GAME partition header at #x50000
    (put-be32 iso (+ #x50000 #x2A4) #x100)
    (put-be32 iso (+ #x50000 #x2A8) (ash #x300 -2))
    (put-be32 iso (+ #x50000 #x2B8) (ash #x1000 -2))
    (put-be32 iso (+ #x50000 #x2BC) (ash #x10000 -2))
    (put-be32 iso (+ #x50300 #x000) #xCAFEBABE)
    (put-be32 iso (+ #x51400 #x000) #x13579BDF)
    iso))

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

(let ((name "di-batch3.iso")
      (buf (stage-alloc 64)))
  (ref-host-file-put name (make-di-batch3-disc))
  (dotimes (i (length name))
    (mem-write 8 (+ buf i) (char-code (char name i))))
  (di-mount-handle (host-file-open buf (length name)) #x68000))

(let ((req #x10001000)
      (path #x10001100)
      (in #x10001200)
      (out #x10002000)
      (vec #x10001400))
  (let ((difd (ipc-open req path "/dev/di" 0)))
    ;; 1. NULL / short buffer guards on output-returning DVDLow ioctls
    (let ((g-inq-n (ipc-ioctl req difd #x12 0 0 0 32))
          (g-inq-s (ipc-ioctl req difd #x12 0 0 out 16))
          (g-id-s  (ipc-ioctl req difd #x70 0 0 out 16))
          (g-cvr-n (ipc-ioctl req difd #x7A 0 0 0 4))
          (g-bca-s (ipc-ioctl req difd #x7E 0 0 out 32))
          (g-cs-s  (ipc-ioctl req difd #x88 0 0 out 2))
          (g-sr-n  (ipc-ioctl req difd #x95 0 0 0 4))
          (g-cr-s  (ipc-ioctl req difd #x96 0 0 out 2))
          (g-b2-s  (ipc-ioctl req difd #xDA 0 0 out 32))
          (g-vec-n (ipc-ioctlv req difd #x8B 1 1 0)))
      (format t "di-guards: inq ~8,'0X/~8,'0X id ~8,'0X cvr ~8,'0X bca ~8,'0X/~8,'0X cs ~8,'0X sr ~8,'0X cr ~8,'0X vec ~8,'0X~%"
              g-inq-n g-inq-s g-id-s g-cvr-n g-bca-s g-b2-s g-cs-s g-sr-n g-cr-s g-vec-n))

    ;; 2. DVDLowInquiry, ReadDiskID, GetCoverStatus, GetCoverRegister, GetStatusRegister
    (let* ((r-inq (ipc-ioctl req difd #x12 0 0 out 32))
           (inq-d (r32 (+ out 4)))
           (r-id (ipc-ioctl req difd #x70 0 0 out 32))
           (id-0 (r32 out))
           (r-cs (ipc-ioctl req difd #x88 0 0 out 4))
           (cs-v (r32 out))
           (r-cvr (ipc-ioctl req difd #x7A 0 0 out 4))
           (r-sr (ipc-ioctl req difd #x95 0 0 out 4)))
      (format t "di-id: inq ~D/~8,'0X id ~D/~8,'0X cs ~D/~D cvr ~D sr ~D~%"
              r-inq inq-d r-id id-0 r-cs cs-v r-cvr r-sr))

    ;; 3. DVDLowUnencryptedRead (#x8D), OpenPartition (#x8B), Read (#x71), ClosePartition (#x8C)
    (w32 in #x8D000000)
    (w32 (+ in 4) 32)
    (w32 (+ in 8) 0)
    (let* ((r-raw (ipc-ioctl req difd #x8D in 12 out 32))
           (raw-0 (r32 out)))
      (w32 in #x8B000000)
      (w32 (+ in 4) (ash #x50000 -2))
      (set-vec vec 0 in 8)
      (set-vec vec 1 out #x100)
      (let* ((r-op (ipc-ioctlv req difd #x8B 1 1 vec))
             (tmd-0 (r32 out)))
        (w32 in #x71000000)
        (w32 (+ in 4) 4)
        (w32 (+ in 8) 0)
        (let* ((r-rd (ipc-ioctl req difd #x71 in 12 out 32))
               (rd-0 (r32 out))
               (r-cl-p (ipc-ioctl req difd #x8C 0 0 0 0))
               (r-rd2 (ipc-ioctl req difd #x71 in 12 out 32)))
          (format t "di-part: raw ~D/~8,'0X op ~D/~8,'0X rd ~D/~8,'0X clp ~D rd2 ~D~%"
                  r-raw raw-0 r-op tmd-0 r-rd rd-0 r-cl-p r-rd2))))

    ;; 4. RequestError short buffer preserves latched error; Reset clears; StopMotor & ReadDiskBca
    (let ((g-err-s (ipc-ioctl req difd #xE0 0 0 out 2))
          (r-err (ipc-ioctl req difd #xE0 0 0 out 4))
          (err-v (r32 out))
          (r-rst (ipc-ioctl req difd #x8A 0 0 0 0))
          (r-stp (ipc-ioctl req difd #xE3 0 0 0 0))
          (r-bca (ipc-ioctl req difd #xDA 0 0 out 64))
          (bca-55 (r8 (+ out 55)))
          (r-cl (ipc-close req difd)))
      (format t "di-tail: errs ~8,'0X err ~D/~6,'0X rst ~D stp ~D bca ~D/~D cl ~D unknown ~D unmapped ~D~%"
              g-err-s r-err err-v r-rst r-stp r-bca bca-55 r-cl *io-unknown-count* *gc-unmapped*))))
