;;;; wii_hle_ios_batch163.lisp - Wii HLE IOS Batch 163:
;;;;   - WBFS (src/sys/gc/di.lisp): multi-disc slot counting (*wbfs-active-slot*,
;;;;     *wbfs-disc-count*), WLBA table clamp to n-per-disc, and reset behavior.
;;;;   - /dev/di (src/sys/wii/hollywood.lisp): DVDLowOpenPartitionWithTmdAndTicket (#x93)
;;;;     and DVDLowOpenPartitionWithTmdAndTicketView (#x94) success, out-of-range
;;;;     failure, and invalid-pointer rejection.
;;;;   - /dev/es (src/sys/wii/ios_es.lisp): ES_LAUNCHTITLE (#x08) IOS version reload
;;;;     tracking (*es-ios-version*, *es-launch-count*) and propagation to ES_GETTMDVIEWS
;;;;     (#x1A) and ios-es-reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))

(defun put-be16 (vec off v)
  (setf (aref vec off) (ldb (byte 8 8) v)
        (aref vec (+ off 1)) (ldb (byte 8 0) v)))

(defun put-be32 (vec off v)
  (setf (aref vec off) (ldb (byte 8 24) v)
        (aref vec (+ off 1)) (ldb (byte 8 16) v)
        (aref vec (+ off 2)) (ldb (byte 8 8) v)
        (aref vec (+ off 3)) (ldb (byte 8 0) v)))

(defun write-cstr (pa s)
  (dotimes (i (length s))
    (w8 (+ pa i) (char-code (char s i))))
  (w8 (+ pa (length s)) 0))

(defun ipc-ack ()
  (w32 #x0D000004 #x16)
  (w32 #x0D000030 +hw-irq-ipc+))

(defun ipc-send (req-pa)
  (w32 #x0D000000 req-pa)
  (w32 #x0D000004 #x11))

(defun ipc-sync (req-pa)
  (ipc-send req-pa)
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

(defun ipc-ioctlv (req-pa fd ioctl in-cnt out-cnt vec-pa)
  (w32 req-pa 7)
  (w32 (+ req-pa 4) #xFFFFFFFF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-cnt)
  (w32 (+ req-pa 20) out-cnt)
  (w32 (+ req-pa 24) vec-pa)
  (ipc-sync req-pa))

(defun set-vec (vec-pa idx ptr len)
  (w32 (+ vec-pa (* idx 8)) ptr)
  (w32 (+ vec-pa (* idx 8) 4) len))

(defun make-batch163-wbfs ()
  "build a valid 320 KiB (#x50000) synthetic WBFS container with two active slots"
  (let ((wbfs (make-array #x50000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be32 wbfs #x0000 +wbfs-magic+)
    (put-be32 wbfs #x0004 (ash #x50000 -9))
    (setf (aref wbfs #x0008) 9
          (aref wbfs #x0009) 16
          (aref wbfs #x000C) 1
          (aref wbfs #x000E) 1)
    (put-be32 wbfs #x0200 #x524D4745)
    (put-be32 wbfs #x0218 +wii-magic+)
    (put-be16 wbfs (+ #x300 (* 0 2)) 2)
    (put-be16 wbfs (+ #x300 (* 4 2)) 1)
    (put-be16 wbfs (+ #x300 (* 5 2)) 4)
    (put-be16 wbfs (+ #x300 (* 6 2)) 3)
    (put-be32 wbfs #x20000 #x524D4745)
    (put-be32 wbfs #x20018 +wii-magic+)
    (put-be32 wbfs #x10000 1)
    (put-be32 wbfs #x10004 (ash #x40020 -2))
    (put-be32 wbfs #x10020 (ash #x50000 -2))
    (put-be32 wbfs #x10024 0)
    ;; DATA partition header at logical 50000h (physical 40000h)
    (put-be32 wbfs #x401DC #x00010000)
    (put-be32 wbfs #x401E0 #x524D4745)
    (put-be32 wbfs #x402A4 #x200)
    (put-be32 wbfs #x402A8 (ash #x2C0 -2))
    (put-be32 wbfs #x402B8 (ash #x8000 -2))
    (put-be32 wbfs #x402BC (ash #x10000 -2))
    wbfs))

(gc-reset)
(dol-boot)

(let ((req #x00100000)
      (path #x00100100)
      (vec #x00100200)
      (cmd-buf #x00100300)
      (tik-buf #x00100400)
      (tmd-buf #x00100700)
      (err-buf #x00100A00)
      (tid-buf #x00100B00)
      (view-buf #x00100C00)
      (name "b163_multi"))
  ;; 1. WBFS multi-disc slot counting, WLBA clamp, and mount for /dev/di
  (ref-host-file-put name (make-batch163-wbfs))
  (let ((nbuf (stage-alloc 128)))
    (dotimes (i (length name))
      (mem-write 8 (+ nbuf i) (char-code (char name i))))
    (let* ((h (host-file-open nbuf (length name)))
           (hu (wrap 32 h))
           (sz (host-file-size hu))
           (flags (wbfs-check-integrity hu (the u64 sz))))
      (format t "wbfs: flags ~4,'0X slot ~D discs ~D nblk ~D oob ~D~%"
              flags *wbfs-active-slot* *wbfs-disc-count* *wbfs-n-blocks* *wbfs-oob-blocks*)
      (di-mount-handle hu (the u64 sz))))

  ;; 2. /dev/di DVDLowOpenPartitionWithTmdAndTicket (#x93) & WithTmdAndTicketView (#x94)
  (let ((difd (ipc-open req path "/dev/di" 0)))
    (w32 cmd-buf #x93000000)
    (w32 (+ cmd-buf 4) (ash #x50000 -2))
    (w32 err-buf #xDEADBEEF)
    (set-vec vec 0 cmd-buf #x20)
    (set-vec vec 1 tik-buf #x2A4)
    (set-vec vec 2 tmd-buf #x200)
    (set-vec vec 3 0 0)
    (set-vec vec 4 err-buf #x20)
    (let ((r93 (ipc-ioctlv req difd #x93 4 1 vec))
          (e93 (r32 err-buf))
          (open93 *wii-part-open*))
      ;; #x94 with ticket view
      (w32 cmd-buf #x94000000)
      (w32 (+ cmd-buf 4) (ash #x50000 -2))
      (w32 err-buf #xDEADBEEF)
      (set-vec vec 0 cmd-buf #x20)
      (set-vec vec 1 tik-buf #xD8)
      (set-vec vec 2 tmd-buf #x200)
      (set-vec vec 3 err-buf #x20)
      (let ((r94 (ipc-ioctlv req difd #x94 3 1 vec))
            (e94 (r32 err-buf))
            (open94 *wii-part-open*))
        ;; #x93 out-of-range partition offset
        (w32 (+ cmd-buf 4) (ash #xF0000 -2))
        (w32 err-buf 0)
        (set-vec vec 0 cmd-buf #x20)
        (set-vec vec 1 err-buf #x20)
        (let ((roob (ipc-ioctlv req difd #x93 1 1 vec))
              (eoob (r32 err-buf)))
          ;; #x93 invalid output pointer outside RAM
          (set-vec vec 0 cmd-buf #x20)
          (set-vec vec 1 #x7F000000 #x20)
          (let ((rbad (ipc-ioctlv req difd #x93 1 1 vec))
                (cdi (ipc-close req difd)))
            (format t "di-open: r93 ~D/~D/o~D r94 ~D/~D/o~D oob ~D/~8,'0X bad ~8,'0X c ~D~%"
                    r93 e93 open93 r94 e94 open94 roob eoob rbad cdi))))))

  ;; Verify wii-disc-reset clears WBFS slot metadata
  (di-unmount)
  (wii-disc-reset)
  (format t "wbfs-rst: slot ~D discs ~D~%" *wbfs-active-slot* *wbfs-disc-count*)

  ;; 3. /dev/es ES_LAUNCHTITLE (#x08) IOS version reload tracking
  (ios-es-reset)
  (let ((esfd (ipc-open req path "/dev/es" 0))
        (iv0 *es-ios-version*)
        (lc0 *es-launch-count*))
    ;; Launch IOS36 (00000001-00000024)
    (w32 tid-buf #x00000001)
    (w32 (+ tid-buf 4) #x00000024)
    (set-vec vec 0 tid-buf 8)
    (let ((rl1 (ipc-ioctlv req esfd #x08 1 0 vec))
          (iv1 *es-ios-version*)
          (lc1 *es-launch-count*))
      ;; Check ES_GETTMDVIEWS (#x1A) reports IOS36 at +08
      (set-vec vec 0 tid-buf 8)
      (set-vec vec 1 view-buf +es-tmd-view-size+)
      (let ((rv1 (ipc-ioctlv req esfd #x1A 1 1 vec))
            (vi1 (r32 (+ view-buf #x08))))
        ;; Launch game title (00010000-524D4745) with no installed TMD -> keeps IOS36
        (w32 tid-buf #x00010000)
        (w32 (+ tid-buf 4) #x524D4745)
        (set-vec vec 0 tid-buf 8)
        (let ((rl2 (ipc-ioctlv req esfd #x08 1 0 vec))
              (iv2 *es-ios-version*)
              (lc2 *es-launch-count*)
              (ces (ipc-close req esfd)))
          (ios-es-reset)
          (format t "es-ios: init ~2,'0X/~D l1 ~D/~2,'0X/~D v1 ~D/~2,'0X l2 ~D/~2,'0X/~D rst ~2,'0X/~D c ~D~%"
                  iv0 lc0 rl1 iv1 lc1 rv1 vi1 rl2 iv2 lc2 *es-ios-version* *es-launch-count* ces)))))

  (format t "batch163-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*))
