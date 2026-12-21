;;;; wd.lisp - Wii Slice 13 IOS test: /dev/net/wd/command minimal offline HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Live Wii game behavior: UNVERIFIED.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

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

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

(let ((req #x10001000) (path #x10001100) (vec #x10001200)
      (in0 #x10002000) (out0 #x10002100))
  (let ((fd (ipc-open req path "/dev/net/wd/command" 0)))
    ;; 1. WD_GetInfo (#x100E): zeroed 0x90 bytes with MAC, "US", channels #x07FF
    (dotimes (i #x90) (w8 (+ out0 i) #xAA))
    (set-vec vec 0 out0 #x90)
    (let ((r-info (ipc-ioctlv req fd #x100E 0 1 vec)))
      (format t "info: ~D mac ~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X cc ~C~C ch ~2,'0X~2,'0X pad ~2,'0X~%"
              r-info
              (r8 out0) (r8 (+ out0 1)) (r8 (+ out0 2))
              (r8 (+ out0 3)) (r8 (+ out0 4)) (r8 (+ out0 5))
              (code-char (r8 (+ out0 6))) (code-char (r8 (+ out0 7)))
              (r8 (+ out0 8)) (r8 (+ out0 9)) (r8 (+ out0 #x8F))))
    ;; 2. WD_GetMode (#x1001) default 1, WD_SetConfig (#x1005) -> 2, WD_GetMode -> 2
    (w32 out0 #xDEADBEEF)
    (set-vec vec 0 out0 4)
    (let* ((r-m1 (ipc-ioctlv req fd #x1001 0 1 vec))
           (m1 (r32 out0)))
      (w32 in0 2)
      (set-vec vec 0 in0 4)
      (let ((r-sc (ipc-ioctlv req fd #x1005 1 0 vec)))
        (w32 out0 #xDEADBEEF)
        (set-vec vec 0 out0 4)
        (let* ((r-m2 (ipc-ioctlv req fd #x1001 0 1 vec))
               (m2 (r32 out0)))
          (format t "mode: ~D/~D set ~D -> ~D/~D~%" r-m1 m1 r-sc r-m2 m2))))
    ;; 3. WD_GetLinkLevel (#x1002) and WD_GetRadioLevel (#x100B) -> 0
    (w32 out0 #xDEADBEEF)
    (set-vec vec 0 out0 4)
    (let* ((r-ll (ipc-ioctlv req fd #x1002 0 1 vec))
           (ll (r32 out0)))
      (w32 out0 #xDEADBEEF)
      (let* ((r-rl (ipc-ioctlv req fd #x100B 0 1 vec))
             (rl (r32 out0)))
        (format t "level: ~D/~D ~D/~D~%" r-ll ll r-rl rl)))
    ;; 4. WD_Scan (#x1003) -> zeroed buffer
    (dotimes (i 16) (w8 (+ out0 i) #xBB))
    (set-vec vec 0 out0 16)
    (let ((r-scan (ipc-ioctlv req fd #x1003 0 1 vec)))
      (format t "scan: ~D ~2,'0X ~2,'0X~%" r-scan (r8 out0) (r8 (+ out0 15))))
    (ipc-close req fd)))

(format t "err: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)
