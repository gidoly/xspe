;;;; di_ext.lisp - Wii Slice 17 tests: extended /dev/di IOS IOCTL coverage.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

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

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

(let ((req #x10001000)
      (path #x10001100)
      (in #x10001200)
      (out #x10002000))
  (let ((difd (ipc-open req path "/dev/di" 0)))
    ;; 1. DVDLowInquiry (#x12)
    (let ((rc-inq (ipc-ioctl req difd #x12 in 32 out 32)))
      (format t "di-inq: rc ~D ~8,'0X ~8,'0X ~8,'0X~%"
              rc-inq (r32 out) (r32 (+ out 4)) (r32 (+ out 8))))
    ;; 2. DVDLowGetCoverRegister (#x7A)
    (w32 out #xDEADBEEF)
    (let ((rc-cvr (ipc-ioctl req difd #x7A 0 0 out 4)))
      (format t "di-cvr: rc ~D ~8,'0X~%" rc-cvr (r32 out)))
    ;; 3. DVDLowReadBCA (#x7E) - prefill output with 0xFF to verify full zeroing
    (dotimes (i 16) (w32 (+ out (* 4 i)) #xFFFFFFFF))
    (let ((rc-bca (ipc-ioctl req difd #x7E 0 0 out 64)))
      (format t "di-bca: rc ~D ~8,'0X ~8,'0X ~D ~8,'0X~%"
              rc-bca (r32 out) (r32 (+ out 52)) (r8 (+ out 55)) (r32 (+ out 60))))
    ;; 4. DVDLowEnableDVDVideo (#x8E), GetStatusRegister (#x95), GetControlRegister (#x96), SetMaximumRotation (#xA4), AudioBufferConfig (#xE4)
    (w32 out #xDEADBEEF)
    (w32 (+ out 4) #xDEADBEEF)
    (let ((rc-vid (ipc-ioctl req difd #x8E 0 0 0 0))
          (rc-sr (ipc-ioctl req difd #x95 0 0 out 4))
          (sr (r32 out))
          (rc-cr (ipc-ioctl req difd #x96 0 0 (+ out 4) 4))
          (cr (r32 (+ out 4)))
          (rc-rot (ipc-ioctl req difd #xA4 0 0 0 0))
          (rc-aud (ipc-ioctl req difd #xE4 0 0 0 0)))
      (format t "di-misc: vid ~D sr ~D/~8,'0X cr ~D/~8,'0X rot ~D aud ~D~%"
              rc-vid rc-sr sr rc-cr cr rc-rot rc-aud))
    ;; 5. Close /dev/di
    (let ((rc-cl (ipc-close req difd)))
      (format t "di-ext-done: cl ~D unknown ~D unmapped ~D~%"
              rc-cl *io-unknown-count* *gc-unmapped*))))
