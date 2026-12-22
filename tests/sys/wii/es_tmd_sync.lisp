;;;; es_tmd_sync.lisp - /dev/es title-dir and stored TMD sync with active Wii disc Title ID.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(defun write-cstr (pa s)
  (dotimes (i (length s))
    (w8 (+ pa i) (char-code (char s i))))
  (w8 (+ pa (length s)) 0))

(defun read-cstr (pa max-len)
  (let ((chars nil))
    (dotimes (i max-len)
      (let ((b (r8 (+ pa i))))
        (when (= b 0) (return))
        (push (code-char b) chars)))
    (coerce (nreverse chars) 'string)))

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

(let ((req #x10001000)
      (path #x10001100)
      (vec #x10001200)
      (out #x10002000))
  (let ((esfd (ipc-open req path "/dev/es" 0)))
    ;; Simulate an active Wii disc partition Title ID
    (setq *wii-title-id-hi* #x00010000
          *wii-title-id-lo* #x54455354)
    ;; 1. ES_GETTITLEDIR (#x1D) with in-cnt = 0 returns "/title/00010000/54455354/data"
    (set-vec vec 0 out 64)
    (let* ((rc-dir (ipc-ioctlv req esfd #x1D 0 1 vec))
           (dir (read-cstr out 64)))
      ;; 2. ES_GETSTOREDTMDSIZE (#x34)
      (set-vec vec 0 (+ out #x80) 4)
      (let* ((rc-sz (ipc-ioctlv req esfd #x34 0 1 vec))
             (tmd-sz (r32 (+ out #x80))))
        ;; 3. ES_GETSTOREDTMD (#x35) returns TMD with synced Title ID at #x18C/#x190
        (set-vec vec 0 (+ out #x100) 520)
        (let* ((rc-tmd (ipc-ioctlv req esfd #x35 0 1 vec))
               (tmd-hi (r32 (+ out #x100 #x18C)))
               (tmd-lo (r32 (+ out #x100 #x190))))
          (format t "es-tmd-sync: dir ~D ~A sz ~D/~D tmd ~D/~8,'0X/~8,'0X~%"
                  rc-dir dir rc-sz tmd-sz rc-tmd tmd-hi tmd-lo))))
    (let ((rc-cl (ipc-close req esfd)))
      (format t "es-tmd-sync-done: cl ~D unknown ~D unmapped ~D~%"
              rc-cl *io-unknown-count* *gc-unmapped*))))
