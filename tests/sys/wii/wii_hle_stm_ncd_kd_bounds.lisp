;;;; wii_hle_stm_ncd_kd_bounds.lisp - Wii HLE IOS batch 4 Slice 1: STM, NCD, and KD bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w8 (pa v) (gc-write8 pa v))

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

(defun ipc-ioctl-async (req-pa fd ioctl in-pa in-len out-pa out-len)
  (w32 req-pa 6)
  (w32 (+ req-pa 4) #xDEADBEEF)
  (w32 (+ req-pa 8) fd)
  (w32 (+ req-pa 12) ioctl)
  (w32 (+ req-pa 16) in-pa)
  (w32 (+ req-pa 20) in-len)
  (w32 (+ req-pa 24) out-pa)
  (w32 (+ req-pa 28) out-len)
  (ipc-send req-pa))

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
      (eh-req #x10001040)
      (path #x10001100)
      (inbuf #x10001200)
      (outbuf #x10001300)
      (vec #x10001400))
  ;; 1. /dev/stm/immediate NULL/short buffer bounds
  (let ((stmfd (ipc-open req path "/dev/stm/immediate" 0)))
    (let ((r-lm-null (ipc-ioctl req stmfd #x2005 0 4 outbuf 4))
          (r-lm-short (ipc-ioctl req stmfd #x2005 inbuf 2 outbuf 4))
          (r-idle-null (ipc-ioctl req stmfd #x3001 0 0 0 4))
          (r-idle-short (ipc-ioctl req stmfd #x3001 0 0 outbuf 2))
          (r-vd-short (ipc-ioctl req stmfd #x5001 inbuf 2 outbuf 4))
          (r-vdg-null (ipc-ioctl req stmfd #x5002 0 0 0 0))
          (r-lf-null (ipc-ioctl req stmfd #x6001 0 4 outbuf 4))
          (r-ver-short (ipc-ioctl req stmfd #x7001 0 0 outbuf 2))
          (r-pwr-badout (ipc-ioctl req stmfd #x2001 0 0 outbuf 2))
          (cl (ipc-close req stmfd)))
      (format t "stm-b: ~8,'0X/~8,'0X ~8,'0X/~8,'0X ~8,'0X/~8,'0X ~8,'0X/~8,'0X ~8,'0X cl ~D~%"
              r-lm-null r-lm-short r-idle-null r-idle-short
              r-vd-short r-vdg-null r-lf-null r-ver-short r-pwr-badout cl)))

  ;; 2. /dev/stm/eventhook short buffer, double-register, and close cancel
  (let ((ehfd (ipc-open req path "/dev/stm/eventhook" 0)))
    (let ((r-bad (ipc-ioctl req ehfd #x1000 0 0 outbuf 2)))
      (ipc-ioctl-async eh-req ehfd #x1000 0 0 outbuf 4)
      (let ((p1 *stm-eh-pending*))
        (ipc-ack)
        (let ((r-dup (ipc-ioctl req ehfd #x1000 0 0 outbuf 4))
              (cl (ipc-close req ehfd))
              (p2 *stm-eh-pending*))
          (format t "eh-b: bad ~8,'0X p1 ~D dup ~8,'0X cl ~D p2 ~D~%"
                  r-bad p1 r-dup cl p2)))))

  ;; 3. /dev/net/ncd/manage NULL vec, oversized counts, and short/missing buffers
  (let ((ncdfd (ipc-open req path "/dev/net/ncd/manage" 0)))
    (let ((r-nullvec (ipc-ioctlv req ncdfd #x01 0 1 0))
          (r-bigcnt (ipc-ioctlv req ncdfd #x01 0 33 vec))
          (r-rd0 (ipc-ioctlv req ncdfd #x03 0 0 vec))
          (r-wr0 (ipc-ioctlv req ncdfd #x04 0 0 vec))
          (r-mac0 (ipc-ioctlv req ncdfd #x06 0 0 vec)))
      (set-vec vec 0 outbuf 2)
      (let ((r-lk-short (ipc-ioctlv req ncdfd #x01 0 1 vec))
            (r-mac-short (ipc-ioctlv req ncdfd #x06 0 1 vec))
            (r-c07-empty (ipc-ioctlv req ncdfd #x07 0 0 vec)))
        (set-vec vec 0 outbuf 4)
        (set-vec vec 1 (+ outbuf 16) 4)
        (let ((r-mac2-short (ipc-ioctlv req ncdfd #x06 0 2 vec))
              (cl (ipc-close req ncdfd)))
          (format t "ncd-b: ~8,'0X/~8,'0X ~8,'0X/~8,'0X/~8,'0X ~8,'0X/~8,'0X/~8,'0X ~8,'0X cl ~D~%"
                  r-nullvec r-bigcnt r-rd0 r-wr0 r-mac0
                  r-lk-short r-mac-short r-c07-empty r-mac2-short cl)))))

  ;; 4. /dev/net/kd/request and /dev/net/kd/time bounds
  (let ((kdfd (ipc-open req path "/dev/net/kd/request" 0))
        (ktfd (ipc-open req path "/dev/net/kd/time" 0)))
    (let ((r-kr-null (ipc-ioctl req kdfd #x01 0 0 0 4))
          (r-kr-short (ipc-ioctl req kdfd #x01 0 0 outbuf 2))
          (r-kr-ok (ipc-ioctl req kdfd #x01 0 0 outbuf 4))
          (r-kt14 (ipc-ioctl req ktfd #x14 0 0 outbuf 8))
          (r-kt15 (ipc-ioctl req ktfd #x15 0 0 0 12))
          (r-kt17 (ipc-ioctl req ktfd #x17 inbuf 2 outbuf 4))
          (r-kt18 (ipc-ioctl req ktfd #x18 inbuf 4 outbuf 4))
          (r-kt19 (ipc-ioctl req ktfd #x19 0 0 outbuf 4))
          (cl1 (ipc-close req kdfd))
          (cl2 (ipc-close req ktfd)))
      (format t "kd-b: ~8,'0X/~8,'0X/~D ~8,'0X/~8,'0X/~8,'0X/~8,'0X/~8,'0X cl ~D/~D~%"
              r-kr-null r-kr-short r-kr-ok r-kt14 r-kt15 r-kt17 r-kt18 r-kt19 cl1 cl2)))

  ;; 5. Error counters
  (format t "stm-ncd-kd-done: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*))
