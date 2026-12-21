;;;; bt_mplus.lisp - Wii Slice 12 Wiimote MotionPlus extension tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Wii titles.

(in-package :sys.gc)

(defun w32 (pa v) (gc-write32 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r16 (pa) (gc-read16 pa))
(defun w8 (pa v) (gc-write8 pa v))
(defun r8 (pa) (gc-read8 pa))

(defun w16le (pa v)
  (w8 pa (logand v #xFF))
  (w8 (+ pa 1) (logand (ash v -8) #xFF)))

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

(defun bt-write-acl-hdr (buf handle dcid plen)
  (w16le buf (logior handle #x2000))
  (w16le (+ buf 2) (+ 4 plen))
  (w16le (+ buf 4) plen)
  (w16le (+ buf 6) dcid))

(defun bt-blk-out (req fd vec ep-pa len-pa buf total-len)
  (w8 ep-pa #x02)
  (w16 len-pa total-len)
  (set-vec vec 0 ep-pa 1)
  (set-vec vec 1 len-pa 2)
  (set-vec vec 2 buf total-len)
  (ipc-ioctlv req fd 1 3 0 vec))

(defun bt-blk-in-sync (req fd vec ep-pa len-pa buf max-len)
  (w8 ep-pa #x82)
  (w16 len-pa max-len)
  (set-vec vec 0 ep-pa 1)
  (set-vec vec 1 len-pa 2)
  (set-vec vec 2 buf max-len)
  (ipc-ioctlv req fd 1 2 1 vec))

(defun wm-write-reg8 (req-out req-in fd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf addr val)
  (bt-write-acl-hdr outbuf #x000B #x0041 8)
  (w8 (+ outbuf 8) #xA2)
  (w8 (+ outbuf 9) #x16)
  (w8 (+ outbuf 10) #x04)
  (w8 (+ outbuf 11) (logand (ash addr -16) #xFF))
  (w8 (+ outbuf 12) (logand (ash addr -8) #xFF))
  (w8 (+ outbuf 13) (logand addr #xFF))
  (w8 (+ outbuf 14) 1)
  (w8 (+ outbuf 15) val)
  (bt-blk-out req-out fd vec-out ep-out len-out outbuf 16)
  (bt-blk-in-sync req-in fd vec-in ep-in len-in inbuf 64))

(defun wm-read-reg (req-out req-in fd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf addr sz)
  (bt-write-acl-hdr outbuf #x000B #x0041 8)
  (w8 (+ outbuf 8) #xA2)
  (w8 (+ outbuf 9) #x17)
  (w8 (+ outbuf 10) #x04)
  (w8 (+ outbuf 11) (logand (ash addr -16) #xFF))
  (w8 (+ outbuf 12) (logand (ash addr -8) #xFF))
  (w8 (+ outbuf 13) (logand addr #xFF))
  (w8 (+ outbuf 14) (logand (ash sz -8) #xFF))
  (w8 (+ outbuf 15) (logand sz #xFF))
  (bt-blk-out req-out fd vec-out ep-out len-out outbuf 16)
  (bt-blk-in-sync req-in fd vec-in ep-in len-in inbuf 64))

(gc-reset)
(dol-boot)
(w32 #x0D000034 +hw-irq-ipc+)
(w32 #x0D000004 #x10)

(let ((req0 #x10001000) (path #x10001100)
      (req-in #x10006000) (req-out #x10006040)
      (vec-in #x10006100) (vec-out #x10006140)
      (ep-in #x100061A0) (len-in #x100061A4)
      (ep-out #x100061B0) (len-out #x100061B4)
      (inbuf #x10006200) (outbuf #x10006300))
  ;; 1. Connect Wiimote + L2CAP HID Control (0x11) and Interrupt (0x13)
  (let ((btfd (ipc-open req0 path "/dev/usb/oh1/57e/305" 0)))
    (w8 ep-in #x81) (w16 len-in 64)
    (set-vec vec-in 0 ep-in 1) (set-vec vec-in 1 len-in 2) (set-vec vec-in 2 inbuf 64)
    (w8 outbuf #x03) (w8 (+ outbuf 1) #x0C) (w8 (+ outbuf 2) 0)
    (dotimes (i 6) (set-vec vec-out i (+ outbuf 32) 2))
    (set-vec vec-out 6 outbuf 3)
    (ipc-ioctlv req-out btfd 0 6 1 vec-out)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)
    (w8 outbuf #x05) (w8 (+ outbuf 1) #x04) (w8 (+ outbuf 2) 13)
    (w8 (+ outbuf 3) #x01) (w8 (+ outbuf 4) #x00) (w8 (+ outbuf 5) #x00)
    (w8 (+ outbuf 6) #xAB) (w8 (+ outbuf 7) #x17) (w8 (+ outbuf 8) #x00)
    (set-vec vec-out 6 outbuf 16)
    (ipc-ioctlv req-out btfd 0 6 1 vec-out)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)
    (ipc-ioctlv req-in btfd 2 2 1 vec-in)

    (bt-write-acl-hdr outbuf #x000B #x0001 8)
    (w8 (+ outbuf 8) #x02) (w8 (+ outbuf 9) 1) (w16le (+ outbuf 10) 4)
    (w16le (+ outbuf 12) #x0011) (w16le (+ outbuf 14) #x0060)
    (bt-blk-out req-out btfd vec-out ep-out len-out outbuf 16)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)

    (bt-write-acl-hdr outbuf #x000B #x0001 8)
    (w8 (+ outbuf 8) #x02) (w8 (+ outbuf 9) 2) (w16le (+ outbuf 10) 4)
    (w16le (+ outbuf 12) #x0013) (w16le (+ outbuf 14) #x0061)
    (bt-blk-out req-out btfd vec-out ep-out len-out outbuf 16)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64)

    ;; 2. Attach MotionPlus extension (type 3) -> verify 0x20 Status Report has bit 1 (#x02) set
    (ios-bt-set-extension 3)
    (let* ((ns (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64))
           (rs (r8 (+ inbuf 9)))
           (fl (r8 (+ inbuf 12)))
           (bat (r8 (+ inbuf 15))))
      (format t "mp-attach: n ~D rpt ~2,'0X flags ~2,'0X bat ~2,'0X~%" ns rs fl bat))

    ;; 3. Read unactivated MotionPlus ID at 0x04A600FA
    (let* ((nr (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA600FA 6))
           (rr (r8 (+ inbuf 9)))
           (se (r8 (+ inbuf 12)))
           (b0 (r8 (+ inbuf 15))) (b1 (r8 (+ inbuf 16))) (b2 (r8 (+ inbuf 17)))
           (b3 (r8 (+ inbuf 18))) (b4 (r8 (+ inbuf 19))) (b5 (r8 (+ inbuf 20))))
      (format t "mp-id-unact: n ~D rpt ~2,'0X se ~2,'0X id ~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X~%"
              nr rr se b0 b1 b2 b3 b4 b5))

    ;; 4. Activate MotionPlus (0x04A600FE = 0x04) and read activated ID at 0x04A400FA
    (wm-write-reg8 req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA600FE #x04)
    (let* ((nr (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA400FA 6))
           (rr (r8 (+ inbuf 9)))
           (se (r8 (+ inbuf 12)))
           (b0 (r8 (+ inbuf 15))) (b1 (r8 (+ inbuf 16))) (b2 (r8 (+ inbuf 17)))
           (b3 (r8 (+ inbuf 18))) (b4 (r8 (+ inbuf 19))) (b5 (r8 (+ inbuf 20))))
      (format t "mp-id-act: active ~D n ~D rpt ~2,'0X se ~2,'0X id ~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X~%"
              *wm-mp-active* nr rr se b0 b1 b2 b3 b4 b5))

    ;; 5. Report mode 0x32 (Core + 8B Ext) + MotionPlus packed gyro bytes
    (bt-write-acl-hdr outbuf #x000B #x0041 4)
    (w8 (+ outbuf 8) #xA2) (w8 (+ outbuf 9) #x12) (w8 (+ outbuf 10) #x04) (w8 (+ outbuf 11) #x32)
    (bt-blk-out req-out btfd vec-out ep-out len-out outbuf 12)
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64) ; 0x22 ack
    (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64) ; initial 0x32 report
    (ios-bt-set-motionplus #x1234 #x2345 #x1F7F)
    (ios-bt-push-input-report #x0000)
    (let* ((np (bt-blk-in-sync req-in btfd vec-in ep-in len-in inbuf 64))
           (rp (r8 (+ inbuf 9)))
           (btns (logior (ash (r8 (+ inbuf 10)) 8) (r8 (+ inbuf 11))))
           (e0 (r8 (+ inbuf 12))) (e1 (r8 (+ inbuf 13))) (e2 (r8 (+ inbuf 14)))
           (e3 (r8 (+ inbuf 15))) (e4 (r8 (+ inbuf 16))) (e5 (r8 (+ inbuf 17))))
      (format t "mp-32: n ~D rpt ~2,'0X btns ~4,'0X ext ~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X~%"
              np rp btns e0 e1 e2 e3 e4 e5))

    ;; 6. Deactivate MotionPlus (0x04A400F0 = 0x55) and verify unactivated ID at 0x04A600FA
    (wm-write-reg8 req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA400F0 #x55)
    (let* ((nr (wm-read-reg req-out req-in btfd vec-out vec-in ep-out len-out ep-in len-in outbuf inbuf #xA600FA 6))
           (rr (r8 (+ inbuf 9)))
           (se (r8 (+ inbuf 12)))
           (b0 (r8 (+ inbuf 15))) (b1 (r8 (+ inbuf 16))) (b2 (r8 (+ inbuf 17)))
           (b3 (r8 (+ inbuf 18))) (b4 (r8 (+ inbuf 19))) (b5 (r8 (+ inbuf 20))))
      (format t "mp-deact: active ~D n ~D rpt ~2,'0X se ~2,'0X id ~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X/~2,'0X~%"
              *wm-mp-active* nr rr se b0 b1 b2 b3 b4 b5))

    ;; 7. Close and verify zero unknown/unmapped accesses
    (let ((rc (ipc-close req0 btfd)))
      (format t "bt-mplus-done: close ~D unknown ~D unmapped ~D~%"
              rc *io-unknown-count* *gc-unmapped*))))
