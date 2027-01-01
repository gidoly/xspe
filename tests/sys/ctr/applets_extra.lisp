;;;; applets_extra.lisp - error (406h), extrapad (408h), photo/sound applets, and err:f port test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.hle)

(defun check-eq (label got want)
  (declare (type u32 got want))
  (format t "~A: ~A (~8,'0X == ~8,'0X)~%" label (if (= got want) "ok" "FAIL") got want))

(defun send-ipc (sess hdr &rest words)
  (let ((cb (+ (tls-of *cur*) #x80)) (i 1))
    (wr32 cb hdr)
    (dolist (w words) (wr32 (+ cb (* 4 i)) w) (setq i (1+ i)))
    (ipc-request sess)
    (rd32 (+ cb 4))))

(defun cb-word (idx) (rd32 (+ (tls-of *cur*) #x80 (* 4 idx))))

(defun apt-recv (apt rx-va size)
  (wr32 (+ (tls-of *cur*) #x180) (logior (ash size 14) 2))
  (wr32 (+ (tls-of *cur*) #x184) rx-va)
  (send-ipc apt #x000D0080 #x300 size))

(setq *fmt-verbose* 0)
(mem-reset)
(mem-set-mode 0)
(mem-set-linear #x220)
(handles-reset)
(threads-reset)
(services-reset)
(setq *cur* 0)

(let* ((buf-va #x08000000)
       (rx-va #x08000800)
       (apt (obj-handle (session-new (iface-of "snx::ctr::apt_wire")))))
  (fc-alloc buf-va #x2000 0)
  (ctr-map buf-va #x2000 +ms-private+ (logior +perm-r+ +perm-w+))

  ;; APT Initialize + consume startup Wakeup
  (check-eq "apt-init" (send-ipc apt #x00020080 #x300 0) +ok+)
  (check-eq "apt-startup" (apt-recv apt rx-va 0) +ok+)

  ;; Error display applet (406h): 0x188-byte errorConf
  (guest-zero buf-va #x188)
  (wr32 buf-va 2)                               ; errorType = 2
  (wr32 (+ buf-va 4) #xD8A01234)                ; errorCode
  (check-eq "error-prep" (send-ipc apt #x00180040 #x406) +ok+)
  (check-eq "error-start" (send-ipc apt #x001E0084 #x406 #x188 0 0 (logior (ash #x188 14) 2) buf-va) +ok+)
  (check-eq "error-recv" (apt-recv apt rx-va #x188) +ok+)
  (check-eq "error-sender" (cb-word 2) #x406)
  (check-eq "error-signal" (cb-word 3) +apt-wakeup-by-exit+)
  (check-eq "error-returncode" (rd32 (+ rx-va #x18)) 1)

  ;; Extrapad applet (408h): 0x14-byte config
  (guest-zero buf-va #x14)
  (wr32 buf-va 1)
  (check-eq "extrapad-prep" (send-ipc apt #x00180040 #x408) +ok+)
  (check-eq "extrapad-start" (send-ipc apt #x001E0084 #x408 #x14 0 0 (logior (ash #x14 14) 2) buf-va) +ok+)
  (check-eq "extrapad-recv" (apt-recv apt rx-va #x14) +ok+)
  (check-eq "extrapad-sender" (cb-word 2) #x408)
  (check-eq "extrapad-signal" (cb-word 3) +apt-wakeup-by-exit+)
  (check-eq "extrapad-status" (rd32 rx-va) 0)

  ;; Photo selector (404h) and Sound selector (405h)
  (check-eq "photo-prep" (send-ipc apt #x00180040 #x404) +ok+)
  (check-eq "photo-start" (send-ipc apt #x001E0084 #x404 #x10 0 0 (logior (ash #x10 14) 2) buf-va) +ok+)
  (check-eq "photo-recv" (apt-recv apt rx-va #x10) +ok+)
  (check-eq "photo-cancelled" (rd32 rx-va) 1)

  (check-eq "sound-prep" (send-ipc apt #x00180040 #x405) +ok+)
  (check-eq "sound-start" (send-ipc apt #x001E0084 #x405 #x10 0 0 (logior (ash #x10 14) 2) buf-va) +ok+)
  (check-eq "sound-recv" (apt-recv apt rx-va #x10) +ok+)
  (check-eq "sound-cancelled" (rd32 rx-va) 1)

  ;; err:f port via svcConnectToPort + Throw (#x1) + SetUserString (#x2)
  (put-literal buf-va "err:f")
  (wr8 (+ buf-va 5) 0)
  (setf (aref (arm-r *cpu*) 1) buf-va)
  (check-eq "errf-connect" (svc-connect-to-port) +ok+)
  (let ((errf (aref (arm-r *cpu*) 1)))
    (check-eq "errf-throw" (send-ipc errf #x00010800 1 #xD8E007F7 #x00100040) +ok+)
    (check-eq "errf-count" *errf-throws* 1)
    (check-eq "errf-last-code" *errf-last-code* #xD8E007F7)
    (check-eq "errf-user-str" (send-ipc errf #x00020042 4 (logior (ash 4 14) 2) buf-va) +ok+)))
