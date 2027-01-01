;;;; nfctest.lisp - nfc:u and nfc:m IPC lifecycle unit test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tests Initialize, StartCommunication, StartTagDetection (tag-absent and
;;;; tag-present), GetTagState, GetTagInfo, LoadAmiiboData, OpenApplicationArea,
;;;; InitializeWriteAppData, ReadApplicationArea, WriteApplicationArea, Format,
;;;; StopTagDetection, StopCommunication, and Shutdown through real IPC dispatch.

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

(setq *fmt-verbose* 0)
(mem-reset)
(mem-set-mode 0)
(mem-set-linear #x220)
(handles-reset)
(threads-reset)
(services-reset)
(setq *cur* 0)

(let* ((buf-va #x08000000)
       (rx-va #x08000400)
       (o-u (session-new (iface-of "xspe::ctr::nfc")))
       (h-u (obj-handle o-u)))
  (fc-alloc buf-va #x1000 0)
  (ctr-map buf-va #x1000 +ms-private+ (logior +perm-r+ +perm-w+))

  ;; Initial state: Uninitialized (0)
  (check-eq "get-state-uninit" (send-ipc h-u #x000D0000) +ok+)
  (check-eq "state-is-0" (cb-word 2) +nfc-state-uninit+)

  ;; Initialize -> NotScanning (1)
  (check-eq "initialize" (send-ipc h-u #x00010040 1) +ok+)
  (send-ipc h-u #x000D0000)
  (check-eq "state-not-scanning" (cb-word 2) +nfc-state-not-scanning+)

  ;; StartCommunication -> status 2 (connected)
  (check-eq "start-comm" (send-ipc h-u #x00030000) +ok+)
  (send-ipc h-u #x000F0000)
  (check-eq "comm-connected" (cb-word 2) +nfc-comm-connected+)

  ;; StartTagScanning with no tag -> Scanning (2); LoadAmiiboData fails with no-tag
  (check-eq "start-scan-absent" (send-ipc h-u #x00050040 0) +ok+)
  (send-ipc h-u #x000D0000)
  (check-eq "state-scanning" (cb-word 2) +nfc-state-scanning+)
  (check-eq "load-no-tag" (send-ipc h-u #x00070000) +nfc-err-no-tag+)
  (check-eq "tag-info-no-tag" (send-ipc h-u #x00110000) +nfc-err-invalid-state+)

  ;; Insert virtual tag -> TagInRange (3), GetTagInfo returns 7-byte UID at +0x04
  (nfc-insert-tag)
  (send-ipc h-u #x000D0000)
  (check-eq "state-in-range" (cb-word 2) +nfc-state-in-range+)
  (check-eq "get-tag-info" (send-ipc h-u #x00110000) +ok+)
  (check-eq "tag-uid-len" (logand (cb-word 2) #xFFFF) 7)
  (check-eq "tag-uid-b0" (rd8 (+ (tls-of *cur*) #x80 8 4)) #x04)
  (check-eq "tag-uid-b6" (rd8 (+ (tls-of *cur*) #x80 8 10)) #x66)

  ;; LoadAmiiboData -> DataLoaded (5), GetAmiiboConfig (#x18) has appdata_size #xD8 at +0x0E and +0x0F..0x3F zeroed
  (check-eq "load-amiibo" (send-ipc h-u #x00070000) +ok+)
  (send-ipc h-u #x000D0000)
  (check-eq "state-loaded" (cb-word 2) +nfc-state-data-loaded+)
  (check-eq "get-amiibo-cfg" (send-ipc h-u #x00180000) +ok+)
  (check-eq "amiibo-cfg-appdata-size" (rd8 (+ (tls-of *cur*) #x80 8 #x0E)) #xD8)
  (let ((tail-or 0))
    (dotimes (i (- #x40 #x0F))
      (setq tail-or (logior tail-or (rd8 (+ (tls-of *cur*) #x80 8 #x0F i)))))
    (check-eq "amiibo-cfg-tail-zero" tail-or 0))

  ;; OpenApplicationArea before init -> app-area-not-init
  (check-eq "open-app-uninit" (send-ipc h-u #x00130040 #x12345678) +nfc-err-app-area-not-init+)

  ;; InitializeWriteAppData with IPC_Desc_CurProcessId (#x20) + PID before static buffer
  (wr32 buf-va #xCAFEBABE)
  (wr32 (+ buf-va 4) #x11223344)
  (check-eq "init-write-app"
            (send-ipc h-u #x00140084 #x12345678 16 #x20 0 (logior (ash 16 14) 2) buf-va) +ok+)
  (wr32 (+ (tls-of *cur*) #x180) (logior (ash 16 14) 2))
  (wr32 (+ (tls-of *cur*) #x184) rx-va)
  (check-eq "read-after-init" (send-ipc h-u #x00150040 16) +ok+)
  (check-eq "init-word-0" (rd32 rx-va) #xCAFEBABE)
  (check-eq "init-word-1" (rd32 (+ rx-va 4)) #x11223344)

  ;; OpenApplicationArea with wrong ID -> mismatch; right ID -> ok
  (check-eq "open-app-mismatch" (send-ipc h-u #x00130040 #x99999999) +nfc-err-app-area-mismatch+)
  (check-eq "open-app-ok" (send-ipc h-u #x00130040 #x12345678) +ok+)

  ;; WriteApplicationArea + ReadApplicationArea round-trip
  (wr32 buf-va #xDEADBEEF)
  (wr32 (+ buf-va 4) #x55667788)
  (check-eq "write-app" (send-ipc h-u #x00160042 16 (logior (ash 16 14) 2) buf-va) +ok+)
  (wr32 (+ (tls-of *cur*) #x180) (logior (ash 16 14) 2))
  (wr32 (+ (tls-of *cur*) #x184) rx-va)
  (check-eq "read-app" (send-ipc h-u #x00150040 16) +ok+)
  (check-eq "read-word-0" (rd32 rx-va) #xDEADBEEF)
  (check-eq "read-word-1" (rd32 (+ rx-va 4)) #x55667788)

  ;; nfc:m Format clears app area
  (check-eq "format" (send-ipc h-u #x04040000) +ok+)
  (check-eq "open-after-format" (send-ipc h-u #x00130040 #x12345678) +nfc-err-app-area-not-init+)

  ;; StopTagScanning, StopCommunication, Shutdown
  (check-eq "stop-scan" (send-ipc h-u #x00060000) +ok+)
  (check-eq "stop-comm" (send-ipc h-u #x00040000) +ok+)
  (check-eq "shutdown" (send-ipc h-u #x00020040 1) +ok+)
  (send-ipc h-u #x000D0000)
  (check-eq "state-after-shutdown" (cb-word 2) +nfc-state-uninit+))
