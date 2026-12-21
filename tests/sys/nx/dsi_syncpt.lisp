;;;; dsi_syncpt.lisp - tests for T210 DSI (5430_0000h) packet TX/RX, DCS panel state,
;;;; HOST_CONTROL IMM_BTA/PERIPH_RESET, DC_CMD_GENERAL_INCR_SYNCPT (5420_0000h) -> HOST1X
;;;; (5000_0000h) threshold status/mask/ack behavior, and soc-reset (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dsi+ #x54300000)
(defconstant +dsi-rd+ (* 4 #x09))
(defconstant +dsi-wr+ (* 4 #x0A))
(defconstant +dsi-host+ (* 4 #x0F))
(defconstant +dsi-trig+ (* 4 #x13))
(defconstant +dsi-stat+ (* 4 #x15))

(defconstant +dc+ #x54200000)
(defconstant +host1x+ #x50000000)
(defconstant +h1x-intstatus+ (+ +host1x+ #x2100))
(defconstant +h1x-cpu0-stat0+ (+ +host1x+ #x2F80))
(defconstant +h1x-int-dis0+ (+ +host1x+ #x3000))
(defconstant +h1x-int-en0+ (+ +host1x+ #x3020))
(defconstant +h1x-int-stat0+ (+ +host1x+ #x3040))
(defconstant +h1x-int-mask0+ (+ +host1x+ #x3058))
(defconstant +h1x-syncpt0+ (+ +host1x+ #x3080))
(defconstant +h1x-thresh0+ (+ +host1x+ #x3380))
(defconstant +h1x-syncpt-intmask+ (+ +host1x+ #x38DC))

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun dsi-tx (w) (w32 (+ +dsi+ +dsi-wr+) w))
(defun dsi-send-and-bta ()
  (w32 (+ +dsi+ +dsi-trig+) 2)
  (w32 (+ +dsi+ +dsi-host+) 8))

(defun dsi-dcs-read1 (cmd)
  (dsi-tx (logior #x37 (ash 1 8)))
  (dsi-tx (logior #x06 (ash cmd 8)))
  (dsi-send-and-bta)
  (let ((ack (r32 (+ +dsi+ +dsi-rd+)))
        (hdr (r32 (+ +dsi+ +dsi-rd+)))
        (dat (r32 (+ +dsi+ +dsi-rd+))))
    (list ack hdr (logand dat #xFF))))

(defun test-dsi ()
  (check "DSI reset defaults: HOST_CONTROL, TRIGGER, STATUS, empty RD_DATA"
         (list (r32 (+ +dsi+ +dsi-host+))
               (r32 (+ +dsi+ +dsi-trig+))
               (r32 (+ +dsi+ +dsi-stat+))
               (r32 (+ +dsi+ +dsi-rd+)))
         '(0 0 0 0))
  ;; Multi-byte DCS GET_DISPLAY_ID (04h) with MAX_RET = 3
  (dsi-tx (logior #x37 (ash 3 8)))
  (dsi-tx (logior #x06 (ash #x04 8)))
  (dsi-send-and-bta)
  (check "DSI TRIGGER and IMM_BTA self-clear and STATUS reports 3 RX words"
         (list (r32 (+ +dsi+ +dsi-trig+))
               (r32 (+ +dsi+ +dsi-host+))
               (r32 (+ +dsi+ +dsi-stat+)))
         '(0 0 3))
  (check "DSI GET_DISPLAY_ID reply words match panel 10h 00h 09h and drain RX FIFO"
         (list (r32 (+ +dsi+ +dsi-rd+))
               (r32 (+ +dsi+ +dsi-rd+))
               (r32 (+ +dsi+ +dsi-rd+))
               (r32 (+ +dsi+ +dsi-stat+)))
         '(#x87 #x31C #x00090010 0))
  ;; Short DCS writes (05h/15h) and long DCS write (39h)
  (dsi-tx (logior #x05 (ash #x11 8)))                 ; SLEEP_OUT
  (dsi-tx (logior #x05 (ash #x29 8)))                 ; DISPLAY_ON
  (dsi-tx (logior #x05 (ash #x21 8)))                 ; INVERT_ON
  (dsi-tx (logior #x05 (ash #x35 8)))                 ; TEAR_ON
  (dsi-tx (logior #x15 (ash #x36 8) (ash #xC0 16)))   ; ADDR_MODE = C0h
  (dsi-tx (logior #x15 (ash #x3A 8) (ash #x55 16)))   ; PIXFMT = 55h
  (dsi-tx (logior #x15 (ash #x51 8) (ash #xAB 16)))   ; BRIGHTNESS = ABh
  (dsi-tx (logior #x39 (ash 2 8)))                    ; long write, len=2
  (dsi-tx #x00002C53)                                 ; CTRLD (53h) = 2Ch
  (w32 (+ +dsi+ +dsi-trig+) 2)
  (check "DSI DCS power, mode, format, address, brightness, and long-write CTRLD readback"
         (list (dsi-dcs-read1 #x0A)
               (dsi-dcs-read1 #x0B)
               (dsi-dcs-read1 #x0C)
               (dsi-dcs-read1 #x0D)
               (dsi-dcs-read1 #x52)
               (dsi-dcs-read1 #x54))
         '((#x87 #x11C #x9C)
           (#x87 #x11C #xC0)
           (#x87 #x11C #x55)
           (#x87 #x11C #x21)
           (#x87 #x11C #xAB)
           (#x87 #x11C #x2C)))
  ;; PERIPH_RESET (bit 7) self-clears, preserves other HOST_CONTROL bits, resets panel DCS state
  (w32 (+ +dsi+ +dsi-host+) #x85)
  (check "DSI PERIPH_RESET self-clears, keeps other HOST_CONTROL bits, resets panel state"
         (list (r32 (+ +dsi+ +dsi-host+))
               (third (dsi-dcs-read1 #x0A))
               (third (dsi-dcs-read1 #x0C)))
         '(#x05 #x80 #x77)))

(defun test-dc-host1x-thresh ()
  (let ((n 7)
        (bit (ash 1 7)))
    ;; Configure threshold = 2 and enable CPU0 threshold IRQ for syncpt 7
    (w32 (+ +h1x-thresh0+ (* 4 n)) 2)
    (w32 +h1x-int-en0+ bit)
    (check "HOST1X threshold armed below target does not assert status or IRQ"
           (list (r32 +h1x-cpu0-stat0+) (r32 +h1x-intstatus+) (dev-irq *host1x*))
           '(0 0 0))
    ;; First immediate DC_CMD_GENERAL_INCR_SYNCPT (cond=0, syncpt=7)
    (w32 +dc+ n)
    (check "first DC immediate incr advances syncpt 7 to 1 without tripping threshold 2"
           (list (r32 (+ +h1x-syncpt0+ (* 4 n))) (r32 +h1x-cpu0-stat0+) (r32 +h1x-intstatus+))
           '(1 0 0))
    ;; Second immediate DC_CMD_GENERAL_INCR_SYNCPT reaches threshold 2
    (w32 +dc+ n)
    (check "second DC immediate incr hits threshold 2 and sets status, alias, and INTSTATUS"
           (list (r32 (+ +h1x-syncpt0+ (* 4 n)))
                 (r32 +h1x-cpu0-stat0+)
                 (r32 +h1x-int-stat0+)
                 (r32 +h1x-intstatus+)
                 (dev-irq *host1x*))
           (list 2 bit bit #x40000000 1))
    ;; Mask CPU0 via SYNCPT_INTMASK bit 0: suppresses INTSTATUS/IRQ while status stays latched
    (w32 +h1x-syncpt-intmask+ 0)
    (check "HOST1X SYNCPT_INTMASK=0 suppresses IRQ while latched status remains"
           (list (r32 +h1x-intstatus+) (dev-irq *host1x*) (r32 +h1x-cpu0-stat0+))
           (list 0 0 bit))
    ;; Unmask CPU0, then W1C acknowledge status, then disable threshold enable bit
    (w32 +h1x-syncpt-intmask+ 1)
    (check "HOST1X SYNCPT_INTMASK=1 reasserts INTSTATUS"
           (r32 +h1x-intstatus+)
           #x40000000)
    (w32 +h1x-cpu0-stat0+ bit)
    (w32 +h1x-int-dis0+ bit)
    (check "HOST1X W1C ack and INT_DISABLE clear status, IRQ, and enable mask"
           (list (r32 +h1x-cpu0-stat0+) (r32 +h1x-intstatus+) (r32 +h1x-int-mask0+))
           '(0 0 0))))

(defun test-reset ()
  ;; Dirty DSI and HOST1X state before soc-reset
  (dsi-tx (logior #x05 (ash #x11 8)))
  (dsi-tx (logior #x05 (ash #x29 8)))
  (w32 (+ +dsi+ +dsi-trig+) 2)
  (w32 (+ +dsi+ +dsi-host+) #x05)
  (w32 +h1x-syncpt-intmask+ 0)
  (w32 (+ +h1x-thresh0+ (* 4 7)) 5)
  (soc-reset)
  (check "soc-reset restores DSI and HOST1X state"
         (list (r32 (+ +dsi+ +dsi-host+))
               (r32 (+ +dsi+ +dsi-stat+))
               (third (dsi-dcs-read1 #x0A))
               (third (dsi-dcs-read1 #x0C))
               (r32 (+ +h1x-syncpt0+ (* 4 7)))
               (r32 (+ +h1x-thresh0+ (* 4 7)))
               (r32 +h1x-syncpt-intmask+)
               (r32 +h1x-cpu0-stat0+)
               (r32 +h1x-intstatus+))
         '(0 0 #x80 #x77 0 0 1 0 0)))

(soc-reset)
(test-dsi)
(test-dc-host1x-thresh)
(test-reset)
(check "zero unmapped accesses" *soc-unmapped* 0)
