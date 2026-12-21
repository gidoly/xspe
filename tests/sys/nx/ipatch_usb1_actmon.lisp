;;;; ipatch_usb1_actmon.lisp - tests for T210 IPATCH (6001_DC00h), USB1/USBD (7D00_0000h),
;;;; and ACTMON (6000_C800h) (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +sb+ #x6000C000)
(defconstant +actmon+ #x6000C800)
(defconstant +ipatch+ #x6001DC00)
(defconstant +usb1+ #x7D000000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun irom-put32 (off v)
  (setf (aref *soc-irom* off) (logand v #xFF)
        (aref *soc-irom* (+ off 1)) (logand (ash v -8) #xFF)
        (aref *soc-irom* (+ off 2)) (logand (ash v -16) #xFF)
        (aref *soc-irom* (+ off 3)) (logand (ash v -24) #xFF)))

(defun test-ipatch ()
  (soc-reset)
  (setq *soc-irom-loaded* 1)
  (irom-put32 #x0000 #x11223344)
  (irom-put32 #x0100 #xAABBCCDD)
  (irom-put32 #x10000 #x55667788)
  (irom-put32 #x12004 #x13579BDF)
  (check "IPATCH reset defaults are 0 and iROM reads unpatched"
         (list (r32 (+ +ipatch+ #x00))
               (r32 (+ +ipatch+ #x04))
               (r32 (+ +irom+ #x0100))
               (r32 #x00000000))
         '(0 0 #xAABBCCDD #x11223344))
  ;; Program slot 0 for low halfword of +100h (hw0 = 80h), disabled in IPATCH_SELECT
  (w32 (+ +ipatch+ #x04) (logior (ash #x80 16) #x1234))
  (check "IPATCH disabled slot does not patch iROM"
         (r32 (+ +irom+ #x0100))
         #xAABBCCDD)
  ;; Enable slot 0: patches low halfword of +100h
  (w32 (+ +ipatch+ #x00) #x00000001)
  (check "IPATCH enabled slot 0 patches low halfword of iROM word"
         (r32 (+ +irom+ #x0100))
         #xAABB1234)
  ;; Program slot 11 (+30h) for high halfword of +100h (hw1 = 81h); upper IPATCH_SELECT bits masked
  (w32 (+ +ipatch+ #x30) (logior (ash #x81 16) #x5678))
  (w32 (+ +ipatch+ #x00) #xFFFF0801)
  (check "IPATCH slot 11 patches high halfword and IPATCH_SELECT masks to bits 11:0"
         (list (r32 (+ +ipatch+ #x00)) (r32 (+ +irom+ #x0100)))
         '(#x00000801 #x56781234))
  ;; Slot 1 patches low halfword of boot vector alias at 0000_0000h (hw0 = 0)
  (w32 (+ +ipatch+ #x08) #x0000DEAD)
  (w32 (+ +ipatch+ #x00) #x00000803)
  (check "IPATCH patches boot vector alias at 0000_0000h"
         (r32 #x00000000)
         #x1122DEAD)
  ;; Upper 32 KiB of iROM (10000h..17FFFh) is patched across full +irom-size+
  (w32 (+ +ipatch+ #x0C) (logior (ash #x8000 16) #xBEEF))
  (w32 (+ +ipatch+ #x10) (logior (ash #x9003 16) #xCAFE))
  (w32 (+ +ipatch+ #x00) #x0000080F)
  (check "IPATCH patches upper 32 KiB iROM offsets (10000h and 12004h)"
         (list (r32 (+ +irom+ #x10000)) (r32 (+ +irom+ #x12004)))
         '(#x5566BEEF #xCAFE9BDF))
  ;; Disabling IPATCH_SELECT restores unpatched iROM reads
  (w32 (+ +ipatch+ #x00) 0)
  (check "IPATCH clearing IPATCH_SELECT restores unpatched iROM"
         (list (r32 (+ +irom+ #x0100)) (r32 #x00000000))
         '(#xAABBCCDD #x11223344))
  (soc-reset)
  (check "soc-reset clears IPATCH state"
         (list (r32 (+ +ipatch+ #x00))
               (r32 (+ +ipatch+ #x04))
               (r32 (+ +ipatch+ #x30)))
         '(0 0 0)))

(defun test-usb1 ()
  (soc-reset)
  (check "USB1 reset defaults: USBCMD=0, ENDPTSTAT=0, USB_SUSP_CTRL bit 7 set"
         (list (r32 (+ +usb1+ #x140))
               (r32 (+ +usb1+ #x1B8))
               (r32 (+ +usb1+ #x400)))
         '(0 0 #x00000080))
  ;; USBCMD (+140h) self-clears bit 1 (RST) while keeping other bits
  (w32 (+ +usb1+ #x140) #x00000003)
  (check "USB1 USBCMD self-clears RST (bit 1)"
         (r32 (+ +usb1+ #x140))
         #x00000001)
  ;; USBSTS (+144h) W1C
  (setf (dev-reg *usb1* #x144) #x00000055)
  (w32 (+ +usb1+ #x144) #x00000011)
  (check "USB1 USBSTS is W1C"
         (r32 (+ +usb1+ #x144))
         #x00000044)
  ;; PORTSC1 (+174h) W1C #x2A and self-clear bit 8 (PR)
  (setf (dev-reg *usb1* #x174) #x0000002A)
  (w32 (+ +usb1+ #x174) #x00001108)
  (check "USB1 PORTSC1 W1C #x2A and self-clears PR (bit 8)"
         (r32 (+ +usb1+ #x174))
         #x00001022)
  ;; ENDPTSETUPSTAT (+1ACh) and ENDPTCOMPLETE (+1BCh) W1C
  (setf (dev-reg *usb1* #x1AC) #x0000000F)
  (setf (dev-reg *usb1* #x1BC) #x00030003)
  (w32 (+ +usb1+ #x1AC) #x00000005)
  (w32 (+ +usb1+ #x1BC) #x00010002)
  (check "USB1 ENDPTSETUPSTAT and ENDPTCOMPLETE are W1C"
         (list (r32 (+ +usb1+ #x1AC)) (r32 (+ +usb1+ #x1BC)))
         '(#x0000000A #x00020001))
  ;; ENDPTPRIME (+1B0h) and ENDPTFLUSH (+1B4h) self-clear to 0; ENDPTSTAT (+1B8h) RO=0
  (w32 (+ +usb1+ #x1B0) #x00010001)
  (w32 (+ +usb1+ #x1B4) #xFFFFFFFF)
  (w32 (+ +usb1+ #x1B8) #xFFFFFFFF)
  (check "USB1 ENDPTPRIME/ENDPTFLUSH self-clear to 0 and ENDPTSTAT is RO=0"
         (list (r32 (+ +usb1+ #x1B0))
               (r32 (+ +usb1+ #x1B4))
               (r32 (+ +usb1+ #x1B8)))
         '(0 0 0))
  ;; USB_SUSP_CTRL (+400h): bit 7 = ~UTMIP_RESET (bit 11), write ignores bit 7
  (w32 (+ +usb1+ #x400) #x00000881)
  (check "USB1 USB_SUSP_CTRL bit 7 clears when UTMIP_RESET (bit 11) is 1"
         (r32 (+ +usb1+ #x400))
         #x00000801)
  (w32 (+ +usb1+ #x400) #x00000001)
  (check "USB1 USB_SUSP_CTRL bit 7 sets when UTMIP_RESET (bit 11) is 0"
         (r32 (+ +usb1+ #x400))
         #x00000081)
  ;; Other offsets R/W across 0..3FFFh
  (w32 (+ +usb1+ #x158) #x40010000)
  (w32 (+ +usb1+ #x3FFC) #xCAFEBABE)
  (check "USB1 other offsets are R/W across 0..3FFFh"
         (list (r32 (+ +usb1+ #x158)) (r32 (+ +usb1+ #x3FFC)))
         '(#x40010000 #xCAFEBABE))
  (soc-reset)
  (check "soc-reset clears USB1 state"
         (list (r32 (+ +usb1+ #x140))
               (r32 (+ +usb1+ #x158))
               (r32 (+ +usb1+ #x174))
               (r32 (+ +usb1+ #x400)))
         '(0 0 0 #x00000080)))

(defun test-actmon ()
  (soc-reset)
  ;; GLB_STATUS (+000h) RO, GLB_PERIOD_CTRL (+004h) R/W
  (w32 (+ +actmon+ #x000) #xFFFFFFFF)
  (w32 (+ +actmon+ #x004) #x00000105)
  (check "ACTMON GLB_STATUS is RO and GLB_PERIOD_CTRL is R/W"
         (list (r32 (+ +actmon+ #x000)) (r32 (+ +actmon+ #x004)))
         '(0 #x00000105))
  ;; Per-device 0 (+080h): DEV_COUNT (+1Ch) and DEV_AVG_COUNT (+20h) RO
  (w32 (+ +actmon+ #x09C) #x11111111)
  (w32 (+ +actmon+ #x0A0) #x22222222)
  (check "ACTMON DEV_COUNT and DEV_AVG_COUNT are RO"
         (list (r32 (+ +actmon+ #x09C)) (r32 (+ +actmon+ #x0A0)))
         '(0 0))
  ;; DEV_AVG_COUNT returns DEV_INIT_AVG (+0Ch) when DEV_CTRL (+00h) bit 31 ENB is set
  (w32 (+ +actmon+ #x08C) #x00012345)
  (check "ACTMON DEV_AVG_COUNT is 0 while DEV_CTRL.ENB is 0"
         (r32 (+ +actmon+ #x0A0))
         0)
  (w32 (+ +actmon+ #x080) #x80000000)
  (check "ACTMON dev 0 DEV_AVG_COUNT returns DEV_INIT_AVG when ENB is set"
         (r32 (+ +actmon+ #x0A0))
         #x00012345)
  ;; Per-device 6 (+200h, last device in +080h..+23Fh)
  (w32 (+ +actmon+ #x20C) #x000ABCDE)
  (w32 (+ +actmon+ #x200) #x80000000)
  (check "ACTMON dev 6 DEV_AVG_COUNT returns DEV_INIT_AVG when ENB is set"
         (r32 (+ +actmon+ #x220))
         #x000ABCDE)
  ;; DEV_INTR_STATUS (+24h) is W1C
  (setf (dev-reg *actmon* #x0A4) #xF000000F)
  (w32 (+ +actmon+ #x0A4) #x10000005)
  (check "ACTMON DEV_INTR_STATUS is W1C"
         (r32 (+ +actmon+ #x0A4))
         #xE000000A)
  ;; Other offsets R/W and SB (6000_C000h..6000_C7FFh) remains independent
  (w32 (+ +actmon+ #x084) #x00005A5A)
  (w32 (+ +actmon+ #x3FC) #x13579BDF)
  (w32 (+ +sb+ #x230) #x40010000)
  (check "ACTMON other offsets are R/W and SB remains independent"
         (list (r32 (+ +actmon+ #x084))
               (r32 (+ +actmon+ #x3FC))
               (r32 (+ +sb+ #x230)))
         '(#x00005A5A #x13579BDF #x40010000))
  (soc-reset)
  (check "soc-reset clears ACTMON state"
         (list (r32 (+ +actmon+ #x004))
               (r32 (+ +actmon+ #x080))
               (r32 (+ +actmon+ #x0A0))
               (r32 (+ +actmon+ #x220)))
         '(0 0 0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-ipatch)
(test-usb1)
(test-actmon)
(format t "nx_ipatch_usb1_actmon: all passed~%")
