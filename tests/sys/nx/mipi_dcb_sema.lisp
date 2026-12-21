;;;; mipi_dcb_sema.lisp - tests for T210 MIPI_CAL (700E_3000h), DC_B (5424_0000h),
;;;; RES_SEMA (6000_1000h), and ARB_SEMA (6000_2000h) (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dc+ #x54200000)
(defconstant +dcb+ #x54240000)
(defconstant +syncpt0+ #x50003080)
(defconstant +res-sema+ #x60001000)
(defconstant +arb-sema+ #x60002000)
(defconstant +mipi-cal+ #x700E3000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))
(defun syncpt (n) (r32 (+ +syncpt0+ (* 4 n))))

(defun test-mipi-cal ()
  (soc-reset)
  (check "MIPI_CAL reset defaults are 0"
         (list (r32 (+ +mipi-cal+ #x00)) (r32 (+ +mipi-cal+ #x08)))
         '(0 0))
  ;; Writing CTRL without bit 0 stores bits and leaves CAL_DONE = 0
  (w32 (+ +mipi-cal+ #x00) #x00000100)
  (check "MIPI_CAL_CTRL without STARTCAL preserves bits and leaves STATUS 0"
         (list (r32 (+ +mipi-cal+ #x00)) (r32 (+ +mipi-cal+ #x08)))
         '(#x00000100 0))
  ;; Writing STARTCAL (bit 0) self-clears bit 0 and sets CAL_DONE (bit 0) in RO STATUS
  (w32 (+ +mipi-cal+ #x00) #x00000101)
  (check "MIPI_CAL STARTCAL self-clears and sets CAL_DONE with CAL_ACTIVE=0"
         (list (r32 (+ +mipi-cal+ #x00))
               (r32 (+ +mipi-cal+ #x08))
               (logbitp 16 (r32 (+ +mipi-cal+ #x08))))
         '(#x00000100 1 nil))
  ;; MIPI_CAL_STATUS (+08h) is RO
  (w32 (+ +mipi-cal+ #x08) #xFFFFFFFF)
  (w32 (+ +mipi-cal+ #x08) 0)
  (check "MIPI_CAL_STATUS is RO"
         (r32 (+ +mipi-cal+ #x08))
         1)
  ;; Other offsets are R/W including byte-masked writes
  (w32 (+ +mipi-cal+ #x38) #x12345678)
  (soc-write32 (+ +mipi-cal+ #x38) #x000000AB #x000000FF)
  (check "MIPI_CAL other offsets are R/W"
         (r32 (+ +mipi-cal+ #x38))
         #x123456AB)
  (soc-reset)
  (check "soc-reset clears MIPI_CAL state"
         (list (r32 (+ +mipi-cal+ #x00))
               (r32 (+ +mipi-cal+ #x08))
               (r32 (+ +mipi-cal+ #x38)))
         '(0 0 0)))

(defun test-dcb ()
  (soc-reset)
  ;; DC_B (5424_0000h) is independent from DC_A (5420_0000h)
  (w32 (+ +dcb+ (* 4 #x32)) #x20)
  (check "DC_B DISPLAY_COMMAND is independent of DC_A"
         (list (r32 (+ +dc+ (* 4 #x32))) (r32 (+ +dcb+ (* 4 #x32))))
         '(0 #x20))
  ;; DC_B GENERAL_INCR_SYNCPT IMMEDIATE (cond=0, syncpt=10)
  (w32 (+ +dcb+ #x00) 10)
  (check "DC_B GENERAL_INCR_SYNCPT IMMEDIATE increments syncpt 10"
         (syncpt 10)
         1)
  ;; DC_B GENERAL_INCR_SYNCPT FRAME_DONE (cond=5, syncpt=11) + CONT_SYNCPT_VSYNC (syncpt=12)
  (w32 (+ +dcb+ #x00) (logior (ash 5 8) 11))
  (w32 (+ +dcb+ (* 4 #x28)) (logior #x100 12))
  (check "DC_B FRAME_DONE and CONT_SYNCPT_VSYNC defer before frame"
         (list (syncpt 11) (syncpt 12))
         '(0 0))
  (soc-advance +frame-us+)
  (check "DC_B soc-advance drains FRAME_DONE syncpt 11 and increments VSYNC syncpt 12"
         (list (syncpt 11) (syncpt 12))
         '(1 1))
  ;; Reset clears DC_B state and drops queued syncpts
  (w32 (+ +dcb+ #x00) (logior (ash 5 8) 13))
  (soc-reset)
  (w32 (+ +dcb+ (* 4 #x32)) #x20)
  (soc-advance +frame-us+)
  (check "soc-reset clears DC_B queued syncpts"
         (syncpt 13)
         0))

(defun test-res-sema ()
  (soc-reset)
  ;; SHRD_SMP_STA (+00h) is RO
  (w32 (+ +res-sema+ #x00) #xFFFFFFFF)
  (check "RES_SEMA SHRD_SMP_STA is RO"
         (r32 (+ +res-sema+ #x00))
         0)
  ;; SHRD_SMP_SET (+04h) W1S into +00h; +04h/+08h read +00h
  (w32 (+ +res-sema+ #x04) #x00000005)
  (w32 (+ +res-sema+ #x04) #x0000000A)
  (check "RES_SEMA SHRD_SMP_SET W1S sets bits and +04h/+08h mirror +00h"
         (list (r32 (+ +res-sema+ #x00))
               (r32 (+ +res-sema+ #x04))
               (r32 (+ +res-sema+ #x08)))
         '(#x0000000F #x0000000F #x0000000F))
  ;; SHRD_SMP_CLR (+08h) W1C into +00h
  (w32 (+ +res-sema+ #x08) #x00000003)
  (check "RES_SEMA SHRD_SMP_CLR W1C clears written bits only"
         (list (r32 (+ +res-sema+ #x00))
               (r32 (+ +res-sema+ #x04))
               (r32 (+ +res-sema+ #x08)))
         '(#x0000000C #x0000000C #x0000000C))
  ;; INBOX (+10h) and OUTBOX (+20h) are R/W
  (w32 (+ +res-sema+ #x10) #xCAFEBABE)
  (w32 (+ +res-sema+ #x20) #xDEADBEEF)
  (check "RES_SEMA INBOX and OUTBOX are R/W"
         (list (r32 (+ +res-sema+ #x10)) (r32 (+ +res-sema+ #x20)))
         '(#xCAFEBABE #xDEADBEEF))
  (soc-reset)
  (check "soc-reset clears RES_SEMA state"
         (list (r32 (+ +res-sema+ #x00))
               (r32 (+ +res-sema+ #x10))
               (r32 (+ +res-sema+ #x20)))
         '(0 0 0)))

(defun test-arb-sema ()
  (soc-reset)
  ;; SMP_GNT_ST (+00h) and SMP_REQ_ST (+0Ch) are RO (and +0Ch is always 0)
  (w32 (+ +arb-sema+ #x00) #xFFFFFFFF)
  (w32 (+ +arb-sema+ #x0C) #xFFFFFFFF)
  (check "ARB_SEMA SMP_GNT_ST and SMP_REQ_ST are RO"
         (list (r32 (+ +arb-sema+ #x00)) (r32 (+ +arb-sema+ #x0C)))
         '(0 0))
  ;; SMP_GET (+04h) W1S into +00h; +04h/+08h read +00h
  (w32 (+ +arb-sema+ #x04) #x00000011)
  (w32 (+ +arb-sema+ #x04) #x00000022)
  (check "ARB_SEMA SMP_GET W1S sets bits and +04h/+08h mirror +00h"
         (list (r32 (+ +arb-sema+ #x00))
               (r32 (+ +arb-sema+ #x04))
               (r32 (+ +arb-sema+ #x08))
               (r32 (+ +arb-sema+ #x0C)))
         '(#x00000033 #x00000033 #x00000033 0))
  ;; SMP_PUT (+08h) W1C into +00h
  (w32 (+ +arb-sema+ #x08) #x00000012)
  (check "ARB_SEMA SMP_PUT W1C clears written bits only"
         (list (r32 (+ +arb-sema+ #x00))
               (r32 (+ +arb-sema+ #x04))
               (r32 (+ +arb-sema+ #x08))
               (r32 (+ +arb-sema+ #x0C)))
         '(#x00000021 #x00000021 #x00000021 0))
  (soc-reset)
  (check "soc-reset clears ARB_SEMA state"
         (list (r32 (+ +arb-sema+ #x00)) (r32 (+ +arb-sema+ #x0C)))
         '(0 0))
  (check "zero unmapped accesses" *soc-unmapped* 0))

(test-mipi-cal)
(test-dcb)
(test-res-sema)
(test-arb-sema)
(format t "nx_mipi_dcb_sema: all passed~%")
