;;;; dc_syncpt.lisp - tests for T210 DC window activation, FRAME_END/V_BLANK IRQ -> GIC SPI 73 + LIC bank 2 bit 9,
;;;; DC_CMD_GENERAL_INCR_SYNCPT, DC_CMD_CONT_SYNCPT_VSYNC, and SYNCPT_SOFT_RESET (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +dc+ #x54200000)
(defconstant +syncpt0+ #x50003080)
(defun w32 (pa v) (soc-write32 pa v +all+))
(defun syncpt (n) (soc-read32 (+ +syncpt0+ (* 4 n))))

(defun test-dc-syncpt ()
  (soc-reset)
  ;; Enable GIC distributor + SPI 73 (IRQ 105 = 32 + 73) in ISENABLER3 bit 9
  (w32 #x50041000 1)
  (w32 #x5004110C (ash 1 9))
  ;; Configure DC window A: DISPLAY_WINDOW_HEADER (042h), COLOR_DEPTH (703h), WIN_OPTIONS (700h), STATE_CONTROL (041h)
  (w32 (+ +dc+ (* 4 #x42)) #x10)
  (w32 (+ +dc+ (* 4 #x703)) #x0C)
  (w32 (+ +dc+ (* 4 #x700)) #x40000000)
  (w32 (+ +dc+ (* 4 #x41)) #x03)
  (w32 (+ +dc+ (* 4 #x40)) 2)
  (check "window A activation self-clears STATE_CONTROL and sets active WIN_ENABLE"
         (list (soc-read32 (+ +dc+ (* 4 #x41)))
               (logbitp 30 (soc-read32 (+ +dc+ (* 4 #x700)))))
         '(0 t))
  (w32 (+ +dc+ (* 4 #x40)) 0)
  ;; Enable C_DISPLAY mode (032h) and INT_ENABLE FRAME_END | V_BLANK (039h)
  (w32 (+ +dc+ (* 4 #x32)) #x20)
  (w32 (+ +dc+ (* 4 #x39)) #x06)
  ;; DC_CMD_GENERAL_INCR_SYNCPT (000h): IMMEDIATE (cond=0, syncpt=3)
  (w32 (+ +dc+ #x00) 3)
  (check "GENERAL_INCR_SYNCPT IMMEDIATE increments syncpt 3 immediately"
         (syncpt 3) 1)
  ;; DC_CMD_GENERAL_INCR_SYNCPT (000h): FRAME_DONE (cond=5, syncpt=4)
  (w32 (+ +dc+ #x00) (logior (ash 5 8) 4))
  (check "GENERAL_INCR_SYNCPT FRAME_DONE defers syncpt 4 before frame"
         (syncpt 4) 0)
  ;; Advance one frame and propagate IRQs
  (soc-advance +frame-us+)
  (soc-irqs)
  (check "frame end increments syncpt 4, sets INT_STATUS, and asserts GIC SPI 73 + LIC bank 2 bit 9"
         (list (syncpt 4)
               (logand (soc-read32 (+ +dc+ (* 4 #x37))) #x06)
               (logbitp 9 (soc-read32 #x5004120C))
               (logbitp 9 (aref *lic-isr* 2)))
         '(1 #x06 t t))
  ;; W1C clear INT_STATUS (037h) and propagate IRQs
  (w32 (+ +dc+ (* 4 #x37)) #x06)
  (soc-irqs)
  (check "INT_STATUS W1C deasserts GIC SPI 73 and LIC bank 2 bit 9"
         (list (logand (soc-read32 (+ +dc+ (* 4 #x37))) #x06)
               (logbitp 9 (soc-read32 #x5004120C))
               (logbitp 9 (aref *lic-isr* 2)))
         '(0 nil nil))
  ;; DC_CMD_CONT_SYNCPT_VSYNC (028h): enable + syncpt 5
  (w32 (+ +dc+ (* 4 #x28)) (logior #x100 5))
  (soc-advance +frame-us+)
  (check "CONT_SYNCPT_VSYNC increments syncpt 5 on frame end"
         (syncpt 5) 1)
  ;; Queue FRAME_DONE syncpt 6, then SYNCPT_SOFT_RESET (001h)
  (w32 (+ +dc+ #x00) (logior (ash 5 8) 6))
  (w32 (+ +dc+ #x04) 1)
  (check "SYNCPT_SOFT_RESET self-clears"
         (soc-read32 (+ +dc+ #x04)) 0)
  (soc-advance +frame-us+)
  (check "SYNCPT_SOFT_RESET drops queued FRAME_DONE syncpt 6"
         (syncpt 6) 0))

(test-dc-syncpt)
