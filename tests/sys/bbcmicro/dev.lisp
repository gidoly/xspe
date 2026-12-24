;;;; dev.lisp - BBC Micro hardware unit tests: CRTC, Video ULA, IC32->SN76489, dual 6522 VIAs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.bbcmicro)

(defparameter *fails* 0)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev ()
  (setq *os-size* 0 *srom-size* 0 *audio-on* 0)
  (bbc-power-on 1)

  ;; 1. Video ULA palette & Mode 1 pixel scanout at 3000h
  (bbc-write8 #xFE21 #xA1) ; logical 10 -> physical 6 (Cyan 00FFFFh; 6^7 = 1)
  (bbc-write8 #x3000 #xFF) ; Mode 1 all 4 pixels = logical 10 (Cyan)
  (vula-render-line 0)
  (chk "vula-cyan" (vula-pixel 0 0) #x00FFFF)
  ;; a line shows memory and pens as they were when it was drawn
  (vula-render-line 1)
  (bbc-write8 #x3000 0)
  (vula-render-line 2)
  (bbc-write8 #xFE21 #x06)            ; logical 0 -> physical 1 (red)
  (vula-render-line 3)
  (chk "line-1-stays" (vula-pixel 0 1) #x00FFFF)
  (chk "line-2-written" (vula-pixel 0 2) 0)
  (chk "line-3-pen" (vula-pixel 0 3) #xFF0000)

  ;; 2. System VIA IC32 slow bus write to SN76489
  (bbc-write8 #xFE43 #xFF) ; DDRA = out
  (bbc-write8 #xFE42 #x0F) ; DDRB low 4 = out
  (bbc-write8 #xFE40 #x08) ; IC32 bit 0 = 1 (WE inactive)
  (bbc-write8 #xFE41 #x82) ; tone 0 lo = 2
  (bbc-write8 #xFE40 #x00) ; IC32 bit 0 = 0 (WE strobe -> sn-write!)
  (bbc-write8 #xFE40 #x08)
  (bbc-write8 #xFE41 #x90) ; vol 0 = max
  (bbc-write8 #xFE40 #x00)
  (bbc-write8 #xFE40 #x08)
  (sn-step) (sn-step)
  (chk "ic32-sn-nz" (if (/= (sn-sample) 0) 1 0) 1)

  ;; 3. System VIA CA1 rising-edge VSync IRQ
  (bbc-write8 #xFE4C #x01) ; PCR bit 0 = rising edge
  (bbc-write8 #xFE4E #x82) ; IER enable CA1
  (via-ca1-edge *sys-via* 0)
  (via-ca1-edge *sys-via* 1)
  (bbc-update-irq)
  (chk "via-irq-on" (m6502-irq *cpu*) 1)
  (bbc-write8 #xFE4D #x02) ; clear CA1 IFR
  (chk "via-irq-off" (m6502-irq *cpu*) 0)

  (format t "bbcmicro_dev: ~D failures~%" *fails*))

(run-dev)
