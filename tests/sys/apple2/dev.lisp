;;;; dev.lisp - Apple II hardware unit tests: soft-switches, Text/Lo-Res/Hi-Res, keyboard, speaker.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.apple2)

(defparameter *fails* 0)

(defun chk (name got want)
  (when (/= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~8,'0X want ~8,'0X~%" name got want)))

(defun run-dev ()
  (setq *rom-size* 0 *audio-on* 0)
  (apple2-power-on 1)

  ;; 1. Soft-switches: Graphics + Lo-Res
  (apple2-read8 #xC050) ; Graphics
  (apple2-read8 #xC056) ; Lo-Res
  (apple2-write8 #x0400 #x91) ; top=1 (magenta/red DD0033h), bottom=9 (orange FF6600h)
  (dotimes (y 5) (a2-render-line y))                  ; a picture's lines come in their order
  (chk "lores-top" (a2-pixel 0 0) #xDD0033)
  (chk "lores-bot" (a2-pixel 0 4) #xFF6600)

  ;; 2. Hi-Res + Mixed mode
  (apple2-read8 #xC057) ; Hi-Res
  (apple2-read8 #xC053) ; Mixed
  (apple2-write8 #x2000 #x7F) ; white pixels at (0..6, 0)
  (a2-render-line 0)
  (chk "hires-white" (a2-pixel 0 0) #xFFFFFF)

  ;; 3. a line shows what the switches and memory held when it was drawn
  (apple2-write8 #x2400 #x01)                         ; line 1, dot 0: violet on an even column
  (a2-render-line 1)
  (apple2-read8 #xC051)                               ; text from line 2 on
  (a2-render-line 2)
  (apple2-read8 #xC050)
  (apple2-write8 #x2000 0)                            ; after line 0 was drawn: it stays
  (apple2-write8 #x2800 #x7F)                         ; line 2 was drawn as text
  (chk "line-0-stays" (a2-pixel 0 0) #xFFFFFF)
  (chk "line-1-written" (a2-pixel 0 1) #xDD22DD)
  (chk "line-2-text" (a2-pixel 7 2) #x00FF66)         ; the next cell is memory 0, inverse: its margin is lit
  (dolist (y '(3 4 5 6 7)) (a2-render-line y))
  (apple2-write8 #x2080 #x01)                         ; line 8 is in the page that line 0 saw
  (a2-render-line 8)
  (chk "line-8-written" (a2-pixel 0 8) #xDD22DD)
  (a2-render-line 0)
  (chk "line-0-next-picture" (a2-pixel 0 0) 0)

  ;; 4. Keyboard latch & strobe clear (C000h / C010h)
  (apple2-key-push #x41) ; 'A'
  (chk "kbd-ready" (apple2-read8 #xC000) #xC1)
  (apple2-read8 #xC010)
  (chk "kbd-clr" (apple2-read8 #xC000) #x41)

  ;; 5. Speaker toggle on C030h
  (let ((before *spk-toggles*))
    (apple2-read8 #xC030)
    (chk "spk-toggle" (if (= *spk-toggles* (+ before 1)) 1 0) 1))

  (format t "apple2_dev: ~D failures~%" *fails*))

(run-dev)
