;;;; compose.lisp - the machine's E2D-COMPOSE and E2D-DRAW-OBJECTS (src/sys/gba/compose.lisp) on frames whose memories change between their
;;;; lines, drawn through GPU-LINE. The golden is what the composition and the objects as written by hand
;;;; (tests/isa/nds2d/before.lisp) draws from the same writes (the same program with that file in the place of
;;;; lines.lisp and compose.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(declaim (type u32 *t-seed*))
(defvar *t-seed* #x2545F491)

(defun t-random ()
  (setq *t-seed* (logxor *t-seed* (wrap 32 (ash *t-seed* 13)))
        *t-seed* (logxor *t-seed* (ash *t-seed* -17))
        *t-seed* (logxor *t-seed* (wrap 32 (ash *t-seed* 5))))
  *t-seed*)

(defun t-fill (at words)
  "WORDS pseudo-random words from AT, as the CPU writes them"
  (declare (type u32 at words))
  (dotimes (i words) (bus-store 32 (+ at (* 4 i)) (t-random))))

(defun t-reset (flags)
  "RegisterRamReset of FLAGS, with DISPCNT, which it sets to the blank screen, put back"
  (declare (type u32 flags))
  (let ((d (bus-load 16 #x04000000)))
    (declare (type u32 d))
    (bios-register-ram-reset flags)
    (bus-store 16 #x04000000 d))
  nil)

(defun t-writes (line)
  "what is written after line LINE's HBlank"
  (declare (type u32 line))
  (when (= line 39) (t-fill #x06000000 64))
  (when (= line 79) (t-fill #x06000800 32))                      ; the map
  (when (= line 99) (bus-store 16 #x05000002 #x1234))
  (when (= line 119) (t-fill #x06010000 64))                     ; above the backgrounds' 64 KiB
  (when (= line 129) (t-fill #x07000000 8))                      ; OAM
  (when (= line 131) (bus-store 16 (+ #x06000800 (* 2 (+ (* 17 32) 3))) #x3C05)) ; one write after another unit's
  (when (= line 139) (bus-store 16 #x05000202 #x2345))           ; the objects' palette
  (when (= line 149) (t-fill #x06014000 64))                     ; tiles of the objects, those a bitmap mode shows
  nil)

(defun t-frame (f)
  (declare (type u32 f))
  (gpu-frame-start)
  (dotimes (l 160)
    (gpu-line l)
    (t-writes l)
    (when (and (= f 0) (= l 149)) (t-reset #x04))              ; the BIOS clears, by no line of the map: the palettes,
    (when (and (= f 2) (= l 104)) (t-reset #x08)))             ; and VRAM
  (gpu-vblank)
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i 38400) (setq h (wrap 32 (* (logxor h (aref *gba-frame* i)) 16777619))))
    (say 0 "frame " (udec f) ": " (udec h)))
  nil)

(define-entry main "main" ()
  (board-power-on)
  (gba-gpu-reset)
  (io-reset)
  (t-fill #x06000000 24576)
  (t-fill #x07000000 256)
  (bus-store 16 #x0400004C #x2300)
  (dotimes (i 512) (bus-store 16 (+ #x05000000 (* 2 i)) (logand (t-random) #x7FFF)))
  (bus-store 16 #x05000000 #x3C1F)                              ; a backdrop that a cleared palette changes
  ;; mode 0: BG0 a text background of 16 colours, BG1 one of 256 whose tiles are at 48 KiB, so that its last tiles lie
  ;; above the backgrounds' 64 KiB
  (bus-store 16 #x04000008 #x0100)
  (bus-store 16 #x0400000A #x028C)
  (bus-store 16 #x04000000 #x1340)
  (t-frame 0)
  (dotimes (i 512) (bus-store 16 (+ #x05000000 (* 2 i)) (logand (t-random) #x7FFF)))
  (bus-store 16 #x04000000 #x1444)                              ; mode 4: a bitmap of 256 colours
  (t-frame 1)
  (bus-store 16 #x04000000 #x1454)                              ; its second frame
  (t-frame 2))
