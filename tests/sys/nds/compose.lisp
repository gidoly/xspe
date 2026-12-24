;;;; compose.lisp - the machine's E2D-COMPOSE and E2D-DRAW-OBJECTS (src/sys/nds/compose.lisp) on frames whose memories change between their
;;;; lines, drawn through NDS-GPU-LINE: a mark that a writer forgets, or one that is not followed, shows in a hash. The
;;;; golden is what the composition and the objects as written by hand (tests/isa/nds2d/before.lisp) draws from the same writes (the
;;;; same program with that file in the place of lines.lisp and compose.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nds)

(declaim (type u32 *t-seed*))
(defvar *t-seed* #x2545F491)

(defun t-random ()
  (setq *t-seed* (logxor *t-seed* (wrap 32 (ash *t-seed* 13)))
        *t-seed* (logxor *t-seed* (ash *t-seed* -17))
        *t-seed* (logxor *t-seed* (wrap 32 (ash *t-seed* 5))))
  *t-seed*)

(defun t-fill (at words)
  "WORDS pseudo-random words from AT, as the ARM9 writes them"
  (declare (type u32 at words))
  (dotimes (i words) (bus-write 32 (+ at (* 4 i)) (t-random))))

(defun t-writes (f line)
  "what frame F writes after line LINE's HBlank"
  (declare (type u32 f line))
  (when (= line 39) (t-fill #x06000000 64))                     ; tiles of the backgrounds, under lines to come
  (when (= line 79)                                             ; bank A away, bank B in its place
    (bus-write 8 #x04000240 (if (= f 1) #x81 #x80))
    (bus-write 8 #x04000241 (if (= f 1) #x80 #x81)))
  (when (= line 119) (bus-write 16 #x05000002 (+ #x1234 f)) (bus-write 16 #x05000402 (+ #x4321 f)))
  (when (= line 134) (t-fill #x06200000 64))                     ; engine B's tiles
  (when (and (= line 50) (/= f 1))                              ; bank A captured into while it is the LCDC's, into
    (bus-write 8 #x04000240 #x80)                               ; rows of the map that are still to be drawn
    (dotimes (i 96) (isa.nds2d:e2d-vram-write *nds-ea* 16 0 (+ #x800 (* 2 (+ (* 7 32) i))) (t-random)))
    (bus-write 8 #x04000240 #x81))
  (when (= line 59) (t-fill #x06400000 4096))                    ; tiles of the objects
  (when (= line 89) (t-fill #x06600000 4096))                    ; engine B's
  (when (= line 99) (t-fill #x07000000 8) (t-fill #x07000400 8)) ; OAM
  (when (= line 109) (t-fill #x05000200 128) (t-fill #x05000600 128))  ; the objects' palettes
  (when (= line 144) (bus-write 16 (+ #x06000800 (* 2 (+ (* 18 32) 3))) #x3C05)) ; one write after another unit's
  (when (= line 149) (t-fill #x06000800 16))                    ; the map
  (when (= line 169)                                            ; the extended palettes' banks taken, written, given back
    (bus-write 8 #x04000244 #x80)
    (t-fill #x06880000 32)
    (bus-write 8 #x04000244 #x84)
    (bus-write 8 #x04000246 #x80)
    (t-fill #x06894000 64)
    (bus-write 8 #x04000246 #x85))
  nil)

(defun t-frame (f)
  (declare (type u32 f))
  (dotimes (l 263)
    (nds-gpu-line l)
    (when (< l 191) (t-writes f l))
    (when (= l 192) (nds-gpu-vblank)))
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i 98304) (setq h (wrap 32 (* (logxor h (aref *nds-frame* i)) 16777619))))
    (say 0 "frame " (udec f) ": " (udec h)))
  nil)

(define-entry main "main" ()
  (board-power-on)
  (nds-gpu-reset)
  (bus-write 16 #x04000304 #x820F)
  ;; bank A the backgrounds', B beside it in the LCDC space, C engine B's backgrounds, E the extended palettes, F the
  ;; objects', D engine B's objects', G the objects' extended palettes
  (bus-write 8 #x04000240 #x80)
  (bus-write 8 #x04000241 #x80)
  (bus-write 8 #x04000242 #x80)
  (bus-write 8 #x04000244 #x80)
  (bus-write 8 #x04000243 #x80)
  (bus-write 8 #x04000245 #x80)
  (bus-write 8 #x04000246 #x80)
  (t-fill #x06800000 1024)
  (t-fill #x06860000 4096)
  (t-fill #x06890000 4096)
  (t-fill #x06894000 2048)
  (t-fill #x06820000 1024)
  (t-fill #x06840000 1024)
  (t-fill #x06880000 4096)
  (bus-write 8 #x04000240 #x81)
  (bus-write 8 #x04000242 #x84)
  (bus-write 8 #x04000244 #x84)
  (bus-write 8 #x04000243 #x84)
  (bus-write 8 #x04000245 #x82)
  (bus-write 8 #x04000246 #x85)
  (t-fill #x07000000 512)
  (dotimes (i 1024) (bus-write 16 (+ #x05000000 (* 2 i)) (logand (t-random) #x7FFF)))
  ;; engine A: BG0 a text background of 16 colours, BG1 one of 256 with the extended palettes; engine B: BG0
  (bus-write 16 #x04000008 #x0100)
  (bus-write 16 #x0400000A #x0180)
  (bus-write 16 #x04001008 #x0100)
  (bus-write 32 #x04000000 #xC0011310)
  (bus-write 32 #x04001000 #x00011110)
  (bus-write 16 #x0400004C #x2300)
  (bus-write 16 #x0400104C #x1200)
  (t-frame 0)
  (t-frame 1)
  (t-frame 2))
