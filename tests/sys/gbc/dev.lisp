;;;; dev.lisp - the Game Boy Color's own hardware on hand-made cases (gbc_dev): its registers, banks, palettes,
;;;; HDMA, speed switch and a line with attributes, the bus driven from the test with no CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sys.gb)

(defparameter *fails* 0)

(defun check (what got expected)
  (if (eql got expected)
      (format t "~A: ok~%" what)
      (progn (setq *fails* (+ *fails* 1))
             (format t "~A: BAD, got ~X expected ~X~%" what got expected))))

(defun fresh (cgb)
  "power on in the Color's mode (CGB 1) or the Game Boy's (0), the LCD off, no cartridge"
  (setq *boot-on* 0 *cart-rom-size* 0 *cart-mbc* +mbc-none+ *cart-ram-size* 0 *cart-rtc* 0 *cart-battery* 0
        *audio-on* 0 *cgb* cgb)
  (gb-power-on)
  (gb-write8 #xFF40 0)
  (setq *if* 0))

;; VBK and SVBK [PANDOCS "CGB Registers"]
(fresh 1)
(gb-write8 #xFF4F 1)
(gb-write8 #x8000 #x5A)
(gb-write8 #xFF4F 0)
(check "VBK: bank 1's byte at $8000 is not bank 0's" (gb-read8 #x8000) 0)
(check "VBK: reads $FE with the bank" (gb-read8 #xFF4F) #xFE)
(gb-write8 #xFF70 0)
(check "SVBK: 0 picks bank 1, read with $F8" (gb-read8 #xFF70) #xF9)
(gb-write8 #xFF70 3)
(gb-write8 #xD000 #x33)
(gb-write8 #xFF70 4)
(check "SVBK: bank 4's $D000 is not bank 3's" (gb-read8 #xD000) 0)

;; the palettes: the index moves on after a data write with bit 7 set [PANDOCS "Palettes"]
(gb-write8 #xFF68 #x82)
(gb-write8 #xFF69 #x1F)
(gb-write8 #xFF69 #x00)
(check "BCPS: index 2 + 2 after two writes, read with $40" (gb-read8 #xFF68) #xC4)
(check "BG palette 0 colour 1 is $001F (red)" (pal-colour *bg-pal* 0 1) #x001F)

;; KEY1 and STOP [PANDOCS "CPU speed switch"]
(gb-write8 #xFF4D 1)
(check "KEY1: asked, normal speed" (gb-read8 #xFF4D) #x7F)
(gb-stop-insn *cpu*)
(check "KEY1: STOP switched to double speed, the request cleared" (gb-read8 #xFF4D) #xFE)
(check "... and the CPU runs on" (gbsm83-halt *cpu*) 0)
(gb-write8 #xFF4D 1)
(gb-stop-insn *cpu*)

;; HDMA: a general copy of 2 blocks from $C000 to $8100 [PANDOCS "HDMA"]
(fresh 1)
(dotimes (k 32) (gb-write8 (+ #xC000 k) (+ k 1)))
(gb-write8 #xFF51 #xC0) (gb-write8 #xFF52 #x00) (gb-write8 #xFF53 #x01) (gb-write8 #xFF54 #x00)
(gb-write8 #xFF55 1)
(check "HDMA: 32 bytes copied, the last one $20" (gb-read8 #x811F) #x20)
(check "HDMA: done, HDMA5 reads $FF" (gb-read8 #xFF55) #xFF)
(gb-write8 #xFF55 #x82)
(check "HDMA: an HBlank copy of 3 blocks waiting, HDMA5 reads 2" (gb-read8 #xFF55) 2)
(ppu-hblank)
(check "HDMA: one block at an HBlank, 1 left less 1" (gb-read8 #xFF55) 1)

;; a line in the Color's mode: tile 1 at the map's first entry, its attributes palette 2 and X flip; tile 1's row
;; 0 is colour 1 in its leftmost pixel only, so flipped the line's pixel 7 is palette 2's colour 1
;; [PANDOCS "BG Map Attributes"]
(fresh 1)
(setf (aref *bg-pal* (+ 16 2)) #xE0 (aref *bg-pal* (+ 16 3)) #x03)   ; palette 2 colour 1: $03E0 (green)
(mem-write 8 (+ +vram+ 16) #x80)                                     ; tile 1, row 0, low plane: pixel 0
(mem-write 8 (+ +vram+ #x1800) 1)                                    ; the map's first entry: tile 1
(mem-write 8 (+ +vram+ #x2000 #x1800) #x22)                          ; its attributes: palette 2, X flip
(setq *lcdc* #x91 *ly* 0 *scx* 0 *scy* 0 *nobj* 0)
(line-picture)
(check "a line: pixel 7 is palette 2's colour 1, the tile flipped" (screen-pixel 7 0) (shade-rgb #x03E0))
(check "a line: pixel 0 is palette 2's colour 0" (screen-pixel 0 0) (shade-rgb (pal-colour *bg-pal* 2 0)))

;; the Game Boy's mode on the Color: the compatibility palettes, white to black
(fresh 0)
(check "the Game Boy's mode: background palette 0 white, $7FFF" (pal-colour *bg-pal* 0 0) #x7FFF)
(check "... and black, $0000" (pal-colour *bg-pal* 0 3) 0)
(check "... OPRI by X" *opri* 1)

(format t "~D wrong~%" *fails*)
