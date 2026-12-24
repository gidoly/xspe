;;;; boot.lisp - the Game Boy at power on, and the state its boot ROM leaves.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; With --boot-rom FILE the image (256 bytes; the Color's 2304) is mapped over
;;;; $0000 and runs from power on, until it writes $FF50. Without one the machine
;;;; starts where that ROM leaves it, at $0100 [PANDOCS "Power-Up Sequence"]: the
;;;; I/O registers of its table's DMG column (what a read gives: the APU's through
;;;; their masks, apu.lisp) and the CPU's registers (bus.lisp gives them to the
;;;; GBSM83). Where the table gives no value, or "??", this description chooses:
;;;;
;;;;   - the system counter $ABCC: DIV $AB, its low byte a choice (mooneye's
;;;;     boot_div checks the phase);
;;;;   - LY $00 and STAT $85: the PPU in line 153 four dots or more into it, at dot
;;;;     400 (a choice), mode 1;
;;;;   - OBP0 and OBP1 $FF; work RAM, HRAM, VRAM and OAM $00 (the boot ROM's logo is
;;;;     not drawn into VRAM);
;;;;   - CH1 on (NR52 $F1) at volume 0, its envelope having run down; NR13, NR18,
;;;;     NR1D and NR20 written $FF and NR14 $BF (the write-only bits as they read).

(in-package :sys.gb)

;; the Color's own registers at power on: its machine's (src/sys/gbc), defined again there
(declaim (notinline color-power-on))
(defun color-power-on () nil)

(defun gb-power-on ()
  "every device as power on makes it, then the boot ROM's end state unless a boot ROM runs"
  (setq *dots* 0 *insns* 0 *frames* 0 *frame-limit* 0 *insn-limit* 0 *gb-stop* 0 *frame-done* 0 *off-dots* 0
        *if* 0 *ie* 0 *double* 0 *vbk* 0 *svbk* 1)
  (dotimes (i #x8000) (mem-write 8 (+ +wram+ i) 0))
  (dotimes (i #x4000) (mem-write 8 (+ +vram+ i) 0))
  (dotimes (i 160) (mem-write 8 (+ +oam+ i) 0))
  (dotimes (i 127) (mem-write 8 (+ +hram+ i) 0))
  (setq *sys* 0 *tima* 0 *tma* 0 *tac* 0 *tima-state* 0)
  (setq *pad* 0 *joyp-sel* #x30 *joyp-low* #x0F)
  (setq *sb* 0 *sc* 0 *serial-bits* 0)
  (setq *lcdc* 0 *stat* 0 *scy* 0 *scx* 0 *ly* 0 *lyc* 0 *bgp* 0 *obp0* 0 *obp1* 0 *wy* 0 *wx* 0 *ppu-mode* 0
        *ppu-dot* 0 *stat-line* 0 *win-line* 0 *win-y-hit* 0 *nobj* 0)
  (setq *dma-active* 0 *dma-reg* #xFF *dma-wait* 0 *dma-pos* 0)
  (apu-power-on)
  (blank-picture)
  (cart-power-on)
  (color-power-on)
  (when (= *boot-on* 0) (boot-io))
  nil)

(defun boot-io ()
  "the I/O registers as the monochrome boot ROM leaves them at $0100 [PANDOCS \"Power-Up Sequence\", DMG]"
  (setq *joyp-sel* 0)
  (joyp-update)
  (setq *sb* 0 *sc* 0 *sys* #xABCC *tima* 0 *tma* 0 *tac* 0 *if* #x01)
  ;; the sound on, NR10-NR51 as the table reads them (through the masks), CH1 triggered by its NR14 write and its
  ;; envelope run down to 0
  (apu-write #xFF26 #x80)
  (apu-write #xFF10 #x80) (apu-write #xFF11 #xBF) (apu-write #xFF12 #xF3) (apu-write #xFF13 #xFF)
  (apu-write #xFF16 #x3F) (apu-write #xFF17 #x00) (apu-write #xFF18 #xFF) (apu-write #xFF1A #x7F)
  (apu-write #xFF1B #xFF) (apu-write #xFF1C #x9F) (apu-write #xFF1D #xFF) (apu-write #xFF20 #xFF)
  (apu-write #xFF21 #x00) (apu-write #xFF22 #x00) (apu-write #xFF24 #x77) (apu-write #xFF25 #xF3)
  (apu-write #xFF14 #xBF)
  (setf (aref *env-vol* 0) 0)
  (setq *lcdc* #x91 *stat* 0 *scy* 0 *scx* 0 *lyc* 0 *dma-reg* #xFF *bgp* #xFC *obp0* #xFF *obp1* #xFF *wy* 0 *wx* 0
        *ie* 0)
  (setq *ly* 153 *ppu-dot* 400 *ppu-mode* 1)
  (setq *stat-line* (stat-level *stat*))
  nil)
