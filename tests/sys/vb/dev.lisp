;;;; dev.lisp - Virtual Boy unit tests: WRAM/SRAM/ROM mirrors, VIP 3D BG/OBJ/scanout, VSU audio, Timer, Gamepad.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(defparameter *fails* 0)
(defun check (label got want)
  (unless (= got want)
    (setq *fails* (+ *fails* 1))
    (format t "FAIL ~A: got ~X, want ~X~%" label got want)))

(vb-reset)

;; 1. WRAM (05000000h mirror), Cart SRAM (06000000h), and ROM power-of-2 mirror (07000000h)
(vb-write32 #x05000100 #xCAFEBABE)
(check "wram mirror" (vb-read32 #x05010100) #xCAFEBABE)
(vb-write16 #x06000020 #xBEEF)
(check "sram mirror" (vb-read16 #x06010020) #xBEEF)
(mem-write 32 +rom+ #x11223344 :le)
(setq *rom-mask* #x7FF)
(check "rom mirror read" (vb-read32 #x07000800) #x11223344)

;; 2. V810 reset PC check
(check "v810 reset pc" (v810-pc *cpu*) #xFFFFFFF0)

;; 3. VIP: setup 2bpp Tile 1 (solid pixel color 3 in 8x8), BGMap0 cell 0 -> tile 1, World 31 Normal BG
;; Write CHR tile 1 at 00078010h..0007801Eh (all 2-bit pixels = 3 -> #xFFFF per row)
(dotimes (r 8) (vb-write16 (+ #x00078010 (* r 2)) #xFFFF))
;; GPLT0 = #xE4 (0->0, 1->1, 2->2, 3->3), XPCTRL = 2 (XP_EN), BRTA/B/C
(vb-write16 #x0005F860 #x00E4)
(vb-write16 #x0005F842 #x0002)
(vb-write16 #x0005F824 32)
(vb-write16 #x0005F826 64)
(vb-write16 #x0005F828 128)
;; BGMap0 entry (0,0) at DRAM offset 0 (PA 00020000h) = tile 1, pal 0
(vb-write16 #x00020000 #x0001)
;; World 31 at DRAM 1D800h + 31*32 = 3DBE0h (PA 0003DBE0h):
;; w0 = #xC000 (LON|RON, BGM=0, SCX=0, SCY=0, BGMap=0), gx=16, gp=2, gy=16, mx=0, mp=0, my=0, ww=15, wh=15
(vb-write16 #x0003DBE0 #xC000)
(vb-write16 #x0003DBE2 16)
(vb-write16 #x0003DBE4 2)
(vb-write16 #x0003DBE6 16)
(vb-write16 #x0003DBE8 0)
(vb-write16 #x0003DBEA 0)
(vb-write16 #x0003DBEC 0)
(vb-write16 #x0003DBEE 15)
(vb-write16 #x0003DBF0 15)
;; World 30 = END (bit 6 = #x40)
(vb-write16 #x0003DBC0 #x0040)
;; Render & scanout in anaglyph mode (*stereo-mode* = 1):
(setq *stereo-mode* 1)
(vip-frame-event)
;; Left eye draws tile 1 at x=14..21 (red); right eye draws tile 1 at x=18..25 (cyan) -> 18..21 white!
(check "vip left-eye red" (screen-pixel 15 18) #xFF0000)
(check "vip stereo overlap white" (screen-pixel 20 18) #xFFFFFF)
(check "vip right-eye cyan" (screen-pixel 24 18) #x00FFFF)

;; 4. VIP OBJ test: World 31 = OBJ (BGM=3 #xF000), SPT3 = 0, OAM[0] at 3E000h: jx=100, jp=0 (L|R #xC000), jy=50, jca=1
(vb-write16 #x0003DBE0 #xF000)
(vb-write16 #x0005F84E 0)                ; SPT3 = 0
(vb-write16 #x0005F868 #x00E4)           ; JPLT0 identity
(vb-write16 #x0003E000 100)              ; jx=100
(vb-write16 #x0003E002 #xC000)           ; jlron = L|R, jp=0
(vb-write16 #x0003E004 50)               ; jy=50
(vb-write16 #x0003E006 1)                ; char 1, pal 0
(vip-frame-event)
(check "vip obj white" (screen-pixel 102 52) #xFFFFFF)

;; 5. VSU 6-channel audio: load Wave 0 = all 63 (bright positive +31), enable ch0 L+R, step sample
(dotimes (i 32) (vb-write8 (+ #x01000000 (* i 4)) 63))
(vb-write8 #x01000404 #xFF)              ; S1LRV = L15/R15
(vb-write8 #x01000410 #xF0)              ; S1EV0 = init env 15
(vb-write8 #x01000418 0)                 ; S1RAM = wave 0
(vb-write8 #x01000400 #x80)              ; S1INT = enable
(vsu-sample-event)
(check "vsu sample count >= 1" (if (>= *vsu-samples* 1) 1 0) 1)
(check "vsu positive pcm L" (if (> *vsu-last-l* 0) 1 0) 1)
(check "vsu positive pcm R" (if (> *vsu-last-r* 0) 1 0) 1)

;; 6. Hardware Timer & IRQ level 1 + V810 interrupt vector FFFFFE10h
(vb-write8 #x02000018 2)                 ; TLR = 2
(vb-write8 #x0200001C 0)                 ; THR = 0
(vb-write8 #x02000020 #x09)              ; TCR = TENABLE | TIMZINT
(timer-event)
(timer-event)
(check "timer zero status" (logand (vb-read8 #x02000020) 2) 2)
(check "timer irq level 1 pending" (vb-pending-irq-level) 1)

;; 7. Gamepad SCR hardware latch + signature bit 1
(vb-write8 #x02000028 #x84)
(check "gamepad signature bit 1" (logand (vb-read8 #x02000010) 2) 2)

(format t "vb_dev: ~D failures~%" *fails*)
