;;;; main.lisp - the Nintendo DS as a program: load a card image, boot it directly, run it a frame at a time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The DS's part of the emulator binary of XSPE_MACHINE=nds (src/sys/nds/
;;;; README.md); the shared options, the run loop and save states are the run
;;;; interface's (src/run/machine.lisp), the functions it calls that the GBA
;;;; has too src/sys/gbads/runmain.lisp's (loaded after this file). IMAGE is a
;;;; card image (.nds). A frame is 263 lines of 2130 bus cycles at 33.513982
;;;; MHz: 59.8261 frames a second of the guest's clock. The window is the two
;;;; screens one above the other, 256 x 384.

(defpackage :sys.nds.main
  (:use :cl :core :lib :isa.a32 :sys.gbads :sys.nds :run))

(in-package :sys.nds.main)

(declaim (type u32 *opt-bios7* *opt-bios9* *opt-firmware* *opt-gba-card*) (type u64 *opt-hashes* *opt-state-hash*))
(defparameter *opt-bios7* arg-none)
(defparameter *opt-bios9* arg-none)
(defparameter *opt-firmware* arg-none)
(defparameter *opt-gba-card* arg-none)
(defparameter *opt-hashes* 0)
(defparameter *opt-state-hash* 0)
(declaim (type u64 *opt-raster* *opt-raster-check*))
(defparameter *opt-raster* 0)
(defparameter *opt-raster-check* 0)

(define-machine-options "IMAGE: a DS card image (.nds)"
  (:path "--bios7" *opt-bios7* "FILE" "the DS's ARM7 BIOS (16 KiB): decrypts a card image's encrypted secure area; lle runs it")
  (:path "--bios9" *opt-bios9* "FILE" "lle: the DS's ARM9 BIOS (4 KiB), which the ARM9 starts in")
  (:path "--firmware" *opt-firmware* "FILE" "lle: the DS's firmware (256 KiB), which the ARM7's BIOS starts")
  (:path "--gba-card" *opt-gba-card* "FILE" "a GBA cartridge image in the second slot: its ROM and its SRAM or flash")
  (:number "--watch" *opt-watch* "ADDR" "say each write of the ARM9 to the word at ADDR: its width, value, frame and pc")
  (:flag "--saves" *opt-saves*
    "the card's save memory in a file: FS-ROOT/nds/<game code>.sav; lle: the firmware's settings too")
  (:number "--save-size" *opt-save-size* "BYTES" "the save memory's size, the card's own (with a wrong one the game's writes land wrong in the save), for a program that drives its chip: 512, 8192, 65536, 131072 (EEPROM), 262144, 524288, 1048576 (flash); default: the game's own word, else its file's, else 8192 and no file"
    :one-of (512 8192 65536 131072 262144 524288 1048576))
  (:flag "--frame-hashes" *opt-hashes* "say each frame's hash (its pixels, both screens)")
  (:flag "--check-bands" *opt-bands*
    "make each frame a second time from the marks of what changed between its lines, as a GPU would; at the end: what differed, and how many draws a frame took")
  (:number "--raster" *opt-raster* "N" "1: the 3D engine's picture drawn on the GPU host, from its rules (default 0: the processor draws it)" :range (0 1))
  (:number "--raster-check" *opt-raster-check* "N" "with --raster 1: every N pictures, the GPU's against the processor's (default 0: never)")
  (:flag "--state-hash" *opt-state-hash* "at the end: a hash of the ARM9's registers and of main memory"))

(defconstant +board-hz+ +bus-hz+)

(defun board-state-hash ()
  "the ARM9's registers and main memory, by 64-bit words (FNV-1a's step)"
  (let ((h +gfx-fnv-offset+) (c *cpu*) (a +main-base+))
    (declare (type u64 h a))
    (dotimes (i 15) (setq h (gfx-mix h (aref (arm-r c) i))))
    (setq h (gfx-mix h (arm-pc c)))
    (setq h (gfx-mix h (arm-cpsr c)))
    (loop while (< a (+ +main-base+ +main-size+))
          do (setq h (gfx-mix h (mem-read 64 a :le)))
             (setq a (+ a 8)))
    h))

;; the options are the run's, not the machine's state. Version 1 has the 2D engines' AGB (src/isa/nds2d/state.lisp),
;; which took a byte that was free: a state from before it would be read one byte off. Version 2
;; has the saves' names where the game code is none (*SAVE-SUM*, *GBASAVE-SUM*). Version 3 has the 3D engine's rules' registers
;; (src/isa/ndsgx/prim.lisp)
(define-state :packages (:sys.gbads :sys.nds) :variables (*state-version*)
              :except (*opt-hashes* *opt-state-hash* *opt-raster* *opt-raster-check* *trail-said*))
(defconstant nds-state-version 3)
(defun machine-before-save () (units-rest) (setq *state-version* nds-state-version) nil)
(defun machine-before-load () (units-rest) (isa.ndsgx:gx-card-invalidate) (sys.nds::saves-before-load) (setq *state-version* 0) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (state-version-check r nds-state-version))
(defun machine-deterministic-p ()
  "T when DS runs completely on the main thread (--deterministic, --raster 1, no host threads, or 1-thread host)"
  (or (= *opt-deterministic* 1)
      (= *opt-raster* 1)
      (not (build-has :threads-host))
      (= (sched:sched-conc-units-default-p) 0)))

(defun machine-options-check ()
  "the options that would be given for nothing -> 0, or -1 after saying which"
  (cond ((and (= *opt-raster* 1) (= *opt-no-gpu* 1))
         (option-error (host-write-string "--raster 1 draws the 3D engine's picture on the GPU host, and --no-gpu opens none"))
         -1)
        ((and (/= *opt-raster-check* 0) (= *opt-raster* 0))
         (option-error (host-write-string "--raster-check compares the picture --raster 1 draws, and --raster is 0: nothing would be compared"))
         -1)
        (t 0)))

(defun board-open ()
  "the presenter is open: with --raster 1 the 3D engine's picture is drawn on it (kept inline on the main thread)"
  (when (= *opt-raster* 1)
    (setq isa.ndsgx:*gx-card-check* *opt-raster-check*)
    (let ((r (isa.ndsgx:gx-card-open)))
      (unless (= r 0)
        (say 0 "run: no rasterizer on the GPU host (" (dec r) "): the processor draws the 3D picture")))
    (when (= isa.ndsgx:*gx-card* 1)
      (sched:sched-conc-set-deterministic 1)
      (sched:sched-host-set 0)
      (sys.nds::nds-gx-thread-start)))
  0)

(defun machine-size () (+ 256 (* 65536 384)))
(defun machine-title-id () (title-word-code sys.nds::*gamecode*))
(defun board-load ()
  (setq sys.nds::*nds-language* (lang-nds (lang-id)))
  (let ((r (build-case (:services (nds-load-card *opt-image* *opt-bios7*))
                       (t (nds-load-firmware *opt-image* *opt-bios9* *opt-bios7* *opt-firmware*)))))
    (if (and (= r 0) (/= *opt-gba-card* arg-none))
        (nds-load-gba-card *opt-gba-card*)
        r)))
(defun machine-image-optional-p () (build-case (:services nil) (t t)))
(defun board-frame-hash () (nds-frame-hash))
