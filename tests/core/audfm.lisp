;;;; audfm.lisp - the audio state's FM voices (src/core/audio/audfm.lisp): scripts of OPL register writes, each hashed.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Eight scripts of our own, each from a reset: 2-op voices in the OPL2's
;;;; mode, the OPL3's eight waveforms, its 4-op connections in both banks,
;;;; rhythm mode, the tremolo and vibrato at both depths, the key scale
;;;; (KSL, KSR, NTS) with instant attacks and EGT, the OPL3's outputs A-D,
;;;; and a sweep of the envelope's rates. A script is triples (WAIT REG V):
;;;; WAIT samples made, then REG written V (FFFEh: a reset; FFFFh: the end of
;;;; script V: its line). Each line: the script, its samples, the FNV-1a of
;;;; every sample's outputs A B C D as s16le. The hashes are those that
;;;; [NUKED-OPL3] (commit 765ec962, OPL3_Generate4Ch with OPL3_WriteReg between
;;;; samples) gives for the same scripts: checked by hand with that library
;;;; outside the tree (docs/audio.md, "Cross-verification"). The first lines
;;;; check the two ROMs made at transpile time against the chip's: their sums
;;;; and FNV-1a hashes are [NUKED-OPL3]'s tables'. lower_audfm runs it as C.

(in-package :core)

(declaim (type u32 *fmt-hash* *fmt-n*))
(defparameter *fmt-hash* 2166136261)
(defparameter *fmt-n* 0)
(defvar *fmt-fm* (make-aud-fm))

(defun fmt-byte (b)
  (declare (type u32 b))
  (setq *fmt-hash* (wrap 32 (* (logxor *fmt-hash* b) 16777619))))

(defun fmt-s16 (s)
  (declare (type s32 s))
  (fmt-byte (logand s #xFF))
  (fmt-byte (logand (ash s -8) #xFF)))

(defun fmt-rom (name rom)
  (declare (type string name) (type (simple-array (unsigned-byte 16) (256)) rom))
  (let ((sum 0))
    (declare (type u32 sum))
    (setq *fmt-hash* 2166136261)
    (dotimes (i 256) (setq sum (+ sum (aref rom i))) (fmt-s16 (aref rom i)))
    (host-write-string name)
    (host-write-string ": sum ")
    (host-write-dec sum)
    (host-write-string ", FNV-1a ")
    (host-write-hex *fmt-hash* 8)
    (host-newline)))

(declaim (type (simple-array (unsigned-byte 32) (2757)) *fmt-script*) (type aud-fm *fmt-fm*))
(defparameter *fmt-script*
  (make-array 2757 :element-type '(unsigned-byte 32) :initial-contents '(
    0 #xFFFE #x0 0 #x20 #x1 0 #x23 #x1 0 #x40 #x10 0 #x43 #x0 0 #x60 #xF0 0 #x63 #xF0 0 #x80 #x77 0 #x83 #x77
    0 #xE0 #x0 0 #xE3 #x0 0 #xC0 #xE 0 #x21 #x2 0 #x24 #x4 0 #x41 #x5 0 #x44 #x2 0 #x61 #xA3 0 #x64 #x84
    0 #x81 #x25 0 #x84 #x48 0 #xE1 #x0 0 #xE4 #x0 0 #xC1 #x7 0 #xA0 #x98 0 #xB0 #x31 0 #xA1 #x41 0 #xB1 #x2D
    2400 #xA0 #x98 0 #xB0 #x11 1200 #xA1 #x41 0 #xB1 #xD 2000 #xFFFF #x1 0 #xFFFE #x0 0 #x105 #x1 0 #x20 #x21
    0 #x23 #x1 0 #x40 #x18 0 #x43 #x4 0 #x60 #xF4 0 #x63 #xF2 0 #x80 #x36 0 #x83 #x46 0 #xE0 #x7 0 #xE3 #x0
    0 #xC0 #x31 0 #x21 #x21 0 #x24 #x1 0 #x41 #x19 0 #x44 #x4 0 #x61 #xF4 0 #x64 #xF2 0 #x81 #x36 0 #x84 #x46
    0 #xE1 #x6 0 #xE4 #x1 0 #xC1 #x33 0 #x22 #x21 0 #x25 #x1 0 #x42 #x1A 0 #x45 #x4 0 #x62 #xF4 0 #x65 #xF2
    0 #x82 #x36 0 #x85 #x46 0 #xE2 #x5 0 #xE5 #x2 0 #xC2 #x31 0 #x28 #x21 0 #x2B #x1 0 #x48 #x1B 0 #x4B #x4
    0 #x68 #xF4 0 #x6B #xF2 0 #x88 #x36 0 #x8B #x46 0 #xE8 #x4 0 #xEB #x3 0 #xC3 #x33 0 #x29 #x21 0 #x2C #x1
    0 #x49 #x1C 0 #x4C #x4 0 #x69 #xF4 0 #x6C #xF2 0 #x89 #x36 0 #x8C #x46 0 #xE9 #x3 0 #xEC #x4 0 #xC4 #x31
    0 #x2A #x21 0 #x2D #x1 0 #x4A #x1D 0 #x4D #x4 0 #x6A #xF4 0 #x6D #xF2 0 #x8A #x36 0 #x8D #x46 0 #xEA #x2
    0 #xED #x5 0 #xC5 #x33 0 #x30 #x21 0 #x33 #x1 0 #x50 #x1E 0 #x53 #x4 0 #x70 #xF4 0 #x73 #xF2 0 #x90 #x36
    0 #x93 #x46 0 #xF0 #x1 0 #xF3 #x6 0 #xC6 #x31 0 #x31 #x21 0 #x34 #x1 0 #x51 #x1F 0 #x54 #x4 0 #x71 #xF4
    0 #x74 #xF2 0 #x91 #x36 0 #x94 #x46 0 #xF1 #x0 0 #xF4 #x7 0 #xC7 #x33 0 #xA0 #x0 0 #xB0 #x2D 0 #xA1 #x25
    0 #xB1 #x31 0 #xA2 #x4A 0 #xB2 #x35 0 #xA3 #x6F 0 #xB3 #x2D 0 #xA4 #x94 0 #xB4 #x31 0 #xA5 #xB9 0 #xB5 #x35
    0 #xA6 #xDE 0 #xB6 #x2D 0 #xA7 #x3 0 #xB7 #x32 150 #xA0 #x0 0 #xB0 #xD 150 #xA1 #x25 0 #xB1 #x11 150 #xA2 #x4A
    0 #xB2 #x15 150 #xA3 #x6F 0 #xB3 #xD 150 #xA4 #x94 0 #xB4 #x11 150 #xA5 #xB9 0 #xB5 #x15 150 #xA6 #xDE
    0 #xB6 #xD 150 #xA7 #x3 0 #xB7 #x12 1500 #xFFFF #x2 0 #xFFFE #x0 0 #x105 #x1 0 #x104 #x3F 0 #x20 #x1
    0 #x23 #x2 0 #x40 #x12 0 #x43 #x8 0 #x60 #xF3 0 #x63 #xE4 0 #x80 #x45 0 #x83 #x34 0 #xE0 #x0 0 #xE3 #x1
    0 #xC0 #x36 0 #x28 #x3 0 #x2B #x1 0 #x48 #xC 0 #x4B #x0 0 #x68 #xD5 0 #x6B #xF2 0 #x88 #x56 0 #x8B #x27
    0 #xE8 #x2 0 #xEB #x0 0 #xC3 #x30 0 #xA0 #xA0 0 #xB0 #x31 0 #x21 #x1 0 #x24 #x2 0 #x41 #x12 0 #x44 #x8
    0 #x61 #xF3 0 #x64 #xE4 0 #x81 #x45 0 #x84 #x34 0 #xE1 #x0 0 #xE4 #x1 0 #xC1 #x30 0 #x29 #x3 0 #x2C #x1
    0 #x49 #xC 0 #x4C #x0 0 #x69 #xD5 0 #x6C #xF2 0 #x89 #x56 0 #x8C #x27 0 #xE9 #x2 0 #xEC #x0 0 #xC4 #x31
    0 #xA1 #xC8 0 #xB1 #x31 0 #x22 #x1 0 #x25 #x2 0 #x42 #x12 0 #x45 #x8 0 #x62 #xF3 0 #x65 #xE4 0 #x82 #x45
    0 #x85 #x34 0 #xE2 #x0 0 #xE5 #x1 0 #xC2 #x31 0 #x2A #x3 0 #x2D #x1 0 #x4A #xC 0 #x4D #x0 0 #x6A #xD5
    0 #x6D #xF2 0 #x8A #x56 0 #x8D #x27 0 #xEA #x2 0 #xED #x0 0 #xC5 #x30 0 #xA2 #xF0 0 #xB2 #x31 0 #x120 #x1
    0 #x123 #x2 0 #x140 #x12 0 #x143 #x8 0 #x160 #xF3 0 #x163 #xE4 0 #x180 #x45 0 #x183 #x34 0 #x1E0 #x0
    0 #x1E3 #x1 0 #x1C0 #x36 0 #x128 #x3 0 #x12B #x1 0 #x148 #xC 0 #x14B #x0 0 #x168 #xD5 0 #x16B #xF2
    0 #x188 #x56 0 #x18B #x27 0 #x1E8 #x2 0 #x1EB #x0 0 #x1C3 #x31 0 #x1A0 #xA0 0 #x1B0 #x31 0 #x121 #x1
    0 #x124 #x2 0 #x141 #x12 0 #x144 #x8 0 #x161 #xF3 0 #x164 #xE4 0 #x181 #x45 0 #x184 #x34 0 #x1E1 #x0
    0 #x1E4 #x1 0 #x1C1 #x31 0 #x129 #x3 0 #x12C #x1 0 #x149 #xC 0 #x14C #x0 0 #x169 #xD5 0 #x16C #xF2
    0 #x189 #x56 0 #x18C #x27 0 #x1E9 #x2 0 #x1EC #x0 0 #x1C4 #x30 0 #x1A1 #xC8 0 #x1B1 #x31 0 #x122 #x1
    0 #x125 #x2 0 #x142 #x12 0 #x145 #x8 0 #x162 #xF3 0 #x165 #xE4 0 #x182 #x45 0 #x185 #x34 0 #x1E2 #x0
    0 #x1E5 #x1 0 #x1C2 #x31 0 #x12A #x3 0 #x12D #x1 0 #x14A #xC 0 #x14D #x0 0 #x16A #xD5 0 #x16D #xF2
    0 #x18A #x56 0 #x18D #x27 0 #x1EA #x2 0 #x1ED #x0 0 #x1C5 #x31 0 #x1A2 #xF0 0 #x1B2 #x31 600 #xA0 #xA0
    0 #xB0 #x11 600 #xA1 #xC8 0 #xB1 #x11 600 #xA2 #xF0 0 #xB2 #x11 600 #x1A0 #xA0 0 #x1B0 #x11 600 #x1A1 #xC8
    0 #x1B1 #x11 600 #x1A2 #xF0 0 #x1B2 #x11 1500 #x104 #x5 0 #xA1 #x0 0 #xB1 #x36 1000 #xFFFF #x3 0 #xFFFE #x0
    0 #x30 #x0 0 #x33 #x0 0 #x50 #xB 0 #x53 #x0 0 #x70 #xA8 0 #x73 #xD6 0 #x90 #x4C 0 #x93 #x4F 0 #xF0 #x0
    0 #xF3 #x0 0 #xC6 #x0 0 #x31 #xC 0 #x34 #x12 0 #x51 #x0 0 #x54 #x0 0 #x71 #xF6 0 #x74 #xF7 0 #x91 #x8
    0 #x94 #x68 0 #xF1 #x0 0 #xF4 #x0 0 #xC7 #x0 0 #x32 #x4 0 #x35 #x1 0 #x52 #x0 0 #x55 #x0 0 #x72 #xF7
    0 #x75 #xF7 0 #x92 #x8 0 #x95 #x8 0 #xF2 #x0 0 #xF5 #x0 0 #xC8 #x0 0 #xA6 #x58 0 #xB6 #x9 0 #xA7 #x58
    0 #xB7 #xD 0 #xA8 #xE5 0 #xB8 #x11 0 #xBD #x20 10 #xBD #x3F 1500 #xBD #x20 300 #xBD #x31 900 #xBD #x2A
    900 #xBD #x24 1200 #xBD #x0 500 #xFFFF #x4 0 #xFFFE #x0 0 #x20 #xE1 0 #x23 #xC1 0 #x40 #x20 0 #x43 #x0
    0 #x60 #xF0 0 #x63 #xF0 0 #x80 #x0 0 #x83 #x0 0 #xE0 #x0 0 #xE3 #x0 0 #xC0 #x1 0 #x21 #x61 0 #x24 #x41
    0 #x41 #x3F 0 #x44 #x0 0 #x61 #xF0 0 #x64 #xF0 0 #x81 #x0 0 #x84 #x0 0 #xE1 #x0 0 #xE4 #x0 0 #xC1 #x1
    0 #xA0 #xB0 0 #xB0 #x36 0 #xA1 #xB0 0 #xB1 #x36 9000 #xBD #xC0 9000 #xBD #x40 9000 #xFFFF #x5 0 #xFFFE #x0
    0 #x8 #x40 0 #x20 #x10 0 #x23 #x10 0 #x40 #x8 0 #x43 #xC0 0 #x60 #xF0 0 #x63 #xF0 0 #x80 #x9 0 #x83 #x23
    0 #xE0 #x0 0 #xE3 #x0 0 #xC0 #x0 0 #x21 #x31 0 #x24 #x31 0 #x41 #x48 0 #x44 #x80 0 #x61 #xF1 0 #x64 #xF5
    0 #x81 #x18 0 #x84 #x24 0 #xE1 #x0 0 #xE4 #x0 0 #xC1 #x2 0 #x22 #x12 0 #x25 #x12 0 #x42 #x88 0 #x45 #x40
    0 #x62 #xF2 0 #x65 #xFA 0 #x82 #x27 0 #x85 #x25 0 #xE2 #x0 0 #xE5 #x0 0 #xC2 #x4 0 #x28 #x33 0 #x2B #x33
    0 #x48 #xC8 0 #x4B #x0 0 #x68 #xF3 0 #x6B #xFF 0 #x88 #x36 0 #x8B #x26 0 #xE8 #x0 0 #xEB #x0 0 #xC3 #x6
    0 #x29 #x14 0 #x2C #x14 0 #x49 #x8 0 #x4C #xC0 0 #x69 #xF4 0 #x6C #xF4 0 #x89 #x45 0 #x8C #x27 0 #xE9 #x0
    0 #xEC #x0 0 #xC4 #x8 0 #x2A #x35 0 #x2D #x35 0 #x4A #x48 0 #x4D #x80 0 #x6A #xF5 0 #x6D #xF9 0 #x8A #x54
    0 #x8D #x28 0 #xEA #x0 0 #xED #x0 0 #xC5 #xA 0 #x30 #x16 0 #x33 #x16 0 #x50 #x88 0 #x53 #x40 0 #x70 #xF6
    0 #x73 #xFE 0 #x90 #x63 0 #x93 #x29 0 #xF0 #x0 0 #xF3 #x0 0 #xC6 #xC 0 #x31 #x37 0 #x34 #x30 0 #x51 #xC8
    0 #x54 #x0 0 #x71 #xF7 0 #x74 #xF3 0 #x91 #x72 0 #x94 #x2A 0 #xF1 #x0 0 #xF4 #x0 0 #xC7 #xE 0 #x32 #x18
    0 #x35 #x11 0 #x52 #x8 0 #x55 #xC0 0 #x72 #xF8 0 #x75 #xF8 0 #x92 #x81 0 #x95 #x2B 0 #xF2 #x0 0 #xF5 #x0
    0 #xC8 #x0 0 #xA0 #xFF 0 #xB0 #x23 0 #xA1 #xC3 0 #xB1 #x27 0 #xA2 #x87 0 #xB2 #x2B 0 #xA3 #x4B 0 #xB3 #x2F
    0 #xA4 #xF 0 #xB4 #x33 0 #xA5 #xD3 0 #xB5 #x36 0 #xA6 #x97 0 #xB6 #x3A 0 #xA7 #x5B 0 #xB7 #x3E 0 #xA8 #x1F
    0 #xB8 #x22 700 #xA0 #xFF 0 #xB0 #x3 700 #xA1 #xC3 0 #xB1 #x7 700 #xA2 #x87 0 #xB2 #xB 700 #xA3 #x4B
    0 #xB3 #xF 700 #xA4 #xF 0 #xB4 #x13 700 #xA5 #xD3 0 #xB5 #x16 700 #xA6 #x97 0 #xB6 #x1A 700 #xA7 #x5B
    0 #xB7 #x1E 700 #xA8 #x1F 0 #xB8 #x2 0 #x8 #x0 50 #xA0 #xFF 0 #xB0 #x3C 50 #xA1 #x59 0 #xB1 #x39 50 #xA2 #xB3
    0 #xB2 #x35 50 #xA3 #xD 0 #xB3 #x32 50 #xA4 #x67 0 #xB4 #x2E 50 #xA5 #xC1 0 #xB5 #x2A 50 #xA6 #x1B 0 #xB6 #x27
    50 #xA7 #x75 0 #xB7 #x23 50 #xA8 #xCF 0 #xB8 #x3F 3000 #xFFFF #x6 0 #xFFFE #x0 0 #x105 #x1 0 #x120 #x21
    0 #x123 #x21 0 #x140 #x20 0 #x143 #x0 0 #x160 #xF2 0 #x163 #xF2 0 #x180 #x33 0 #x183 #x33 0 #x1E0 #x0
    0 #x1E3 #x3 0 #x1C0 #x10 0 #x1A0 #x50 0 #x1B0 #x31 0 #x121 #x21 0 #x124 #x21 0 #x141 #x20 0 #x144 #x0
    0 #x161 #xF2 0 #x164 #xF2 0 #x181 #x33 0 #x184 #x33 0 #x1E1 #x1 0 #x1E4 #x4 0 #x1C1 #x22 0 #x1A1 #x64
    0 #x1B1 #x31 0 #x122 #x21 0 #x125 #x21 0 #x142 #x20 0 #x145 #x0 0 #x162 #xF2 0 #x165 #xF2 0 #x182 #x33
    0 #x185 #x33 0 #x1E2 #x2 0 #x1E5 #x5 0 #x1C2 #x44 0 #x1A2 #x78 0 #x1B2 #x31 0 #x128 #x21 0 #x12B #x21
    0 #x148 #x20 0 #x14B #x0 0 #x168 #xF2 0 #x16B #xF2 0 #x188 #x33 0 #x18B #x33 0 #x1E8 #x3 0 #x1EB #x6
    0 #x1C3 #x86 0 #x1A3 #x8C 0 #x1B3 #x31 0 #x129 #x21 0 #x12C #x21 0 #x149 #x20 0 #x14C #x0 0 #x169 #xF2
    0 #x16C #xF2 0 #x189 #x33 0 #x18C #x33 0 #x1E9 #x4 0 #x1EC #x7 0 #x1C4 #x10 0 #x1A4 #xA0 0 #x1B4 #x31
    0 #x12A #x21 0 #x12D #x21 0 #x14A #x20 0 #x14D #x0 0 #x16A #xF2 0 #x16D #xF2 0 #x18A #x33 0 #x18D #x33
    0 #x1EA #x5 0 #x1ED #x0 0 #x1C5 #x22 0 #x1A5 #xB4 0 #x1B5 #x31 0 #x130 #x21 0 #x133 #x21 0 #x150 #x20
    0 #x153 #x0 0 #x170 #xF2 0 #x173 #xF2 0 #x190 #x33 0 #x193 #x33 0 #x1F0 #x6 0 #x1F3 #x1 0 #x1C6 #x44
    0 #x1A6 #xC8 0 #x1B6 #x31 0 #x131 #x21 0 #x134 #x21 0 #x151 #x20 0 #x154 #x0 0 #x171 #xF2 0 #x174 #xF2
    0 #x191 #x33 0 #x194 #x33 0 #x1F1 #x7 0 #x1F4 #x2 0 #x1C7 #x86 0 #x1A7 #xDC 0 #x1B7 #x31 0 #x132 #x21
    0 #x135 #x21 0 #x152 #x20 0 #x155 #x0 0 #x172 #xF2 0 #x175 #xF2 0 #x192 #x33 0 #x195 #x33 0 #x1F2 #x0
    0 #x1F5 #x3 0 #x1C8 #x10 0 #x1A8 #xF0 0 #x1B8 #x31 2000 #x1C2 #xF1 500 #x1C3 #x0 500 #x105 #x0 500 #x1C4 #xF0
    800 #xFFFF #x7 0 #xFFFE #x0 0 #x20 #x1 0 #x23 #x1 0 #x40 #x3F 0 #x43 #x0 0 #x60 #xFF 0 #x63 #xF 0 #x80 #xFF
    0 #x83 #x50 0 #xE0 #x0 0 #xE3 #x0 0 #xC0 #x1 0 #xA0 #x0 0 #xB0 #x32 300 #xA0 #x0 0 #xB0 #x12 0 #x21 #x1
    0 #x24 #x11 0 #x41 #x3F 0 #x44 #x0 0 #x61 #xFF 0 #x64 #x1E 0 #x81 #xFF 0 #x84 #x41 0 #xE1 #x0 0 #xE4 #x0
    0 #xC1 #x1 0 #xA1 #x0 0 #xB1 #x32 320 #xA1 #x0 0 #xB1 #x12 0 #x22 #x1 0 #x25 #x1 0 #x42 #x3F 0 #x45 #x0
    0 #x62 #xFF 0 #x65 #x2D 0 #x82 #xFF 0 #x85 #x72 0 #xE2 #x0 0 #xE5 #x0 0 #xC2 #x1 0 #xA2 #x0 0 #xB2 #x32
    340 #xA2 #x0 0 #xB2 #x12 0 #x28 #x1 0 #x2B #x11 0 #x48 #x3F 0 #x4B #x0 0 #x68 #xFF 0 #x6B #x3C 0 #x88 #xFF
    0 #x8B #x63 0 #xE8 #x0 0 #xEB #x0 0 #xC3 #x1 0 #xA3 #x0 0 #xB3 #x32 360 #xA3 #x0 0 #xB3 #x12 0 #x29 #x1
    0 #x2C #x1 0 #x49 #x3F 0 #x4C #x0 0 #x69 #xFF 0 #x6C #x4B 0 #x89 #xFF 0 #x8C #x14 0 #xE9 #x0 0 #xEC #x0
    0 #xC4 #x1 0 #xA4 #x0 0 #xB4 #x32 380 #xA4 #x0 0 #xB4 #x12 0 #x2A #x1 0 #x2D #x11 0 #x4A #x3F 0 #x4D #x0
    0 #x6A #xFF 0 #x6D #x5A 0 #x8A #xFF 0 #x8D #x5 0 #xEA #x0 0 #xED #x0 0 #xC5 #x1 0 #xA5 #x0 0 #xB5 #x32
    400 #xA5 #x0 0 #xB5 #x12 0 #x30 #x1 0 #x33 #x1 0 #x50 #x3F 0 #x53 #x0 0 #x70 #xFF 0 #x73 #x69 0 #x90 #xFF
    0 #x93 #x36 0 #xF0 #x0 0 #xF3 #x0 0 #xC6 #x1 0 #xA6 #x0 0 #xB6 #x32 420 #xA6 #x0 0 #xB6 #x12 0 #x31 #x1
    0 #x34 #x11 0 #x51 #x3F 0 #x54 #x0 0 #x71 #xFF 0 #x74 #x78 0 #x91 #xFF 0 #x94 #x27 0 #xF1 #x0 0 #xF4 #x0
    0 #xC7 #x1 0 #xA7 #x0 0 #xB7 #x32 440 #xA7 #x0 0 #xB7 #x12 0 #x32 #x1 0 #x35 #x1 0 #x52 #x3F 0 #x55 #x0
    0 #x72 #xFF 0 #x75 #x87 0 #x92 #xFF 0 #x95 #xD8 0 #xF2 #x0 0 #xF5 #x0 0 #xC8 #x1 0 #xA8 #x0 0 #xB8 #x32
    460 #xA8 #x0 0 #xB8 #x12 0 #x20 #x1 0 #x23 #x11 0 #x40 #x3F 0 #x43 #x0 0 #x60 #xFF 0 #x63 #x96 0 #x80 #xFF
    0 #x83 #xC9 0 #xE0 #x0 0 #xE3 #x0 0 #xC0 #x1 0 #xA0 #x0 0 #xB0 #x32 480 #xA0 #x0 0 #xB0 #x12 0 #x21 #x1
    0 #x24 #x1 0 #x41 #x3F 0 #x44 #x0 0 #x61 #xFF 0 #x64 #xA5 0 #x81 #xFF 0 #x84 #xFA 0 #xE1 #x0 0 #xE4 #x0
    0 #xC1 #x1 0 #xA1 #x0 0 #xB1 #x32 500 #xA1 #x0 0 #xB1 #x12 0 #x22 #x1 0 #x25 #x11 0 #x42 #x3F 0 #x45 #x0
    0 #x62 #xFF 0 #x65 #xB4 0 #x82 #xFF 0 #x85 #xEB 0 #xE2 #x0 0 #xE5 #x0 0 #xC2 #x1 0 #xA2 #x0 0 #xB2 #x32
    520 #xA2 #x0 0 #xB2 #x12 0 #x28 #x1 0 #x2B #x1 0 #x48 #x3F 0 #x4B #x0 0 #x68 #xFF 0 #x6B #xC3 0 #x88 #xFF
    0 #x8B #x9C 0 #xE8 #x0 0 #xEB #x0 0 #xC3 #x1 0 #xA3 #x0 0 #xB3 #x32 540 #xA3 #x0 0 #xB3 #x12 0 #x29 #x1
    0 #x2C #x11 0 #x49 #x3F 0 #x4C #x0 0 #x69 #xFF 0 #x6C #xD2 0 #x89 #xFF 0 #x8C #x8D 0 #xE9 #x0 0 #xEC #x0
    0 #xC4 #x1 0 #xA4 #x0 0 #xB4 #x32 560 #xA4 #x0 0 #xB4 #x12 0 #x2A #x1 0 #x2D #x1 0 #x4A #x3F 0 #x4D #x0
    0 #x6A #xFF 0 #x6D #xE1 0 #x8A #xFF 0 #x8D #xBE 0 #xEA #x0 0 #xED #x0 0 #xC5 #x1 0 #xA5 #x0 0 #xB5 #x32
    580 #xA5 #x0 0 #xB5 #x12 0 #x30 #x1 0 #x33 #x11 0 #x50 #x3F 0 #x53 #x0 0 #x70 #xFF 0 #x73 #xF0 0 #x90 #xFF
    0 #x93 #xAF 0 #xF0 #x0 0 #xF3 #x0 0 #xC6 #x1 0 #xA6 #x0 0 #xB6 #x32 600 #xA6 #x0 0 #xB6 #x12 4000 #xFFFF #x8
    )))

(defun fmt-run ()
  (let ((n (floor 2757 3)))
    (declare (type u32 n))
    (dotimes (k n)
      (let ((wait (aref *fmt-script* (* 3 k))) (reg (aref *fmt-script* (+ 1 (* 3 k)))) (v (aref *fmt-script* (+ 2 (* 3 k)))))
        (declare (type u32 wait reg v))
        (dotimes (i wait)
          (aud-fm-sample *fmt-fm* 36)
          (dotimes (o 4) (fmt-s16 (aref (aud-fm-outs *fmt-fm*) o)))
          (setq *fmt-n* (+ *fmt-n* 1)))
        (cond ((= reg #xFFFE) (aud-fm-reset *fmt-fm*) (setq *fmt-hash* 2166136261 *fmt-n* 0))
              ((= reg #xFFFF)
               (host-write-string "script ")
               (host-write-dec v)
               (host-write-string ": ")
               (host-write-dec *fmt-n*)
               (host-write-string " samples, FNV-1a ")
               (host-write-hex *fmt-hash* 8)
               (host-newline))
              (t (aud-fm-write *fmt-fm* reg v)))))))

(define-entry main "main" ()
  (fmt-rom "logsin" *aud-fm-logsin*)
  (fmt-rom "exp" *aud-fm-exp*)
  (fmt-run))

#-ctil (main)
