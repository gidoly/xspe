;;;; kanji.lisp - the BIOS's Kanji font (src/os/ps1/bios/kanji.lisp): the glyphs the boot puts in the ROM and the
;;;; addresses B(51h) Krom2RawAdd gives for them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; With the embedded font bytes absent (0 bytes), and with one charset of
;;;; the wrong size, the boot says so and Krom2RawAdd answers -1. With the
;;;; bytes cmake/ps1.cmake embedded (this test fails without them), each code's
;;;; glyph index (B(53h)
;;;; Krom2Offset) and address are those of [PSXSPX] "BIOS Character Sets"
;;;; (charset 2 from BFC66000h, charset 3 from BFC69D68h, 1Eh bytes a glyph)
;;;; with the font's layout ([OPENBIOSFONT], sjis.c's newBiosTable): the
;;;; first and last code of each charset, the full-width digit 0, the Latin
;;;; A, the hiragana A, and in charset 3 a code before and after a JIS row's
;;;; trail byte 7Fh and the first of the next row; a code sign-extended as a
;;;; 16-bit argument; codes outside both charsets. Each glyph is drawn (#
;;;; a set pixel) and one row word of it checked: the drawings in the golden
;;;; file are the characters each code is.

(in-package :sys.ps1.bios)

(defvar *fails* 0)

(defun want (what got expected)
  (format t "~60A ~8,'0X~:[  WRONG, want ~8,'0X~;~]~%" what got (= got expected) expected)
  (unless (= got expected) (incf *fails*)))

(defun b-call (n a0)
  "B(N) with A0 -> v0"
  (set-reg r-a0 a0) (set-reg r-ra #x80001234)
  (call-b n)
  (reg r-v0))

(defun glyph-row (addr r)
  "row R of the glyph at ROM address ADDR: its two bytes, the first in bits 15-8"
  (logior (ash (ram-read8 (+ (logand addr #x1FFFFFFF) (* 2 r))) 8) (ram-read8 (+ (logand addr #x1FFFFFFF) (* 2 r) 1))))

(defun draw-glyph (addr)
  (dotimes (r 15)
    (let ((w (glyph-row addr r)))
      (format t "    ~{~A~}~%" (loop for b from 15 downto 0 collect (if (logbitp b w) "#" "."))))))

(defun kanji-main ()
  (ps1-reset)
  (let ((n1 *kanji-font1-bytes*) (n2 *kanji-font2-bytes*))
    ;; no embedded font: each charset said, -1
    (setq *kanji-font1-bytes* 0 *kanji-font2-bytes* 0)
    (bios-hardware)
    (want "no font: B(51h)(8260h) Krom2RawAdd" (b-call #x51 #x8260) #xFFFFFFFF)
    (want "no font: B(51h)(889Fh)" (b-call #x51 #x889F) #xFFFFFFFF)
    (if (or (= n1 0) (= n2 0))
        (format t "the font's bytes are not in this build: cmake/ps1.cmake could not fetch them~%")
        (progn
          ;; charset 2 100 bytes long: said with its size, -1 for its codes; charset 3 whole
          (setq *kanji-font1-bytes* 100 *kanji-font2-bytes* n2)
          (bios-hardware)
          (want "a short charset 2: B(51h)(8260h)" (b-call #x51 #x8260) #xFFFFFFFF)
          (want "charset 3 whole: B(51h)(889Fh)" (b-call #x51 #x889F) #xBFC69D68)
          ;; both charsets whole from the embedded bytes
          (setq *kanji-font1-bytes* n1 *kanji-font2-bytes* n2)
          (bios-hardware)
          (loop for (code name index addr row word) in
                '((#x8140 "ideographic space" #x000 #xBFC66000 7 #x0000)
                  (#x824F "full-width digit 0" #x093 #xBFC6713A 1 #x0380)
                  (#x8260 "full-width Latin A" #x09D #xBFC67266 8 #x0FE0)
                  (#x82A0 "hiragana A" #x0D2 #xBFC6789C 2 #x1F00)
                  (#x84BE "box drawing, charset 2's last" #x20B #xBFC69D4A 7 #xFFFC)
                  (#x889F "kanji, charset 3's first" #x000 #xBFC69D68 1 #x7FF8)
                  (#x897E "kanji before trail 7Fh" #x09C #xBFC6AFB0 8 #x2008)
                  (#x8980 "kanji after trail 7Fh" #x09D #xBFC6AFCE 3 #x2FE8)
                  (#x899F "kanji, the next JIS row's first" #x0BC #xBFC6B370 3 #x7E48)
                  (#x9872 "kanji, charset 3's last" #xB94 #xBFC7F8C0 2 #x27FC))
                do (want (format nil "~4,'0X ~A: B(53h) Krom2Offset" code name) (b-call #x53 code) index)
                   (want (format nil "~4,'0X: B(51h) Krom2RawAdd" code) (b-call #x51 code) addr)
                   (want (format nil "~4,'0X: row ~D" code row) (glyph-row addr row) word)
                   (draw-glyph addr))
          (want "FFFF8260h (sign-extended): B(51h)" (b-call #x51 #xFFFF8260) #xBFC67266)
          (loop for code in '(#x8000 #x813F #x84BF #x889E #x9873 #xFFFF)
                do (want (format nil "~4,'0X, in no charset: B(51h)" code) (b-call #x51 code) #xFFFFFFFF))
          (want "8000h: B(53h)" (b-call #x53 #x8000) 0))))
  (format t "~D wrong~%" *fails*)
  nil)

(kanji-main)
