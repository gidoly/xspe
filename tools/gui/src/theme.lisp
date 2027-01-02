;;;; theme.lisp - declarative colour tokens and console palettes for the flat Console OS.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every theme and console colour is declared once at compile time and lowered by ctil to
;;;; static typed arrays with zero runtime allocation. Palette values match xspe-ux-mockup v9.
(in-package :gui.xmb)

(defconstant theme-daylight 0)
(defconstant theme-plum 1)
(defconstant theme-os-dark 2)
(defconstant theme-os-light 3)
(defconstant theme-hc 4)
(defconstant theme-total 5)

;;; Declarative theme token table: each symbol becomes a compile-time slot index (0..N-1)
;;; and DEFTHEMES lowers all themes into one flat static (simple-array u32 (*)) table.
(defmacro defthemes ((&rest tokens) &rest themes)
  (let ((stride (length tokens))
        (flat nil))
    (dolist (th themes)
      (let ((plist (cdr th)))
        (dolist (tok tokens)
          (let ((hex (getf plist tok)))
            (unless hex (error "theme ~A missing token ~A" (car th) tok))
            (push (logior #xFF000000
                          (ash (ldb (byte 8 0) hex) 16)
                          (logand hex #xFF00)
                          (ldb (byte 8 16) hex))
                  flat)))))
    `(progn
       (defconstant +theme-stride+ ,stride)
       ,@(loop for tok in tokens for i from 0
               collect `(defconstant ,(intern (format nil "TH-~A" (symbol-name tok))) ,i))
       (declaim (type (simple-array u32 (,(* stride (length themes)))) *theme-table*))
       (defparameter *theme-table*
         (make-array ,(* stride (length themes)) :element-type 'u32
                     :initial-contents ',(nreverse flat))))))

(defthemes (:outer :status :top :top-band :bottom :surface :surface-alt
            :slot-empty :slot-border :ink :ink-soft :ink-dim
            :plum :cyan :emerald :cerulean :amber :violet
            :border :border-strong :cursor :cta-bg :cta-ink :footer
            :ok-bg :ok-ink :bld-bg :bld-ink :err-bg :err-ink)
  (daylight
   :outer #xD4D9E0 :status #xE9EEF3 :top #xF6F8FB :top-band #xEDF2F7
   :bottom #xE8EDF3 :surface #xFFFFFF :surface-alt #xDDE4EC
   :slot-empty #xDFE6EE :slot-border #xC5D0DC
   :ink #x1B1322 :ink-soft #x4E4658 :ink-dim #x5F576A
   :plum #x66003B :cyan #x007EB5 :emerald #x0B7A20 :cerulean #x1469B8
   :amber #xA36200 :violet #x5A36B0
   :border #xB8C4D2 :border-strong #x7B8CA0 :cursor #x007EB5
   :cta-bg #x0074A8 :cta-ink #xFFFFFF :footer #xF3F6FA
   :ok-bg #xDAF5DF :ok-ink #x0A6B1B :bld-bg #xFCECC4 :bld-ink #x854800
   :err-bg #xFDE2E2 :err-ink #x991B1B)
  (plum
   :outer #x090307 :status #x140510 :top #x1F0918 :top-band #x280C20
   :bottom #x170612 :surface #x2A0F22 :surface-alt #x38152D
   :slot-empty #x220B1B :slot-border #x421A36
   :ink #xFAF5F8 :ink-soft #xC9B0C2 :ink-dim #xB394A9
   :plum #xE0469C :cyan #x25EBFF :emerald #x11CE35 :cerulean #x3AAEFF
   :amber #xE6B822 :violet #x956AE8
   :border #x4A203E :border-strong #x6E345D :cursor #x25EBFF
   :cta-bg #xA31C68 :cta-ink #xFFFFFF :footer #x220A1B
   :ok-bg #x123820 :ok-ink #x5AF07D :bld-bg #x3D2B10 :bld-ink #xF5C84C
   :err-bg #x4A1525 :err-ink #xFF8FA3)
  (os-dark
   :outer #x141416 :status #x1A1A1E :top #x222226 :top-band #x2A2A2F
   :bottom #x1C1C20 :surface #x2A2A2F :surface-alt #x36363C
   :slot-empty #x222227 :slot-border #x2E2E34
   :ink #xF5F5F7 :ink-soft #xB8B8C0 :ink-dim #x9E9EA8
   :plum #x38D6CE :cyan #x38D6CE :emerald #x34D17B :cerulean #x4DB8FF
   :amber #xE6B03A :violet #x9A82E8
   :border #x383840 :border-strong #x54545E :cursor #x2EE6D6
   :cta-bg #x0A7285 :cta-ink #xFFFFFF :footer #x18181C
   :ok-bg #x163424 :ok-ink #x52E392 :bld-bg #x3B2D14 :bld-ink #xF2C25B
   :err-bg #x3E1B24 :err-ink #xFF8A9A)
  (os-light
   :outer #xD4DED8 :status #xE5EFE9 :top #xF5FAF7 :top-band #xE8F3EC
   :bottom #xE6F0EA :surface #xFFFFFF :surface-alt #xD8E7DE
   :slot-empty #xDCE9E1 :slot-border #xBDD2C5
   :ink #x132119 :ink-soft #x43594C :ink-dim #x4C6255
   :plum #x167A4B :cyan #x167A4B :emerald #x167A4B :cerulean #x1B8A5A
   :amber #xC98100 :violet #x5E54A8
   :border #xC1D4C8 :border-strong #x9AB8A6 :cursor #x168A54
   :cta-bg #x167A4B :cta-ink #xFFFFFF :footer #xEEF6F1
   :ok-bg #xD6F2E0 :ok-ink #x0D6339 :bld-bg #xFCECC4 :bld-ink #x854800
   :err-bg #xFDE2E2 :err-ink #x991B1B)
  (high-contrast
   :outer #xFFFFFF :status #xFFFFFF :top #xFFFFFF :top-band #xFFFFFF
   :bottom #xF4F4F4 :surface #xFFFFFF :surface-alt #xE8E8E8
   :slot-empty #xEEEEEE :slot-border #x000000
   :ink #x000000 :ink-soft #x000000 :ink-dim #x1F1F1F
   :plum #x4D002D :cyan #x004B73 :emerald #x005A14 :cerulean #x004488
   :amber #x6E3D00 :violet #x361A7D
   :border #x000000 :border-strong #x000000 :cursor #x004B73
   :cta-bg #x004B73 :cta-ink #xFFFFFF :footer #xFFFFFF
   :ok-bg #xDAF5DF :ok-ink #x004D0E :bld-bg #xFFF2CC :bld-ink #x5C3300
   :err-bg #xFFD6D6 :err-ink #x7A0000))

(declaim (type u32 *os-prefs* *cur-theme* *cur-vision* *cur-motion* *cur-tscale*))
(defparameter *os-prefs* 0)             ; bitmask from (host-ui-prefs): bit0=dark, bit1=hc, bit2=reduce-motion, 8..15=scale%
(defparameter *cur-theme* 0)            ; resolved concrete palette 0..4 (theme-daylight..theme-hc)
(defparameter *cur-vision* 0)           ; 0=default, 1=high-contrast, 2=deuteranopia (Okabe-Ito), 3=tritanopia
(defparameter *cur-motion* 0)           ; 0=auto (OS), 1=reduced (instant), 2=slow (2x)
(defparameter *cur-tscale* 0)           ; 0=auto (OS), 1=100%, 2=115%, 3=130%

(defun resolve-theme (setting)
  "Map ui.theme SETTING (0=Auto OS, 1=Daylight, 2=Plum, 3=OS Dark, 4=OS Light, 5=High Contrast) to 0..4."
  (declare (type u32 setting))
  (cond ((= *cur-vision* 1) theme-hc)
        ((= setting 0)
         (cond ((/= 0 (logand *os-prefs* ui-pref-contrast)) theme-hc)
               ((/= 0 (logand *os-prefs* ui-pref-dark)) theme-os-dark)
               (t theme-daylight)))
        ((<= setting theme-total) (- setting 1))
        (t theme-daylight)))

(defun resolve-motion-scale ()
  "Animation duration multiplier: 0.0 for Reduced Motion (setting or OS), 2.0 for Slow, 1.0 default."
  (cond ((= *cur-motion* 1) 0d0)
        ((= *cur-motion* 2) 2d0)
        ((/= 0 (logand *os-prefs* ui-pref-reduced-motion)) 0d0)
        (t 1d0)))

(defun resolve-text-scale ()
  "Text and row scale factor: 1.00, 1.15, or 1.30 (from ui.textscale or OS TextScaleFactor / GTK DPI)."
  (case *cur-tscale*
    (1 1d0)
    (2 1.15d0)
    (3 1.30d0)
    (t
      (let ((pct (ldb (byte 8 8) *os-prefs*)))
        (declare (type u32 pct))
        (cond ((>= pct 125) 1.30d0)
              ((>= pct 110) 1.15d0)
              (t 1d0))))))

(defun th (tok)
  "Look up colour token TOK for the active theme *CUR-THEME* and colour-vision palette *CUR-VISION*."
  (declare (type u32 tok))
  (cond
    ;; Okabe-Ito Deuteranopia / Protanopia accessible palette (xspe-ux-mockup styles.css)
    ((= *cur-vision* 2)
     (cond ((or (= tok th-cursor) (= tok th-cta-bg) (= tok th-emerald) (= tok th-ok-ink)) (rgb #x0072B2))
           ((or (= tok th-amber) (= tok th-bld-ink)) (rgb #xE69F00))
           ((= tok th-plum) (rgb #xCC79A7))
           ((= tok th-violet) (rgb #x56B4E9))
           (t (let ((tidx (if (< *cur-theme* theme-total) *cur-theme* 0)))
                (declare (type u32 tidx))
                (aref *theme-table* (+ (* tidx +theme-stride+) tok))))))
    ;; Tritanopia accessible palette (xspe-ux-mockup styles.css)
    ((= *cur-vision* 3)
     (cond ((= tok th-cursor) (rgb #xD55E00))
           ((= tok th-cta-bg) (rgb #xB84200))
           ((or (= tok th-emerald) (= tok th-ok-ink) (= tok th-cyan)) (rgb #x009E73))
           ((or (= tok th-amber) (= tok th-bld-ink)) (rgb #xCC79A7))
           (t (let ((tidx (if (< *cur-theme* theme-total) *cur-theme* 0)))
                (declare (type u32 tidx))
                (aref *theme-table* (+ (* tidx +theme-stride+) tok))))))
    (t
     (let ((tidx (if (< *cur-theme* theme-total) *cur-theme* 0)))
       (declare (type u32 tidx))
       (aref *theme-table* (+ (* tidx +theme-stride+) tok))))))

(defun theme-dark-p ()
  "1 when the active theme is a dark palette (Plum Dark or OS Dark)."
  (if (or (= *cur-theme* theme-plum) (= *cur-theme* theme-os-dark)) 1 0))

(defun theme-hc-p ()
  "1 when High Contrast mode is active (2px borders)."
  (if (or (= *cur-theme* theme-hc) (= *cur-vision* 1)) 1 0))

;;; Declarative console tile art palette (from xspe-ux-mockup CONSOLE_PALETTES)
(defmacro defpalettes (&rest hexes)
  `(progn
     (defconstant +console-pal-n+ ,(length hexes))
     (declaim (type (simple-array u32 (,(length hexes))) *console-pal*))
     (defparameter *console-pal*
       (make-array ,(length hexes) :element-type 'u32
                   :initial-contents ',(mapcar (lambda (c)
                                                 (logior #xFF000000
                                                         (ash (ldb (byte 8 0) c) 16)
                                                         (logand c #xFF00)
                                                         (ldb (byte 8 16) c)))
                                               hexes)))))

(defpalettes
  #x7D2063  ; 0 Switch (plum)
  #x1E4F8A  ; 1 PS3 (deep royal blue)
  #x2F388C  ; 2 PS2 (indigo)
  #x5A5369  ; 3 PS1 (slate violet)
  #x0E7899  ; 4 Wii (teal cyan)
  #x19733F  ; 5 N64 (emerald)
  #x563996  ; 6 GameCube (violet)
  #x8C225D  ; 7 GBA (magenta)
  #xA32E4F  ; 8 3DS (crimson rose)
  #xB0481E  ; 9 Dreamcast (burnt orange)
  #x6A1B54  ; 10 Switch 2 (deep plum)
  #x0B7A20) ; 11 PC / Computer (forest)

(defun palette-for-hash (h)
  "Deterministic console art colour from an integer key or name hash H."
  (declare (type u32 h))
  (aref *console-pal* (mod h +console-pal-n+)))

(defun machine-art-color (m)
  "Flat tile background colour for machine index M, keyed from its canonical machine id."
  (declare (type u32 m))
  (if (>= m machine-total)
      (aref *console-pal* 0)
      (let* ((k (+ (* 2 group-count) (* 4 m)))
             (a (aref *text-at* k))
             (b (aref *text-at* (+ k 1)))
             (n (if (> b a) (- b a) 0))
             (c0 (if (> n 0) (aref *texts* a) 0))
             (c1 (if (> n 1) (aref *texts* (+ a 1)) 0))
             (c2 (if (> n 2) (aref *texts* (+ a 2)) 0))
             (c3 (if (> n 3) (aref *texts* (+ a 3)) 0)))
        (declare (type u32 k a b n c0 c1 c2 c3))
        (cond ((and (= n 2) (= c0 110) (= c1 120)) (aref *console-pal* 0))                 ; nx
              ((and (= n 5) (= c0 111) (= c1 117)) (aref *console-pal* 10))                ; ounce
              ((and (= n 3) (= c0 112) (= c1 115) (= c2 51)) (aref *console-pal* 1))       ; ps3
              ((and (= n 3) (= c0 112) (= c1 115) (= c2 50)) (aref *console-pal* 2))       ; ps2
              ((and (= n 3) (= c0 112) (= c1 115) (= c2 49)) (aref *console-pal* 3))       ; ps1
              ((and (= n 3) (= c0 119) (= c1 105) (= c2 105)) (aref *console-pal* 4))      ; wii
              ((and (= n 4) (= c0 119) (= c1 105) (= c2 105) (= c3 117)) (aref *console-pal* 4)) ; wiiu
              ((and (= n 3) (= c0 110) (= c1 54) (= c2 52)) (aref *console-pal* 5))        ; n64
              ((and (= n 2) (= c0 103) (= c1 99)) (aref *console-pal* 6))                  ; gc
              ((and (= n 3) (= c0 103) (= c1 98) (= c2 97)) (aref *console-pal* 7))        ; gba
              ((and (= n 3) (= c0 99) (= c1 116) (= c2 114)) (aref *console-pal* 8))       ; ctr / 3ds
              ((and (= n 2) (= c0 100) (= c1 99)) (aref *console-pal* 9))                  ; dc
              ((and (= n 2) (= c0 112) (= c1 99)) (aref *console-pal* 11))                 ; pc
              (t (let ((h 2166136261))
                   (declare (type u32 h))
                   (loop for i from a below b do
                     (setq h (wrap 32 (* (logxor h (aref *texts* i)) 16777619))))
                   (palette-for-hash h)))))))

(defun cat-accent-color (c)
  "Signature 3px bottom dot-bar / badge colour for category C."
  (declare (type u32 c))
  (cond ((= c cat-games) (th th-cyan))
        ((= c cat-making) (th th-amber))
        ((= c cat-messages) (th th-cerulean))
        ((= c cat-settings) (th th-plum))
        (t (let ((k (if (< (- c 1) group-count) (aref *group-icon* (- c 1)) 0)))
             (declare (type u32 k))
             (case k
               (0 (th th-violet))
               (1 (th th-cyan))
               (2 (th th-amber))
               (3 (th th-emerald))
               (4 (th th-cerulean))
               (t (th th-plum)))))))

(defun sign-badge-color (s)
  "Background colour for the 30x30 rounded row icon badge (.row-sq) matching mockup categories."
  (declare (type u32 s))
  (cond ((or (= s icon-games) (= s icon-disc) (= s icon-cart)) (th th-plum))
        ((or (= s icon-consoles) (= s icon-chip)) (th th-violet))
        ((or (= s icon-handheld) (= s icon-lle)) (th th-cyan))
        ((or (= s icon-arcade) (= s icon-make) (= s icon-build) (= s icon-again) (= s icon-stop)) (th th-amber))
        ((or (= s icon-computer) (= s icon-folder) (= s icon-check)) (th th-emerald))
        ((or (= s icon-phone) (= s icon-messages) (= s icon-window) (= s icon-limits) (= s icon-page) (= s icon-file)) (th th-cerulean))
        ((or (= s icon-settings) (= s icon-wrench) (= s icon-jobs) (= s icon-hle) (= s icon-mle)) (th th-plum))
        ((= s icon-trash) (th th-err-ink))
        (t (th th-cyan))))
