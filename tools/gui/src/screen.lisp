;;;; screen.lisp - the menu's picture as a whole: its size, its letters, its ground, and when it is drawn again.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture has the window's own dots, so that the words are sharp. The ground is the wave, and where a picture
;;;; with it takes longer than a frame of a 60 Hz screen, the plain ground with two waves; where that is too long too,
;;;; the picture is made smaller (3/4, 2/3 or 1/2 of the window each way) and the presenter scales it up. That is
;;;; measured, never told from the machine, and before the menu shows (present.lisp draws the pictures out of sight behind
;;;; the mark): what the menu comes in with stays. A file beside the configuration keeps it with the window's size and the
;;;; program's commit, so the next start takes it: one of its own, since the menu writes it unasked, and a write that fails
;;;; must not cost the user's settings. The configuration overrules it with ui.bg (wave, waves, gradient, flat) and
;;;; ui.rscale (100, 75, 50), as the C menu's does.
(in-package :gui.xmb)

(defconstant frame-usec 16667 "a frame of a 60 Hz screen")

(defconstant notes-room 4096 "the bytes for what was measured, and for the file that keeps it")

(declaim (type u32 *ground* *asked-ground* *asked-scale* *scale* *picture* *ends* *settled* *win-w* *win-h* *notes*
               *notes-n*))
(defparameter *ground* 0)               ; the ground in use: GROUND-AUTO until it is chosen
(defparameter *asked-ground* 0)         ; ui.bg, GROUND-AUTO: measured
(defparameter *asked-scale* 0)          ; ui.rscale, 0: measured
(defparameter *scale* 100)              ; the picture's share of the window each way, in 100ths
(defparameter *picture* 0)              ; its dots, and the wave's table
(defparameter *ends* 0)
(defparameter *settled* 0)              ; 1: the ground and the scale stay
(defparameter *notes* 0)                ; the lines of what was measured, for the file of the choice
(defparameter *notes-n* 0)
(defparameter *win-w* 0)                ; the window that the places are for
(defparameter *win-h* 0)

;;; ---- the letters' files ------------------------------------------------------------------

(defun open-font (face path n)
  "the font file PATH, N bytes long, for FACE -> 1, or 0 when it is not there or no font for us"
  (declare (type u32 face path n))
  (let ((h (host-file-open path n)) (ok 0))
    (declare (type s32 h) (type u32 ok))
    (when (>= h 0)
      (let ((size (host-file-size (wrap 32 h))))
        (declare (type s64 size))
        (when (and (> size 0) (< size #x1000000))
          (let ((ea (stage-alloc (wrap 32 size))) (name (stage-alloc (+ n 1))))
            (declare (type u32 ea name))
            ;; what is wrong with one of its glyphs is said with the file's name
            (when (/= name 0)
              (copy-text name path n)
              (if (= face face-bold) (ttf-named *bold* name n) (ttf-named *regular* name n)))
            (when (and (/= ea 0) (= size (host-file-read (wrap 32 h) 0 ea (wrap 32 size)))
                       (= 0 (open-face face ea (wrap 32 size))))
              (setq ok 1)))))
      (host-file-close (wrap 32 h)))
    ok))

(defun open-fonts (ui)
  "the regular and the bold face: what the configuration names (ui.font, ui.font.bold), else the first of the usual
   places that has one"
  (declare (type xmb ui))
  (let ((at (slot-address ui 3)) (found 0) (n 0))
    (declare (type u32 at found n))
    (macrolet ((face (face key &rest paths)
                 `(let ((named 0))
                    (declare (type u32 named))
                    (label-at ui 3 ,key)
                    (setq found 0 named (config-get ui at))
                    (when (/= named 0) (setq found (open-font ,face named (cstr-len named slot-size))))
                    (when (= found 1) (setq named 0))
                    ,@(loop for p in paths
                            collect `(when (= found 0)
                                       (setq n (put-literal at ,p))
                                       (setq found (open-font ,face at n))))
                    (when (/= named 0)
                      (say-on 0 "xmb: " ,key " names " (text named (cstr-len named slot-size))
                              ", which is not there or no TrueType file below 16 MiB: ")
                      (if (= found 1)
                          (say 0 (text at n) " is taken")
                          (say 0 ,(if (eq face 'face-bold) "the regular face is taken" "none is taken")))))))
      (cond ((eq (build-value :input-host :none) :lv2_pad)
             (face face-regular "ui.font" "/dev_flash/data/font/SCE-PS3-RD-R-LATIN.TTF"
                   "/dev_flash/data/font/SCE-PS3-VR-R-LATIN.TTF")
             (face face-bold "ui.font.bold" "/dev_flash/data/font/SCE-PS3-RD-B-LATIN.TTF"))
            ((= *system* 1)
             ;; Windows: check Segoe UI first so startup avoids 30 failed Unix/macOS/Android probes.
             (face face-regular "ui.font" "C:/Windows/Fonts/segoeui.ttf" "C:/Windows/Fonts/arial.ttf")
             (face face-bold "ui.font.bold" "C:/Windows/Fonts/segoeuib.ttf" "C:/Windows/Fonts/arialbd.ttf"))
            (t
             (face face-regular "ui.font" "/usr/share/fonts/noto/NotoSans-Regular.ttf"
                   "/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf"
                   "/usr/share/fonts/google-noto/NotoSans-Regular.ttf" "/usr/share/fonts/TTF/DejaVuSans.ttf"
                   "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" "/usr/share/fonts/dejavu/DejaVuSans.ttf"
                   "/usr/share/fonts/dejavu-sans-fonts/DejaVuSans.ttf"
                   "/usr/local/share/fonts/dejavu/DejaVuSans.ttf"
                   "/usr/local/share/fonts/noto/NotoSans-Regular.ttf"
                   "/usr/share/fonts/liberation/LiberationSans-Regular.ttf"
                   "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf"
                   "/System/Library/Fonts/Supplemental/Arial.ttf" "/system/fonts/Roboto-Regular.ttf"
                   "/system/fonts/NotoSans-Regular.ttf" "/system/fonts/DroidSans.ttf"
                   "C:/Windows/Fonts/segoeui.ttf")
             (face face-bold "ui.font.bold" "/usr/share/fonts/noto/NotoSans-Bold.ttf"
                   "/usr/share/fonts/truetype/noto/NotoSans-Bold.ttf"
                   "/usr/share/fonts/google-noto/NotoSans-Bold.ttf"
                   "/usr/share/fonts/TTF/DejaVuSans-Bold.ttf" "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"
                   "/usr/share/fonts/dejavu/DejaVuSans-Bold.ttf"
                   "/usr/share/fonts/dejavu-sans-fonts/DejaVuSans-Bold.ttf"
                   "/usr/local/share/fonts/dejavu/DejaVuSans-Bold.ttf"
                   "/usr/local/share/fonts/noto/NotoSans-Bold.ttf"
                   "/usr/share/fonts/liberation/LiberationSans-Bold.ttf"
                   "/usr/share/fonts/truetype/liberation/LiberationSans-Bold.ttf"
                   "/System/Library/Fonts/Supplemental/Arial Bold.ttf" "/system/fonts/Roboto-Bold.ttf"
                   "/system/fonts/NotoSans-Bold.ttf" "/system/fonts/DroidSans-Bold.ttf"
                   "C:/Windows/Fonts/segoeuib.ttf"))))
    (unless (logbitp face-regular *faces*)
      (say 0 "xmb: no font of this machine could be read (ui.font names one): the letters are those of 5 by 8 dots")))
  nil)

;;; ---- the picture -------------------------------------------------------------------------

(defun screen-open (ui fonts)
  "the rooms, the letters and what the configuration says of the look -> 1, or 0 with no memory for them. FONTS 0: the
   letters of 5 by 8 dots, whatever the machine has"
  (declare (type xmb ui) (type u32 fonts))
  (let ((glyphs (stage-alloc glyph-room)))
    (declare (type u32 glyphs))
    (setq *picture* (stage-alloc (* 4 room-dots)) *ends* 0 *ends-at* 0 *ends-tried* 0
          *kept-at* 0 *kept-tried* 0 *kept-w* 0
          *line* (stage-alloc slot-size) *notes* (stage-alloc notes-room) *notes-n* 0 *faces* 0
          *ground* ground-flat *measured* ground-flat *asked-scale* 0 *scale* 100
          *settled* 0 *win-w* 0 *win-h* 0 *starting* 0)
    (when (or (= glyphs 0) (= *picture* 0) (= *line* 0) (= *notes* 0)) (return-from screen-open 0))
    (letters-room glyphs))
  (when (= fonts 1) (open-fonts ui))
  (macrolet ((setting (key &rest cases)
               `(progn (label-at ui 3 ,key)
                       (let ((v (config-get ui (slot-address ui 3))))
                         (declare (type u32 v))
                         (when (/= v 0)
                           (let ((n (cstr-len v slot-size)))
                             (declare (type u32 n))
                             (cond ,@(loop for (word form) in cases
                                           collect `((and (= n ,(length word)) (bytes= v ,word)) ,form))
                                   (t (say 0 "xmb: " ,key " is " (text v n)
                                           ", which is none of its values: measured")))))))))
    (setting "ui.bg" ("wave" (setq *ground* ground-wave)) ("waves" (setq *ground* ground-waves))
             ("gradient" (setq *ground* ground-gradient)) ("flat" (setq *ground* ground-flat))
             ("auto" (setq *ground* ground-auto)))
    (setting "ui.rscale" ("100" (setq *asked-scale* 100)) ("75" (setq *asked-scale* 75)) ("50" (setq *asked-scale* 50))
             ("auto" nil)))
  (setq *asked-ground* *ground*)
  (when (/= *asked-scale* 0) (setq *scale* *asked-scale*))
  (when (and (/= *asked-scale* 0) (/= *ground* ground-auto)) (setq *settled* 1))
  1)

(defun screen-size (w h)
  "the picture for a window of W by H dots: the places are found again when it is another one"
  (declare (type u32 w h))
  (when (or (/= w *win-w*) (/= h *win-h*))
    (setq *win-w* w *win-h* h)
    (let* ((k *scale*) (pw (max 1 (floor (* w k) 100))) (ph (max 1 (floor (* h k) 100))))
      (declare (type u32 k pw ph))
      ;; a window larger than the room gets a smaller picture (multiply pw*ph to avoid u32 overflow at 4K)
      (loop while (and (> k 1) (or (> pw room-cols) (> (* pw ph) room-dots))) do
        (setq k (- k 1) pw (max 1 (floor (* w k) 100)) ph (max 1 (floor (* h k) 100))))
      (canvas-open *picture* pw ph)
      (when (/= k *scale*)
        (say 0 "xmb: the window of " (udec w) "x" (udec h) " gets a picture of " (udec *cv-w*) "x" (udec *cv-h*) ", "
             (udec k) "% of it each way and not " (udec *scale*) "%: a picture has at most " (udec room-dots)
             " dots and " (udec room-cols) " columns"))
      (when (/= *ends-at* 0) (ground-room *ends-at*))
      (lay-out)))
  nil)

(defun screen-draw (ui seconds)
  "the picture at the time SECONDS"
  (declare (type xmb ui) (type double-float seconds))
  (setq *cur-motion* (edited ui act-motion set-motion))
  (look-step ui seconds)
  (let ((g (ground-shown ui)) (light (aref *move* move-light))
        (t-sec (if (> (resolve-motion-scale) 0d0) seconds 0d0))
        (theme (edited ui act-theme set-theme))
        (vis (edited ui act-vision set-vision)))
    (declare (type u32 g theme vis) (type double-float light t-sec))
    (setq *cur-vision* vis
          *cur-theme* (resolve-theme theme))
    (cond ((= g ground-waves) (waves t-sec light))
          ((= g ground-wave) (part part-waves (wave-spans (* t-sec 0.6d0)))
                             (part part-ground (ground *cur-theme* 1 light)))
          ((= g ground-gradient) (part part-ground (ground *cur-theme* 0 light)))
          (t (if (/= *starting* 0)
                 (progn
                   (part part-ground (fill-box 0 0 *cv-w* *cv-h* (th th-bottom) 255))
                   (setq *flat-cleared* 1))
                 (setq *flat-cleared* 2))))
    (when (/= *starting* 0)
      (draw-mark (* (if (= *starting* 2) 1d0 light) (- 1d0 (out-circle (aref *move* move-in)))))))
  (draw-look ui)
  nil)

(defun screen-mark (light)
  "the picture before the menu: the mark at LIGHT on black"
  (declare (type double-float light))
  (fill-box 0 0 *cv-w* *cv-h* #xFF000000 255)
  (draw-mark light)
  nil)

(defun screen-alive (ui)
  "1 when a visible ground wave moves by itself; 0 on flat/gradient, under Reduced Motion, or while a game runs."
  (declare (type xmb ui))
  (let ((g (ground-shown ui)))
    (if (and (= *running* 0)
             (> (resolve-motion-scale) 0d0)
             (or (= g ground-wave) (= g ground-waves)))
        1 0)))

(defun scale-apply (v)
  "Settings: Render scale is its V-th value now"
  (declare (type s32 v))
  (when (> v 0) (setq *scale* (case v
                                (1 100)
                                (2 75)
                                (t 50)) *win-w* 0))
  nil)

(defun screen-choice (usec)
  "a picture takes USEC microseconds as the ground and the scale are now: what it says of them -> 1 when they stay, 0
   when a picture has to be timed again with what is next"
  (declare (type u32 usec))
  (let ((slow (if (> usec frame-usec) 1 0)))
    (declare (type u32 slow))
    (cond ((and (= *ground* ground-auto) (= slow 0)) (setq *ground* ground-wave *settled* 1))
          ((= *ground* ground-auto) (setq *ground* ground-waves))
          ((and (= *asked-ground* ground-auto) (= *ground* ground-waves) (= slow 1))
           (setq *ground* ground-flat))
          ((or (= slow 0) (/= *asked-scale* 0) (<= *scale* 50)) (setq *settled* 1))
          ;; the time goes with the dots
          (t (setq *scale* (cond ((and (> *scale* 75) (<= (* usec 9) (* 16 frame-usec))) 75)
                                 ((and (> *scale* 66) (<= (* usec *scale* *scale*) (* 22500 frame-usec))) 66)
                                 (t 50))
                   *win-w* 0)))
    ;; both were asked for: nothing is left to find
    (when (and (/= *asked-scale* 0) (/= *asked-ground* ground-auto)) (setq *settled* 1)))
  *settled*)

(defmacro ground-word (g &rest forms)
  "the form of FORMS for the ground G, each made from its word"
  `(cond ,@(loop for (n word) in '((ground-wave "wave") (ground-waves "waves") (ground-gradient "gradient")
                                   (ground-flat "flat"))
                 collect `((= ,g ,n) ,@(subst word :word forms)))
         (t ,@(subst "auto" :word forms))))

(defun note-line ()
  "the line in *LINE* to the log, and to the notes while they have room"
  (say 0 "xmb: " (text *line* *line-n*))
  (when (< (+ *notes-n* *line-n* 1) notes-room)
    (guest-move (+ *notes* *notes-n*) *line* *line-n*)
    (setq *notes-n* (+ *notes-n* *line-n* 1))
    (mem-write 8 (+ *notes* *notes-n* -1) 10))
  nil)

(defun choice-line (w h commit n)
  "the line up to the choice: the window, the program (N bytes at COMMIT) and what the configuration asks for"
  (declare (type u32 w h commit n))
  (line-of (:number w) "x" (:number h) " ")
  (add-bytes commit n 0)
  (add-code 32)
  (ground-word *asked-ground* (line-more :word))
  (add-code 32) (add-number *asked-scale*) (add-code 32)
  nil)

(defun choice-path (ui)
  "the name of the choice's file, the configuration's with .look behind it, in slot 3 -> its length, 0: too long"
  (declare (type xmb ui))
  (let* ((conf (slot-address ui 1)) (n (cstr-len conf slot-size)) (at (slot-address ui 3)))
    (declare (type u32 conf n at))
    (when (>= (+ n 6) slot-size) (return-from choice-path 0))
    (guest-move at conf n)
    (mem-write 8 (+ at n (put-literal (+ at n) ".look")) 0)
    (+ n 5)))

(defun choice-take (ui w h commit n)
  "what an earlier start measured for a window of W by H with the program COMMIT (N bytes) -> 1, or 0: nothing"
  (declare (type xmb ui) (type u32 w h commit n))
  (when (or (= n 0) (= *settled* 1)) (return-from choice-take 0))
  (let ((path (choice-path ui)) (size 0) (g 0) (k 0))
    (declare (type u32 path size g k))
    (when (= path 0) (return-from choice-take 0))
    (let ((f (host-file-open (slot-address ui 3) path)))
      (declare (type s32 f))
      (when (< f 0) (return-from choice-take 0))
      (setq size (wrap 32 (max 0 (min notes-room (host-file-read (wrap 32 f) 0 *notes* notes-room)))))
      (host-file-close (wrap 32 f)))
    ;; its first line, whole
    (setq size (dotimes (i size 0) (when (= 10 (mem-read 8 (+ *notes* i))) (return i))))
    (choice-line w h commit n)
    (let ((v *notes*) (at *line-n*))
      (declare (type u32 v at))
      (when (<= size at) (return-from choice-take 0))
      (dotimes (i at) (when (/= (mem-read 8 (+ v i)) (mem-read 8 (+ *line* i))) (return-from choice-take 0)))
      (macrolet ((is (word form)
                   `(when (and (= (- size at) ,(length word)) (bytes= (+ v at) ,word)) ,form)))
        (macrolet ((each ()
                     `(progn ,@(loop for (word n) in '(("wave" 1) ("waves" 2) ("gradient" 3) ("flat" 4))
                                     append (loop for s in '(100 75 66 50)
                                                  collect `(is ,(format nil "~a ~d" word s) (setq g ,n k ,s)))))))
          (each))))
    (when (= k 0) (return-from choice-take 0))
    (setq *ground* g *scale* k *settled* 1 *win-w* 0)
    1))

(defun choice-keep (ui w h commit n)
  "the choice for the next start, and under it what was measured -> 1, or 0 when it could not be written"
  (declare (type xmb ui) (type u32 w h commit n))
  (choice-line w h commit n)
  (ground-word *ground* (line-more :word))
  (add-code 32) (add-number *scale*) (add-code 10)
  (let ((path (choice-path ui)))
    (declare (type u32 path))
    (when (= path 0) (return-from choice-keep 0))
    (let ((f (host-file-create (slot-address ui 3) path)))
      (declare (type s32 f))
      (when (< f 0) (return-from choice-keep 0))
      (let ((all (and (= *line-n* (host-file-write (wrap 32 f) 0 *line* *line-n*))
                      (= *notes-n* (host-file-write (wrap 32 f) *line-n* *notes* *notes-n*)))))
        (if (and (= 0 (host-file-close (wrap 32 f))) all) 1 0)))))
