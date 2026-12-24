;;;; compose.lisp - the GBA's E2D-COMPOSE and E2D-DRAW-OBJECTS: a line and its objects by the rules of a pixel
;;;; (src/isa/nds2d/lines.lisp, objlines.lisp) over copies of the VRAM and palettes, which the writers' marks keep up
;;;; (*PICTURE-CHANGED*, bus.lisp): a line copies the 4 KiB units written since the last one, and nothing else.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(defvar *compose* (isa.nds2d:make-p2))
(defvar *objects* (isa.nds2d:make-p2o))
(define-run-variables *compose* *objects*)  ; no part of a save state: a loaded one marks everything

;; the 4 KiB unit U of VRAM into the backgrounds' copy, and into the objects' when it is theirs, by words. Above
;; 64 KiB each lies a second time, as E2D-VRAM reads them
(defmacro copy-unit (vram objects u)
  `(let ((from (+ +vram-base+ (* ,u 4096))) (at (* ,u 2048)))
     (declare (type u32 from at))
     (dotimes (i 512)
       (let ((w (mem-read 64 (+ from (* 8 i)) :le)) (to (+ at (* 4 i))))
         (declare (type u64 w) (type u32 to))
         (macrolet ((halves (array place)
                      `(let ((p ,place))
                         (declare (type u32 p))
                         (setf (aref ,array p) (ldb (byte 16 0) w) (aref ,array (+ p 1)) (ldb (byte 16 16) w)
                               (aref ,array (+ p 2)) (ldb (byte 16 32) w) (aref ,array (+ p 3)) (ldb (byte 16 48) w)))))
           (halves ,vram to)
           (when (>= ,u 16)
             (halves ,vram (+ to 16384))
             (halves ,objects (- to 32768))
             (halves ,objects (- to 16384))))))))

(defun copy-marked ()
  "what was written since the last line, into both copies"
  (let ((marks *picture-changed*))
    (declare (type u64 marks))
    (when (/= marks 0)
      (let ((vram (isa.nds2d:p2-vram *compose*)) (objects (isa.nds2d:p2o-ovram *objects*)))
        (dotimes (u 24)
          (when (logbitp u marks) (copy-unit vram objects u))))
      (when (logbitp +changed-pal+ marks)
        (let ((palette (isa.nds2d:p2-palette *compose*)) (colours (isa.nds2d:p2o-opal *objects*)))
          (dotimes (i 256)
            (setf (aref palette i) (mem-rd 16 (+ +pal-base+ (* 2 i)))
                  (aref colours i) (mem-rd 16 (+ +pal-base+ #x200 (* 2 i)))))))
      (setq *picture-changed* 0)))
  nil)

(defun isa.nds2d:e2d-compose (e line)
  "line LINE composed into E2D-SHOWN"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (copy-marked)
  (isa.nds2d:p2-compose *compose* e line)
  nil)

(defun isa.nds2d:e2d-draw-objects (e line)
  "the objects' line LINE"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (copy-marked)
  (isa.nds2d:p2o-line *objects* e line)
  nil)
