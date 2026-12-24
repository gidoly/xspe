;;;; lines.lisp - a line of an engine by the rules of a pixel (pixel.lisp) as loops over it (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; It does what COMPOSE-LINE (line.lisp) does: from the objects' line, which E2D-OBJECTS made, and the 3D picture's to
;;;; E2D-SHOWN. The memories in P2 are the board's to keep up (P2-BIND copies all of them).

(in-package :isa.nds2d)

(defun p2-compose (p e y)
  "line Y of engine E into E2D-SHOWN, by P's memories"
  (declare (type p2 p) (type e2d e) (type u32 y))
  (let* ((agb (e2d-agb e)) (cnt (e2d-dispcnt e)) (wide (if (= agb 1) 240 256))
         (three (if (and (= agb 0) (= (e2d-id e) 0) (logbitp 3 cnt) (logbitp 8 cnt)) 1 0))
         (from 0))
    (declare (type u32 agb cnt wide three from))
    (p2-assemble p e y)
    (when (= three 1) (kind-case e nil (bg-3d-line e y)))       ; a GBA build has no 3D
    (when (= (p2-loops-load p (p2-program p) (p2-steps p)) 0)
      (host-write-string "nds2d: the line's program cannot run as loops; the line is not drawn") (host-newline)
      (return-from p2-compose nil))
    (loop while (< from wide) do
      (let ((n (min 64 (- wide from))))
        (declare (type (integer 0 64) n))
        (dotimes (i n)
          (let ((x (+ from i)))
            (declare (type (integer 0 255) x))
            (setf (p2-loops-at i x) x (p2-loops-at i o-col) (aref (e2d-o-col e) x)
                  (p2-loops-at i o-prio) (aref (e2d-o-prio e) x) (p2-loops-at i o-kind) (aref (e2d-o-kind e) x)
                  (p2-loops-at i o-alpha) (aref (e2d-o-alpha e) x) (p2-loops-at i o-win) (aref (e2d-o-win e) x)
                  (p2-loops-at i bg 0) (if (= three 1) (bgl 0 x) 0) (p2-loops-at i bg 1) 0 (p2-loops-at i bg 2) 0
                  (p2-loops-at i bg 3) 0)))
        (p2-loops-run p n)
        (dotimes (i n) (setf (aref (e2d-shown e) (+ from i)) (p2-loops-at i out)))
        (setq from (+ from n)))))
  nil)
