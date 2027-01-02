;;;; gfxranges.lisp - a set of addresses as ranges (src/core/gfx/gfx.lisp) against the puller's table that it replaced, on random
;;;; additions and removals, and with faults planted in what the set is told.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defconstant +old-cap+ 2048)
(declaim (type (simple-array (unsigned-byte 64) (2048)) *res-base* *res-end*) (type (unsigned-byte 32) *res-n*))
(defparameter *res-base* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *res-end* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *res-n* 0)

;;; ---- the old table, word for word but for its names and the address check ---------------------------------------

(defun old-reset ()
  "clear all GPU-resident pool ranges"
  (setq *res-n* 0)
  nil)

(defun old-add (gva size)
  "record [GVA, GVA + SIZE) as GPU-resident (CPU_NO_ACCESS or explicit-invalidate CPU_CACHED)"
  (declare (type (unsigned-byte 64) gva size))
  (when (and (> size 0))
    (let ((end (wrap 64 (+ gva size))))
      (declare (type (unsigned-byte 64) end))
      (when (> end gva)
        (dotimes (i *res-n*)
          (when (= (aref *res-base* i) gva)
            (setf (aref *res-end* i) (max (aref *res-end* i) end))
            (return-from old-add nil)))
        (when (< *res-n* +old-cap+)
          (let ((k *res-n*))
            (declare (type (unsigned-byte 32) k))
            (setf (aref *res-base* k) gva (aref *res-end* k) end
                  *res-n* (+ k 1)))))))
  nil)

(defun old-remove (gva size)
  "remove or trim [GVA, GVA + SIZE) from the GPU-resident range table"
  (declare (type (unsigned-byte 64) gva size))
  (when (> size 0)
    (let ((end (wrap 64 (+ gva size)))
          (i 0))
      (declare (type (unsigned-byte 64) end) (type (unsigned-byte 32) i))
      (when (> end gva)
        (loop while (< i *res-n*) do
          (let ((b (aref *res-base* i))
                (e (aref *res-end* i)))
            (declare (type (unsigned-byte 64) b e))
            (cond
              ((or (<= e gva) (>= b end))
               (setq i (+ i 1)))
              ((and (>= b gva) (<= e end))
               (let ((last (- *res-n* 1)))
                 (declare (type (unsigned-byte 32) last))
                 (when (< i last)
                   (setf (aref *res-base* i) (aref *res-base* last)
                         (aref *res-end* i) (aref *res-end* last)))
                 (setq *res-n* last)))
              ((and (< b gva) (> e end))
               (setf (aref *res-end* i) gva)
               (when (< *res-n* +old-cap+)
                 (let ((k *res-n*))
                   (declare (type (unsigned-byte 32) k))
                   (setf (aref *res-base* k) end
                         (aref *res-end* k) e
                         *res-n* (+ k 1))))
               (setq i (+ i 1)))
              ((< b gva)
               (setf (aref *res-end* i) gva)
               (setq i (+ i 1)))
              (t
               (setf (aref *res-base* i) end)
               (setq i (+ i 1)))))))))
  nil)

(defun old-p (gva)
  "1 when GVA falls inside a registered GPU-resident range, else 0"
  (declare (type (unsigned-byte 64) gva))
  (dotimes (i *res-n* 0)
    (when (and (>= gva (aref *res-base* i)) (< gva (aref *res-end* i)))
      (return 1))))

;;; ------------------------------------------------------------------------------------------------------------

(declaim (type gfx-ranges *set*) (type u32 *dice*))
(defparameter *set* (make-gfx-ranges))
(defparameter *dice* 11)

(defun ranges-dice (n)
  (declare (type u32 n))
  (setq *dice* (logand (+ (* *dice* 1103515245) 12345) #x7FFFFFFF))
  (mod (ash *dice* -12) n))

(defun ranges-run (steps fault)
  "-> the first step after which an address of 512 pages is in one set and not in the other, or 0. FAULT in what the new set
   is told: 1 a page off, 2 a tile (16 pages) off, 3 an end a page short, 4 an addition taken as a removal"
  (declare (type u32 steps fault))
  (setq *dice* 11)
  (old-reset)
  (gfx-ranges-clear *set*)
  (dotimes (n steps)
    (let* ((add (< (ranges-dice 5) 3))
           (base (* 4096 (+ 16 (ranges-dice 440))))
           (size (* 4096 (+ 1 (ranges-dice (if (= (ranges-dice 10) 0) 100 9)))))
           (told (case fault
                   (1 (+ base 4096))
                   (2 (+ base 65536))
                   (t base)))
           (end (- (+ told size) (if (= fault 3) 4096 0))))
      (declare (type boolean add) (type (unsigned-byte 64) base size told end))
      (cond (add (old-add base size)
                 (if (= fault 4) (gfx-ranges-remove *set* told end) (gfx-ranges-add *set* told end)))
            (t (old-remove base size) (gfx-ranges-remove *set* told end)))
      (dotimes (p 640)
        ;; the first and the last byte of each page
        (dotimes (side 2)
          (let ((a (+ (* p 4096) (* side 4095))))
            (declare (type (unsigned-byte 64) a))
            (unless (= (old-p a) (gfx-ranges-has *set* a))
              (return-from ranges-run (+ n 1))))))))
  0)

(defun ranges-full ()
  "a full set says so where it has to lose a range -> the refusals, of 2"
  (gfx-ranges-clear *set*)
  (dotimes (i +gfx-ranges-max+)
    (gfx-ranges-add *set* (* i 16) (+ (* i 16) 8)))
  (+ (- 1 (gfx-ranges-add *set* 100000 100008)) (- 1 (gfx-ranges-remove *set* 2 4))))

(define-entry main "main" ()
  (host-write-string "gfxranges: 3000 steps, the first wrong one ")
  (host-write-udec (ranges-run 3000 0))
  (host-write-string ", ranges at the end ")
  (host-write-udec (grs-n *set*))
  (host-newline)
  (dotimes (f 4)
    (host-write-string "fault ")
    (host-write-udec (+ f 1))
    (host-write-string ": found at step ")
    (host-write-udec (ranges-run 3000 (+ f 1)))
    (host-newline))
  (host-write-string "full: refused ")
  (host-write-udec (ranges-full))
  (host-write-string " of 2")
  (host-newline)
  0)
