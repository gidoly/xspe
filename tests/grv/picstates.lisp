;;;; picstates.lisp - a machine's picture on random states, a line of text a line of the picture: what tools/ci/picture-sweep.py compares.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after a machine, in whose package its own file then says (tests/sys/sms/picture.lisp is the example):
;;;;
;;;;   (define-picture-states sms-picture
;;;;     :size (256 192) :states 24
;;;;     :state ((k) FORM ...)     ; state K, written as the machine's program writes it: through its ports or its bus
;;;;     :line ((y) FORM ...)      ; line Y is made. What a program does to the picture between two lines goes before that
;;;;     :pixel ((x y) FORM)       ; the pixel, read when the picture is whole
;;;;     :also (FORM ...))         ; numbers that the lines leave: flags, counters
;;;;
;;;; It gives (sms-picture from states step): for each line of each STEP-th state its number, a hash of its pixels, and the :ALSO.
;;;; (sms-picture-line state y) prints the pixels of one line. (LIB::PICTURE-SUMS n), of the file's one form, prints a hash
;;;; for each of the first N states: the golden test (sums.lisp).
;;;;
;;;; A state decides what is compared, so it is random where the picture reads and near a rule's edges on purpose:
;;;; (RANDOM-BELOW n), (RANDOM-OF a b ...), and (RANDOM-NEAR n) for N and its neighbours. The same state has the same numbers in
;;;; any text of the machine, whatever that asks for: each state and each line begins its own series.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-picture-states random-below random-of random-near random-bits)))

(declaim (type u64 *state-seed*))
(defparameter *state-seed* 1)

(defun random-bits ()
  (let ((x *state-seed*))
    (declare (type u64 x))
    (setq x (logxor x (wrap 64 (ash x 13))))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (wrap 64 (ash x 17))))
    (setq *state-seed* x)
    (wrap 32 (ash x -20))))
(defun random-from (state line)
  (declare (type u32 state line))
  (setq *state-seed* (wrap 64 (+ #x9E3779B97F4A7C15 (* (+ (* state 1024) line) #xD1B54A32D192ED03))))
  (dotimes (i 4) (random-bits))
  nil)
(defun random-below (n) (declare (type u32 n)) (wrap 32 (mod (random-bits) n)))
(defun random-near (n) "N - 2 to N + 2" (declare (type u32 n)) (wrap 32 (+ n (- (the s32 (random-below 5)) 2))))
(defmacro random-of (&rest forms) `(case (random-below ,(length forms)) ,@(loop for f in forms for i from 0 collect `(,(if (= i (1- (length forms))) t i) ,f))))

(defmacro define-picture-states (name &key size (states 8) state line pixel also)
  (let ((make (intern (format nil "~A-MAKE" name) (symbol-package name))) (one (intern (format nil "~A-LINE" name) (symbol-package name)))
        (flags (intern (format nil "*~A-FLAGS*" name) (symbol-package name))) (w (first size)) (h (second size)) (n (max 1 (length also))))
    `(progn
       (declaim (type (simple-array u32 (,(* h n))) ,flags))
       (defvar ,flags (make-array ,(* h n) :element-type 'u32 :initial-element 0))
       (defun ,make (k)
         "state K, and its picture"
         (declare (type u32 k))
         (random-from k 1000)
         (let ((,(first (first state)) k)) (declare (type u32 ,(first (first state))) (ignorable ,(first (first state)))) ,@(rest state))
         (dotimes (y ,h)
           (random-from k y)
           (let ((,(first (first line)) y)) (declare (type u32 ,(first (first line)))) ,@(rest line))
           ,@(loop for f in also for i from 0 collect `(setf (aref ,flags (+ (* y ,n) ,i)) ,f)))
         nil)
       (defun ,name (from states step)
         (declare (type u32 from states step))
         (loop for k from from below (if (= states 0) ,states states) by step do
           (,make k)
           (dotimes (y ,h)
             (let ((hash #xCBF29CE484222325))
               (declare (type u64 hash))
               (dotimes (x ,w)
                 (let ((v (let ((,(first (first pixel)) x) (,(second (first pixel)) y)) (declare (type u32 ,(first (first pixel)) ,(second (first pixel)))) ,@(rest pixel))))
                   (declare (type u32 v))
                   ;; a state's difference comes down into the low half too, so that no other pixel's undoes it (tools/ci/test-picture-sweep.py)
                   (setq hash (wrap 64 (* (logxor hash v) #x9E3779B97F4A7C15)) hash (logxor hash (ash hash -32)))))
               (host-write-udec k) (host-write-string " ") (host-write-udec y) (host-write-string " ") (host-write-hex hash 16)
               (dotimes (i ,n) (host-write-string " ") (host-write-hex (aref ,flags (+ (* y ,n) i)) 1))
               (host-newline))))
         nil)
       (defun picture-sums (states)
         (declare (type u32 states))
         (dotimes (k states)
           (,make k)
           (let ((hash #xCBF29CE484222325))
             (declare (type u64 hash))
             (dotimes (y ,h)
               (dotimes (x ,w)
                 (let ((v (let ((,(first (first pixel)) x) (,(second (first pixel)) y)) (declare (type u32 ,(first (first pixel)) ,(second (first pixel)))) ,@(rest pixel))))
                   (declare (type u32 v))
                   (setq hash (wrap 64 (* (logxor hash v) #x100000001B3)))))
               (dotimes (i ,n) (setq hash (wrap 64 (* (logxor hash (aref ,flags (+ (* y ,n) i))) #x100000001B3)))))
             (host-write-string "picture ") (host-write-udec k) (host-write-string " ") (host-write-hex hash 16) (host-newline)))
         nil)
       (defun ,one (k y)
         (declare (type u32 k y))
         (,make k)
         (dotimes (x ,w)
           (host-write-hex (let ((,(first (first pixel)) x) (,(second (first pixel)) y)) (declare (type u32 ,(first (first pixel)) ,(second (first pixel)))) ,@(rest pixel)) 6)
           (host-write-string " "))
         (host-newline)
         nil))))
