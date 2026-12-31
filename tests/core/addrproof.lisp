;;;; addrproof.lisp - the searched maps of src/core/addrspace.lisp put to the SAT solver (src/isel/prove.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For every address of every declared line, and of every two: the lines do not meet, none meets a line of the host,
;;;; and a line is one piece. The formula proved is MAP-FORM's, what the kit computes, not the search's intervals.

(in-package :core)

;; one memory at three places, on a host that maps nothing twice
(defspace mirrors (:bits 32)
  (ram      #x00000000 #x20000000 :fixed)
  (uncached #xA0000000 #x20000000 :fixed :is ram)
  (combined #xC0000000 #x20000000 :fixed :is ram))
(defspace once (:bits 32 :sum 2 :disp t)
  (low  #x00000000 #x00010000 :kept)
  (high #x80000000 #x80000000 :kept))

;; a long line that has only one hole, and a short one that a displacement would then push out: the search finds an XOR
(defspace swap-guest (:bits 32)
  (long  #x00000000 #x20000000 :fixed)
  (short #x40000000 #x10000000 :fixed))
(defspace swap-host (:bits 32 :sum 2 :disp t)
  (a #x10000000 #x30000000 :kept)
  (b #x60000000 #xA0000000 :kept))

;; 39-bit guest address space (e.g. [0x8000000, 2^39)) for static xcc identity-map admissibility proofs
(defspace guest-39 (:bits 39)
  (main #x0008000000 #x7FF8000000 :fixed))

(in-package :isel)

(defun host-of (map a &optional (bits 32)) (list 'core:wrap bits (core:map-form map a)))

(defun never (test assume &optional (bits 32))
  (car (prove-same (list 'if test 1 0) 0 :fields (list (cons 'x bits) (cons 'y bits)) :assume assume)))

(defun in-line (x at size) (list 'and (list '<= at x) (list '< x (+ at size))))

(defun prove-map (title map lines kept &optional (bits 32))
  "LINES: ((name at size of) ...), OF the line that a mirror is the same memory as; KEPT: ((name at size) ...)"
  (let ((n 0) (bad nil))
    (flet ((ask (what test assume)
             (incf n)
             (let ((r (never test assume bits))) (unless (eq r :proved) (push (list what r) bad)))))
      (loop for ((name at size of) . rest) on lines
            do (ask (list name 'whole)
                    (list '/= (host-of map '(+ x 1) bits) (list '+ (host-of map 'x bits) 1)) (in-line 'x at (1- size)))
               (dolist (k kept)
                 (ask (list name (first k)) (in-line (host-of map 'x bits) (second k) (third k)) (in-line 'x at size)))
               (loop for (name2 at2 size2 of2) in rest
                     do (if (or (eq of name2) (eq of2 name))
                            (ask (list name name2 'same)     ; one memory: the same byte at the same place
                                 (list '/= (host-of map 'x bits) (host-of map (list '+ 'x (- at2 at)) bits)) (in-line 'x at (min size size2)))
                            (unless (and of (eq of of2))
                              (ask (list name name2) (list '= (host-of map 'x bits) (host-of map 'y bits))
                                   (list 'and (in-line 'x at size) (in-line 'y at2 size2))))))))
    (format t "~A: ~D questions, ~:[~D not proved: ~{~(~{~S ~S~}~)~^, ~}~;all proved~]~%" title n (null bad) (length bad) (reverse bad))))

(defun prove-plan (guest host)
  (let* ((p (core:space-plan guest host))
         (bits (core::space-bits (core::plan-host p))))
    (prove-map (format nil "~(~A on ~A, ~S~)~{ ~8,'0X~}" guest host (car (core:plan-map p)) (cdr (core:plan-map p)))
               (core:plan-map p)
               (loop for (l at size) in (core:plan-places p)
                     when at collect (list (core::sl-name l) at size (core::sl-is l)))
               (append (loop for l in (core::space-lines (core::plan-host p))
                             unless (eq (core::sl-who l) :ours) collect (list (core::sl-name l) (core::sl-at l) (core::sl-size l)))
                       (loop for (l at size h) in (core:plan-places p)
                             unless at collect (list (core::sl-name l) h size)))
               bits)))

(dolist (h '(core::xspe-com core::linux-i386 core::win98)) (prove-plan 'core::ps3 h))
(prove-plan 'core::mirrors 'core::once)
(prove-plan 'core::swap-guest 'core::swap-host)

(format t ";; 39-bit guest identity-map admissibility and fallback~%")
(dolist (h '(core::linux-x64-xcc core::freebsd-x64-xcc))
  (let ((p (core:space-plan 'core::guest-39 h)))
    (assert (equal (core:plan-map p) '(:same)))
    (assert (null (core:plan-fault p)))
    (prove-plan 'core::guest-39 h)))
(dolist (h '(core::wide core::win64-xcc))
  (let ((p (core:space-plan 'core::guest-39 h)))
    (assert (equal (core:plan-map p) '(:base)))
    (assert (null (core:plan-fault p)))
    (format t "~(~A on ~A~): ~(~S~), fault ~A~%" 'core::guest-39 h (car (core:plan-map p)) (or (core:plan-fault p) "nil"))))
(let ((p (core:space-plan 'core::ps3 'core::win98)))
  (assert (not (equal (core:plan-map p) '(:same))))
  (assert (null (core:plan-fault p))))
(multiple-value-bind (lo hi) (core:space-guest-va-bounds 'core::guest-39)
  (assert (= lo #x8000000))
  (assert (= hi (ash 1 39))))
(core:defspace guest-ours (:bits 39 :page #x1000)
  (code  #x0008000000 #x0010000000 :fixed)
  (extra nil         #x0001000000 :ours :align #x10000))
(let ((p (core:space-plan 'core::guest-ours 'core::linux-x64-xcc)))
  (assert (equal (core:plan-map p) '(:same)))
  (multiple-value-bind (lo hi) (core:space-guest-va-bounds p)
    (assert (and lo hi (<= lo #x8000000) (>= hi #x18000000)))))
(core:defspace guest-guard-clash (:bits 39 :page #x10000)
  (hi #x7FFD0000 #x10000 :fixed))
(let ((p (core:space-plan 'core::guest-guard-clash 'core::win64-xcc)))
  (assert (equal (core:plan-map p) '(:base)))
  (assert (null (core:plan-fault p))))

(format t ";; and what is wrong is not proved~%")
(prove-map "an XOR through the program" '(:xor #x20000000 #x30000000)
           '((program #x00010000 #x2DEF0000) (user #x30000000 #x0D500000)) '((compat 0 #x00400000)))
(prove-map "two lines at one place" '(:and #x3FFFFFFF 0) '((low 0 #x1000) (high #x40000000 #x1000)) nil)
