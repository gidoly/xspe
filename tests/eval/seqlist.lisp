;;;; seqlist.lisp - REPLACE, FILL and MAP-INTO with a list on either side (CLHS 17.3), each list walked once from
;;;; its start: MAKE-ARRAY's :INITIAL-CONTENTS of a long list is linear, where ELT from the list's head for each
;;;; element was N^2 (100000 elements: minutes).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; a line for each value (FORMAT ~S: PRINT's form, no trailing space)
(defun show (x) (format t "~S~%" x))

;; a list of 100000 into an (unsigned-byte 32) array, checked by its sum (0 + .. + 99999)
(let* ((n 100000)
       (a (make-array n :element-type '(unsigned-byte 32) :initial-contents (loop for i below n collect i)))
       (sum 0))
  (dotimes (i n) (incf sum (aref a i)))
  (show (list (length a) (aref a 0) (aref a (1- n)) sum)))       ; (100000 0 99999 4999950000)

;; long lists as the destination: FILL, MAP-INTO and REPLACE each once over 100000 elements
(let* ((n 100000) (l (make-list n :initial-element 1)) (c (make-list n :initial-element 0)))
  (fill l 2 :start 1)                                              ; (1 2 2 ..)
  (map-into l #'+ l l)                                             ; (2 4 4 ..)
  (replace c l)
  (show (list (reduce #'+ l) (reduce #'+ c))))                    ; (399998 399998)

;; the bounds on either side, a list or a vector
(let ((v (make-array 6 :initial-element 0)))
  (replace v '(1 2 3 4 5) :start1 1 :start2 2)
  (show (coerce v 'list)))                                        ; (0 3 4 5 0 0)
(let ((l (list 1 2 3 4 5 6)))
  (replace l (vector 9 8 7) :start1 2 :end1 4)
  (show l))                                                       ; (1 2 9 8 5 6)
(let ((l (list 1 2 3 4 5)))
  (replace l '(a b c d) :start1 1 :start2 1 :end2 3)
  (show l))                                                       ; (1 B C 4 5)
(show (list (fill (list 1 2 3 4 5) 0 :start 1 :end 3) (fill (list 1 2 3) 7) (fill (vector 1 2 3) 0 :start 2)))
                                                                   ; ((1 0 0 4 5) (7 7 7) #(1 2 0))
(show (map-into (list 0 0 0 0) #'+ '(1 2 3) (vector 10 20 30 40))) ; (11 22 33 0)
(show (map-into (make-array 3 :initial-element 0) #'1+ '(4 5 6 7))) ; #(5 6 7)

;; hoisted :test/:key fast paths (symbol and function designators) and fast_entry 3/4 optional calls
(let ((al '((a . 1) (b . 2) ("c" . 3)))
      (lst '(a b "c" 4)))
  (assert (eql (cdr (assoc 'b al :test 'eq)) 2))
  (assert (eql (cdr (assoc 'b al :test #'eq :key #'identity)) 2))
  (assert (eql (cdr (assoc "c" al :test 'equal)) 3))
  (assert (eql (cdr (assoc "c" al :test #'equal :key 'identity)) 3))
  (assert (equal (member 'b lst :test 'eq) '(b "c" 4)))
  (assert (equal (member "c" lst :test 'equal) '("c" 4)))
  (assert (equal (find "c" lst :test 'equal) "c"))
  (assert (eql (position "c" lst :test #'equal) 2))
  (assert (eql (position 'b lst :test 'eq) 1)))

(defun opt-fast-check (a &optional (b 10) (c 20))
  (+ a b c))

(let ((base 100))
  (let ((cl (lambda (a &optional (b 5) (c 7)) (+ base a b c))))
    (assert (eql (opt-fast-check 1) 31))
    (assert (eql (opt-fast-check 1 2) 23))
    (assert (eql (opt-fast-check 1 2 3) 6))
    (assert (eql (funcall cl 1) 113))
    (assert (eql (funcall cl 1 2) 110))
    (assert (eql (funcall cl 1 2 3) 106))))
