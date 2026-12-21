;;;; hashspread.lisp - hash tables of keys whose low bits are alike (builtin.c, hash_spread): integers that share
;;;; trailing zero bits (a stride of 4096, as pages and addresses have) and floats (whose low bits are mostly
;;;; clear) spread over the slots. Their slot was the hash's low bits, all alike, and the probes of N such keys
;;;; ran in one cluster: N^2 (200000 keys of a stride of 4096: most of a minute).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; a line for each value (FORMAT ~S: PRINT's form, no trailing space)
(defun show (x) (format t "~S~%" x))

;; N keys K(I) into a table of TEST, each read back: (count, the sum of the values read, the keys not found,
;; the count MAPHASH sees)
(defun fill-read (n test key)
  (let ((h (make-hash-table :test test)) (sum 0) (missing 0) (seen 0))
    (dotimes (i n) (setf (gethash (funcall key i) h) i))
    (dotimes (i n)
      (multiple-value-bind (v found) (gethash (funcall key i) h)
        (if found (incf sum v) (incf missing))))
    (maphash (lambda (k v) (declare (ignore k v)) (incf seen)) h)
    (list (hash-table-count h) sum missing seen)))

;; integers of a stride of 4096 and of 65536, as EQL and EQUAL keys
(show (fill-read 200000 'eql (lambda (i) (* i 4096))))           ; (200000 19999900000 0 200000)
(show (fill-read 100000 'eql (lambda (i) (* i 65536))))          ; (100000 4999950000 0 100000)
(show (fill-read 100000 'equal (lambda (i) (* i 4096))))         ; (100000 4999950000 0 100000)
;; integers past an immediate's range (boxed), a stride of 2^62
(show (fill-read 50000 'eql (lambda (i) (* (1+ i) (expt 2 62)))))  ; (50000 1249975000 0 50000)
;; floats: whole numbers and halves, as EQL and EQUAL keys
(show (fill-read 100000 'eql (lambda (i) (* i 1.0d0))))          ; (100000 4999950000 0 100000)
(show (fill-read 100000 'equal (lambda (i) (* i 0.5d0))))        ; (100000 4999950000 0 100000)
;; lists of such integers as EQUAL keys
(show (fill-read 50000 'equal (lambda (i) (list (* i 4096) 0)))) ; (50000 1249975000 0 50000)
;; a key removed and put back, beside keys of its cluster
(let ((h (make-hash-table)))
  (dotimes (i 1000) (setf (gethash (* i 4096) h) i))
  (dotimes (i 500) (remhash (* 2 i 4096) h))
  (setf (gethash 0 h) 'back)
  (show (list (hash-table-count h) (gethash 0 h) (gethash 4096 h) (gethash 8192 h))))  ; (501 BACK 1 NIL)
;; -0.0 and 0.0 are EQL (ctil's EQL compares a float's value), so a table finds one by the other
(let ((h (make-hash-table)) (e (make-hash-table :test 'equal)))
  (setf (gethash 0.0d0 h) 'zero (gethash (list 1 0.0d0) e) 'list)
  (show (list (eql -0.0d0 0.0d0) (gethash -0.0d0 h) (gethash (list 1 -0.0d0) e))))  ; (T ZERO LIST)
;; regression: live container bounds exceed old 65536 hash / 16384 stream limits without overflowing
(let ((hs (make-array 70000)) (ss (make-array 20000)))
  (dotimes (i 70000) (setf (aref hs i) (make-hash-table)))
  (dotimes (i 20000) (setf (aref ss i) (make-string-output-stream)))
  (unless (and (hash-table-p (aref hs 69999)) (string= (get-output-stream-string (aref ss 19999)) ""))
    (error "container bound regression")))
