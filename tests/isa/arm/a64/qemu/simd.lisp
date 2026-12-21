;; simd.s in xspe's A64 interpreter (simd.cmake): its words, read from
;; *SIMD-BODY* (the .text of simd.o), at 0x10000 of the wide space, called
;; with x0 the record buffer at 0x200000, x30 = 0 and the stack at
;; 0x40000000, run until it returns; the records (x0 bytes, or up to x28
;; where it stops before) printed as
;; simd.cmake prints qemu-aarch64's: a record's number and its 32 bytes.
(in-package :isa.a64)

(defvar *cpu* (make-a64))
(lib:ref-host-file-slurp *simd-body*)
(let ((data (gethash *simd-body* lib:*ref-host-files*)))
  (dotimes (i (length data)) (wmem-write 8 (+ #x10000 i) (aref data i))))
(setf (a64-pc *cpu*) #x10000 (aref (a64-x *cpu*) 0) #x200000 (aref (a64-x *cpu*) 30) 0
      (aref (a64-x *cpu*) 31) #x40000000)
(a64-run *cpu* 0 10000000)
;; stopped elsewhere: the records written so far (x28 the next one's address)
(defvar *done* (and (= (a64-exc *cpu*) 0) (= (a64-pc *cpu*) 0)))
(unless *done*
  (format t "stopped at ~X with exception ~D~%" (a64-pc *cpu*) (a64-exc *cpu*)))
(dotimes (k (floor (if *done* (aref (a64-x *cpu*) 0) (- (aref (a64-x *cpu*) 28) #x200000)) 32))
  (format t "~D " k)
  (dotimes (i 32) (format t "~2,'0X" (wmem-read 8 (+ #x200000 (* 32 k) i))))
  (terpri))
