;; body.s in xspe's A64 interpreter (qemu.cmake): its words, read from
;; *QEMU-BODY* (the .text of body.o), at 0x10000 of the wide space, called
;; with x30 = 0 and the stack at 0x40000000, run until it returns; x0-x28
;; printed as qemu.cmake prints qemu-aarch64's.
(in-package :isa.a64)

(defvar *cpu* (make-a64))
(lib:ref-host-file-slurp *qemu-body*)
(let ((data (gethash *qemu-body* lib:*ref-host-files*)))
  (dotimes (i (length data)) (wmem-write 8 (+ #x10000 i) (aref data i))))
(setf (a64-pc *cpu*) #x10000 (aref (a64-x *cpu*) 30) 0 (aref (a64-x *cpu*) 31) #x40000000)
(a64-run *cpu* 0 100000)
(unless (and (= (a64-exc *cpu*) 0) (= (a64-pc *cpu*) 0))
  (format t "stopped at ~X with exception ~D~%" (a64-pc *cpu*) (a64-exc *cpu*)))
(dotimes (r 29) (format t "x~D ~16,'0X~%" r (aref (a64-x *cpu*) r)))
