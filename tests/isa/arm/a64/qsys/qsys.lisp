;;;; qsys.lisp - prog.s in xspe's a57 model, for qsys.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; *QSYS-PROG* (prog.s's .text) at physical address 0, the core reset there
;;;; (RVBAR_EL3 0, MPIDR_EL1 #x80000000: core 0 of qemu's virt) and run to
;;;; prog.s's dump (#x40001800); the words from #x40080000 to x28 printed in
;;;; hex, as qsys.cmake prints what qemu-system-aarch64 wrote.
(in-package :isa.a64)

(defvar *cpu* (make-a64))
(lib:ref-host-file-slurp *qsys-prog*)
(let ((data (gethash *qsys-prog* lib:*ref-host-files*)))
  (dotimes (i (length data)) (a64-bus-write8 i 0 (aref data i))))
(setf (a64-mpidr *cpu*) #x80000000 (a64-rvbar *cpu*) 0)
(a64-reset *cpu*)
(a64-run *cpu* #x40001800 200000)
(unless (= (a64-pc *cpu*) #x40001800)
  (format t "stopped at ~X with exception ~D (refused ~D)~%" (a64-pc *cpu*) (a64-exc *cpu*) (a64-refused *cpu*)))
(do ((a #x40080000 (+ a 8))) ((>= a (aref (a64-x *cpu*) 28)))
  (format t "~16,'0X~%" (a64-bus-read64 a 1)))
