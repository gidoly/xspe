;; a PPU program of atomic increments, after schedprg.lisp (its helpers):
;; the main thread starts three workers, and each of the four threads adds 1
;; to one word N times with lwarx and stwcx., retrying a store that fails;
;; main joins the workers and exits. The word must be 4N: in the
;; deterministic mode (a slice may end between lwarx and stwcx.) and in the
;; host mode (src/core/sched/host.lisp), where the store-conditionals of threads
;; in parallel are host compare-and-swaps (the ppc-cas switch).
(in-package :sys.ps3.lv2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cas-asm*
    `(main-d
      (lis 30 4)
      (addi 3 30 #x60) (addi 4 30 #x70) (li 5 0) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (addi 3 30 #x68) (addi 4 30 #x70) (li 5 0) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (addi 3 30 #x78) (addi 4 30 #x70) (li 5 0) (li 6 500) (lis 7 1) (li 8 1) (addi 9 30 #x90)
      ,@(hcall "sys_ppu_thread_create")
      (lwz 28 #x104 30) (addi 29 30 #x100)
      m-retry
      (lwarx 5 0 29) (addi 5 5 1) (stwcx. 5 0 29) (bne m-retry)
      (addi 28 28 -1) (cmpwi 28 0) (bne m-retry)
      (ld 3 #x60 30) (addi 4 30 #x88) ,@(syscall 44)
      (ld 3 #x68 30) (addi 4 30 #x88) ,@(syscall 44)
      (ld 3 #x78 30) (addi 4 30 #x88) ,@(syscall 44)
      (li 3 0) ,@(syscall 41)

      worker-d
      (mflr 31) (lis 30 4) (lwz 28 #x104 30) (addi 29 30 #x100)
      w-retry
      (lwarx 5 0 29) (addi 5 5 1) (stwcx. 5 0 29) (bne w-retry)
      (addi 28 28 -1) (cmpwi 28 0) (bne w-retry)
      (li 3 0) (mtlr 31) (blr))))

(defconstant cas-org #x20000)

(defmacro define-cas-program (name)
  `(define-words ,name ,(ppu-assemble *cas-asm* cas-org)))

(define-cas-program *cas-prog*)

(defmacro cas-label (label) (asm-label *cas-asm* label cas-org))

(defun run-program-d (cpu n max)
  "boot program D as the process, each thread adding N, run it for at most
   MAX instructions -> the counter"
  (declare (type ppu cpu) (type (unsigned-byte 32) n) (type (unsigned-byte 64) max))
  (sched-program cpu (cas-label main-d))
  (dotimes (i (length *cas-prog*))
    (mem-write 32 (+ cas-org (* 4 i)) (aref *cas-prog* i)))
  (mem-write 32 (+ prog-data #x70) (cas-label worker-d))
  (mem-write 32 (+ prog-data #x100) 0)
  (mem-write 32 (+ prog-data #x104) n)
  (sched-run cpu max)
  (mem-read 32 (+ prog-data #x100)))
