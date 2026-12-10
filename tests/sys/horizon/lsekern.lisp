;; A64's atomics (FEAT_LSE) from four threads: lse.nro (lse.s, made by
;; mkfix.cmake) loaded, its main thread booted, the run to its
;; ExitProcess, then the counters it left. LSE-RUN is shared by lserun.lisp
;; (ctil --eval: the deterministic mode) and lsehost.lisp (lowered to C: the
;; host mode, a host thread for each guest thread); it prints with the
;; host's console only. With N iterations a thread, a count that no thread
;; splits is 4N (a byte's and a halfword's modulo their size), the pair's
;; high doubleword 8N, the XOR 0, the unsigned max N, the signed min -N,
;; the set bits #xF and the cleared word #xFFFFFFF0.
(in-package :sys.horizon.kernel)

(declaim (type u64 *lse-res*))
(defparameter *lse-res* 0)

(defun lse-show (what v width)
  (declare (type u64 v width))
  (host-write-string what)
  (host-write-string " ")
  (host-write-hex v width)
  (host-newline))

(defun lse-run (iters)
  "run lse.s with ITERS iterations a thread and print its results"
  (declare (type u64 iters))
  (host-write-string "iterations ")
  (host-write-udec iters)
  (host-newline)
  (stage-reset)
  (when (= (program-load-nro (stage-lse-nro) +lse-nro-len+) fmt-ok)
    (setq *lse-res* (+ (aref *mod-base* 0) (aref *mod-data* 0)))
    (ww64 (+ *lse-res* #x30) iters)
    (kernel-reset)
    (vm-boot +code-base+)
    (kernel-boot *program-entry* 0 +code-base+ 44 0)
    (kernel-run 100000000)
    (lse-show "stop" *sched-stop* 8)
    (lse-show "CreateThread core 0" (wr32 *lse-res*) 8)
    (lse-show "CreateThread core 1" (wr32 (+ *lse-res* 4)) 8)
    (lse-show "CreateThread core 2" (wr32 (+ *lse-res* 8)) 8)
    (lse-show "ldaddal word" (wr32 (+ *lse-res* #x40)) 8)
    (lse-show "staddl doubleword" (wr64 (+ *lse-res* #x48)) 16)
    (lse-show "ldaddb byte" (ldb (byte 8 0) (wr32 (+ *lse-res* #x50))) 2)
    (lse-show "ldaddlh halfword" (ldb (byte 16 16) (wr32 (+ *lse-res* #x50))) 4)
    (lse-show "swpa lock" (wr32 (+ *lse-res* #x54)) 8)
    (lse-show "the word under the lock" (wr32 (+ *lse-res* #x58)) 8)
    (lse-show "casal loop" (wr64 (+ *lse-res* #x60)) 16)
    (lse-show "caspal loop, low" (wr64 (+ *lse-res* #x70)) 16)
    (lse-show "caspal loop, high" (wr64 (+ *lse-res* #x78)) 16)
    (lse-show "ldeoral" (wr32 (+ *lse-res* #x80)) 8)
    (lse-show "ldumax" (wr32 (+ *lse-res* #x84)) 8)
    (lse-show "ldsmin" (wr32 (+ *lse-res* #x88)) 8)
    (lse-show "ldsetal" (wr32 (+ *lse-res* #x8C)) 8)
    (lse-show "ldclral" (wr32 (+ *lse-res* #x90)) 8)))
