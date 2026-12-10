;; The kernel's tests: kern.nro (kern.s, made by mkfix.cmake) loaded, its
;; main thread booted with the part to run in X0, the run to its
;; ExitProcess, then the results the part wrote. KERN-PART is shared by
;; kernel.lisp (ctil --eval and ECL: the deterministic mode) and kernhost.lisp
;; (lowered to C, the host mode); it prints with the host's console only.
(in-package :sys.horizon.kernel)

(declaim (type u64 *res*))
(defparameter *res* 0)

(defun show (what v)
  (declare (type u64 v))
  (host-write-string what)
  (host-write-string " ")
  (host-write-hex v 8)
  (host-newline))

;; (show-words (offset "what") ...): the 32-bit results at *RES* + offset
(defmacro show-words (&rest items)
  `(progn ,@(mapcar (lambda (i) `(show ,(second i) (wr32 (+ *res* ,(first i))))) items)))

(defun kern-load ()
  "load kern.nro afresh -> 1 when it loaded"
  (stage-reset)
  (if (= (program-load-nro (stage-kern-nro) +kern-nro-len+) fmt-ok)
      (progn (setq *res* (+ (aref *mod-base* 0) (aref *mod-data* 0))) 1)
      0))

(defun kern-part (part iters)
  "run part PART of kern.s (4: ITERS increments a thread) and print its results"
  (declare (type u64 part iters))
  (host-write-string "part ")
  (host-write-udec part)
  (host-newline)
  (when (= (kern-load) 1)
    (ww64 (+ *res* #xF8) iters)
    (kernel-reset)
    (vm-boot +code-base+)
    (kernel-boot *program-entry* part +code-base+ 44 0)
    (kernel-run 100000000)
    (show "stop" *sched-stop*)
    (cond
      ((= part 1)
       (show-words (0 "CreateThread priority 70") (4 "CreateThread core 7") (8 "CreateThread A")
                   (12 "CreateThread B") (16 "StartThread A") (20 "StartThread A again")
                   (24 "StartThread 0x1234") (28 "SetThreadPriority B 30") (32 "GetThreadPriority B")
                   (36 "  priority") (40 "SetThreadPriority B 2") (44 "SetThreadCoreMask B 1 3")
                   (48 "GetThreadCoreMask B") (52 "  ideal core") (56 "  mask") (64 "SetThreadCoreMask mask 0")
                   (68 "SetThreadCoreMask core 2 mask 3") (72 "SetThreadCoreMask mask 0x10")
                   (76 "StartThread B") (80 "WaitSynchronization A, B") (84 "  index")
                   (88 "WaitSynchronization B") (92 "  index") (96 "WaitSynchronization none, 0")
                   (100 "WaitSynchronization pseudo-handle") (104 "WaitSynchronization 65")
                   (108 "CloseHandle A") (112 "CloseHandle A again") (116 "the end")
                   (#x84 "A's argument") (#x88 "B's argument")))
      ((= part 2)
       (show-words (0 "WaitSynchronization consumer") (4 "the consumer's sum") (8 "the mutex at the end")))
      ((= part 3)
       (show-words (0 "WaitForAddress misaligned") (4 "WaitForAddress type 7") (8 "WaitIfEqual 5")
                   (12 "WaitIfLessThan 1, no time") (16 "WaitIfEqual 0, 2 ms") (20 "SignalAndIncrementIfEqual 7")
                   (24 "SignalToAddress type 9") (28 "Signal W") (32 "Signal W2") (36 "SignalAndIncrementIfEqual 1")
                   (40 "SignalAndModifyByWaitingCountIfEqual 2") (44 "W") (48 "W2") (52 "waiter 1 saw W not 0")
                   (56 "waiter 2's result")))
      ((= part 5)
       (show-words (0 "the started thread of 43 ran: order") (4 "StartThread returned: order")
                   (8 "the mover of 46 ran on core") (12 "the spinner's end (1: the flag seen)")
                   (16 "the owner's priority after its sleep") (20 "the owner after its unlock: order")
                   (24 "  its priority") (28 "the second spinner saw the flag: order")
                   (32 "the asker got the mutex: order")))
      (t
       (show-words (0 "CreateThread core 0") (4 "CreateThread core 1") (8 "CreateThread core 2")
                   (16 "the word"))
       (show "the pair's low doubleword" (wr64 (+ *res* 24)))
       (show "the pair's high doubleword" (wr64 (+ *res* 32)))))))
