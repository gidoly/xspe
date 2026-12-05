;; program D of casprg.lisp in the deterministic scheduler: four threads,
;; 500 atomic increments each, slices of 100 instructions so that slices end
;; between a lwarx and its stwcx.
(in-package :sys.ps3.lv2)

(defvar *cpu* (make-ppu))
(setq *sched-quantum* 100)
(let ((n (run-program-d *cpu* 500 10000000)))
  (format t "count ~D, stop ~D, threads ~D~%" n *sched-stop* *thr-created*))
(setq *sched-quantum* 10000)

;; with an SPU (spucas.lisp): 500 increments a PPU thread, 500 by the SPU
(setq *sched-quantum* 100)
(let ((n (run-program-e *cpu* 500 500 10000000)))
  (format t "count with the SPU ~D, stop ~D~%" n *sched-stop*))
(setq *sched-quantum* 10000)

;; with three SPUs and their marks (spuhost.lisp, F): 4 x 500 + 3 x 500
(setq *sched-quantum* 100)
(let ((n (run-program-f *cpu* 500 500 10000000)))
  (format t "count with three SPUs ~D, stop ~D~%" n *sched-stop*)
  (dotimes (k 3) (format t "mark ~8,'0X~%" (mem-read 32 (+ prog-data #x200 (* 16 k))))))
(setq *sched-quantum* 10000)

;; a thread and a SPURS task in turn (spuhost.lisp, H): 20 signals, 20 counts
(let ((n (run-program-h *cpu* 20 10000000)))
  (format t "the task's count ~D, stop ~D~%" n *sched-stop*))

;; F with a watch (spuhost.lisp, W): on SPU 0's mark, then on one word for
;; SPUs 1 and 2 (in the order the turns run here)
(setq *sched-quantum* 100)
(let ((n (run-program-fw *cpu* 100 100 10000000 #x200 #x210 #x220 #x200)))
  (format t "watched count ~D, stop ~D~%" n *sched-stop*))
(let ((n (run-program-fw *cpu* 100 100 10000000 #x200 #x230 #x230 #x230)))
  (format t "watched count, one word for two SPUs ~D, stop ~D~%" n *sched-stop*))
(setq *sched-quantum* 10000)

;; the three SPUs on a job guard's count against a thread's notifies
;; (spuhost.lisp, G): 501 - 500 + 3 x 500
(setq *sched-quantum* 100)
(let ((n (run-program-g *cpu* 500 500 10000000)))
  (format t "the guard's count with three SPUs ~D, stop ~D~%" n *sched-stop*)
  (dotimes (k 3) (format t "mark ~8,'0X~%" (mem-read 32 (+ prog-data #x200 (* 16 k))))))
(setq *sched-quantum* 10000)
;; an SPU waiting for its reservation to be lost, a thread storing to the
;; line (spuhost.lisp, L): 20 stores, each ends the wait
(let ((n (run-program-l *cpu* 20 10000000)))
  (format t "the waiting SPU's count ~D, stop ~D~%" n *sched-stop*))
;; an SPU thread group of two threads sending events to a PPU thread
;; (sputhrprg.lisp, S): 2 x 50 events, 50 x 1000 + 50 x 2000 + 2 x 1225
(let ((n (run-program-s *cpu* 50 10000000)))
  (format t "the group's events ~D, stop ~D~%" n *sched-stop*)
  (show-program-s))
