;; The SPU's place prices (src/rec/place.lisp): each instruction's price on
;; the CPU host and on the GPU (its SPIR-V covering, or none), then programs
;; priced whole as an SPU runs them: a byte loop of the hot job's kind (no
;; GPU price: named), and programs of lane maps at a job chain's
;; parallelism, with the window of the local store each instance takes to
;; the GPU and back (the measured costs keep every one on x86; an x86 price
;; set high shows the other side). A block entered
;; on every lap of a loop counts once, a program is said once, and the
;; stop that ends a program is free.
(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(define-place-prices isa.spu::spu :spv (isel:spu-tilings))

(format t "an interpreter call: ~D units~%" +place-call-units+)
(let ((gpu 0) (n 0))
  (dolist (i (isa-insn-list 'isa.spu::spu))
    (let ((x (aref *place-x86* (insn-index i))) (s (aref *place-spv* (insn-index i))))
      (incf n)
      (unless (= s +place-none+) (incf gpu))
      (format t "~(~A~) x86 ~D gpu ~A~%" (insn-name i) x (if (= s +place-none+) "-" s))))
  (format t "spu: ~D instructions, ~D with a GPU price~%" n gpu))

;;; programs, as the run loop sees them

;; over the build's table of SPU local code (spu.lisp)
(define-placement isa.spu::spu :decode isa.spu:spu-decode)

(defparameter *cpu* (isa.spu:make-spu))

(defun spu-words (program origin)
  (isa.spu:spu-assemble
   (labels ((f (x) (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
                         ((consp x) (cons (f (car x)) (f (cdr x))))
                         (t x))))
     (f program))
   :origin origin))

(defun run-program (name program n &key (times 1) (laps 1) (data 0) x86)
  "PROGRAM loaded at 0x4C00 of instance 0, one block per run of words up to
   a branch or a stop (64 at most, as a translator's), entered in order LAPS times (a loop: each block
   counts once), DATA bytes written at 0x10000 while it runs (a DMA of its
   input), the program closed at its last word, TIMES times with N
   instances; X86, when given, its CPU host's price instead (the other side
   of the choice)"
  (let* ((words (spu-words program #x4C00)) (ls (isa.spu:spu-ls *cpu*)) (pc #x4C00))
    (loop for w in words for a from #x4C00 by 4 do (isa.spu:spu-ls-store *cpu* a 4 w))
    (lcode-wrote 0 #x4C00 (* 4 (length words)))
    (format t "~A, ~D words, ~D instances:~%" name (length words) n)
    (dotimes (k times)
      (place-open 0 #x4C00)
      (when (> data 0) (lcode-wrote 0 #x10000 data))
      (dotimes (lap laps)
      (setq pc #x4C00)
      (loop while (< pc (+ #x4C00 (* 4 (length words))))
            do (let* ((start pc) (len 0))
                 (loop (let ((op (isa.spu:spu-decode (spu-rec-fetch ls pc))))
                         (incf len) (incf pc 4)
                         (when (or (>= pc (+ #x4C00 (* 4 (length words)))) (>= len +rec-max-insns+)
                                   (member (symbol-name (insn-name (nth op (isa-insn-list 'isa.spu::spu))))
                                           '("BR" "BRZ" "BRNZ" "BI" "STOP") :test #'string=))
                           (return))))
                 (let ((s (lcode-find 0 ls start)))
                   (when (= s +lcode-none+) (setq *rec-pos* 0) (setq s (lcode-commit 0 ls start len 0 0)))
                   (place-block 0 s start)))))
      (when x86 (setf (aref *place-x86-sum* 0) x86))
      (format t "  window ~D bytes, gpu cheaper: ~D~%" (place-window 0) (place-close 0 n (- pc 4))))))

(run-program "byte loop"
             '(top (lqd 5 0 3) (rotqby 6 5 4) (cbd 7 0 8) (shufb 9 6 10 7) (stqd 9 0 8)
               (ai 4 4 1) (ai 8 8 1) (ceqi 11 4 0) (brz 11 top) (stop 0))
             1 :laps 5)
(defparameter *lanes* '((a 3 4 5) (ai 3 3 1) (and 6 3 7) (xor 8 6 9) (ceq 10 8 3) (sf 11 10 4) (or 12 11 6)))
(run-program "lane maps" (append *lanes* '((stop 0))) 1)
(run-program "lane maps" (append *lanes* '((stop 0))) 4096)
(run-program "lane maps, long" (append (loop repeat 40 append *lanes*) '((stop 0))) 1)
(run-program "lane maps, long, run again" (append (loop repeat 40 append *lanes*) '((stop 0))) 4096 :times 2)
(run-program "lane maps, long, 16 KiB of input" (append (loop repeat 40 append *lanes*) '((stop 0))) 4096
             :data 16384)
(run-program "lane maps, an x86 price of 10^12" (append *lanes* '((stop 0))) 4096 :x86 1000000000000)
(run-program "a stop inside" (append *lanes* '((stop 1)) *lanes* '((stop 0))) 4096)
