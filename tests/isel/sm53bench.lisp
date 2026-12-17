;;;; sm53bench.lisp - the same SM53 programs for ROCm and for Vulkan, larger, to time both (rocm_bench, isel_sm53rdna_bench).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Integer SM53 programs of the instructions both GPU hosts cover,
;;;; generated from a seed: BENCH-ILP8 runs eight independent chains (each
;;;; instruction reads its chain's last value and the inputs, so no value is
;;;; dead and eight are in flight), BENCH-CHAIN one (each instruction waits
;;;; for the one before), BENCH-CBUF eight chains whose operands come from
;;;; the constant banks too, all straight-line; BENCH-LOOP a loop of 64 such
;;;; instructions run *ROCMBENCH-ITERS* times (a counter in R10 against its
;;;; last value in R12, whose predicate ISET and R2P make, a BRA under it
;;;; back: the ROCm host's sweep against SPIR-V's structured loop). Each is
;;;; translated by the SPIR-V path (SM53XL) into NAME.spv and by the ROCm
;;;; host's (SM53RX)
;;;; into NAME.co, and run on the interpreter for 64 invocations (R0-R124,
;;;; PR with PT and CC random; the banks 0 and 1 random): NAME.in, NAME.want,
;;;; NAME.u0, NAME.u1, as tests/isel/sm53rdnagpu.lisp writes them. The runners'
;;;; --bench (hsarun.c, gpurun.c) repeat those 64 invocations up to the
;;;; cases' count (*ROCMBENCH-INVOCATIONS*, a multiple of 64), so every
;;;; result word of a timed run is checked. Both translators must take every
;;;; program; each one's sizes are printed (SM53 words, RDNA dwords, SPIR-V
;;;; words).

(in-package :isel)

(defvar *rb-dir* (symbol-value (find-symbol "*ROCMGPU-DIR*" :cl-user)))
(defvar *rb-isa* (symbol-value (find-symbol "*ROCMGPU-ISA*" :cl-user)))
(defvar *rb-invocations* (symbol-value (find-symbol "*ROCMBENCH-INVOCATIONS*" :cl-user)))
(defvar *rb-length* (symbol-value (find-symbol "*ROCMBENCH-LENGTH*" :cl-user)))
(defvar *rb-iters* (symbol-value (find-symbol "*ROCMBENCH-ITERS*" :cl-user)))
(unless (and (integerp *rb-iters*) (<= 1 *rb-iters* 1000000))
  (error "the bench loop's rounds, ~S, are not 1 to 1000000" *rb-iters*))
(unless (and (integerp *rb-invocations*) (> *rb-invocations* 0) (= (mod *rb-invocations* 64) 0))
  (error "the bench's invocations, ~S, are not a positive multiple of 64" *rb-invocations*))
(unless (and (integerp *rb-length*) (<= 16 *rb-length* 2048))
  (error "the bench programs' length, ~S instructions, is not 16 to 2048" *rb-length*))

(defvar *rb-seed* 20261207)
(defun rb-rnd (bits)
  "BITS random bits from the high 15 of each step of the generator"
  (let ((r 0))
    (loop repeat (ceiling bits 15)
          do (setq *rb-seed* (mod (+ (* *rb-seed* 1103515245) 12345) 2147483648)
                   r (logior (ash r 15) (ash *rb-seed* -16))))
    (ldb (byte bits 0) r)))
(defun rb-pick (n) (mod (rb-rnd 16) n))

(defun rb-program (n chains cbuf)
  "N instructions over CHAINS chains (accumulators R1 ..), the other operands inputs from R16-R47 (with CBUF, a
   third of them from the banks), then EXIT -> the items"
  (flet ((in () (+ 16 (rb-pick 32)))
         (cb () (list :cbuf-bank (rb-pick 2) :cbuf-offset (rb-pick 4096))))
    (append
     (loop for i below n
           for acc = (+ 1 (mod i chains))
           collect (if (and cbuf (= (rb-pick 3) 0))
                       (if (= (rb-pick 2) 0)
                           `(iadd-c :rd ,acc :ra ,acc ,@(cb))
                           `(sel-c :rd ,acc :ra ,acc ,@(cb) :pred-s ,(rb-pick 8)))
                       (case (rb-pick 11)
                         (0 `(iadd-r :rd ,acc :ra ,acc :rb ,(in)))
                         (1 `(iadd3-r :rd ,acc :ra ,acc :rb ,(in) :rc ,(in)))
                         (2 `(imad-r :rd ,acc :ra ,acc :rb ,(in) :rc ,(in)))
                         (3 `(imul-r :rd ,acc :ra ,acc :rb ,(in)))
                         (4 `(lop32i :rd ,acc :ra ,acc :imm32 ,(rb-rnd 32) :op ,(rb-pick 3)))
                         (5 `(shl-i :rd ,acc :ra ,acc :imm ,(+ 1 (rb-pick 31)) :w 1))
                         (6 `(shr-i :rd ,acc :ra ,acc :imm ,(+ 1 (rb-pick 31)) :w 1))
                         ;; to 30: neither GPU host has a plan for an arithmetic SHR whose count clamps (31 up)
                         (7 `(shr-i :rd ,acc :ra ,acc :imm ,(+ 1 (rb-pick 30)) :w 0 :signed 1))
                         (8 `(imnmx-r :rd ,acc :ra ,acc :rb ,(in) :signed ,(rb-pick 2) :pred-s 7))
                         (9 `(sel-r :rd ,acc :ra ,acc :rb ,(in) :pred-s ,(rb-pick 8)))
                         (t `(iadd32i :rd ,acc :ra ,acc :imm32 ,(rb-rnd 32))))))
     (list '(exit)))))

(defun rb-loop (iters body chains)
  "ITERS rounds of a body of BODY instructions over CHAINS chains (RB-PROGRAM's): R10 counts the rounds done,
   ISET (R10 at or below R12, which holds ITERS - 1; neither GPU host has a plan for ISET's not-equal, so no
   count down to RZ) and R2P make P0 of it, and a BRA under P0 goes back -> the items"
  (append `((mov32i :rd 10 :imm32 0) (mov32i :rd 12 :imm32 ,(- iters 1)) :head)
          (butlast (rb-program body chains nil))
          '((iadd32i :rd 10 :ra 10 :imm32 1)
            (iset-r :rd 11 :ra 10 :rb 12 :cmp 3 :pred-s 7)
            (r2p-i :ra 11 :imm 1)
            (bra :target (:to :head) :pred 0)
            (exit))))

(defvar *rb-rdna* (make-sm53rx-xl))
(defvar *rb-spv* (make-sm53xl-xl))
(defvar *rb-warp* (isa.nvsass::make-sm53-warp))
(defvar *rb-cases* nil)

(defun rb-write (name ext words)
  (with-open-file (f (format nil "~A/~A.~A" *rb-dir* name ext) :direction :output
                                                               :element-type '(unsigned-byte 8) :if-exists :supersede)
    (map nil (lambda (w) (dotimes (b 4) (write-byte (ldb (byte 8 (* 8 b)) w) f))) words)))

(defun rb-inputs ()
  "64 invocations' input words: R0-R124 random (a third small), PR with PT, CC, KILLED 0"
  (loop repeat 64
        collect (append (loop for r below 125 collect (if (= (rb-pick 3) 0) (rb-rnd 6) (rb-rnd 32)))
                        (list (logior #x80 (rb-rnd 7)) (rb-rnd 4) 0))))

(defun rb-run (words inputs)
  "WORDS on the interpreter for each of INPUTS -> the 128 words each leaves"
  (let ((code #x10000) (out nil) (w *rb-warp*))
    (loop for word in words for i from 0
          do (with-isa (isa.nvsass::sm53) (set-mem 64 (+ code (* 8 i)) word)))
    (loop for base from 0 below 64 by 32
          do (dotimes (lane 32)
               (let ((cpu (aref (isa.nvsass::sm53-warp-lanes w) lane)) (in (nth (+ base lane) inputs)))
                 (dotimes (r 256) (setf (aref (isa.nvsass::sm53-r cpu) r) (if (< r 125) (nth r in) 0)))
                 (setf (isa.nvsass::sm53-pr cpu) (nth 125 in) (isa.nvsass::sm53-cc cpu) (nth 126 in))))
             (isa.nvsass::sm53-warp-start w #xFFFFFFFF code 0)
             (isa.nvsass::sm53-warp-run w 100000000)
             (dotimes (lane 32)
               (let ((cpu (aref (isa.nvsass::sm53-warp-lanes w) lane)))
                 (unless (and (= (isa.nvsass::sm53-warp-exc w) 0) (= (isa.nvsass::sm53-done cpu) 1))
                   (error "the interpreter stopped: exc ~D, lane ~D done ~D" (isa.nvsass::sm53-warp-exc w) lane
                          (isa.nvsass::sm53-done cpu)))
                 (push (append (loop for r below 125 collect (aref (isa.nvsass::sm53-r cpu) r))
                               (list (isa.nvsass::sm53-pr cpu) (isa.nvsass::sm53-cc cpu) (isa.nvsass::sm53-killed cpu)))
                       out))))
    (reverse out)))

(defun rb-case (name items)
  "translate ITEMS' program both ways (both must take it), run it on the interpreter, write the case"
  (let* ((words (rx-program items)) (x *rb-rdna*)
         (n (progn (loop for word in words for i from 0 do (setf (aref (sm53rx-code x) i) word))
                   (sm53rx-translate x (length words))))
         (m (progn (loop for word in words for i from 0 do (setf (aref (sm53xl-code *rb-spv*) i) word))
                   (sm53xl-translate *rb-spv* (length words) 0 1))))
    (when (= n 0)
      (error "~A: the RDNA translator refuses it: why ~D at word ~D (~(~A~))" name (sm53rx-why x) (sm53rx-fail-pc x)
             (if (< (sm53rx-fail-op x) 0) "no instruction"
                 (insn-name (nth (sm53rx-fail-op x) (isa-insn-list 'isa.nvsass::sm53))))))
    (when (= m 0) (error "~A: the SPIR-V translator refuses it: why ~D" name (sm53xl-why *rb-spv*)))
    (with-open-file (f (format nil "~A/~A.co" *rb-dir* name) :direction :output :element-type '(unsigned-byte 8)
                                                           :if-exists :supersede)
      (dolist (b (isa.rdna::rdna-code-object (loop for i below n collect (aref (sm53rx-out x) i)) :processor *rb-isa*
                                             :vgprs (sm53rx-vgprs x) :sgprs (sm53rx-sgprs x)))
        (write-byte b f)))
    (rb-write name "spv" (loop for i below m collect (aref (sm53xl-words *rb-spv*) i)))
    (dotimes (bank 2)
      (dotimes (i 4096) (setf (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)) (rb-rnd 32)))
      (rb-write name (if (= bank 0) "u0" "u1")
                (loop for i below 4096 collect (aref isa.nvsass:*sm53-cb* (+ (* bank 16384) i)))))
    (let* ((inputs (rb-inputs)) (outputs (rb-run words inputs)))
      (rb-write name "in" (loop for in in inputs append in append (make-list 128 :initial-element 0)))
      (rb-write name "want" (loop for in in inputs for o in outputs append in append o)))
    (push (format nil "~A ~D FFFFFFFF -1 0" name *rb-invocations*) *rb-cases*)
    (format t "~A: ~D SM53 instructions in ~D words; RDNA ~D dwords (~D VGPRs, ~D SGPRs); SPIR-V ~D words~%" name
            (count-if #'consp items) (length words) n (sm53rx-vgprs x) (sm53rx-sgprs x) m)))

(rb-case "bench-ilp8" (rb-program *rb-length* 8 nil))
(rb-case "bench-chain" (rb-program *rb-length* 1 nil))
(rb-case "bench-cbuf" (rb-program *rb-length* 8 t))
(rb-case "bench-loop" (rb-loop *rb-iters* 64 8))
(with-open-file (f (format nil "~A/cases" *rb-dir*) :direction :output :if-exists :supersede)
  (dolist (c (reverse *rb-cases*)) (format f "~A~%" c)))
(format t "3 programs of ~D instructions and a loop of 64 run ~D times, ~D invocations each~%" *rb-length* *rb-iters*
        *rb-invocations*)
