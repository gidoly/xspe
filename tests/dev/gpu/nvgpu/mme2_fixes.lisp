;; MME2 256-slot start table, multi-call MME_DMA_READ_FIFOED queue, split-packet CALL_MME_MACRO+DATA,
;; and mme2-insn.lisp ISA fixes (backward JAL, loop-end taken branch / end-next, pred-mode=UUUU with
;; pred=load0, and chained ADDC/SUBB carry propagation).

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +opb+ #x2000)
(defconstant +data+ #x5000)
(defconstant +data2+ #x5100)
(defconstant +ch+ 21)

(maxwell-reset)
(gmmu-map 0 +guest+ #x20000 0)

(defun gput (gva v) (wmem-write 32 (gmmu-translate gva) v))
(defvar *opb* +opb+)
(defun h (mode sub m n) (pb-header mode sub m n))

(defun submit-run (ws)
  (let ((va *opb*) (n (length ws)))
    (loop for x in ws for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)))
    (maxwell-submit-begin +ch+ 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))

(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

(defun clear-scratch ()
  (dotimes (i 8) (setf (mx-r3d +ch+ (+ #xD00 i)) 0)))

(defun upload (slot pc insns)
  (let ((ws (isa.nvmme::assemble insns)))
    (submit-run
     (append (list (h 1 0 #x45 1) pc
                   (h 3 0 #x46 (length ws)))
             ws
             (list (h 1 0 #x47 1) slot
                   (h 1 0 #x48 1) pc)))))

(defmacro with-asm (&body body)
  `(flet ((ins (&rest a) (apply #'isa.nvmme::ins a))
          (mov (&rest a) (apply #'isa.nvmme::mov a))
          (mov2 (&rest a) (apply #'isa.nvmme::mov2 a))
          (snd (&rest a) (apply #'isa.nvmme::snd a))
          (snd2 (&rest a) (apply #'isa.nvmme::snd2 a))
          (nop () (isa.nvmme::nop)))
     ,@body))

(submit-run (list (h 1 0 0 1) +class-3d+))

;;; 1) 256 macro start slots on GA10F: slots >= 0x80 must not alias slots 0..0x7F
(with-asm
  (upload 5 #x10 (list (mov 'r0 'imm #x555) (snd #xD00 'r0 1) (nop)))
  (upload #x85 #x20 (list (mov 'r0 'imm #x1585) (snd #xD01 'r0 1) (nop)))
  (upload #xFF #x30 (list (mov 'r0 'imm #x7FFF) (snd #xD02 'r0 1) (nop))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 5)) 0)
                  (h 4 0 (+ #xE00 (* 2 #x85)) 0)
                  (h 4 0 (+ #xE00 (* 2 #xFF)) 0)))
(check "slots-256"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02)
             (mx-mme-start +ch+ 5) (mx-mme-start +ch+ #x85) (mx-mme-start +ch+ #xFF))
       '(#x555 #x1585 #x7FFF 48 96 144))

;;; 2) Split-packet CALL_MME_MACRO(n) + CALL_MME_DATA(n): single execution collecting all params
(with-asm
  (upload 10 #x40 (list (mov2 'r0 'load0 0 'r1 'load1 0)
                        (mov2 'r2 'load0 0 'r3 'load1 0)
                        (snd2 #xD00 'r0 #xD01 'r1)
                        (snd2 #xD02 'r2 #xD03 'r3 1)
                        (nop))))

(clear-scratch)
(let ((calls-before *mx-macros*))
  (submit-run (list (h 1 0 (+ #xE00 (* 2 10)) 1) #x11
                    (h 3 0 (+ #xE00 (* 2 10) 1) 2) #x22 #x33
                    (h 4 0 (+ #xE00 (* 2 10) 1) #x44)))
  (check "split-packet-call"
         (list (- *mx-macros* calls-before)
               (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02) (mx-r3d +ch+ #xD03)
               isa.nvmme:*mme2-past-params*)
         '(1 #x11 #x22 #x33 #x44 0)))

;;; 3) Multiple MME_DMA_READ_FIFOED calls with changing SET_MME_MEM_ADDRESS before one barrier
(gput +data+ 101)
(gput (+ +data+ 4) 102)
(gput +data2+ 201)
(gput (+ +data2+ 4) 202)
(with-asm
  (upload 11 #x50 (list (mov2 'r0 'imm +data+ 'r1 'imm 2)
                        (snd2 #x154 'zero #x155 'r0)
                        (snd #x158 'r1)
                        (mov 'r0 'imm +data2+)
                        (snd2 #x155 'r0 #x158 'r1)
                        (mov2 'r6 'imm #x1000 'r7 'imm 1)
                        (ins :op0 'extended :a0 'r6 :b0 'r7)
                        (mov2 'r2 'load0 0 'r3 'load1 0)
                        (mov2 'r4 'load0 0 'r5 'load1 0)
                        (snd2 #xD00 'r2 #xD01 'r3)
                        (snd2 #xD02 'r4 #xD03 'r5 1)
                        (nop))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 11)) 0)))
(check "multi-fifo-barrier"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02) (mx-r3d +ch+ #xD03)
             isa.nvmme:*mme2-past-params*)
       '(101 102 201 202 0))

;;; 4) Backward JAL (#x9FFE = -2)
(with-asm
  (upload 12 #x70 (list (mov2 'r0 'imm 0 'r1 'imm 0)
                        (ins :op0 'jal :i0 #x8002)
                        (ins :d0 'r0 :a0 'r0 :b0 'imm :i0 10 :op1 'jal :i1 #x8003)
                        (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 7)
                        (ins :op0 'jal :i0 #x9FFE)
                        (snd2 #xD00 'r0 #xD01 'r1 1)
                        (nop))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 12)) 0)))
(check "backward-jal"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01))
       '(10 7))

;;; 5) loop-end: suppress end-next while looping back, and do not loop back on taken branch
(with-asm
  (upload 13 #x80 (list (mov2 'r0 'imm 3 'r1 'zero 0)
                        (ins :op0 'loop :a0 'r0 :i0 2)
                        (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 1 :end 1)
                        (snd #xD00 'r1)
                        (snd #xD01 'r0)))
  (upload 14 #x90 (list (mov2 'r0 'imm 5 'r1 'zero 0)
                        (mov 'r2 'imm 2)
                        (ins :op0 'loop :a0 'r0 :i0 3)
                        (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 1)
                        (ins :op0 'beq :a0 'r1 :b0 'r2 :i0 #x8002)
                        (snd #xD02 'r0)
                        (snd #xD03 'r1 1)
                        (nop))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 13)) 0)
                  (h 4 0 (+ #xE00 (* 2 14)) 0)))
(check "loop-end-branch-and-endnext"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02) (mx-r3d +ch+ #xD03))
       '(3 0 0 2))

;;; 6) pred-mode=UUUU with pred=load0 must not consume a parameter
(with-asm
  (upload 15 #xA0 (list (ins :pmode 'uuuu :pred 'load0 :d0 'r0 :a0 'imm :i0 42)
                        (mov 'r1 'load0 0)
                        (snd2 #xD00 'r0 #xD01 'r1 1)
                        (nop))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 15)) 99)))
(check "pred-uuuu-load0"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) isa.nvmme:*mme2-past-params*)
       '(42 99 0))

;;; 7) Chained ADDC and SUBB carry/borrow propagation
(with-asm
  (upload 16 #xB0 (list (mov2 'r0 'load0 0 'r1 'imm 1)
                        (ins :op0 'add :d0 'r2 :a0 'r0 :b0 'r1 :op1 'addc :d1 'r3 :a1 'r0 :b1 'zero)
                        (ins :op0 'addc :d0 'r4 :a0 'zero :b0 'zero)
                        (ins :op0 'sub :d0 'r5 :a0 'zero :b0 'r1 :op1 'subb :d1 'r6 :a1 'zero :b1 'zero)
                        (ins :op0 'subb :d0 'r7 :a0 'imm :i0 5 :b0 'zero)
                        (snd2 #xD00 'r2 #xD01 'r3)
                        (snd2 #xD02 'r4 #xD03 'r5)
                        (snd2 #xD04 'r6 #xD05 'r7 1)
                        (nop))))

(clear-scratch)
(submit-run (list (h 5 0 (+ #xE00 (* 2 16)) 1) #xFFFFFFFF))
(check "chained-addc-subb-carry"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02)
             (mx-r3d +ch+ #xD03) (mx-r3d +ch+ #xD04) (mx-r3d +ch+ #xD05))
       '(0 0 1 #xFFFFFFFF #xFFFFFFFF 4))

;;; 8) JAL at loop-end must not loop back, and JAL with end-next=1 must still end after target
(with-asm
  (upload 17 #xD0 (list (mov2 'r0 'imm 5 'r1 'zero 0)
                        (ins :op0 'loop :a0 'r0 :i0 3)
                        (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 1)
                        (ins :op0 'jal :i0 #x8002)
                        (ins :d0 'r1 :a0 'r1 :b0 'imm :i0 100)
                        (ins :op0 'jal :i0 #x8002 :end 1)
                        (snd #xD02 'r0)
                        (snd #xD00 'r1)
                        (snd #xD01 'r0))))

(clear-scratch)
(submit-run (list (h 4 0 (+ #xE00 (* 2 17)) 0)))
(check "jal-at-loop-end"
       (list (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01) (mx-r3d +ch+ #xD02))
       '(1 0 0))

;;; 9) Multi-channel MME_DMA_READ_FIFOED queue isolation across channels and unrelated channel reset
(defconstant +ch2+ 22)
(defun submit-run-ch (ch ws)
  (let ((va *opb*) (n (length ws)))
    (loop for x in ws for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *opb* (+ *opb* (* 4 n)))
    (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior va (ash n 42)))
    (maxwell-run 0)))

(defun upload-ch (ch slot pc insns)
  (let ((ws (isa.nvmme::assemble insns)))
    (submit-run-ch ch
     (append (list (h 1 0 #x45 1) pc
                   (h 3 0 #x46 (length ws)))
             ws
             (list (h 1 0 #x47 1) slot
                   (h 1 0 #x48 1) pc)))))

(submit-run-ch +ch2+ (list (h 1 0 0 1) +class-3d+))
(gput +data+ 301)
(gput (+ +data+ 4) 302)
(gput +data2+ 401)
(gput (+ +data2+ 4) 402)
(with-asm
  (let ((prog (list (mov2 'r6 'imm #x1000 'r7 'imm 1)
                    (ins :op0 'extended :a0 'r6 :b0 'r7)
                    (mov2 'r2 'load0 0 'r3 'load1 0)
                    (snd2 #xD00 'r2 #xD01 'r3 1)
                    (nop))))
    (upload-ch +ch+ 18 #xE0 prog)
    (upload-ch +ch2+ 18 #xE0 prog)))

(clear-scratch)
(setf (mx-r3d +ch2+ #xD00) 0 (mx-r3d +ch2+ #xD01) 0)
(submit-run-ch +ch+ (list (h 1 0 #x154 2) 0 +data+ (h 4 0 #x158 2)))
(submit-run-ch +ch2+ (list (h 1 0 #x154 2) 0 +data2+ (h 4 0 #x158 2)
                           (h 4 0 (+ #xE00 (* 2 18)) 0)))
(mx-macro-channel-reset 23)
(submit-run-ch +ch+ (list (h 4 0 (+ #xE00 (* 2 18)) 0)))
(check "multi-channel-fifo-isolation"
       (list (mx-r3d +ch2+ #xD00) (mx-r3d +ch2+ #xD01)
             (mx-r3d +ch+ #xD00) (mx-r3d +ch+ #xD01)
             isa.nvmme:*mme2-past-params*)
       '(401 402 301 302 0))

;;; 10) Re-entrant MME2 macro execution does not clobber outer state, params, or step counter
(with-asm
  (upload-ch +ch+ 19 #xF0 (list (mov 'r0 'load0 0)
                                (snd #xD04 'r0)
                                (mov 'r1 'load0 0)
                                (snd #xD05 'r1 1)
                                (nop)))
  (upload-ch +ch2+ 20 #xF8 (list (mov 'r0 'load0 0)
                                 (snd #xD06 'r0 1)
                                 (nop))))

(clear-scratch)
(setf (mx-r3d +ch2+ #xD06) 0)
(let ((saved-send (symbol-function 'isa.nvmme:mme2-send))
      (fired nil))
  (unwind-protect
       (progn
         (setf (symbol-function 'isa.nvmme:mme2-send)
               (lambda (m v)
                 (funcall saved-send m v)
                 (when (and (not fired) (= m #xD04) (= *mx-mme2-ch* +ch+))
                   (setq fired t)
                   (setf (mx-mme-param +ch2+ 0) #xCC)
                   (mx-macro-run +ch2+ 20 1))))
         (submit-run-ch +ch+ (list (h 1 0 (+ #xE00 (* 2 19)) 1) #xAA
                                   (h 4 0 (+ #xE00 (* 2 19) 1) #xBB))))
    (setf (symbol-function 'isa.nvmme:mme2-send) saved-send)))
(check "reentrant-mme2-isolation"
       (list (mx-r3d +ch+ #xD04) (mx-r3d +ch+ #xD05) (mx-r3d +ch2+ #xD06)
             *mx-mme2-depth* *mx-mme2-unit* isa.nvmme:*mme2-cut*)
       '(#xAA #xBB #xCC 0 0 0))
