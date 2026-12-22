;;;; exec.lisp - MC6800/MC6801/MC6803 opcode decode, interrupts, WAI, SWI, reset, step, run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m6800)

;;; ---- Interrupts & Stack Frame Helpers ---------------------------------------------------------

(defun m6800-push-frame (cpu)
  "push 7-byte MC6800 interrupt frame: PCL, PCH, XL, XH, A, B, CC"
  (declare (type m6800 cpu))
  (m6800-push16 cpu (m6800-pc cpu))
  (m6800-push16 cpu (m6800-x cpu))
  (m6800-push8  cpu (m6800-a cpu))
  (m6800-push8  cpu (m6800-b cpu))
  (m6800-push8  cpu (logior (m6800-cc cpu) +cc-fixed+))
  nil)

(defun m6800-take-vector (cpu vec cyc)
  (declare (type m6800 cpu) (type u16 vec) (type u32 cyc))
  (if (= (m6800-wai cpu) 1)
      (setf (m6800-wai cpu) 0)
      (m6800-push-frame cpu))
  (setf (m6800-cc cpu) (logior (m6800-cc cpu) +cc-i+ +cc-fixed+)
        (m6800-pc cpu) (m6800-rd16 vec))
  (m6800-add-cycles cpu cyc)
  nil)

(defun m6800-check-irqs (cpu)
  "service pending NMI / IRQ / 6801-6803 internal interrupts; returns 1 if serviced or WAI"
  (declare (type m6800 cpu))
  (let* ((nmi-now (m6800-nmi cpu))
         (nmi-edge (if (and (/= nmi-now 0) (= (m6800-nmilast cpu) 0)) 1 0))
         (i-open (if (= (logand (m6800-cc cpu) +cc-i+) 0) 1 0)))
    (declare (type u8 nmi-now nmi-edge i-open))
    (setf (m6800-nmilast cpu) nmi-now)
    (cond
      ((= nmi-edge 1)
       (m6800-take-vector cpu +vec-nmi+ 12)
       1)
      ((and (= i-open 1) (/= (m6800-irq cpu) 0))
       (m6800-take-vector cpu +vec-irq+ 12)
       1)
      ((and (= i-open 1) (/= (m6800-icf cpu) 0))
       (m6800-take-vector cpu +vec-icf+ 12)
       1)
      ((and (= i-open 1) (/= (m6800-ocf cpu) 0))
       (m6800-take-vector cpu +vec-ocf+ 12)
       1)
      ((and (= i-open 1) (/= (m6800-tof cpu) 0))
       (m6800-take-vector cpu +vec-tof+ 12)
       1)
      ((and (= i-open 1) (/= (m6800-sci cpu) 0))
       (m6800-take-vector cpu +vec-sci+ 12)
       1)
      ((= (m6800-wai cpu) 1)
       (m6800-add-cycles cpu 2)
       1)
      (t 0))))

;;; ---- Addressing Mode Helpers ------------------------------------------------------------------

(defun m6800-ea (cpu mode)
  "compute effective address for mode: 1=DIR (00xx), 2=IDX (X + unsigned u8), 3=EXT (u16)"
  (declare (type m6800 cpu) (type u8 mode))
  (case mode
    (1 (m6800-fetch8 cpu))
    (2 (wrap 16 (+ (m6800-x cpu) (m6800-fetch8 cpu))))
    (t (m6800-fetch16 cpu))))

(defun m6800-op8-read (cpu mode)
  (declare (type m6800 cpu) (type u8 mode))
  (if (= mode 0)
      (m6800-fetch8 cpu)
      (m6800-rd8 (m6800-ea cpu mode))))

(defun m6800-op16-read (cpu mode)
  (declare (type m6800 cpu) (type u8 mode))
  (if (= mode 0)
      (m6800-fetch16 cpu)
      (m6800-rd16 (m6800-ea cpu mode))))

(defun m6800-mode-cyc (mode imm-c dir-c idx-c ext-c)
  (declare (type u8 mode) (type u32 imm-c dir-c idx-c ext-c))
  (case mode (0 imm-c) (1 dir-c) (2 idx-c) (t ext-c)))

;;; ---- Instruction Definitions (core:definsn) ---------------------------------------------------

(defmacro defm6800-unary (prefix lo-bits alu-fn &key (store t) (rmw-cyc 6) (no-arg nil))
  "define the 4 unary DEFINSNs (A=4x, B=5x, IDX=6x, EXT=7x) for low nibble LO-BITS"
  (let ((a-name (intern (concatenate 'string (symbol-name prefix) "A")))
        (b-name (intern (concatenate 'string (symbol-name prefix) "B")))
        (i-name (intern (concatenate 'string (symbol-name prefix) "-IDX")))
        (e-name (intern (concatenate 'string (symbol-name prefix) "-EXT")))
        (a-enc (concatenate 'string "0100 " lo-bits))
        (b-enc (concatenate 'string "0101 " lo-bits))
        (i-enc (concatenate 'string "0110 " lo-bits))
        (e-enc (concatenate 'string "0111 " lo-bits)))
    `(progn
       (definsn m6800 ,a-name ,a-enc
         (:asm ,(string-downcase (symbol-name a-name)))
         ,(cond (no-arg `(setf (m6800-a cpu) (,alu-fn cpu)))
                (store  `(setf (m6800-a cpu) (,alu-fn cpu (m6800-a cpu))))
                (t      `(,alu-fn cpu (m6800-a cpu))))
         (m6800-add-cycles cpu 2)
         nil)
       (definsn m6800 ,b-name ,b-enc
         (:asm ,(string-downcase (symbol-name b-name)))
         ,(cond (no-arg `(setf (m6800-b cpu) (,alu-fn cpu)))
                (store  `(setf (m6800-b cpu) (,alu-fn cpu (m6800-b cpu))))
                (t      `(,alu-fn cpu (m6800-b cpu))))
         (m6800-add-cycles cpu 2)
         nil)
       (definsn m6800 ,i-name ,i-enc
         (:asm ,(string-downcase (symbol-name i-name)))
         (let ((ea (wrap 16 (+ (m6800-x cpu) (m6800-fetch8 cpu)))))
           (declare (type u16 ea))
           ,(cond (no-arg `(m6800-wr8 ea (,alu-fn cpu)))
                  (store  `(m6800-wr8 ea (,alu-fn cpu (m6800-rd8 ea))))
                  (t      `(,alu-fn cpu (m6800-rd8 ea)))))
         (m6800-add-cycles cpu ,rmw-cyc)
         nil)
       (definsn m6800 ,e-name ,e-enc
         (:asm ,(string-downcase (symbol-name e-name)))
         (let ((ea (m6800-fetch16 cpu)))
           (declare (type u16 ea))
           ,(cond (no-arg `(m6800-wr8 ea (,alu-fn cpu)))
                  (store  `(m6800-wr8 ea (,alu-fn cpu (m6800-rd8 ea))))
                  (t      `(,alu-fn cpu (m6800-rd8 ea)))))
         (m6800-add-cycles cpu ,rmw-cyc)
         nil))))

;; Inherent ops (00h..1Fh)
(definsn m6800 nop "0000 0001" (:asm "nop") (m6800-add-cycles cpu 2) nil)
(definsn m6800 lsrd "0000 0100" (:asm "lsrd") (m6800-lsrd cpu) (m6800-add-cycles cpu 3) nil)
(definsn m6800 asld "0000 0101" (:asm "asld") (m6800-asld cpu) (m6800-add-cycles cpu 3) nil)
(definsn m6800 tap "0000 0110" (:asm "tap")
  (setf (m6800-cc cpu) (logior (m6800-a cpu) +cc-fixed+))
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 tpa "0000 0111" (:asm "tpa")
  (setf (m6800-a cpu) (logior (m6800-cc cpu) +cc-fixed+))
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 inx "0000 1000" (:asm "inx")
  (let ((nx (wrap 16 (+ (m6800-x cpu) 1))))
    (declare (type u16 nx))
    (setf (m6800-x cpu) nx)
    (m6800-set-cc cpu +cc-z+ (if (= nx 0) +cc-z+ 0))
    (m6800-add-cycles cpu 3))
  nil)
(definsn m6800 dex "0000 1001" (:asm "dex")
  (let ((nx (wrap 16 (- (m6800-x cpu) 1))))
    (declare (type u16 nx))
    (setf (m6800-x cpu) nx)
    (m6800-set-cc cpu +cc-z+ (if (= nx 0) +cc-z+ 0))
    (m6800-add-cycles cpu 3))
  nil)
(definsn m6800 clv "0000 1010" (:asm "clv") (m6800-set-cc cpu +cc-v+ 0) (m6800-add-cycles cpu 2) nil)
(definsn m6800 sev "0000 1011" (:asm "sev") (m6800-set-cc cpu +cc-v+ +cc-v+) (m6800-add-cycles cpu 2) nil)
(definsn m6800 clc "0000 1100" (:asm "clc") (m6800-set-cc cpu +cc-c+ 0) (m6800-add-cycles cpu 2) nil)
(definsn m6800 sec "0000 1101" (:asm "sec") (m6800-set-cc cpu +cc-c+ +cc-c+) (m6800-add-cycles cpu 2) nil)
(definsn m6800 cli "0000 1110" (:asm "cli") (m6800-set-cc cpu +cc-i+ 0) (m6800-add-cycles cpu 2) nil)
(definsn m6800 sei "0000 1111" (:asm "sei") (m6800-set-cc cpu +cc-i+ +cc-i+) (m6800-add-cycles cpu 2) nil)
(definsn m6800 sba "0001 0000" (:asm "sba")
  (setf (m6800-a cpu) (m6800-sub8 cpu (m6800-a cpu) (m6800-b cpu) 0))
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 cba "0001 0001" (:asm "cba")
  (m6800-sub8 cpu (m6800-a cpu) (m6800-b cpu) 0)
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 tab "0001 0110" (:asm "tab")
  (setf (m6800-b cpu) (m6800-nzv0-8 cpu (m6800-a cpu)))
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 tba "0001 0111" (:asm "tba")
  (setf (m6800-a cpu) (m6800-nzv0-8 cpu (m6800-b cpu)))
  (m6800-add-cycles cpu 2) nil)
(definsn m6800 daa "0001 1001" (:asm "daa") (m6800-daa cpu) (m6800-add-cycles cpu 2) nil)
(definsn m6800 aba "0001 1011" (:asm "aba")
  (setf (m6800-a cpu) (m6800-add8 cpu (m6800-a cpu) (m6800-b cpu) 0))
  (m6800-add-cycles cpu 2) nil)

;; Conditional & unconditional branches (20h..2Fh)
(definsn m6800 bcc "0010 cc:4"
  (:asm "bcc" (imm cc))
  (let ((off (m6800-s8 (m6800-fetch8 cpu))))
    (declare (type s32 off))
    (when (= (m6800-branch-cond (m6800-cc cpu) insn) 1)
      (setf (m6800-pc cpu) (wrap 16 (+ (m6800-pc cpu) off))))
    (m6800-add-cycles cpu 3))
  nil)

;; Stack, index & system ops (30h..3Fh)
(definsn m6800 tsx "0011 0000" (:asm "tsx")
  (setf (m6800-x cpu) (wrap 16 (+ (m6800-sp cpu) 1))) (m6800-add-cycles cpu 3) nil)
(definsn m6800 ins "0011 0001" (:asm "ins")
  (setf (m6800-sp cpu) (wrap 16 (+ (m6800-sp cpu) 1))) (m6800-add-cycles cpu 3) nil)
(definsn m6800 pula "0011 0010" (:asm "pula")
  (setf (m6800-a cpu) (m6800-pull8 cpu)) (m6800-add-cycles cpu 4) nil)
(definsn m6800 pulb "0011 0011" (:asm "pulb")
  (setf (m6800-b cpu) (m6800-pull8 cpu)) (m6800-add-cycles cpu 4) nil)
(definsn m6800 des "0011 0100" (:asm "des")
  (setf (m6800-sp cpu) (wrap 16 (- (m6800-sp cpu) 1))) (m6800-add-cycles cpu 3) nil)
(definsn m6800 txs "0011 0101" (:asm "txs")
  (setf (m6800-sp cpu) (wrap 16 (- (m6800-x cpu) 1))) (m6800-add-cycles cpu 3) nil)
(definsn m6800 psha "0011 0110" (:asm "psha")
  (m6800-push8 cpu (m6800-a cpu)) (m6800-add-cycles cpu 3) nil)
(definsn m6800 pshb "0011 0111" (:asm "pshb")
  (m6800-push8 cpu (m6800-b cpu)) (m6800-add-cycles cpu 3) nil)
(definsn m6800 pulx "0011 1000" (:asm "pulx")
  (setf (m6800-x cpu) (m6800-pull16 cpu)) (m6800-add-cycles cpu 5) nil)
(definsn m6800 rts "0011 1001" (:asm "rts")
  (setf (m6800-pc cpu) (m6800-pull16 cpu)) (m6800-add-cycles cpu 5) nil)
(definsn m6800 abx "0011 1010" (:asm "abx")
  (setf (m6800-x cpu) (wrap 16 (+ (m6800-x cpu) (m6800-b cpu)))) (m6800-add-cycles cpu 3) nil)
(definsn m6800 rti "0011 1011" (:asm "rti")
  (setf (m6800-cc cpu) (logior (m6800-pull8 cpu) +cc-fixed+)
        (m6800-b cpu)  (m6800-pull8 cpu)
        (m6800-a cpu)  (m6800-pull8 cpu)
        (m6800-x cpu)  (m6800-pull16 cpu)
        (m6800-pc cpu) (m6800-pull16 cpu))
  (m6800-add-cycles cpu 10) nil)
(definsn m6800 pshx "0011 1100" (:asm "pshx")
  (m6800-push16 cpu (m6800-x cpu)) (m6800-add-cycles cpu 4) nil)
(definsn m6800 mul "0011 1101" (:asm "mul")
  (m6800-mul cpu) (m6800-add-cycles cpu 10) nil)
(definsn m6800 wai "0011 1110" (:asm "wai")
  (m6800-push-frame cpu)
  (setf (m6800-wai cpu) 1)
  (m6800-add-cycles cpu 9) nil)
(definsn m6800 swi "0011 1111" (:asm "swi")
  (m6800-push-frame cpu)
  (setf (m6800-cc cpu) (logior (m6800-cc cpu) +cc-i+ +cc-fixed+)
        (m6800-pc cpu) (m6800-rd16 +vec-swi+))
  (m6800-add-cycles cpu 12) nil)

;; Unary operations (4x A, 5x B, 6x IDX, 7x EXT) & JMP (6E, 7E)
(defm6800-unary neg "0000" m6800-neg8)
(defm6800-unary com "0011" m6800-com8)
(defm6800-unary lsr "0100" m6800-lsr8)
(defm6800-unary ror "0110" m6800-ror8)
(defm6800-unary asr "0111" m6800-asr8)
(defm6800-unary asl "1000" m6800-asl8)
(defm6800-unary rol "1001" m6800-rol8)
(defm6800-unary dec "1010" m6800-dec8)
(defm6800-unary inc "1100" m6800-inc8)
(defm6800-unary tst "1101" m6800-tst8 :store nil :rmw-cyc 5)
(defm6800-unary clr "1111" m6800-clr8 :no-arg t)

(definsn m6800 jmp-idx "0110 1110" (:asm "jmp-idx")
  (setf (m6800-pc cpu) (wrap 16 (+ (m6800-x cpu) (m6800-fetch8 cpu))))
  (m6800-add-cycles cpu 3) nil)

(definsn m6800 jmp-ext "0111 1110" (:asm "jmp-ext")
  (setf (m6800-pc cpu) (m6800-fetch16 cpu))
  (m6800-add-cycles cpu 3) nil)

;; Group A (80h..BFh: Acc A, SUBD, CPX, BSR/JSR, LDS/STS)
(definsn m6800 suba "10 mode:2 0000" (:asm "suba" (imm mode))
  (setf (m6800-a cpu) (m6800-sub8 cpu (m6800-a cpu) (m6800-op8-read cpu mode) 0))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 cmpa "10 mode:2 0001" (:asm "cmpa" (imm mode))
  (m6800-sub8 cpu (m6800-a cpu) (m6800-op8-read cpu mode) 0)
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 sbca "10 mode:2 0010" (:asm "sbca" (imm mode))
  (let ((cin (if (/= (logand (m6800-cc cpu) +cc-c+) 0) 1 0)))
    (declare (type u8 cin))
    (setf (m6800-a cpu) (m6800-sub8 cpu (m6800-a cpu) (m6800-op8-read cpu mode) cin)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 subd "10 mode:2 0011" (:asm "subd" (imm mode))
  (let ((v (m6800-op16-read cpu mode)))
    (declare (type u16 v))
    (m6800-set-d cpu (m6800-sub16 cpu (m6800-d cpu) v)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 4 5 6 6)) nil)

(definsn m6800 anda "10 mode:2 0100" (:asm "anda" (imm mode))
  (setf (m6800-a cpu) (m6800-nzv0-8 cpu (logand (m6800-a cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 bita "10 mode:2 0101" (:asm "bita" (imm mode))
  (m6800-nzv0-8 cpu (logand (m6800-a cpu) (m6800-op8-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 ldaa "10 mode:2 0110" (:asm "ldaa" (imm mode))
  (setf (m6800-a cpu) (m6800-nzv0-8 cpu (m6800-op8-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 staa "10 mode:2!00 0111" (:asm "staa" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-wr8 ea (m6800-nzv0-8 cpu (m6800-a cpu)))
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 3 4 4)))
  nil)

(definsn m6800 eora "10 mode:2 1000" (:asm "eora" (imm mode))
  (setf (m6800-a cpu) (m6800-nzv0-8 cpu (logxor (m6800-a cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 adca "10 mode:2 1001" (:asm "adca" (imm mode))
  (let ((cin (if (/= (logand (m6800-cc cpu) +cc-c+) 0) 1 0)))
    (declare (type u8 cin))
    (setf (m6800-a cpu) (m6800-add8 cpu (m6800-a cpu) (m6800-op8-read cpu mode) cin)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 oraa "10 mode:2 1010" (:asm "oraa" (imm mode))
  (setf (m6800-a cpu) (m6800-nzv0-8 cpu (logior (m6800-a cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 adda "10 mode:2 1011" (:asm "adda" (imm mode))
  (setf (m6800-a cpu) (m6800-add8 cpu (m6800-a cpu) (m6800-op8-read cpu mode) 0))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 cpx "10 mode:2 1100" (:asm "cpx" (imm mode))
  (let ((v (m6800-op16-read cpu mode)))
    (declare (type u16 v))
    (m6800-sub16 cpu (m6800-x cpu) v))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 4 5 6 6)) nil)

(definsn m6800 bsr "1000 1101" (:asm "bsr")
  (let ((off (m6800-s8 (m6800-fetch8 cpu))))
    (declare (type s32 off))
    (m6800-push16 cpu (m6800-pc cpu))
    (setf (m6800-pc cpu) (wrap 16 (+ (m6800-pc cpu) off)))
    (m6800-add-cycles cpu 6))
  nil)

(definsn m6800 jsr "10 mode:2!00 1101" (:asm "jsr" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-push16 cpu (m6800-pc cpu))
    (setf (m6800-pc cpu) ea)
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 5 6 6)))
  nil)

(definsn m6800 lds "10 mode:2 1110" (:asm "lds" (imm mode))
  (setf (m6800-sp cpu) (m6800-nzv0-16 cpu (m6800-op16-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 3 4 5 5)) nil)

(definsn m6800 sts "10 mode:2!00 1111" (:asm "sts" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-wr16 ea (m6800-nzv0-16 cpu (m6800-sp cpu)))
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 4 5 5)))
  nil)

;; Group B (C0h..FFh: Acc B, ADDD, LDD/STD, LDX/STX)
(definsn m6800 subb "11 mode:2 0000" (:asm "subb" (imm mode))
  (setf (m6800-b cpu) (m6800-sub8 cpu (m6800-b cpu) (m6800-op8-read cpu mode) 0))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 cmpb "11 mode:2 0001" (:asm "cmpb" (imm mode))
  (m6800-sub8 cpu (m6800-b cpu) (m6800-op8-read cpu mode) 0)
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 sbcb "11 mode:2 0010" (:asm "sbcb" (imm mode))
  (let ((cin (if (/= (logand (m6800-cc cpu) +cc-c+) 0) 1 0)))
    (declare (type u8 cin))
    (setf (m6800-b cpu) (m6800-sub8 cpu (m6800-b cpu) (m6800-op8-read cpu mode) cin)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 addd "11 mode:2 0011" (:asm "addd" (imm mode))
  (let ((v (m6800-op16-read cpu mode)))
    (declare (type u16 v))
    (m6800-set-d cpu (m6800-add16 cpu (m6800-d cpu) v)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 4 5 6 6)) nil)

(definsn m6800 andb "11 mode:2 0100" (:asm "andb" (imm mode))
  (setf (m6800-b cpu) (m6800-nzv0-8 cpu (logand (m6800-b cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 bitb "11 mode:2 0101" (:asm "bitb" (imm mode))
  (m6800-nzv0-8 cpu (logand (m6800-b cpu) (m6800-op8-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 ldab "11 mode:2 0110" (:asm "ldab" (imm mode))
  (setf (m6800-b cpu) (m6800-nzv0-8 cpu (m6800-op8-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 stab "11 mode:2!00 0111" (:asm "stab" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-wr8 ea (m6800-nzv0-8 cpu (m6800-b cpu)))
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 3 4 4)))
  nil)

(definsn m6800 eorb "11 mode:2 1000" (:asm "eorb" (imm mode))
  (setf (m6800-b cpu) (m6800-nzv0-8 cpu (logxor (m6800-b cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 adcb "11 mode:2 1001" (:asm "adcb" (imm mode))
  (let ((cin (if (/= (logand (m6800-cc cpu) +cc-c+) 0) 1 0)))
    (declare (type u8 cin))
    (setf (m6800-b cpu) (m6800-add8 cpu (m6800-b cpu) (m6800-op8-read cpu mode) cin)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 orab "11 mode:2 1010" (:asm "orab" (imm mode))
  (setf (m6800-b cpu) (m6800-nzv0-8 cpu (logior (m6800-b cpu) (m6800-op8-read cpu mode))))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 addb "11 mode:2 1011" (:asm "addb" (imm mode))
  (setf (m6800-b cpu) (m6800-add8 cpu (m6800-b cpu) (m6800-op8-read cpu mode) 0))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 2 3 4 4)) nil)

(definsn m6800 ldd "11 mode:2 1100" (:asm "ldd" (imm mode))
  (m6800-set-d cpu (m6800-nzv0-16 cpu (m6800-op16-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 3 4 5 5)) nil)

(definsn m6800 std "11 mode:2!00 1101" (:asm "std" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-wr16 ea (m6800-nzv0-16 cpu (m6800-d cpu)))
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 4 5 5)))
  nil)

(definsn m6800 ldx "11 mode:2 1110" (:asm "ldx" (imm mode))
  (setf (m6800-x cpu) (m6800-nzv0-16 cpu (m6800-op16-read cpu mode)))
  (m6800-add-cycles cpu (m6800-mode-cyc mode 3 4 5 5)) nil)

(definsn m6800 stx "11 mode:2!00 1111" (:asm "stx" (imm mode))
  (let ((ea (m6800-ea cpu mode)))
    (declare (type u16 ea))
    (m6800-wr16 ea (m6800-nzv0-16 cpu (m6800-x cpu)))
    (m6800-add-cycles cpu (m6800-mode-cyc mode 0 4 5 5)))
  nil)

(defun m6800-illegal (cpu insn)
  (declare (type m6800 cpu) (type (unsigned-byte 8) insn))
  (setf (m6800-exc cpu) +exc-refused+
        (m6800-refused cpu) insn)
  nil)

(define-decoder m6800-decode m6800)
(define-executor m6800-execute m6800 :illegal m6800-illegal)

;;; ---- Reset, Step & Run ------------------------------------------------------------------------

(defun m6800-reset (cpu)
  "assert hardware RESET on MC6800/MC6801/MC6803: mask IRQ, load PC from FFFEh"
  (declare (type m6800 cpu))
  (setf (m6800-a cpu) 0
        (m6800-b cpu) 0
        (m6800-x cpu) 0
        (m6800-sp cpu) #x00FF
        (m6800-cc cpu) (logior +cc-fixed+ +cc-i+)
        (m6800-irq cpu) 0
        (m6800-nmi cpu) 0
        (m6800-nmilast cpu) 0
        (m6800-icf cpu) 0
        (m6800-ocf cpu) 0
        (m6800-tof cpu) 0
        (m6800-sci cpu) 0
        (m6800-wai cpu) 0
        (m6800-cycles cpu) 0
        (m6800-exc cpu) 0
        (m6800-refused cpu) 0
        (m6800-pc cpu) (m6800-rd16 +vec-reset+))
  nil)

(defun m6800-step (cpu)
  "execute one MC6800/MC6801/MC6803 instruction (or service a pending interrupt)"
  (declare (type m6800 cpu))
  (when (/= (m6800-check-irqs cpu) 0)
    (return-from m6800-step nil))
  (m6800-execute cpu (m6800-fetch8 cpu))
  nil)

(defun m6800-run (cpu n)
  "execute up to N instructions or until an exception stops the CPU"
  (declare (type m6800 cpu) (type u32 n))
  (dotimes (i n)
    (when (/= (m6800-exc cpu) 0) (return))
    (m6800-step cpu))
  nil)
