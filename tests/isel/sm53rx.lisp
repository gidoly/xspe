;;;; sm53rx.lisp - SM53's run-time translator onto RDNA dwords for ROCm, made for the tests (lower_sm53rdna, isel_sm53rdna_gpu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-RDNA-TRANSLATOR (src/isel/rdnaxl.lisp) on SM53 and the ROCm
;;;; host's tiles (:rdna-scalar), with the integer instructions that host
;;;; covers and the control flow (BRA, BRX, SSY and SYNC, PBK and BRK, PCNT
;;;; and CONT, CAL and RET, EXIT; KIL, which has no summary); the ISA gives its decoder,
;;;; its guard (SM53-GUARD: PT, or a predicate of PR, which EXEC masks), its
;;;; scheduling words and its constant banks, as it gives them to SM53XL
;;;; (tests/isel/sm53xl.lisp). RX-PROGRAMS are the tests' programs: the
;;;; ones the translator must take (RX-MUST: straight-line integer code,
;;;; instructions under predicates, an if and an else, loops, an EXIT under
;;;; a predicate, a BRX), and one for each reason it can refuse. Their
;;;; predicates come from the inputs' PR, or from a register through R2P
;;;; (ISETP has no plan on RDNA yet).

(in-package :isel)

(define-rdna-translator sm53rx :isa isa.nvsass::sm53
  :decode isa.nvsass::sm53-decode :guard isa.nvsass::sm53-guard :skip isa.nvsass::sm53-sched-p
  :arrays ((isa.nvsass::*sm53-cb* :bank-words 16384))
  :names (isa.nvsass::exit isa.nvsass::mov-r isa.nvsass::mov-c isa.nvsass::mov32i isa.nvsass::iadd-r isa.nvsass::iadd-c
          isa.nvsass::iadd32i isa.nvsass::iadd3-r isa.nvsass::lop32i isa.nvsass::sel-r isa.nvsass::sel-c isa.nvsass::imnmx-r
          isa.nvsass::shl-i isa.nvsass::shr-i isa.nvsass::imul-r isa.nvsass::imad-r isa.nvsass::icmp-r isa.nvsass::pset
          isa.nvsass::iset-r isa.nvsass::iset-i isa.nvsass::r2p-i
          isa.nvsass::bra isa.nvsass::brx isa.nvsass::ssy isa.nvsass::sync isa.nvsass::pbk isa.nvsass::brk isa.nvsass::pcnt
          isa.nvsass::cont isa.nvsass::cal isa.nvsass::ret isa.nvsass::kil))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rx-program (items)
    "ITEMS ((name field value ...) or a label ...) laid out from word 0, a scheduling word before each three
     (SM53-PROGRAM) -> the words"
    (coerce (isa.nvsass::sm53-program (mapcar (lambda (it)
                                              (if (symbolp it) it (cons (intern (symbol-name (car it)) :isa.nvsass) (cdr it))))
                                            items))
            'list))

  (defun rx-programs ()
    "(name . items): straight-line integer programs"
    '(("rdna-alu"
       (mov32i :rd 3 :imm32 #x12345678)
       (iadd-r :rd 4 :ra 1 :rb 2)
       (iadd32i :rd 5 :ra 4 :imm32 #xFFFFFF00)
       (iadd-r :rd 6 :ra 1 :rb 2 :avg 1)
       (iadd3-r :rd 7 :ra 1 :rb 2 :rc 3)
       (lop32i :rd 9 :ra 2 :imm32 #x00FF00FF :op 0)
       (mov-r :rd 11 :rb 10 :mask 15)
       (shl-i :rd 12 :ra 1 :imm 40 :w 0)
       (shl-i :rd 13 :ra 1 :imm 7 :w 1)
       (shr-i :rd 14 :ra 2 :imm 9 :w 1)
       (shr-i :rd 15 :ra 2 :imm 9 :w 0 :signed 1)
       (shr-i :rd 16 :ra 2 :imm 29 :w 0)
       (shr-i :rd 17 :ra 2 :imm 31 :w 0 :signed 1)
       (shr-i :rd 18 :ra 2 :imm 33 :w 0 :signed 1)
       (iset-r :rd 19 :ra 1 :rb 2 :cmp 0 :pred-s 7)
       (iset-r :rd 20 :ra 1 :rb 2 :cmp 5 :pred-s 7)
       (iset-r :rd 21 :ra 1 :rb 255 :cmp 5 :pred-s 7)
       (iset-i :rd 24 :ra 1 :imm 0 :cmp 5 :pred-s 7)
       (imul-r :rd 22 :ra 1 :rb 2)
       (imad-r :rd 23 :ra 1 :rb 2 :rc 3)
       (icmp-r :rd 27 :ra 1 :rb 2 :rc 3 :cmp 2)
       (imnmx-r :rd 28 :ra 1 :rb 2 :signed 1 :pred-s 7)
       (imnmx-r :rd 29 :ra 1 :rb 2 :signed 0 :pred-s 7)
       (iadd32i :rd 255 :ra 1 :imm32 5)
       (exit))
      ;; each write reads what the one before wrote; the last instruction's value is another's register
      ("rdna-chain"
       (iadd-r :rd 1 :ra 1 :rb 2)
       (imul-r :rd 2 :ra 1 :rb 1)
       (iadd3-r :rd 3 :ra 1 :rb 2 :rc 3)
       (imad-r :rd 1 :ra 2 :rb 3 :rc 1)
       (mov-r :rd 4 :rb 1 :mask 15)
       (exit))
      ("rdna-cbuf"
       (mov-c :rd 3 :cbuf-bank 0 :cbuf-offset 0 :mask 15)
       (mov-c :rd 4 :cbuf-bank 0 :cbuf-offset 100 :mask 15)
       (iadd-c :rd 5 :ra 1 :cbuf-bank 1 :cbuf-offset 8)
       (sel-c :rd 7 :ra 2 :cbuf-bank 1 :cbuf-offset 16 :pred-s 7)
       (exit))
      ;; selects on a predicate of PR and a PSET, under PT
      ("rdna-sel"
       (sel-r :rd 6 :ra 1 :rb 2 :pred-s 7)
       (sel-r :rd 7 :ra 1 :rb 2 :pred-s 7 :pred-s-not 1)
       (pset :rd 11 :pred-a 0 :pred-b 1 :bop-ab 0 :pred-c 7 :bop 0 :bf 0)
       (exit))
      ;; instructions under predicates of PR (the inputs'), one negated: EXEC narrowed around each
      ("rdna-guard"
       (iadd-r :rd 4 :ra 1 :rb 2 :pred 0)
       (iadd32i :rd 5 :ra 4 :imm32 7 :pred 1 :pred-not 1)
       (mov-r :rd 6 :rb 4 :mask 15 :pred 2)
       (imul-r :rd 4 :ra 4 :rb 3 :pred 3)
       (exit))
      ;; an if and an else that join at an SSY's SYNC, under a predicate of the inputs
      ("rdna-ifelse"
       (ssy :target (:to :join))
       (bra :target (:to :else) :pred 0)
       (iadd32i :rd 3 :ra 1 :imm32 5)
       (sync)
       :else
       (iadd32i :rd 3 :ra 2 :imm32 7)
       (sync)
       :join
       (iadd-r :rd 4 :ra 3 :rb 1)
       (exit))
      ;; a loop of 1 to 8 rounds (R1's low bits), its predicate from a register: ISET, then R2P into P0
      ("rdna-loop"
       (lop32i :rd 5 :ra 1 :imm32 7 :op 0)
       (mov32i :rd 6 :imm32 0)
       :head
       (iadd32i :rd 6 :ra 6 :imm32 1)
       (iadd-r :rd 7 :ra 7 :rb 6)
       (imad-r :rd 8 :ra 7 :rb 6 :rc 8)
       (iset-r :rd 9 :ra 6 :rb 5 :cmp 3 :pred-s 7)
       (r2p-i :ra 9 :imm 1)
       (bra :target (:to :head) :pred 0)
       (exit))
      ;; a loop of 0 to 7 rounds that a BRK under a predicate leaves (PBK)
      ("rdna-loopbrk"
       (lop32i :rd 5 :ra 1 :imm32 7 :op 0)
       (mov32i :rd 6 :imm32 0)
       (pbk :target (:to :out))
       :head
       (iset-r :rd 9 :ra 6 :rb 5 :cmp 6 :pred-s 7)
       (r2p-i :ra 9 :imm 1)
       (brk :pred 0)
       (iadd32i :rd 6 :ra 6 :imm32 1)
       (iadd-r :rd 7 :ra 7 :rb 6)
       (bra :target (:to :head))
       :out
       (exit))
      ;; an EXIT under a predicate: the lanes where it holds end there with their registers
      ("rdna-exitcond"
       (iadd32i :rd 3 :ra 1 :imm32 1)
       (exit :pred 0)
       (iadd32i :rd 4 :ra 2 :imm32 2)
       (exit))
      ;; BRX on a register that MOV32I writes, the second under a predicate: each lane to its value's target
      ("rdna-brx"
       :start
       (mov32i :rd 9 :imm32 (:to :c0))
       (mov32i :rd 9 :imm32 (:to :c1) :pred 0)
       (brx :ra 9 :target (:to :start))
       :c0
       (iadd32i :rd 3 :ra 1 :imm32 11)
       (bra :target (:to :end))
       :c1
       (iadd32i :rd 3 :ra 2 :imm32 13)
       :end
       (exit))
      ;; refused: one function that CAL calls from two places, with a RET under a predicate (the stack differs
      ;; between the calls: kept at run time, dynamic), KIL (flow with no summary),
      ;; no EXIT (open), a bank past 1 (range), an instruction that is not one of the translator's (unlisted),
      ;; an arithmetic SHR that wraps its count, which the host has no plan for (plan, at its word)
      ("dynamic" (mov32i :rd 7 :imm32 0) (cal :target (:to :fn)) (cal :target (:to :fn)) (exit)
       :fn (iadd-r :rd 7 :ra 7 :rb 1) (ret :pred 0) (iadd32i :rd 7 :ra 7 :imm32 100) (ret))
      ("kil" (iadd32i :rd 3 :ra 1 :imm32 5) (kil :pred 0) (exit))
      ("open" (mov32i :rd 1 :imm32 1) (iadd-r :rd 2 :ra 1 :rb 1))
      ("range" (mov-c :rd 1 :cbuf-bank 2 :cbuf-offset 0 :mask 15) (exit))
      ("unlisted" (imul-r :rd 1 :ra 2 :rb 3) (lop-r :rd 8 :ra 1 :rb 2 :op 1) (exit))
      ("plan-fields" (shr-i :rd 14 :ra 2 :imm 9 :w 1 :signed 1) (exit))))

  (defun rx-must () '("rdna-alu" "rdna-chain" "rdna-cbuf" "rdna-sel" "rdna-guard" "rdna-ifelse" "rdna-loop"
                       "rdna-loopbrk" "rdna-exitcond" "rdna-brx")))
