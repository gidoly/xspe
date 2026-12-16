;;;; fnprove.lisp - leaf functions of A64 code proved equal to declared meanings as one unit (src/isel/fnprove.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each function is llvm-mc 23.1.6's words (-triple=aarch64 -filetype=obj, then llvm-objdump -d), its meaning
;;;; written over the AAPCS64 arguments, the el0 model's addresses (39 bits) in its memory forms. Straight
;;;; line: an add, a scaled sum through x8 and a shift the description gives as UBFM, a 32-bit multiply, a word
;;;; copy (a load and a store), a SUBS and a CMP whose flags a CSET reads (AAPCS64 keeps no flag) are proved; a
;;;; subtract declared as an add, and a function that changes the callee-saved x19, are refuted with their
;;;; counterexamples; a call, and a read after a store at an address it may or may not share, are refused.
;;;; Memory: x19 and x20 saved with STP below the stack pointer and loaded back with LDP are kept (each load
;;;; takes its store's value), the two stores in the function's :frame 16; with no :frame they are stores the
;;;; meaning lacks (refuted); a load at a store's address takes its value, one 8 bytes past it the memory as
;;;; it was; a 4-byte load inside the 8-byte store is refused. The two saves in the frame and one store the
;;;; caller sees, declared, are proved where the store is apart from the frame (:assume); with no :assume
;;;; the store may hit a save, and the load back is refused; a store of 8 bytes at 2^39 - 4 and a load at 0 are not apart in the
;;;; 39-bit address view (the store wraps onto 0 .. 3), so the load is refused. Branches: a CBZ is two paths, refuted against
;;;; "a + 1" (x0 = 0) and proved against what it does. Loops, by induction on the passes: a byte fill behind its
;;;; CBZ guard, n passes exactly (:passes, so it ends), and a string's length are proved; the fill declared
;;;; to run n + 1 passes is refuted (its exit is at pass n - 1), one whose :passes names k is refused (N
;;;; depends on the arguments alone), and the fill declared to stop one pass
;;;; late (the pass where the code leaves and the meaning goes on); the fill whose :at leaves out the count x2 (carried from
;;;; pass to pass), a read after the fill's loop, and a byte copy (reads and stores in its loop) with no
;;;; :passes are refused. The byte copy with :passes n, its two ranges apart in the 39-bit view (:assume), is
;;;; proved: each pass's read apart from every earlier pass's store; with no :assume that row is refuted (the
;;;; ranges overlap). A byte compare (memcmp) leaves its loop from inside the body (b.ne past it) or at the
;;;; count's end: each exit a path after the loop, proved; with the difference declared the other way it is
;;;; refuted on the inner exit's path, with the exit declared as the count's alone on "loop goes on", and its
;;;; :passes n is refused (it may leave before n passes). Two loops one after another (:loops), a zero by words and
;;;; then the bytes left, are proved, the second's entry counted from the first's last pass; the bytes declared from
;;;; dst are refuted (loop entry), one loop declared for the two is refused. A copy that leaves from inside its loop
;;;; after storing a NUL (strncpy's shape) is proved with :bound n (at most n passes, each pass's read apart from
;;;; the earlier passes' stores); :bound n + 1 is refuted, and with no bound it is refused. An exit before a
;;;; pass's store (copy stopping before NUL, two stores with an exit between them, a post-exit NUL store, and
;;;; an exit at the top with no entry guard) is proved when the store's :when matches its condition (and
;;;; refuted when :when is omitted, or when an unconditional store claims :when, or when :bound can be 0).
;;;; Termination by a measure
;;;; (:measure M, falling on each
;;;; pass the loop goes on): n - 1 - k proves memcmp and the fill end; k does not fall (refuted), nor does a
;;;; string's 2^39 - k (refuted at k = 2^39: its bytes may all be nonzero). Each prints its verdict and
;;;; its rows. Last, FN-FOLD's bounds, each case computed or said and
;;;; none stopping the run: ctil's integers at transpile time are 1024-bit two's complement (a result past
;;;; 1023 bits: a shift, ONES, a product, a magnitude, a quotient), its masks at most 510 bits (WRAP, SEXT,
;;;; LDB, ROTL, CLZ), its shift counts 32-bit (a right shift past 1023 bits is its sign), and no division by
;;;; zero.

(in-package :isel)

;; the el0 model's view of an address: its low 39 bits (src/isa/a64/ldst.lisp)
(defun fpa (x) `(ldb (byte 39 0) (wrap 64 ,x)))

(defparameter *fp-cases*
  `(("add2: add x0, x0, x1; ret" (#x8b010000 #xd65f03c0)
     (:args (a b) :results ((wrap 64 (+ a b)))))
    ("scale: add x8, x0, x1; lsl x0, x8, #2; ret" (#x8b010008 #xd37ef500 #xd65f03c0)
     (:args (a b) :results ((wrap 64 (* 4 (+ a b))))))
    ("mul32: mul w0, w0, w1; ret" (#x1b017c00 #xd65f03c0)
     (:args (a b) :results ((wrap 32 (* a b)))))
    ("copyword: ldr x8, [x0, #8]; str x8, [x1]; ret" (#xf9400408 #xf9000028 #xd65f03c0)
     (:args (src dst) :results () :stores ((64 ,(fpa 'dst) (wmem-read 64 ,(fpa '(+ src 8)))))))
    ("sub2 declared as an add: sub x0, x0, x1; ret" (#xcb010000 #xd65f03c0)
     (:args (a b) :results ((wrap 64 (+ a b)))))
    ("clob19: mov x19, x0; add x0, x19, #1; ret" (#xaa0003f3 #x91000660 #xd65f03c0)
     (:args (a) :results ((wrap 64 (+ a 1)))))
    ("call: bl call; ret" (#x94000000 #xd65f03c0)
     (:args () :results ()))
    ("branch: cbz x0, 1f; add x0, x0, #1; 1: ret" (#xb4000040 #x91000400 #xd65f03c0)
     (:args (a) :results ((wrap 64 (+ a 1)))))
    ("subs2: subs x0, x0, x1; ret" (#xeb010000 #xd65f03c0)
     (:args (a b) :results ((wrap 64 (- a b)))))
    ("eq2: cmp x0, x1; cset x0, eq; ret" (#xeb01001f #x9a9f17e0 #xd65f03c0)
     (:args (a b) :results ((if (= a b) 1 0))))
    ("storeload: str x1, [x0]; ldr x0, [x2]; ret" (#xf9000001 #xf9400040 #xd65f03c0)
     (:args (p v q) :results ((wmem-read 64 ,(fpa 'q))) :stores ((64 ,(fpa 'p) v))))
    ;; memory read after stores, and register saves in the frame
    ("save: stp x19, x20, [sp, #-16]!; mov x19, x0; add x20, x1, x19; add x0, x19, x20; ldp x19, x20, [sp], #16; ret"
     (#xa9bf53f3 #xaa0003f3 #x8b130034 #x8b140260 #xa8c153f3 #xd65f03c0)
     (:args (a b) :frame 16 :results ((wrap 64 (+ a (+ b a))))))
    ("save with no :frame" (#xa9bf53f3 #xaa0003f3 #x8b130034 #x8b140260 #xa8c153f3 #xd65f03c0)
     (:args (a b) :results ((wrap 64 (+ a (+ b a))))))
    ("saveput: stp x19, x20, [sp, #-16]!; str x0, [x1]; ldp x19, x20, [sp], #16; ret"
     (#xa9bf53f3 #xf9000020 #xa8c153f3 #xd65f03c0)
     (:args (a b) :frame 16 :results () :stores ((64 ,(fpa 'b) a))
      ;; b's 8 bytes apart from the 16 of the frame, in the 39-bit view
      :assume ((>= (wrap 39 (- b (wrap 64 (+ (:reg 31) -16)))) 16)
               (<= (wrap 39 (- b (wrap 64 (+ (:reg 31) -16)))) ,(- (ash 1 39) 8)))))
    ("saveput with no :assume (b may point into the frame)" (#xa9bf53f3 #xf9000020 #xa8c153f3 #xd65f03c0)
     (:args (a b) :frame 16 :results () :stores ((64 ,(fpa 'b) a))))
    ("wrap39: 8 bytes stored at 2^39 - 4, 8 read at 0 (in the 39-bit view the store wraps onto 0 .. 3)"
     (#xd29fff83 #xf2bfffe3 #xf2c00fe3 #xf9000061 #xd2800004 #xf9400080 #xd65f03c0)
     (:args (a v) :results ((wmem-read 64 0)) :stores ((64 ,(- (ash 1 39) 4) v))))
    ("fwd: str x1, [x0]; ldr x0, [x0]; ret" (#xf9000001 #xf9400000 #xd65f03c0)
     (:args (p v) :results (v) :stores ((64 ,(fpa 'p) v))))
    ("apart: str x1, [x0]; ldr x0, [x0, #8]; ret" (#xf9000001 #xf9400400 #xd65f03c0)
     (:args (p v) :results ((wmem-read 64 ,(fpa '(+ p 8)))) :stores ((64 ,(fpa 'p) v))))
    ("partial: str x1, [x0]; ldr w0, [x0, #4]; ret" (#xf9000001 #xb9400400 #xd65f03c0)
     (:args (p v) :results (0) :stores ((64 ,(fpa 'p) v))))
    ("branch as what it does: cbz x0, 1f; add x0, x0, #1; 1: ret" (#xb4000040 #x91000400 #xd65f03c0)
     (:args (a) :results ((if (= a 0) 0 (wrap 64 (+ a 1))))))
    ;; loops, by induction on the passes done (K)
    ("memset: cbz x2, 2f; 1: strb w1, [x0], #1; subs x2, x2, #1; b.ne 1b; 2: ret"
     (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0) :passes n)))
    ("memset declared to run n + 1 passes" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0) :passes (wrap 64 (+ n 1)))))
    ("strlen: mov x1, x0; 1: ldrb w2, [x1], #1; cbnz w2, 1b; sub x0, x1, x0; sub x0, x0, #1; ret"
     (#xaa0003e1 #x38401422 #x35ffffe2 #xcb000020 #xd1000400 #xd65f03c0)
     (:args (s) :results ((wrap 64 k))
      :loop (:pass k :at (("X1" (wrap 64 (+ s k)))) :exit (= (wmem-read 8 ,(fpa '(+ s k))) 0))))
    ("memset whose :passes names its pass variable" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0) :passes (wrap 64 (+ n k)))))
    ("memset declared to stop one pass late" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k)) 0))))
    ("memset declared without x2" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0))))
    ("fill, then a read: cbz x2, 2f; 1: strb w1, [x0], #1; subs x2, x2, #1; b.ne 1b; 2: ldrb w0, [x3]; ret"
     (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #x39400060 #xd65f03c0)
     (:args (dst v n p) :results ((wmem-read 8 ,(fpa 'p)))
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0))))
    ("memcpy: cbz x2, 2f; 1: ldrb w3, [x1], #1; strb w3, [x0], #1; subs x2, x2, #1; b.ne 1b; 2: ret, no :passes"
     (#xb40000a2 #x38401423 #x38001403 #xf1000442 #x54ffffa1 #xd65f03c0)
     (:args (dst src n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wmem-read 8 ,(fpa '(+ src k)))))
             :exit (= (wrap 64 (- n k 1)) 0))))
    ("memcpy, n passes, the two ranges apart in the 39-bit view (:assume)"
     (#xb40000a2 #x38401423 #x38001403 #xf1000442 #x54ffffa1 #xd65f03c0)
     (:args (dst src n) :results ()
      :assume ((>= (wrap 39 (- src dst)) n) (>= (wrap 39 (- dst src)) n))
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wmem-read 8 ,(fpa '(+ src k)))))
             :exit (= (wrap 64 (- n k 1)) 0) :passes n)))
    ("memcpy, n passes, no :assume (the ranges may overlap)"
     (#xb40000a2 #x38401423 #x38001403 #xf1000442 #x54ffffa1 #xd65f03c0)
     (:args (dst src n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wmem-read 8 ,(fpa '(+ src k)))))
             :exit (= (wrap 64 (- n k 1)) 0) :passes n)))
    ;; memcmp: an exit inside the loop's body (b.ne to after it) beside the count's at the branch back; each a path
    ;; after the loop, K the last pass, its test true there (and the earlier exits' false)
    ,@(let ((words '(#xb40000e2 #x38401403 #x38401424 #x6b040065 #x540000a1 #xf1000442 #x54ffff61 #x52800000
                     #xd65f03c0 #x2a0503e0 #xd65f03c0))
            (at '(("X0" (wrap 64 (+ a k))) ("X1" (wrap 64 (+ b k))) ("X2" (wrap 64 (- n k)))))
            (ak `(wmem-read 8 ,(fpa '(+ a k)))) (bk `(wmem-read 8 ,(fpa '(+ b k)))))
        (flet ((m (result exit &rest more)
                 `(:args (a b n) :results ((if (= n 0) 0 (if (= ,ak ,bk) 0 ,result)))
                   :loop (:pass k :at ,at :exit ,exit ,@more))))
          (let ((exit `(or (/= ,ak ,bk) (= (wrap 64 (- n k 1)) 0))))
            `(("memcmp: cbz x2, 3f; 1: ldrb w3, [x0], #1; ldrb w4, [x1], #1; subs w5, w3, w4; b.ne 2f; subs x2, x2, #1; b.ne 1b; 3: mov w0, #0; ret; 2: mov w0, w5; ret"
               ,words ,(m `(wrap 32 (- ,ak ,bk)) exit))
              ("memcmp, the difference declared the other way" ,words ,(m `(wrap 32 (- ,bk ,ak)) exit))
              ("memcmp, its exit declared as the count's alone" ,words
               ,(m `(wrap 32 (- ,ak ,bk)) '(= (wrap 64 (- n k 1)) 0)))
              ("memcmp with :passes n (it may leave before n passes)" ,words
               ,(m `(wrap 32 (- ,ak ,bk)) exit :passes 'n))
              ;; termination by a measure: n - 1 - k falls on each pass the loop goes on (where the count is not
              ;; at its end, so n - 1 - k is not 0)
              ("memcmp ends: :measure n - 1 - k" ,words
               ,(m `(wrap 32 (- ,ak ,bk)) exit :measure '(- n k 1)))
              ("memcmp with a measure that does not fall, k" ,words
               ,(m `(wrap 32 (- ,ak ,bk)) exit :measure 'k))))))
    ("memset ends: :measure n - 1 - k" (#xb4000082 #x38001401 #xf1000442 #x54ffffc1 #xd65f03c0)
     (:args (dst v n) :results ()
      :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X2" (wrap 64 (- n k))))
             :stores ((8 ,(fpa '(+ dst k)) (wrap 8 v)))
             :exit (= (wrap 64 (- n k 1)) 0) :measure (- n k 1))))
    ;; a string's end depends on its memory: no measure over the arguments falls on every pass (the bytes may all
    ;; be nonzero); 2^39 - k falls but at k = 2^39, where it wraps
    ("strlen with :measure 2^39 - k" (#xaa0003e1 #x38401422 #x35ffffe2 #xcb000020 #xd1000400 #xd65f03c0)
     (:args (s) :results ((wrap 64 k))
      :loop (:pass k :at (("X1" (wrap 64 (+ s k)))) :exit (= (wmem-read 8 ,(fpa '(+ s k))) 0)
             :measure (- ,(expt 2 39) k))))
    ;; two loops one after another (a zero by words, then the bytes left): each by induction, the second's entry
    ;; counted from the first's last pass, n/8 - 1 (its :passes)
    ,@(let ((words '(#xd343fc22 #xb4000082 #xf800841f #xf1000442 #x54ffffc1 #x92400821 #xb4000081 #x3800141f
                     #xf1000421 #x54ffffc1 #xd65f03c0))
            (w1 `(:pass k :at (("X0" (wrap 64 (+ dst (* 8 k)))) ("X2" (wrap 64 (- (ash n -3) k))))
                  :stores ((64 ,(fpa '(+ dst (* 8 k))) 0)) :exit (= (wrap 64 (- (ash n -3) k 1)) 0) :passes (ash n -3))))
        (flet ((bytes (start)
                 `(:pass j :at (("X0" (wrap 64 (+ ,start j))) ("X1" (wrap 64 (- (logand n 7) j))))
                   :stores ((8 ,(fpa `(+ ,start j)) 0)) :exit (= (wrap 64 (- (logand n 7) j 1)) 0) :passes (logand n 7))))
          `(("bzero by words then bytes: lsr x2, x1, #3; cbz x2, 2f; 1: str xzr, [x0], #8; subs x2, x2, #1; b.ne 1b; 2: and x1, x1, #7; cbz x1, 4f; 3: strb wzr, [x0], #1; subs x1, x1, #1; b.ne 3b; 4: ret"
             ,words (:args (dst n) :results () :loops (,w1 ,(bytes '(+ dst (* 8 (ash n -3)))))))
            ("bzero by words then bytes, the bytes declared from dst" ,words
             (:args (dst n) :results () :loops (,w1 ,(bytes 'dst))))
            ("bzero by words then bytes, one loop declared" ,words (:args (dst n) :results () :loop ,w1)))))
    ;; a copy that leaves from inside its loop after storing a NUL (an exit after the pass's store): at most n
    ;; passes (:bound n), each pass's read apart from the earlier passes' stores (:assume the ranges apart)
    ,@(let ((words '(#xb40000c2 #x38401423 #x38001403 #x34000063 #xf1000442 #x54ffff81 #xd65f03c0))
            (sk `(wmem-read 8 ,(fpa '(+ src k)))))
        (flet ((m (&rest more)
                 `(:args (dst src n) :results ()
                   :assume ((>= (wrap 39 (- src dst)) n) (>= (wrap 39 (- dst src)) n))
                   :loop (:pass k :at (("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k))))
                          :stores ((8 ,(fpa '(+ dst k)) ,sk)) :exit (or (= ,sk 0) (= (wrap 64 (- n k 1)) 0)) ,@more))))
          `(("strncpy-like: cbz x2, 3f; 1: ldrb w3, [x1], #1; strb w3, [x0], #1; cbz w3, 3f; subs x2, x2, #1; b.ne 1b; 3: ret"
             ,words ,(m :bound 'n))
            ("strncpy-like with :bound n + 1" ,words ,(m :bound '(wrap 64 (+ n 1))))
            ("strncpy-like with no :bound" ,words ,(m)))))
    ;; an exit before one of its pass's stores: the exiting pass does not perform the later stores
    ,@(let ((words '(#xb40000c2 #x38401423 #x34000083 #x38001403 #xf1000442 #x54ffff81 #xd65f03c0))
            (sk `(wmem-read 8 ,(fpa '(+ src k))))
            (at '(("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k)))))
            (apart `((>= (wrap 39 (- src dst)) n) (>= (wrap 39 (- dst src)) n))))
        (flet ((m (stores)
                 `(:args (dst src n) :results () :assume ,apart
                   :loop (:pass k :at ,at :stores ,stores :exit (or (= ,sk 0) (= (wrap 64 (- n k 1)) 0)) :bound n))))
          `(("copy stopping before NUL: cbz x2, 3f; 1: ldrb w3, [x1], #1; cbz w3, 3f; strb w3, [x0], #1; subs x2, x2, #1; b.ne 1b; 3: ret"
             ,words ,(m `((8 ,(fpa '(+ dst k)) ,sk :when (/= ,sk 0)))))
            ("copy stopping before NUL, store declared unconditional"
             ,words ,(m `((8 ,(fpa '(+ dst k)) ,sk))))
            ("strncpy-like (exit after store), store declared with :when"
             (#xb40000c2 #x38401423 #x38001403 #x34000063 #xf1000442 #x54ffff81 #xd65f03c0)
             ,(m `((8 ,(fpa '(+ dst k)) ,sk :when (/= ,sk 0))))))))
    ;; two stores in a pass with an exit between them
    ,@(let ((words '(#xb40000e3 #x38401424 #x38001404 #x34000084 #x38001444 #xf1000463 #x54ffff61 #xd65f03c0))
            (sk `(wmem-read 8 ,(fpa '(+ src k)))))
        `(("two stores with exit between: cbz x3, 3f; 1: ldrb w4, [x1], #1; strb w4, [x0], #1; cbz w4, 3f; strb w4, [x2], #1; subs x3, x3, #1; b.ne 1b; 3: ret"
           ,words
           (:args (dst1 src dst2 n) :results ()
            :assume ((>= (wrap 39 (- src dst1)) n) (>= (wrap 39 (- dst1 src)) n)
                     (>= (wrap 39 (- src dst2)) n) (>= (wrap 39 (- dst2 src)) n))
            :loop (:pass k :at (("X0" (wrap 64 (+ dst1 k))) ("X1" (wrap 64 (+ src k)))
                                ("X2" (wrap 64 (+ dst2 k))) ("X3" (wrap 64 (- n k))))
                   :stores ((8 ,(fpa '(+ dst1 k)) ,sk)
                            (8 ,(fpa '(+ dst2 k)) ,sk :when (/= ,sk 0)))
                   :exit (or (= ,sk 0) (= (wrap 64 (- n k 1)) 0)) :bound n)))))
    ;; exit before loop store with post-exit NUL termination (on all paths, and on early exit alone)
    ,@(let ((sk `(wmem-read 8 ,(fpa '(+ src k))))
            (at '(("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k)))))
            (apart `((>= (wrap 39 (- src dst)) n) (>= (wrap 39 (- dst src)) n))))
        `(("copy stopping before NUL + post-loop NUL: cbz x2, 2f; 1: ldrb w3, [x1], #1; cbz w3, 2f; strb w3, [x0], #1; subs x2, x2, #1; b.ne 1b; 2: strb wzr, [x0]; ret"
           (#xb40000c2 #x38401423 #x34000083 #x38001403 #xf1000442 #x54ffff81 #x3900001f #xd65f03c0)
           (:args (dst src n) :results () :assume ,apart
            :stores ((8 ,(fpa `(if (= n 0) dst (if (= ,sk 0) (+ dst k) (+ dst k 1)))) 0))
            :loop (:pass k :at ,at
                   :stores ((8 ,(fpa '(+ dst k)) ,sk :when (/= ,sk 0)))
                   :exit (or (= ,sk 0) (= (wrap 64 (- n k 1)) 0)) :bound n)))
          ("copy stopping before NUL + post-exit NUL on early exit only"
           (#xb4000102 #x38401423 #x340000a3 #x38001403 #xf1000442 #x54ffff81 #x14000002 #x3900001f #xd65f03c0)
           (:args (dst src n) :results () :assume ,apart
            :stores ((8 ,(fpa '(+ dst k)) 0 :when (and (/= n 0) (= ,sk 0))))
            :loop (:pass k :at ,at
                   :stores ((8 ,(fpa '(+ dst k)) ,sk :when (/= ,sk 0)))
                   :exit (or (= ,sk 0) (= (wrap 64 (- n k 1)) 0)) :bound n)))))
    ;; exit at the top of the loop (no entry guard): n = 0 exits before reading or storing
    ,@(let ((words '(#xb40000a2 #x38401423 #x38001403 #xf1000442 #x54ffff81 #xd65f03c0))
            (sk `(wmem-read 8 ,(fpa '(+ src k))))
            (at '(("X0" (wrap 64 (+ dst k))) ("X1" (wrap 64 (+ src k))) ("X2" (wrap 64 (- n k)))))
            (apart `((>= (wrap 39 (- src dst)) n) (>= (wrap 39 (- dst src)) n))))
        (flet ((m (bound)
                 `(:args (dst src n) :results () :assume ,apart
                   :loop (:pass k :at ,at
                          :stores ((8 ,(fpa '(+ dst k)) ,sk :when (/= (wrap 64 (- n k)) 0)))
                          :exit (or (= (wrap 64 (- n k)) 0) (= (wrap 64 (- n k 1)) 0))
                          :bound ,bound))))
          `(("copy with top-of-loop exit (no entry guard): 1: cbz x2, 3f; ldrb w3, [x1], #1; strb w3, [x0], #1; subs x2, x2, #1; b.ne 1b; 3: ret"
             ,words ,(m '(if (= n 0) 1 n)))
            ("copy with top-of-loop exit and :bound n (n may be 0)"
             ,words ,(m 'n)))))))

(dolist (c *fp-cases*)
  (destructuring-bind (name words meaning) c
    (multiple-value-bind (verdict rows)
        (fn-prove 'isa.a64::a64 'aapcs64 words meaning :decode #'isa.a64:a64-decode :org #x1000)
      (format t "~A~%  ~(~S~)~%" name verdict)
      (dolist (r rows)
        (format t "    ~A: ~(~S~)~%" (first r) (second r))))))

(dolist (c `(("(ash 1 1022)" (ash 1 1022)) ("(ash 1 1023)" (ash 1 1023)) ("(ones 2000)" (ones 2000))
              ("(ones 1023)" (ones 1023)) ("(ones 1024)" (ones 1024)) ("(ones 8 4)" (ones 8 4))
              ("(* -2 -2^1022)" ,(list '* -2 (- (ash 1 1022)))) ("(* -1 -2^1023)" ,(list '* -1 (ash -1 1023)))
              ("(* 3 5)" (* 3 5)) ("(* -2 -2^1021)" ,(list '* -2 (ash -1 1021)))
              ("(+ -2^1022 -2^1022)" ,(list '+ (ash -1 1022) (ash -1 1022))) ("(- -2^1023)" ,(list '- (ash -1 1023)))
              ("(ash 5 -3000000000)" (ash 5 -3000000000)) ("(ash -5 -3000000000)" (ash -5 -3000000000))
              ("(ash 5 -1023)" (ash 5 -1023))
              ("(wrap 600 5)" (wrap 600 5)) ("(wrap 510 5)" (wrap 510 5)) ("(ldb (byte 600 0) 5)" (ldb (byte 600 0) 5))
              ("(sext 1023 5)" (sext 1023 5)) ("(clz 600 5)" (clz 600 5)) ("(rotl 600 5 1)" (rotl 600 5 1))
              ("(abs -2^1023)" ,(list 'abs (ash -1 1023))) ("(abs -5)" (abs -5))
              ("(floor -2^1023 -1)" ,(list 'floor (ash -1 1023) -1)) ("(floor 7 0)" (floor 7 0))
              ("(logbitp 2000 5)" (logbitp 2000 5))))
  (let* ((*fn-fold-refused* nil) (v (fn-fold (second c))))
    (format t "fn-fold ~A: ~A~%" (first c)
            (cond (*fn-fold-refused*)
                  ((and (integerp v) (> (integer-length v) 64)) (format nil "computed, ~D bits" (integer-length v)))
                  ((integerp v) (format nil "computed, ~D" v))
                  (t "left as it is")))))
