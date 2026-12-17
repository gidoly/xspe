;; The SPU recompiled against interpreted (src/rec/spu.lisp): programs
;; run by isa.spu:spu-run and by spu-rec-run from the same state must end
;; in the same state, every slot compared (define-state-mirror), the local
;; store included. Lowered to C the blocks are real x86-64 (each SPU
;; instruction a direct call of its interpreter entry); the run is also
;; checked block by block (lockstep). The programs: a loop, a call through
;; brsl and bi, stores and loads, a branch on a halfword, halts and an
;; invalid word, halts whose test fails then one that holds, a stop with
;; dependencies, DMA with a channel stall and its resume, a store into the
;; program's own next block, a cached block rewritten with the check off by a
;; store and by a DMA get, a block rewritten under it (the block that
;; stores leaves), a compare whose result its block reads again (on a host
;; with AVX-512VL in a register only EVEX names, which the compare's form
;; has no encoding of), an atomic update (its putllc's call run once, the block
;; checked up to it), native instructions then a stop (its resume address),
;; a block across the local store's end, two jobs loaded in
;; turn at one address in two SPUs, and budgets that end inside a block;
;; interrupts, taken between two blocks as the interpreter takes them
;; between two instructions (on the inbound mailbox while the program
;; spins, on a list's stall-and-notify, on the decrementer); bisled with no
;; event pending, with its link register its own target, on a mailbox word
;; and on the decrementer's underflow;
;; then the emitter's guest context, the SPU's and again the PPU's.
(in-package :rec)

;; the HLE hooks of the PPU's instructions, stubbed (src/sys/ps3/lv2 defines them)
(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore cpu index)) nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sublis-spu (x)
    "X with its symbols the SPU's: the assembler's mnemonics and labels"
    (cond ((and x (symbolp x) (not (keywordp x))) (intern (symbol-name x) :isa.spu))
          ((consp x) (cons (sublis-spu (car x)) (sublis-spu (cdr x))))
          (t x))))

(defmacro defprogram (name origin &rest program)
  "NAME: the words of the SPU PROGRAM assembled at ORIGIN"
  (let ((w (isa.spu:spu-assemble (sublis-spu program) :origin origin)))
    `(progn (eval-when (:compile-toplevel :load-toplevel :execute) (setf (get ',name 'words) ,(length w)))
            (declaim (type (simple-array u32 (,(length w))) ,name))
            (defparameter ,name (make-array ,(length w) :element-type '(unsigned-byte 32) :initial-contents ',w)))))

(defprogram *loop* 0
  (il 3 10) (il 4 0)
  top (a 4 4 3) (ai 3 3 -1) (brnz 3 top)
  (brsl 0 double)
  (ila 5 table) (stqd 4 16 5) (lqa 6 table) (lqd 7 16 5)
  (il 8 0) (brz 8 skip) (il 9 99)
  skip (ilh 10 #x0100) (brhz 10 bad) (brhnz 10 good)
  bad (stop 1)
  good (ila 11 tail) (bi 11)
  double (a 4 4 4) (bi 0)
  tail (stop #x3FF)
  (:align 16)
  table (:quad #x0123456789ABCDEFFEDCBA9876543210))

(defprogram *halt* 0 (il 1 5) (heqi 1 5) (stop 1))
;; halts whose test fails, then one that holds; a stop with dependencies, its code 3FFFh: each the status (and the
;; code) the interpreter leaves, the block that has it ending there
(defprogram *halts* 0 (il 1 5) (il 2 3) (hgt 2 1) (hlgt 2 1) (heq 1 2) (hgti 2 3) (hlgti 1 4) (stop 2))
(defprogram *stopd* 0 (il 1 1) (stopd 0 0 0) (stop 5))
(defprogram *invalid* 0 (il 1 7) (:word #x00800000) (stop 4))

;; a get of 32 bytes, then a read of the inbound mailbox, which stalls
(defprogram *dma* 0
  (ila 1 #x1000) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 3 1) (wrch 18 3)
  (il 4 32) (wrch 19 4) (il 5 3) (wrch 20 5) (il 6 #x40) (wrch 21 6)
  (il 7 8) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 9 24)
  (lqa 10 #x1000) (lqa 11 #x1010) (a 12 10 11)
  (rdch 13 29) (a 14 13 12) (stop #x10))

;; the program stores a new word over its own next instruction (stop 2
;; becomes stop 3): the interpreter runs the new one, so must the blocks
(defprogram *smc* 0
  (ila 1 patch) (lqa 2 new) (stqd 2 0 1) (nop) (nop)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop)
  new (stop 3) (nop) (nop) (nop))

;; a cached block rewritten by a store: the block at patch (stop 2) runs
;; first and is kept; then a stqd puts stop 3 there and branches to it.
;; With the check off only the write hook can tell the table. Which path
;; the store takes, the interpreter's or a plan's, is said (stqd-path)
(defprogram *recache* 0
  (ila 1 patch) (lqa 2 new) (stqd 2 0 1) (br patch)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop)
  new (stop 3) (nop) (nop) (nop))

;; a hundred stores into the data at 0x1000 (page 1), the code in page 0: the write filter
;; (defmem spu) tells the table of none of them, then stop 6
(defprogram *datastores* 0
  (il 3 100) (ila 1 #x1000) (il 2 7)
  dloop (stqd 2 0 1) (ai 1 1 16) (ai 3 3 -1) (brnz 3 dloop) (stop 6))

;; a loop whose block rewrites itself on its first lap (its first word
;; becomes ai 4 4 16): r4 ends at 1 + 16 + 16 = 33, then stop 5
(defprogram *self* 0
  (il 3 3) (ila 1 body) (lqa 2 newbody)
  (:align 16)
  body (ai 4 4 1) (stqd 2 0 1) (ai 3 3 -1) (binz 3 1) (stop 5)
  (:align 16)
  newbody (ai 4 4 16) (stqd 2 0 1) (ai 3 3 -1) (binz 3 1))

;; an atomic update of main memory's line at 0x10000: getllar, its first
;; words + 1, putllc (r7 its status: 0, stored). The putllc's block runs its
;; call once: run again, the line the first run wrote fails the reservation
(defprogram *atomic* 0
  (ila 1 #x1000) (il 2 0) (ilhu 3 1)
  (wrch 16 1) (wrch 17 2) (wrch 18 3) (il 4 #xD0) (wrch 21 4)
  (rdch 5 27)
  (lqa 6 #x1000) (ai 6 6 1) (ila 8 #x1000) (stqd 6 0 8)
  (wrch 16 1) (wrch 17 2) (wrch 18 3) (il 4 #xB4) (wrch 21 4)
  (rdch 7 27)
  (stop #x30))

;; a block across the local store's end: two words at 0x3FFF8, the rest at 0
(defprogram *wrap-end* #x3FFF8 (il 3 1) (ai 3 3 2))
(defprogram *wrap-start* 0 (a 4 3 3) (stop #x22))

;; native instructions, then a stop: the resume address the stop leaves
;; (pc, npc) must be the interpreter's
(defprogram *native-stop* #x6000 (il 3 5) (ai 3 3 1) (a 4 3 3) (stop #x31) (il 5 9) (stop #x32))

;; the same through the MFC: a DMA get of 16 bytes (stop 3) from main memory
;; at 0x30000 over the cached block, its tag waited for, then a branch to it.
;; A channel is always a call into the machine: the interpreter's path
(defprogram *dmacache* 0
  (ila 1 patch) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 3 3) (wrch 18 3)
  (il 4 16) (wrch 19 4) (il 5 0) (wrch 20 5) (il 6 #x40) (wrch 21 6)
  (il 7 1) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 9 24)
  (br patch)
  (:align 16)
  patch (stop 2) (nop) (nop) (nop))
(defprogram *newcode* 0 (stop 3) (nop) (nop) (nop))

;; a link made, then the code it leads to rewritten under it by DMA: the loop's block (ai, br) links
;; to body's block and body's back to it, so two laps run chained; then a DMA get puts ai 4 4 100
;; over body's first word and two more laps run. The loop's exit still names the old body, filled in
;; the epoch before the get: it must not be followed (r4 ends at 1 + 1 + 100 + 100 = 202, stop 0x33)
(defprogram *stalelink* 0
  (il 3 0) (il 4 0) (il 10 2)
  loop (ai 3 3 1) (br body)
  (:align 16)
  body (ai 4 4 1) (nop) (nop) (nop) (ceq 5 3 10) (brz 5 loop)
  (ila 1 body) (wrch 16 1) (il 2 0) (wrch 17 2) (ilhu 6 3) (wrch 18 6)
  (il 7 16) (wrch 19 7) (il 8 0) (wrch 20 8) (il 9 #x40) (wrch 21 9)
  (il 11 1) (wrch 22 11) (il 12 2) (wrch 23 12) (rdch 13 24)
  (ai 10 10 2) (ceqi 14 10 4) (brnz 14 loop)
  (stop #x33))
(defprogram *newbody* 0 (ai 4 4 100) (nop) (nop) (nop))

;; a compare whose result the block reads again: r3, r10 and r5 are each named twice in the first block, so each
;; gets a vector alias (vec.lisp), from xmm16 up on a host with AVX-512VL. ceq's plan is VPCMPEQD, whose xmm
;; result has a VEX form alone: it is made below xmm16 and moved into r5's alias (gen.lisp). The words are
;; equal: no branch, stop 34h
(defprogram *cmpreuse* 0
  (il 3 2) (il 10 2) (ceq 5 3 10) (brz 5 bad) (stop #x34)
  bad (stop #x35))

(defmacro stqd-path ()
  "the path a stqd takes in this build: its plan's, or the interpreter's"
  (if (member "STQD" (mapcar #'symbol-name (spu-rec-covered-names)) :test #'string=)
      "a native store"
      "an interpreted store"))

(defprogram *job-a* #x4C00 (il 3 1) (ai 3 3 2) (a 4 3 3) (stop #x20))
(defprogram *job-b* #x4C00 (il 3 7) (sf 4 3 3) (ceqi 5 4 0) (stop #x21))

;; interrupts: the vector at 0, the program from 4. The mailbox's event
;; enabled, then the interrupts (bi with its E bit); the handler reads the
;; word, acknowledges and returns with the interrupts enabled
(defprogram *intr* 0
  (br handler)
  (il 1 #x10) (wrch 1 1) (ila 2 spin) (bi 2 :rb 16)
  spin (brz 3 spin)
  (rdch 20 13) (stop #x41)
  handler (rdch 11 0) (rdch 12 29) (wrch 2 11) (rdch 14 15) (ai 3 3 1) (iret :rb 16))

;; a getl of three elements, the first two with the stall-and-notify flag:
;; the handler acknowledges each stall, the program waits for the tag group
(defprogram *stall* 0
  (br handler)
  (il 1 2) (wrch 1 1) (ila 2 on) (bi 2 :rb 16)
  on (ila 1 #x3000) (wrch 16 1) (ila 3 #x2000) (wrch 18 3) (il 4 24) (wrch 19 4)
  (il 5 5) (wrch 20 5) (il 6 #x44) (wrch 21 6)
  (il 7 #x20) (wrch 22 7) (il 8 2) (wrch 23 8) (rdch 24 24)
  (lqa 40 #x3000) (lqa 41 #x3010) (lqa 42 #x3020)
  (stop #x42)
  handler (rdch 11 0) (rdch 12 25) (wrch 2 11) (ai 10 10 1)
  (rdch 14 15) (il 15 5) (wrch 26 15) (iret :rb 16))
(defprogram *stall-list* #x2000 (:word #x80000010 #x50000 #x80000010 #x50010 #x00000010 #x50020))

;; the decrementer's interrupt out of a loop of one instruction; the
;; handler sends the program on through SRR0. An SPU alone counts its time
;; by the instructions it ran, and a block's are counted at its end: the
;; write and the read of the decrementer are each the first instruction of
;; a block, and the loop a block of one, so that both runs read one time
(defprogram *dec* 0
  (br handler)
  (il 2 #x20) (il 1 20) (wrch 1 2) (wrch 7 1) (wrch 2 2) (ila 2 spin) (bi 2 :rb 16)
  spin (br spin)
  out (rdch 21 8) (stop #x43)
  handler (rdch 11 0) (wrch 2 11) (rdch 14 15) (ila 15 out) (wrch 14 15) (ai 3 3 1) (iret))

;; bisled with the mailbox's event let through and none pending: the next instruction, its link written; the
;; same with the link register its own target (the old target is the one read); run again from the first bisled
;; with a word in the mailbox, it branches
(defprogram *bisled* 0
  (il 1 #x10) (wrch 1 1)
  (ila 2 seen) (bisled 5 2) (il 20 1)
  (ila 6 seen) (bisled 6 6) (il 21 1)
  (stop #x51)
  seen (rdch 12 29) (stop #x52))

;; bisled on the decrementer's event: its read of the pending events looks for the underflow. The write of the
;; decrementer and each bisled are the first instruction of a block (the write of the mask ends the block before
;; the one, the write of the decrementer and the branch back the block before the other), as *dec*'s, so that both
;; runs read one time
(defprogram *bisled-dec* 0
  (il 1 #x20) (il 3 20) (ila 2 seen) (wrch 1 1) (wrch 7 3)
  top (bisled 5 2) (br top)
  seen (rdch 11 0) (stop #x53))

(declaim (type (simple-array isa.spu:spu (2)) *ref* *rec*))
(defparameter *ref* (let ((v (make-array 2))) (dotimes (i 2 v) (setf (aref v i) (isa.spu:make-spu)))))
(defparameter *rec* (let ((v (make-array 2))) (dotimes (i 2 v) (setf (aref v i) (isa.spu:make-spu)))))

(declaim (type isa.spu:spu *zero*))
(defparameter *zero* (isa.spu:make-spu) "a cleared SPU")

(defun mem-setup ()
  (dotimes (i 8) (mem-write 32 (+ #x10000 (* 4 i)) (* #x01010101 (+ i 1))))
  (dotimes (i 12) (mem-write 32 (+ #x50000 (* 4 i)) (+ #x11110000 i))))

(defun compare (inst ran-ref ran-rec)
  "the two SPUs of instance INST after their runs: said, and whether they agree"
  (declare (type u32 inst) (type u64 ran-ref ran-rec))
  (host-write-string " ran ") (host-write-udec ran-ref)
  (host-write-string " status ") (host-write-hex (isa.spu:spu-status (aref *ref* inst)) 2)
  (host-write-string " pc ") (host-write-hex (isa.spu:spu-pc (aref *ref* inst)) 5)
  (if (and (= ran-ref ran-rec) (spu-mirror-same (aref *rec* inst) (aref *ref* inst)))
      (host-write-string " same")
      (progn (host-write-string " DIFFER: rec ran ") (host-write-udec ran-rec)))
  (host-newline)
  nil)

(defun run-both (inst start limit)
  "both SPUs of INST from START for LIMIT, then compared"
  (declare (type u32 inst start) (type u64 limit))
  (isa.spu:spu-start (aref *ref* inst) start)
  (isa.spu:spu-start (aref *rec* inst) start)
  (compare inst (isa.spu:spu-run (aref *ref* inst) limit) (spu-rec-run (aref *rec* inst) inst limit)))

(defun fresh (inst)
  "both SPUs of INST cleared, the table told"
  (declare (type u32 inst))
  (spu-mirror-copy (aref *ref* inst) *zero*)
  (spu-mirror-copy (aref *rec* inst) *zero*)
  (lcode-wrote inst 0 #x40000))

(defmacro program (inst words &optional (at 0))
  "the words of WORDS (DEFPROGRAM) into both SPUs of INST at AT, the table told"
  (let ((n (get words 'words)))
    `(progn (dotimes (i ,n)
              (isa.spu:spu-ls-store (aref *ref* ,inst) (+ ,at (* 4 i)) 4 (aref ,words i))
              (isa.spu:spu-ls-store (aref *rec* ,inst) (+ ,at (* 4 i)) 4 (aref ,words i)))
            (lcode-wrote ,inst ,at ,(* 4 n)))))

(define-entry main "main" ()
  (mem-setup)
  (spu-rec-set-lockstep 1)
  (host-write-string "loop:") (fresh 0) (program 0 *loop*) (run-both 0 0 10000)
  (host-write-string "loop, budget 7:") (fresh 0) (program 0 *loop*) (run-both 0 0 7)
  (host-write-string "  then on:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 10000)
                                           (spu-rec-run (aref *rec* 0) 0 10000))
  (host-write-string "halt:") (fresh 0) (program 0 *halt*) (run-both 0 0 100)
  (host-write-string "halts not taken, then one:") (fresh 0) (program 0 *halts*) (run-both 0 0 100)
  (host-write-string "stopd:") (fresh 0) (program 0 *stopd*) (run-both 0 0 100)
  (host-write-string "  its code ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "invalid word:") (fresh 0) (program 0 *invalid*) (run-both 0 0 100)
  (host-write-string "dma, stalls:") (fresh 0) (program 0 *dma*) (run-both 0 0 1000)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xCAFE)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xCAFE)
  (host-write-string "  resumed:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 1000)
                                           (spu-rec-run (aref *rec* 0) 0 1000))
  (let ((told (lcode-told)) (epochs (lcode-bumps)))
    (host-write-string "data stores:") (fresh 0) (program 0 *datastores*) (run-both 0 0 2000)
    (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", writes told ") (host-write-udec (- (lcode-told) told))
    (host-write-string ", new epochs ") (host-write-udec (- (lcode-bumps) epochs)) (host-newline))
  (host-write-string "store into the next block:") (fresh 0) (program 0 *smc*) (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  ;; no check: the table hears of the store through the hook alone
  (spu-rec-set-lockstep 0)
  (host-write-string "a cached block, then ") (host-write-string (stqd-path))
  (host-write-string " over it, no check:") (fresh 0) (program 0 *recache*)
  (run-both 0 #x10 100)
  (host-write-string "  first stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "  store, then the block:") (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a cached block, then a DMA get over it, no check:") (fresh 0) (program 0 *dmacache*)
  (dotimes (i 4) (mem-write 32 (+ #x30000 (* 4 i)) (aref *newcode* i)))
  (run-both 0 #x50 100)
  (host-write-string "  first stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "  the get, then the block:") (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (spu-rec-set-lockstep 1)
  (host-write-string "a block rewriting itself:") (fresh 0) (program 0 *self*) (run-both 0 0 1000)
  (host-write-string "  r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 4)))
  (host-write-string ", stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a compare's result read again in its block:") (fresh 0) (program 0 *cmpreuse*)
  (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a link, then DMA over the block it leads to:") (fresh 0) (program 0 *stalelink*)
  (dotimes (i 4) (mem-write 32 (+ #x30000 (* 4 i)) (aref *newbody* i)))
  (let ((linked (lcode-linked))) (run-both 0 0 1000)
    (host-write-string "  r4 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 4)))
    (host-write-string ", stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
    (host-write-string ", runs that went on through a link ") (host-write-udec (- (lcode-linked) linked))
    (host-newline))
  ;; the atomic update in each SPU from the same main memory
  (host-write-string "an atomic update:") (fresh 0) (program 0 *atomic*)
  (isa.spu:spu-start (aref *ref* 0) 0) (isa.spu:spu-start (aref *rec* 0) 0)
  (let ((ran (isa.spu:spu-run (aref *ref* 0) 1000)))
    (mem-setup)
    (compare 0 ran (spu-rec-run (aref *rec* 0) 0 1000)))
  (host-write-string "  r7 ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 7)))
  (host-write-string ", memory ") (host-write-hex (mem-read 32 #x10000) 8) (host-newline)
  (mem-setup)
  (host-write-string "native, then a stop:") (fresh 0) (program 0 *native-stop* #x6000)
  (run-both 0 #x6000 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", resumes at ") (host-write-hex (isa.spu:spu-pc (aref *rec* 0)) 5)
  (host-write-string ", npc ") (host-write-hex (isa.spu:spu-npc (aref *rec* 0)) 5) (host-newline)
  (host-write-string "  restarted there:") (run-both 0 (isa.spu:spu-pc (aref *rec* 0)) 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4) (host-newline)
  (host-write-string "a block across the end:") (fresh 0) (program 0 *wrap-start* 0)
  (program 0 *wrap-end* #x3FFF8) (run-both 0 #x3FFF8 100)
  ;; two jobs at one address, in turn, in two SPUs
  (host-write-string "job A, SPU 0:") (fresh 0) (program 0 *job-a* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "job A, SPU 1:") (fresh 1) (program 1 *job-a* #x4C00) (run-both 1 #x4C00 100)
  (host-write-string "job B over A, SPU 0:") (program 0 *job-b* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "job A again, SPU 0:") (program 0 *job-a* #x4C00) (run-both 0 #x4C00 100)
  (host-write-string "interrupts, the program spins:") (fresh 0) (program 0 *intr*) (run-both 0 4 50)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xF00D)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xF00D)
  (host-write-string "  a mailbox word:") (compare 0 (isa.spu:spu-run (aref *ref* 0) 1000)
                                                   (spu-rec-run (aref *rec* 0) 0 1000))
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 3)))
  (host-write-string ", word ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 12)) 8)
  (host-write-string ", SRR0 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 14)) 5)
  (host-write-string ", enabled ") (host-write-udec (isa.spu:spu-ie (aref *rec* 0))) (host-newline)
  (host-write-string "a list's stalls by interrupt:") (fresh 0) (program 0 *stall*) (program 0 *stall-list* #x2000)
  (run-both 0 4 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 10)))
  (host-write-string ", third element ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 42)) 8)
  (host-write-string ", queue ") (host-write-udec (isa.spu:spu-mfc-qcount (aref *rec* 0))) (host-newline)
  (host-write-string "the decrementer's interrupt:") (fresh 0) (program 0 *dec*) (run-both 0 4 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", handler runs ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 3)))
  (host-write-string ", SRR0 ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 14)) 5)
  (host-newline)
  (host-write-string "bisled, no event:") (fresh 0) (program 0 *bisled*) (run-both 0 0 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", links ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5)
  (host-write-string " ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 6)) 5)
  (host-write-string ", went on ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 20)))
  (host-write-string " ") (host-write-udec (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 21))) (host-newline)
  (isa.spu::spu-write-in-mbox (aref *ref* 0) #xBEEF)
  (isa.spu::spu-write-in-mbox (aref *rec* 0) #xBEEF)
  (host-write-string "  a mailbox word, from the first bisled:") (run-both 0 8 100)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", word ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 12)) 8)
  (host-write-string ", link ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5) (host-newline)
  (host-write-string "bisled on the decrementer:") (fresh 0) (program 0 *bisled-dec*) (run-both 0 0 1000)
  (host-write-string "  stop ") (host-write-hex (isa.spu:spu-stop-code (aref *rec* 0)) 4)
  (host-write-string ", events ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 11)) 2)
  (host-write-string ", link ") (host-write-hex (ldb (byte 32 96) (aref (isa.spu:spu-gpr (aref *rec* 0)) 5)) 5) (host-newline)
  (host-write-string "lockstep: blocks ") (host-write-udec *spu-rec-checked*)
  (host-write-string ", of them up to a call into the machine ") (host-write-udec *spu-rec-calls*)
  (host-write-string ", mismatches ") (host-write-udec *spu-rec-mismatches*)
  (host-write-string ", stale ") (host-write-udec (lcode-stale-count))
  (host-newline)
  ;; the emitter's guest context follows the guest translated: the SPU's
  ;; after its blocks, the PPU's after one of its own
  (host-write-string "context after the SPU's blocks: gprs ") (host-write-udec *rec-gprs*)
  (host-write-string ", aliases ") (host-write-udec *rec-nalias*)
  (host-write-string ", pc bytes ") (host-write-udec *rec-pc-bytes*) (host-newline)
  (mem-write 32 #x20000 #x7C642A14)          ; add r3, r4, r5
  (mem-write 32 #x20004 #x7C642A14)
  (mem-write 32 #x20008 #x4E800020)          ; blr
  (rec-translate #x20000)
  (host-write-string "after a PPU block: gprs ") (host-write-udec *rec-gprs*)
  (host-write-string ", aliases ") (host-write-udec *rec-nalias*)
  (host-write-string ", pc bytes ") (host-write-udec *rec-pc-bytes*) (host-newline)
  (host-write-string "table: translated ") (host-write-udec *lcode-blocks*)
  (host-write-string ", found by content ") (host-write-udec (lcode-found))
  (host-write-string ", new epochs ") (host-write-udec (lcode-bumps))
  (host-write-string ", blocks run ") (host-write-udec (lcode-entered))
  (host-write-string ", instructions in them ") (host-write-udec (lcode-ran))
  (host-write-string ", natively ") (host-write-udec (lcode-ran-native))
  (host-newline)
  ;; the region holds the SPUs' blocks alone, found by content; none after a reset, the made count kept
  (rec-say-cache)
  (rec-reset)
  (rec-say-cache))

#-ctil (main)
