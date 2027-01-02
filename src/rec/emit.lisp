;;;; emit.lisp - writing a block's code: the host-neutral part (registers, temporaries, aliases, counts).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run-time code (the static subset): the emitters gen.lisp makes from the
;;;; isel plans call these to place guest registers in host registers, and
;;;; the translator (run.lisp) calls them for the trampolines and for the
;;;; guest instructions that have no plan. What writes the host's bytes is
;;;; the host's own layer, loaded after this one (src/rec/files.cmake):
;;;; emitx86.lisp for x86-64 and IA-32, emita64.lisp for A64; each defines
;;;; the same functions (rec-mov, rec-load-gpr, rec-state-in, the prologue,
;;;; the fallback, the block's end ...), which this file's code calls.
;;;;
;;;; The guest being translated is a context (src/rec/guest.lisp sets it at
;;;; the start of each of its blocks, from its declarations): where its GPRs,
;;;; its FPRs, its pc and npc are in its state struct, how wide they are,
;;;; how many GPRs host registers may hold, and its aliases. A fallback
;;;; takes the guest's one-instruction interpreter entry for the
;;;; instruction (its step address), which takes the state and the word and
;;;; returns true when the block must be left.

(in-package :rec)

(defmacro define-rec-context ()
  "the guest context's globals, sized for every guest of the build and set
   by a guest's begin (P-begin, guest.lisp): its translator calls it first,
   and a test that emits without one calls it itself. A guest with no begin
   (one translated through block.lisp's hooks, its map without :state) has
   their initial values: the first guest's map's (its GPR count, its
   aliases, Liz's width hooks)"
  (let* ((cs (mapcar (lambda (g)
                       (if (cdr (assoc (car g) *rec-guest-states*))
                           (guest-context (car g))
                           (list :gprs (or (second (assoc :gprs (cdr g))) 32)
                                 :aliases (guest-regmap-numbers (car g) :gpr-alias))))
                     *rec-regmaps*))
         (gprs (max 1 (reduce #'max (mapcar (lambda (x) (getf x :gprs)) cs))))
         ;; and one more, guest memory's base where an object ahead of time has it at 0 (*rec-mem-flat*)
         (aliases (+ 1 (max 1 (reduce #'max (mapcar (lambda (x) (length (getf x :aliases))) cs)))))
         (first (regmap-numbers-opt :gpr-alias)))
    (when (>= gprs +loaded-reg+)
      (error "a guest of this build has ~D GPRs: the registers of a loaded value (isel:+loaded-reg+) are ~D and up"
             gprs +loaded-reg+))
    `(progn
       (defconstant +rec-gpr-capacity+ ,gprs "the most GPRs a guest of the build has (the tables below)")
       (declaim (type (simple-array u8 (,gprs)) *rec-alias* *rec-uses* *rec-gpr-first*)
                (type (simple-array u8 (,aliases)) *rec-alias-regs*)
                (type u16 *rec-gprs* *rec-gpr-count*)
                (type u16 *rec-gprs-held*)
                (type u8 *rec-vgprs* *rec-gpr-bytes* *rec-gpr-stride* *rec-pc-bytes* *rec-nalias*)
                (type u32 *rec-gpr-base* *rec-fpr-base* *rec-pc-at* *rec-npc-at* *rec-spill-base*)
                (type (signed-byte 32) *rec-entries-off*))
       (define-tls *rec-alias* *rec-uses* *rec-gpr-first* *rec-alias-regs*
                   *rec-nalias* *rec-gprs* *rec-gpr-count* *rec-gprs-held*
                   *rec-vgprs* *rec-gpr-bytes* *rec-gpr-stride*
                   *rec-gpr-base* *rec-fpr-base* *rec-spill-base* *rec-entries-off*
                   *rec-pc-at* *rec-npc-at* *rec-pc-bytes* *rec-pc-mask*)
       (defparameter *rec-alias* (make-array ,gprs :element-type '(unsigned-byte 8) :initial-element 255)
         "guest GPR -> its host alias in this block, or 255")
       (defparameter *rec-uses* (make-array ,gprs :element-type '(unsigned-byte 8) :initial-element 0)
         "guest GPR -> uses by the block's native instructions (to choose the hot ones)")
       (defparameter *rec-gpr-first* (make-array ,gprs :element-type '(unsigned-byte 8) :initial-element 0)
         "guest GPR -> first touch in this block: 0 untouched, 1 read/partial/cond, 2 unconditional full write")
       (defparameter *rec-alias-regs*
         (make-array ,aliases :element-type '(unsigned-byte 8)
                     :initial-contents ',(append first (make-list (- aliases (length first)) :initial-element 255)))
         "the translated guest's alias registers")
       (defparameter *rec-nalias* ,(length first) "how many it has")
       (defparameter *rec-gprs* (rec-ngprs) "the translated guest's GPRs")
       (defparameter *rec-gpr-count* (rec-ngprs) "the translated guest's whole GPR slots before split upper halves")
       (defparameter *rec-gprs-held* (rec-ngprs)
         "the first of them host registers may hold, the rest in the state")
       (defparameter *rec-vgprs* (rec-nvgprs) "the translated guest's 128-bit GPRs XMM aliases may hold")
       (defparameter *rec-gpr-bytes* (/ (rec-gpr-bits) 8) "the size of one of its GPRs")
       (defparameter *rec-gpr-stride* (/ (rec-gpr-bits) 8) "the byte stride of one slot in the guest GPR array")
       (defparameter *rec-gpr-base* 0 "where its GPRs start in its state")
       (defparameter *rec-fpr-base* 0 "where its FPRs start, for a guest that has a file of them (FPR)")
       (defparameter *rec-spill-base* 0 "where its spill area starts, for a guest whose state has one (vec.lisp)")
       (defparameter *rec-entries-off* -1
         "byte offset in guest state holding *rec-entries-ptr* (+ (rec-scratch-off) 8), or -1 when unavailable")
       (defparameter *rec-pc-at* 0 "its pc in its state")
       (defparameter *rec-npc-at* 0 "its npc")
       (defparameter *rec-pc-bytes* (/ (rec-pc-bits) 8) "the size of its pc and npc")
       (declaim (type u64 *rec-pc-mask*))
       (defparameter *rec-pc-mask* #xFFFFFFFFFFFFFFFF
         "the bits an address of its code keeps: a guest whose code is a small memory of its own,
          whose addresses wrap (the RSP's IMEM: FFCh), has its npc and nnpc cut to them"))))

(define-rec-context)

(declaim (type (simple-array u32 (2)) *rec-zero-wait*)
         (type u32 *rec-acc-insn-i*))
(defparameter *rec-zero-wait* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0)
  "zero-wait native loads since last rec-account: [0] count, [1] dynamic instruction index + 1 of last one")
(defparameter *rec-acc-insn-i* 0 "block index of the memory access currently being emitted")

(declaim (type (simple-array (unsigned-byte 8) (131072)) *rec-code*)
         (type u32 *rec-pos* *rec-exit*)
         (type u64 *rec-dirty*)
         (type u8 *rec-ntemp* *rec-nvtemp*))

(define-tls *rec-code* *rec-pos* *rec-exit* *rec-dirty* *rec-ntemp* *rec-nvtemp*
            *rec-aot-frame* *rec-aot-internal* *rec-aot-save-k*
            *rec-aot-stub-slowret* *rec-aot-stub-farjump* *rec-aot-stub-indjump* *rec-aot-stub-limit*
            *rec-aot-stub-indmiss* *rec-aot-stub-epilogue*
            *rec-aot-plan* *rec-aot-inner* *rec-aot-ended*
            *rec-aot-extra-n* *rec-aot-extra-suspended* *rec-aot-fused* *rec-aot-in-frame-store*
            *rec-aot-block-n* *rec-aot-extra-reg* *rec-aot-extra-idx* *rec-aot-extra-gpr*
            *rec-temps-max* *rec-push* *rec-npush*
            *rec-chain* *rec-link-ways* *rec-cell-now* *rec-space-cold-on* *rec-scold-n*
            *rec-chain-guard* *rec-link-ctx-off* *rec-guard-jump* *rec-guard-own*
            *rec-link-known* *rec-link-probe* *rec-probe-room* *rec-probe-stub* *rec-lcode-probe-stub*
            *rec-exit-varies* *rec-cell-per-inst* *rec-step-pos*
            *rec-exit-ntargets* *rec-exit-target0* *rec-exit-target1*
            *rec-exit-kind* *rec-exit-ret-pc* *rec-delay-exit-kind* *rec-delay-exit-ret-pc*
            *rec-ras-buf*
            *rec-fused-mode* *rec-fused-jcc* *rec-fused-inv* *rec-fused-cond-reg*
            *rec-fused-taken* *rec-fused-fall* *rec-fused-branches* *rec-fused-flag-elided*
            *rec-native-before* *rec-prefix-exit* *rec-prefix-n*
            *rec-writes-npc* *rec-npc-set* *rec-no-sync* *rec-insn-pc* *rec-pc-exact* *rec-pc-preloaded* *rec-acc-insn-i*
            *rec-br-capture* *rec-br-kept*
            *rec-track-off* *rec-track-mask* *rec-noted-writes* *rec-noted-read* *rec-noted-mem* *rec-dead-fields*
            *rec-track-n* *rec-track-offs* *rec-track-masks* *rec-track-stales*
            *rec-noted-writes-v* *rec-noted-read-v* *rec-dead-fields-v*
            *rec-tfree* *rec-reserved* *rec-kept* *rec-loaded* *rec-pinned* *rec-vpinned*
            *rec-alias-scratch* *rec-call-hook* *rec-call-hook-on* *rec-insn-word*
            *rec-call-result* *rec-insn-bytes* *rec-counting* *rec-wide* *rec-held-host*
            *rec-aot-nrel* *rec-aot-rel-pos* *rec-aot-rel-addr* *rec-aot-rel-kind* *rec-aot-ipos*
            *rec-two-ways* *rec-blk-key-hi* *rec-blk-key-past* *rec-reg-secondary* *rec-last-direct-jmp*
            *rec-loop-body* *rec-blk-inline-flush*
            *rec-sl-reg* *rec-sl-max-cost*
            *rec-blk-loop-dirty* *rec-blk-loop-vdirty*
            *rec-seed-ok-n* *rec-seed-ok-off* *rec-seed-ok-mask* *rec-seed-ok-exp* *rec-seed-ok-stub*
            *rec-tr-pc* *rec-tr-word* *rec-tr-kind* *rec-tr-uses-snap* *rec-tr-first-snap*
            *rec-blk-cfg-dep-pg* *rec-blk-cfg-epoch0* *rec-cfg-root-pc*)

(defparameter *rec-code* (make-array 131072 :element-type '(unsigned-byte 8) :initial-element 0)
  "the block being written (+CODE-BLOCK-MAX+ bytes)")
(declaim (type u32 *rec-code-limit*))
(defparameter *rec-code-limit* 65536
  "the bytes of *rec-code* a block may take (half of it; the VU's takes all, +VU-REC-CODE-LIMIT+; a test sets less): a translator ends a block before
   an instruction that might not fit with the block's end and pool (guest.lisp, rec-room-p)")
(defconstant +rec-insn-max-bytes+ 16384
  "the most code one guest instruction may take, its plan's or its interpreter call's (rec_enc and
   rec_spuenc check every emitter under it): a plan through the spill area (gen.lisp) writes up to some
   9 KiB")
(defparameter *rec-pos* 0 "the write position in *rec-code*")
(defparameter *rec-exit* 0 "where the block's exit sequence starts")
(defparameter *rec-dirty* 0
  "a bit per alias register (its place in *rec-alias-regs*) whose guest GPR it holds is not yet stored")
(defparameter *rec-ntemp* 0 "scratch registers taken by the current guest instruction")
(defparameter *rec-nvtemp* 0
  "XMM scratch registers taken by the current guest instruction: the most it held at once, as *rec-ntemp*
   (rec-vtemp takes the first free one; spillsat.lisp compares it with gen.lisp's count)")
(declaim (type u8 *rec-aot-object*))
(defparameter *rec-aot-object* 0
  "1: an object that only its own entries lead into: no table of its blocks, and no frame of the host's is ever dropped")

(declaim (type u8 *rec-aot-frame* *rec-aot-internal*)
         (type u32 *rec-aot-inner* *rec-aot-save-k*
                   *rec-aot-stub-slowret* *rec-aot-stub-farjump* *rec-aot-stub-indjump* *rec-aot-stub-limit*
                   *rec-aot-stub-indmiss* *rec-aot-stub-epilogue*)
         (type (simple-array u16 (16)) *rec-aot-plan*))
(defparameter *rec-aot-frame* 0
  "1: the block is one of an ahead-of-time function's frame: its aliases the function's, its pushes all the
   callee-saved registers, its other blocks jumping in past its prologue (aot.lisp)")
(defparameter *rec-aot-internal* 0
  "1: an ahead-of-time internal-only block inside a function's frame: emits no host prologue or alias loads")
(defparameter *rec-aot-save-k* 0
  "bytes of an ahead-of-time external entry before its alias loads: the host's callee-saved frame prologue, or on
   a host with native calls what only a caller that does not know the function needs (aot.lisp)")
(defparameter *rec-aot-stub-slowret* 0 "offset in cold stub buffer of shared slow-return unwind+lookup stub")
(defparameter *rec-aot-stub-farjump* 0 "offset in cold stub buffer of the same for a jump that is no return")
(defparameter *rec-aot-stub-indjump* 0 "offset in cold stub buffer of shared indirect-jump lookup stub")
(defparameter *rec-aot-stub-limit* 0 "offset in cold stub buffer of a call's way past the native stack's limit")
(defparameter *rec-aot-stub-indmiss* 0 "offset in cold stub buffer of shared indirect-miss exit stub")

;; unwind tables (aoteh.lisp): the block's calls that one describes, and where the stubs and a thunk change the frame
(declaim (type u8 *rec-eh*)
         (type u32 *rec-eh-n* *rec-aot-stub-frame* *rec-aot-stub-frame-end* *rec-aot-thunk-sub* *rec-aot-thunk-add*)
         (type u32 *rec-eh-overflow*)
         (type u64 *rec-eh-pad-pc*)
         (type (simple-array u32 (4)) *rec-eh-start* *rec-eh-end* *rec-eh-a* *rec-eh-b*)
         (type (simple-array u8 (4)) *rec-eh-kind*) (type (simple-array u64 (4)) *rec-eh-pad*))
(defparameter *rec-eh* 0 "1: the ahead-of-time object has unwind tables")
(defparameter *rec-eh-overflow* 0 "the symbol of the runtime's raise of a native stack overflow")
(defparameter *rec-eh-pad-pc* 0 "the landing pad of the call being written, 0 for none")
(defparameter *rec-eh-n* 0)
(defparameter *rec-eh-start* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
  "each call's first byte in *rec-code*")
(defparameter *rec-eh-end* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-eh-kind* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)
  "0: the CFA is rsp + A at the call; 1: it is *(rsp + A) + B, a call into C")
(defparameter *rec-eh-a* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-eh-b* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-eh-pad* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-aot-stub-frame* 0 "the frame stub's call in the stubs' buffer, and past it")
(defparameter *rec-aot-stub-frame-end* 0)
(defparameter *rec-aot-thunk-sub* 0 "past a thunk's SUB of rsp, and past its ADD")
(defparameter *rec-aot-thunk-add* 0)
(defparameter *rec-aot-stub-epilogue* 0 "offset in cold stub buffer of shared block epilogue stub")
(defparameter *rec-aot-plan* (make-array 16 :element-type '(unsigned-byte 16) :initial-element 65535)
  "the frame's guest GPR of each alias register (*rec-alias-regs*' order), 65535 none")
(defparameter *rec-aot-inner* 0 "where the block's prologue ends: its entry from its frame's blocks")
(declaim (type u8 *rec-aot-ended*))
(defparameter *rec-aot-ended* 0
  "1: an instruction the object writes itself (aot.lisp, rec-aot-own) ended the block with its own jumps")
(declaim (type u8 *rec-aot-extra-n* *rec-aot-extra-suspended* *rec-aot-fused* *rec-aot-in-frame-store*)
         (type u32 *rec-aot-block-n*)
         (type (simple-array u8 (8)) *rec-aot-extra-reg* *rec-aot-extra-idx*)
         (type (simple-array u16 (8)) *rec-aot-extra-gpr*))
(defparameter *rec-aot-extra-n* 0
  "extra function-frame GPR aliases borrowed from the tail of *rec-scratch* (0 outside AOT frames)")
(defparameter *rec-aot-extra-suspended* 0
  "1 while extra GPR aliases are temporarily spilled to context for a high-temp instruction")
(defparameter *rec-aot-fused* 0
  "extra instructions consumed by rec-aot-own in this step (1 for cmp+br, 2 for li+cmp+br)")
(defparameter *rec-aot-in-frame-store* 0
  "1 while aot-frame-store is flushing selective live aliases (avoids redundant full FP flush in rec-flush-dirty)")
(defparameter *rec-aot-block-n* 0
  "instruction count of the current AOT block in pass 2 (for safe intra-block lookahead/fusion)")
(defparameter *rec-aot-extra-reg* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255)
  "extra AOT alias slot -> host GPR number")
(defparameter *rec-aot-extra-idx* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 255)
  "extra AOT alias slot -> index in *rec-scratch*")
(defparameter *rec-aot-extra-gpr* (make-array 8 :element-type '(unsigned-byte 16) :initial-element 65535)
  "extra AOT alias slot -> guest GPR number, 65535 none")
(declaim (notinline rec-aot-fp-load-frame rec-aot-fp-load-frame-live rec-aot-fp-flush-frame rec-aot-fp-flush-local
                    rec-aot-fp-flush-live rec-aot-fp-store-live rec-aot-fp-flush-all rec-aot-fp-reset-local rec-aot-pre-insn rec-aot-post-insn
                    rec-aot-load-hot-entry rec-aot-callr-flush-csave rec-aot-callr-reload-post rec-aot-split-p
                    rec-aot-emit-link-store rec-aot-emit-link-load rec-aot-emit-link-return rec-aot-callr-pointer
                    rec-aot-switch-p rec-aot-emit-switch rec-aot-switch-entry rec-aot-jump-notes rec-aot-text-align
                    rec-aot-or-reg rec-aot-store-ret-hi rec-aot-atomic-p rec-aot-emit-atomic rec-aot-mem-be-p rec-aot-emit-mem-be rec-aot-veneer-word
                    rec-aot-callr-outside))
(defun rec-aot-jump-notes ()
  "number of relocation notes recorded by one unconditional rec-aot-emit-jump (1 by default; 2 for 2-insn pairs)"
  1)
(defun rec-aot-text-align ()
  "minimum .text byte alignment required for every committed AOT block (1 by default; 4 for 2-byte ISAs with 4-byte literal pools)"
  1)
(defun rec-aot-veneer-word ()
  "the word of a jump that reaches all of .text, its place left for AOT-JUMP-WRITE; 0 where no branch between
   blocks needs one (aot.lisp's AOT-VENEERS)"
  0)
(defun rec-aot-or-reg (dst src)
  "on 32-bit hosts: bitwise OR SRC into DST (used for 64-bit guest zero test in rec-aot-branch); unused on 64-bit"
  (declare (type u8 dst src) (ignore dst src)) nil)
(defun rec-aot-store-ret-hi (mode)
  "on 32-bit hosts: write the high 32 bits of r0 after an integer hcall return (MODE 0=zero, 1=sign-extend, 2=EDX)"
  (declare (type u8 mode) (ignore mode)) nil)
(defun rec-aot-atomic-p (op wc)
  "true when the host emitter handles atomic OP (#x24..#x2A) of width class WC natively (else refused by name)"
  (declare (type u8 op wc))
  (or (= (rec-word-bytes) 8) (= op #x2A) (< wc 3)))
(defun rec-aot-emit-atomic (op wc rd ra rb)
  "default stub for hosts without atomic emission (overridden by emitx86/emita64/emitrv64/emitppc/emitisa)"
  (declare (type u8 op wc rd ra rb) (ignore op wc rd ra rb)) nil)
(defun rec-aot-mem-be-p ()
  "true when the host emitter provides native big-endian CBC load/store lowering (flags bit 6)"
  nil)
(defun rec-aot-emit-mem-be (op wc rd ra rb imm)
  "default stub for big-endian CBC load/store emission (overridden by BE host emitters)"
  (declare (type u8 op wc rd ra rb) (type (signed-byte 32) imm) (ignore op wc rd ra rb imm)) nil)
;; a jump by a table (tools/cbcaot/switch.lisp), on a host that writes one
(defun rec-aot-switch-p () nil)
(defun rec-aot-emit-switch (x wide low n out)
  (declare (type u8 x wide) (type u64 low out) (type u32 n) (ignore x wide low n out)) nil)
(defun rec-aot-switch-entry (v) (declare (type u32 v) (ignore v)) nil)
(defun rec-aot-fp-load-frame () nil)
(defun rec-aot-fp-load-frame-live (pc) (declare (type u64 pc) (ignore pc)) (rec-aot-fp-load-frame))
(defun rec-aot-fp-flush-frame (mask) (declare (type u32 mask) (ignore mask)) nil)
(defun rec-aot-fp-flush-local () nil)
(defun rec-aot-fp-flush-live (pc1 pc2) (declare (type u64 pc1 pc2) (ignore pc1 pc2)) (rec-aot-fp-flush-local))
(defun rec-aot-fp-store-live (pc) (declare (type u64 pc) (ignore pc)) nil)
(defun rec-aot-fp-flush-all () nil)
(defun rec-aot-fp-reset-local () nil)
(defun rec-aot-pre-insn (insn) (declare (type u64 insn) (ignore insn)) nil)
(defun rec-aot-post-insn (insn) (declare (type u64 insn) (ignore insn)) nil)
(defun rec-aot-load-hot-entry () (rec-load-hot))
;; an object's calls where the host keeps the return address in a register (*rec-aot-object*, REC-AOT-NATIVE-CALL-P false)
(defun rec-aot-emit-link-store () nil)
(defun rec-aot-emit-link-load () nil)
(defun rec-aot-emit-link-return () nil)
(defun rec-aot-callr-pointer (ra) (declare (type u16 ra) (ignore ra)) nil)
(defun rec-aot-callr-flush-csave () nil)
(defun rec-aot-callr-reload-post (ret-pc) (declare (type u64 ret-pc) (ignore ret-pc)) nil)
(defun rec-aot-split-p (pc) (declare (type u64 pc) (ignore pc)) nil)
(declaim (type u64 *rec-host-features*))
(defparameter *rec-host-features* #xFFFFFFFFFFFFFFFF
  "runtime bitmask of the optional host CPU features emitted code may use (C7): a host with some gives it its build
   CPU's (emitx86.lisp)")

(defun rec-aot-callr-outside (ra base ncode)
  "before a call through a pointer: go on where the pc in the indirect target's register is outside the image (a host
   function's address), with it written to guest GPR RA of the context -> the branch to patch for the other way, or 0
   where the host has no such test"
  (declare (type u16 ra) (type u64 base ncode) (ignore ra base ncode))
  0)

(defun rec-host-features-allow-p (mask)
  "true when every optional host feature bit in MASK is enabled in *REC-HOST-FEATURES*"
  (declare (type u64 mask))
  (= (logand *rec-host-features* mask) mask))

;; a pc the block's normal end goes on to within its function's frame needs no place in the state: the
;; frame's block there knows its own (aot.lisp's own definition)
(declaim (notinline rec-aot-frame-pc-p))
(defun rec-aot-frame-pc-p (pc)
  (declare (type u64 pc) (ignore pc))
  nil)

(declaim (type u8 *rec-temps-max* *rec-npush*) (type (simple-array u8 (8)) *rec-push*))
(defparameter *rec-temps-max* 0 "the most scratch registers an instruction of the block may take")
(defparameter *rec-push* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
  "the callee-saved registers the block uses, which its trampolines save")
(defparameter *rec-npush* 0)

(defconstant +no-reg+ 255)
(defconstant +rec-max-insns+ 64)
(defconstant +rec-insn-tcolds+ 5
  "the most stubs that an instruction leaves in the cold end: its seeds' tests, one a slot of three at most, its trap
   conditions', a store's code watch")
(defconstant +rec-tcold-max+ (* +rec-insn-tcolds+ +rec-max-insns+)
  "the cold end's table: a block of floats that all leave must find a place for each, or the interpreter stands in line")
(defconstant +rec-tcold-bytes+ 512 "the room kept for one of them that calls the interpreter")

(declaim (type u8 *rec-chain* *rec-cell-per-inst* *rec-link-ways* *rec-space-cold-on* *rec-tcold-on*)
         (type u32 *rec-cell-now* *rec-scold-n* *rec-tcold-n* *rec-fp-chain-word* *rec-fp-cur-word*
               *rec-fp-dyn-off* *rec-fp-dyn-bit* *rec-fp-dyn-word*)
         (type (simple-array u32 (#.+rec-tcold-max+)) *rec-tcold-jmp* *rec-tcold-ret* *rec-tcold-idx* *rec-tcold-nbefore*
               *rec-tcold-vdirty* *rec-tcold-post-vdirty* *rec-tcold-pre-fp* *rec-tcold-post-fp*)
         (type (simple-array u64 (#.+rec-tcold-max+)) *rec-tcold-pc* *rec-tcold-insn* *rec-tcold-step* *rec-tcold-dirty*
               *rec-tcold-post-dirty*)
         (type (simple-array u8 (#.+rec-tcold-max+)) *rec-tcold-kind*))
(defconstant +rec-fp-reset+ #xFFFFFFFF "host reset FP control mode (no non-reset chain mode active)")
(defconstant +rec-fp-dyn-ftz+ #xFFFFFFFE "dynamic host FP mode: reset when guest FZ=0, FTZ+DAZ when guest FZ=1")
(define-tls *rec-fp-chain-word* *rec-fp-cur-word* *rec-fp-dyn-off* *rec-fp-dyn-bit* *rec-fp-dyn-word*
            *rec-join-slow-restore* *rec-tcold-n* *rec-tcold-on*
            *rec-tcold-jmp* *rec-tcold-ret* *rec-tcold-idx* *rec-tcold-nbefore*
            *rec-tcold-vdirty* *rec-tcold-post-vdirty* *rec-tcold-pre-fp* *rec-tcold-post-fp*
            *rec-tcold-pc* *rec-tcold-insn* *rec-tcold-step* *rec-tcold-dirty* *rec-tcold-post-dirty*
            *rec-tcold-kind*)
(defparameter *rec-fp-chain-word* +rec-fp-reset+ "host FP control word active at chain entry/exit (+REC-FP-RESET+: reset mode)")
(defparameter *rec-fp-cur-word* +rec-fp-reset+ "host FP control word active at current emission point")
(defparameter *rec-fp-dyn-off* 0 "context byte offset of guest FP control dword for +REC-FP-DYN-FTZ+")
(defparameter *rec-fp-dyn-bit* 0 "single-bit mask of guest FZ flag inside context dword for +REC-FP-DYN-FTZ+")
(defparameter *rec-fp-dyn-word* 0 "host FTZ+DAZ control word loaded when guest FZ bit is 1")
(declaim (type u8 *rec-join-slow-restore*))
(defparameter *rec-join-slow-restore* 0 "1: REC-TRAP-JOIN's slow branch entered with +REC-FP-DYN-FTZ+ live")
(defparameter *rec-chain* 0 "1: the guest's blocks link their normal exits (hosts.lisp)")
(defparameter *rec-link-ways* 1 "link cells per exit: 2 for two-way inline link cache, 1 for single-way")
(defparameter *rec-cell-now* 0 "the link cell of the block being written (a local table's: its first)")
(defparameter *rec-space-cold-on* 0 "1: defer space-store write-hook checks to a cold tail after block end")
(defparameter *rec-scold-n* 0 "pending cold space-store stubs for the current block (space.lisp)")
(defparameter *rec-tcold-on* 1
  "1: defer trap fallback stubs to the block's cold end (after exit, before pool); 0 in the thread that writes one")
(defparameter *rec-tcold-n* 0 "pending cold trap stubs for the current block")
(declaim (type u8 *rec-cold-exact*))
(defparameter *rec-cold-exact* 1
  "0: a float that leaves its first plan is the interpreter's though the cold end could emit the plan of every case, so
   that each way there is a step counted (DEFINE-REC-INTERP-COUNTS)")
(defparameter *rec-tcold-jmp* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-ret* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-idx* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-nbefore* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-vdirty* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-post-vdirty* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-tcold-pre-fp* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element +rec-fp-reset+))
(defparameter *rec-tcold-post-fp* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 32) :initial-element +rec-fp-reset+))
(defparameter *rec-tcold-pc* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-tcold-insn* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-tcold-step* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 64) :initial-element 0)
  "the entry of the guest's own interpreter for that instruction")
(defparameter *rec-tcold-dirty* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-tcold-post-dirty* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-tcold-kind* (make-array +rec-tcold-max+ :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (notinline rec-space-flush-cold))
(defun rec-space-flush-cold () (setq *rec-scold-n* 0) nil)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-results* nil "DEFINE-REC-RESULTS' rows: (NAME TYPE FIRST)"))

(defmacro define-rec-results (&rest rows)
  "what a block's translation leaves beside its code, for the commit and for a copy kept on disk: rows of NAME, TYPE,
   FIRST (the value before a translation) and what it is, or (:when SWITCH ROW ...), rows of a build that has SWITCH.
   Each host thread has its own. REC-RESULTS-RESET sets them all to FIRST"
  (setq rows (loop for r in rows append (cond ((not (eq (first r) :when)) (list r))
                                              ((member (second r) (core::build-features)) (cddr r)))))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *rec-results* ',(loop for (name type first) in rows collect (list name type first))))
     (declaim ,@(loop for (name type) in rows collect `(type ,type ,name)))
     (define-tls ,@(mapcar #'first rows))
     ,@(loop for (name nil first what) in rows collect `(defparameter ,name ,first ,what))))

(defmacro rec-results-reset ()
  "every result as it is before a block's translation"
  `(setq ,@(loop for (name nil first) in *rec-results* append (list name first))))

(define-rec-results
  (*rec-blk-n* u32 0
   "guest instructions in the block compiled into *rec-code*")
  (*rec-blk-entry* u32 0
   "entry offset in *rec-code* of the compiled block")
  (*rec-blk-mask* u64 0
   "native instruction bitmask of the compiled block")
  (*rec-blk-hook* u8 0
   "1 when the compiled block starts with a hook")
  (*rec-comp-native* u32 0
   "native instructions emitted in the compiled block")
  (*rec-comp-fallback* u32 0
   "fallback instructions emitted in the compiled block")
  (*rec-cell-imm* u32 0
   "where the immediate/words of the cell's address in the block's link end (rec-emit-link)")
  (*rec-exit-probes* u8 0
   "1: the block being written has an exit with the table probe (emit-rec-two-way-link)")
  (*rec-blk-need-cell* u8 0
   "1 when the compiled block's link exit needs a real cell allocated and repatched")
  (*rec-blk-known* u8 0
   "1 when the compiled block's normal exit uses a single known-PC link cell")
  (*rec-blk-exit-n* u8 0
   "static exit target count of the compiled block (0 dynamic, 1 direct, 2 conditional)")
  (*rec-blk-exit-t0* u64 0
   "first statically known exit target PC of the compiled block")
  (*rec-blk-exit-t1* u64 0
   "second statically known exit target PC of the compiled block")
  (*rec-blk-image* u8 0
   "a direct exit depends on image data outside the text-only cache key")
  (*rec-blk-devirt* u8 0
   "1 when the compiled block emitted a guarded devirt exit needing a cell repatch")
  (*rec-dv-cell-imm* u32 0
   "where the immediate/words of the guarded direct exit's cell address ends (guest.lisp)")
  (*rec-blk-idiom* u8 0
   "1 when the compiled block emitted a guarded loop-idiom vector fast path")
  (*rec-blk-self-loop* u8 0
   "1 when the compiled block emitted an intra-block self-loop fast back-edge")
  (*rec-blk-trace* u8 0
   "1 when Pass 1 extended the block across a same-page direct jump or leaf call")
  (*rec-blk-tr-span* u32 0
   "packed same-page byte span (lo12 | (hi12 << 12)) of a traced block, 0 if contiguous")
  (*rec-blk-cfg-dep-n* u8 0
   "number of distinct 4 KiB guest code pages the compiled block's CFG exit flag-liveness depended on")
  (*rec-blk-direct-jmp* u32 +code-full+
   "offset of direct E9 jmp rel32 in *rec-code* for a known-PC exit, or +code-full+ for none")
  (*rec-blk-direct-miss* u32 0
   "offset of inline miss handler in *rec-code* for a direct-jmp known-PC exit")
  (*rec-blk-direct-cmp* u32 +code-full+
   "offset of imm8 byte in cmp dword [rcx+4], imm8 for a direct-jmp known-PC exit")
  (*rec-blk-dual-direct* u8 0
   "1 when the compiled block's 2-target conditional exit uses two direct-jmp known-PC cells (cell and cell+1)")
  (*rec-cell-imm2* u32 0
   "offset in *rec-code* of Arm 1's link-cell immediate for a dual-direct conditional exit")
  (*rec-blk-direct-jmp2* u32 +code-full+
   "offset of Arm 1's direct E9 jmp rel32 in *rec-code* for a dual-direct exit, or +code-full+ for none")
  (*rec-blk-direct-miss2* u32 0
   "offset of Arm 1's inline miss handler in *rec-code* for a dual-direct exit")
  (*rec-blk-direct-cmp2* u32 +code-full+
   "offset of Arm 1's imm8 byte in cmp dword [rcx+4], imm8 for a dual-direct exit")
  (*rec-blk-region* u8 0
   "1 when the compiled block emitted a forward-skip diamond region with secondary exit")
  (*rec-reg-cell-imm* u32 0
   "offset in *rec-code* of the diamond region's secondary link-cell immediate")
  (*rec-reg-exit-n* u8 0
   "static exit target count of the diamond region's secondary exit")
  (*rec-reg-exit-t0* u64 0
   "first static exit target of the diamond region's secondary exit")
  (*rec-reg-exit-t1* u64 0
   "second static exit target of the diamond region's secondary exit")
  (*rec-blk-host-addr* u32 0
   "count of raw ASLR-dependent host addresses baked into the current block")
  (*rec-blk-place-n* u32 0
   "addresses in the block's code that are entries of *REC-ENTRY-TAB* (*REC-BLK-PLACE-AT*): a copy gets this run's")
  (*rec-blk-guard* u8 0
   "1: the guest's own test stands before the block's link (REC-EMIT-LINK-GUARD): none such in the static caches")
  (*rec-cur-cyc* u32 0
   "the cycles of the block's leading native instructions, where its guest counts them (DEFINE-REC-BLOCK-GUEST :cycles)")
  (*rec-cur-extra* u32 0
   "their other counter (:extra)")
  (:when :a32-cycles                    ; the block's least internal cycles (a32.lisp, REC-IDLE-NOTE), which its commit keeps
    (*rec-idle-0* u64 0
     "bit I the low bit of native instruction I's least")
    (*rec-idle-1* u64 0
     "the high bit")
    (*rec-idle-m* u64 0
     "1: a multiply, up to 3 more")))

(declaim (type (signed-byte 32) *rec-chain-guard* *rec-link-ctx-off*))
(defparameter *rec-chain-guard* -1
  "the offset in the guest's state of a byte that must be 0 for a normal exit to follow its link (the SPU's
   interrupt enable: an interrupt is taken between two blocks, in the run loop), or -1 for none")
(defparameter *rec-link-ctx-off* -1
  "the offset in the guest's state of a u64 link-context tag XORed with PC at linked exits, or -1 for none")
(declaim (type u32 *rec-guard-jump* *rec-guard-own*))
(defparameter *rec-guard-jump* 0 "where the guard's jump of the exit being written ends (rec-emit-link)")
(defparameter *rec-guard-own* 0 "where the jump of the guest's own test of that exit ends, 0 none (rec-emit-link-guard)")
(declaim (type u8 *rec-link-known*))
(defparameter *rec-link-known* 0
  "1: the exit being written goes to a known pc in a cell of its own, which names no other block: rec-emit-link
   tests no key and takes one way")
(declaim (type u8 *rec-link-probe*))
(defparameter *rec-link-probe* 0
  "1: the guest's linked exits whose next pc a native branch wrote probe block.lisp's table when their cells name
   other blocks (DEFINE-REC-GUEST :probe; the table probe, hosts.lisp), on a host whose link writes one")
(declaim (type u8 *rec-probe-room*)
         (type u32 *rec-probe-stub-keyed-off*)
         (type u64 *rec-probe-stub* *rec-probe-stub-global* *rec-lcode-probe-stub* *rec-lcode-probe-stub-global*))
(defparameter *rec-probe-room* 0
  "1: the block being written may end in an exit with the table probe (its first pass ended at a branch, in a guest
   that probes): REC-ROOM-P keeps room for the probe's call")
(defparameter *rec-probe-stub* 0 "thread-local cache of the table probe's stub address, 0 before this thread fetched it")
(defparameter *rec-probe-stub-global* 0 "shared table probe stub address, initialized once under rec-lock")
(defparameter *rec-probe-stub-keyed-off* 0 "byte offset into *rec-probe-stub* past the initial PC load, for pre-keyed calls")
(defparameter *rec-lcode-probe-stub* 0 "thread-local cache of the local-code probe's stub address, 0 before fetched")
(defparameter *rec-lcode-probe-stub-global* 0 "shared local-code probe stub address, initialized once under rec-lock")

;;; ---- deterministic runtime entry table (read via [arg0 + *rec-entries-off*] -> table[idx]) ------------
(defconstant +rec-entry-hash-cap+ 8192 "open-addressed hash capacity for addr -> slot lookup (power of 2)")
(defconstant +rec-no-entry+ #xFFFFFFFF "sentinel returned by REC-ENTRY-INDEX when an address is not registered")

;; Reserved stub/helper slots 0..7 (fixed across all guests and runs):
(defconstant +rec-ent-probe+       0 "table probe stub (*rec-probe-stub*)")
(defconstant +rec-ent-probe-keyed+ 1 "keyed table probe stub (*rec-probe-stub* + *rec-probe-stub-keyed-off*)")
(defconstant +rec-ent-lcode-probe+ 2 "local-code fast-table probe stub (*rec-lcode-probe-stub*)")
(defconstant +rec-ent-ppc-prolog+  3 "PPC64 single-thread chained prologue stub")
(defconstant +rec-ent-ppc-fb-pos+  4 "PPC64 single-thread fallback+pos stub")
(defconstant +rec-ent-ppc-fb+      5 "PPC64 single-thread fallback stub")
(defconstant +rec-ent-ppc-epi+     6 "PPC64 single-thread chained epilogue stub")
(defconstant +rec-ent-space-wrote+ 7 "wide-space write hook (entry-address rec-space-wrote)")
(defconstant +rec-ent-first-guest+ 8 "first slot for compile-time deterministic per-guest entries")

(declaim (type (simple-array u64 (4096)) *rec-entry-tab*)
         (type (simple-array u64 (8192)) *rec-entry-hkey*)
         (type (simple-array u32 (8192)) *rec-entry-hval*)
         (type (simple-array u32 (1)) *rec-entry-lock*))
(defparameter *rec-entry-tab* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
  "deterministic table of C runtime entry and JIT stub host addresses, read via [arg0 + *rec-entries-off*]")
(defparameter *rec-entry-hkey* (make-array 8192 :element-type '(unsigned-byte 64) :initial-element 0)
  "open-addressed hash keys (host entry address, 0 = empty) published with release store after *rec-entry-hval*")
(defparameter *rec-entry-hval* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
  "open-addressed hash values (index in *rec-entry-tab*), always written before *rec-entry-hkey*")
(defparameter *rec-entry-lock* (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0)
  "leaf spinlock serializing one-time writes to *rec-entry-tab*/*rec-entry-hkey*/*rec-entry-hval* (never nests rec-lock)")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-ct-entry-slots* (make-hash-table :test 'eq)
    "compile-time map from entry symbol -> deterministic slot index in *REC-ENTRY-TAB*")
  (defvar *rec-ct-entry-next* +rec-ent-first-guest+
    "next compile-time deterministic slot index in *REC-ENTRY-TAB*")
  (defvar *rec-ct-entry-inits* nil
    "compile-time list of zero-arg thread-safe init functions for all registered entry groups")

  (defvar *rec-ct-place-slots* nil
    "((NAME . slot) ...) of the places of a run's memory: from the table's end down, so that one more moves no entry")

  (defun rec-ct-entry-slot (sym)
    "assign or return the compile-time deterministic slot index in *REC-ENTRY-TAB* for SYM"
    (cond ((and (symbolp sym) (string= (symbol-name sym) "REC-SPACE-WROTE"))
           +rec-ent-space-wrote+)
          ((gethash sym *rec-ct-entry-slots*))
          (t
           (let ((idx *rec-ct-entry-next*))
             (when (>= idx (- +rec-entry-tab-cap+ (length *rec-ct-place-slots*)))
               (error "rec-ct-entry-slot: exceeded +rec-entry-tab-cap+ (~D) at ~S" +rec-entry-tab-cap+ sym))
             (incf *rec-ct-entry-next*)
             (setf (gethash sym *rec-ct-entry-slots*) idx)
             idx))))

  (defun rec-ct-place-slot (name)
    "assign or return the slot of the place NAME"
    (or (cdr (assoc name *rec-ct-place-slots*))
        (let ((idx (- +rec-entry-tab-cap+ 1 (length *rec-ct-place-slots*))))
          (when (< idx *rec-ct-entry-next*) (error "rec-ct-place-slot: no slot left in *REC-ENTRY-TAB* for ~S" name))
          (push (cons name idx) *rec-ct-place-slots*)
          idx)))

  (defun rec-ct-entry-puts (syms)
    "emit (rec-entry-put-locked CONST-IDX (entry-address SYM)) forms for SYMS; (NAME FORM) among them is a place of this
     run's memory that the blocks use, FORM its address"
    (let ((seen (make-hash-table :test 'eq)))
      (loop for s in syms
            for name = (if (consp s) (first s) s)
            when (and s (not (gethash name seen)))
            do (setf (gethash name seen) t)
            and collect (if (consp s)
                            `(rec-entry-put-locked ,(rec-ct-place-slot name) ,(second s))
                            `(rec-entry-put-locked ,(rec-ct-entry-slot name) (entry-address ,s)))))))

(defun rec-entry-hash (addr)
  (declare (type u64 addr))
  (let ((h (wrap 64 (* (logxor addr (ash addr -33)) #xFF51AFD7ED558CCD))))
    (declare (type u64 h))
    (ldb (byte 13 32) h)))

(defun rec-entry-index (addr)
  "lock-free O(1) lookup of host entry address ADDR in *rec-entry-tab* -> slot index (0..4095) or +rec-no-entry+"
  (declare (type u64 addr))
  (when (= addr 0) (return-from rec-entry-index +rec-no-entry+))
  (let ((b (rec-entry-hash addr)) (step 0))
    (declare (type u32 b step))
    (loop while (< step +rec-entry-hash-cap+) do
      (let ((k (host-rec-entry-hkey-load *rec-entry-hkey* b)))
        (declare (type u64 k))
        (when (= k 0) (return-from rec-entry-index +rec-no-entry+))
        (when (= k addr) (return-from rec-entry-index (aref *rec-entry-hval* b)))
        (setq b (logand (+ b 1) (- +rec-entry-hash-cap+ 1))
              step (+ step 1))))
    +rec-no-entry+))

(defun rec-entry-put-locked (idx addr)
  "store ADDR at fixed slot IDX in *rec-entry-tab* and publish hval before hkey (caller holds *rec-entry-lock*)"
  (declare (type u32 idx) (type u64 addr))
  (when (or (>= idx +rec-entry-tab-cap+) (= addr 0))
    (return-from rec-entry-put-locked +rec-no-entry+))
  (let ((cur (aref *rec-entry-tab* idx)))
    (declare (type u64 cur))
    (when (and (/= cur 0) (/= cur addr))
      (return-from rec-entry-put-locked +rec-no-entry+))
    (when (= cur 0)
      (host-rec-entry-tab-store *rec-entry-tab* idx addr)))
  (let ((b (rec-entry-hash addr)) (step 0))
    (declare (type u32 b step))
    (loop while (< step +rec-entry-hash-cap+) do
      (let ((k (aref *rec-entry-hkey* b)))
        (declare (type u64 k))
        (when (or (= k 0) (= k addr))
          (when (= k 0)
            (setf (aref *rec-entry-hval* b) idx)
            (host-rec-entry-hkey-store *rec-entry-hkey* b addr))
          (return))
        (setq b (logand (+ b 1) (- +rec-entry-hash-cap+ 1))
              step (+ step 1)))))
  idx)

(defun rec-entry-put (idx addr)
  "thread-safe store of ADDR at fixed slot IDX in *rec-entry-tab* and index ADDR -> IDX (idempotent)"
  (declare (type u32 idx) (type u64 addr))
  (when (or (>= idx +rec-entry-tab-cap+) (= addr 0))
    (return-from rec-entry-put +rec-no-entry+))
  (host-rec-entry-lock *rec-entry-lock*)
  (let ((res (rec-entry-put-locked idx addr)))
    (declare (type u32 res))
    (host-rec-entry-unlock *rec-entry-lock*)
    res))

(defun rec-entry-tab-ptr ()
  "host address of *rec-entry-tab*"
  (host-rec-entry-tab-at *rec-entry-tab*))

(declaim (notinline rec-place-entries))
(defmacro define-rec-entry-group (name &body syms)
  "define thread-safe double-checked NAME to populate compile-time deterministic slots of *REC-ENTRY-TAB*
   (safe both inside and outside rec-lock: uses leaf *rec-entry-lock* with acquire/release flag).
   On its one-time slow path, calls the previously registered group first (before taking *rec-entry-lock*),
   guaranteeing strictly increasing slot-index population order across threads even under linker ICF.
   REC-PLACE-ENTRIES is then this group's: it fills every group there is, and blocks from the disk need them all."
  (let* ((pkg (symbol-package name))
         (flag (intern (format nil "*~A-DONE*" (symbol-name name)) pkg))
         (prev (car *rec-ct-entry-inits*))
         (puts (rec-ct-entry-puts syms)))
    (when puts (pushnew name *rec-ct-entry-inits*))
    `(progn
       ,@(if puts
             `((declaim (type (simple-array u32 (1)) ,flag))
               (defparameter ,flag (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0))
               (defun ,name ()
                 (when (= (host-rec-entry-flag-load ,flag) 0)
                   ,@(when (and prev (not (eq prev name))) `((,prev)))
                   (host-rec-entry-lock *rec-entry-lock*)
                   (when (= (host-rec-entry-flag-load ,flag) 0)
                     ,@puts
                     (host-rec-entry-flag-store ,flag 1))
                   (host-rec-entry-unlock *rec-entry-lock*))
                 nil)
               (defun rec-place-entries ()
                 "every group of the table so far is filled, the last one first asking for those before it"
                 (,name)
                 nil))
             `((defun ,name () nil))))))

;; the places of this run's memory that blocks use, in the table as the entries are: a block's code reads them there, or
;; holds the address and says where (REC-BYTES-ADDRESS), and then a copy of it from another run gets this run's
(define-rec-entry-group rec-run-entries
  (rec-zero-wait (host-rec-u32-at *rec-zero-wait*))
  (rec-links (host-code-link-at 0)))

(defconstant +rec-places+ 128 "addresses that one kept block may hold")
(declaim (type (simple-array u32 (#.+rec-places+)) *rec-blk-place-at* *rec-blk-place-slot*))
(define-tls *rec-blk-place-at* *rec-blk-place-slot*)
(defparameter *rec-blk-place-at* (make-array +rec-places+ :element-type 'u32 :initial-element 0)
  "where in *REC-CODE* each address of *REC-BLK-PLACE-N* starts")
(defparameter *rec-blk-place-slot* (make-array +rec-places+ :element-type 'u32 :initial-element 0)
  "its entry in *REC-ENTRY-TAB*")

(defun rec-code-address (at n)
  "the N bytes of *REC-CODE* from AT, little-endian"
  (declare (type u32 at) (type u8 n))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i n) (setq v (logior v (ash (the u64 (aref *rec-code* (+ at i))) (* 8 i)))))
    v))

(defun rec-note-address (n)
  "the N bytes before *REC-POS* hold an address of this run: one of the table's, and where it is, or one that no copy
   could be given (*REC-BLK-HOST-ADDR*)"
  (declare (type u8 n))
  (rec-place-entries)
  (let* ((at (- *rec-pos* n)) (idx (rec-entry-index (rec-code-address at n))))
    (declare (type u32 at idx))
    (if (or (= idx +rec-no-entry+) (>= *rec-blk-place-n* +rec-places+))
        (setq *rec-blk-host-addr* (+ *rec-blk-host-addr* 1))
        (setf (aref *rec-blk-place-at* *rec-blk-place-n*) at
              (aref *rec-blk-place-slot* *rec-blk-place-n*) idx
              *rec-blk-place-n* (+ *rec-blk-place-n* 1))))
  nil)

(defmacro rec-cell-address (&body body)
  "BODY writes the address of the block's link cell, which the commit writes again: none of those counted"
  `(let ((ha *rec-blk-host-addr*) (pn *rec-blk-place-n*))
     (declare (type u32 ha pn))
     ,@body
     (setq *rec-blk-host-addr* ha *rec-blk-place-n* pn)))

(defmacro rec-entries-init-all ()
  "ensure every runtime entry group registered so far is populated in deterministic slot order
   (called when restoring blocks from the on-disk AOT cache before any live translation)"
  (let ((last (car *rec-ct-entry-inits*)))
    (if last `(,last) 'nil)))

(defmacro rec-entries-bind (state cpu)
  "store *rec-entry-tab*'s host pointer at byte offset (+ (rec-scratch-off-form STATE) 8) of CPU
   (entries are populated during translation or disk-cache load; no group-init calls on the hot path)"
  (let* ((spill-p (and (fboundp 'rec-spill-slots) (> (rec-spill-slots state) 0)))
         (accessor (and spill-p (intern (format nil "~A-REC-SPILL" (symbol-name state)) (symbol-package state))))
         (slot (and spill-p (rec-spill-slots state))))
    (if spill-p
        `(let ((p (rec-entry-tab-ptr)))
           (declare (type u64 p))
           (setf (aref (,accessor ,cpu) ,slot)
                 ,(if (rec-host-be-p)
                      '(the (unsigned-byte 128) p)
                      '(ash (the (unsigned-byte 128) p) 64)))
           nil)
        'nil)))

(defmacro with-rec-entries ((state cpu) &body body)
  "bind *rec-entry-tab*'s host pointer into CPU's scratch slot for BODY and restore the prior value on exit,
   so no host ASLR address lingers in guest state across run-loop exits or save-state serialization"
  (let* ((spill-p (and (fboundp 'rec-spill-slots) (> (rec-spill-slots state) 0)))
         (accessor (and spill-p (intern (format nil "~A-REC-SPILL" (symbol-name state)) (symbol-package state))))
         (slot (and spill-p (rec-spill-slots state)))
         (cvar (gensym "CPU"))
         (prev (gensym "PREV"))
         (ptr (gensym "PTR")))
    (if spill-p
        `(let* ((,cvar ,cpu)
                (,prev (aref (,accessor ,cvar) ,slot))
                (,ptr (rec-entry-tab-ptr)))
           (declare (type (unsigned-byte 128) ,prev) (type u64 ,ptr))
           (setf (aref (,accessor ,cvar) ,slot)
                 ,(if (rec-host-be-p)
                      `(the (unsigned-byte 128) ,ptr)
                      `(ash (the (unsigned-byte 128) ,ptr) 64)))
           (prog1 (progn ,@body)
             (setf (aref (,accessor ,cvar) ,slot) ,prev)))
        `(progn ,@body))))

;; Thread-local outputs of lock-free block compilation, consumed by commit under rec-lock
(declaim (type u32 *rec-loop-body* *rec-last-direct-jmp* *rec-sl-max-cost* *rec-blk-loop-vdirty*
                   *rec-blk-key-past*)
         (type u64 *rec-blk-key-hi* *rec-self-loops* *rec-regions* *rec-traces* *rec-dual-directs* *rec-blk-loop-dirty*)
         (type u8 *rec-blk-inline-flush* *rec-reg-secondary* *rec-sl-reg*)
         (type (simple-array u64 (64)) *rec-tr-pc* *rec-tr-word*)
         (type (simple-array u8 (64)) *rec-tr-kind* *rec-tr-first-snap*)
         (type (simple-array u32 (64)) *rec-tr-uses-snap*))
(defconstant +rec-cfg-max-pages+ 8
  "maximum distinct 4 KiB guest code pages one CFG flag-liveness query or compiled block may depend on")
(declaim (type u32 *rec-blk-cfg-epoch0*)
         (type u64 *rec-cfg-root-pc*)
         (type (simple-array u64 (#.+rec-cfg-max-pages+)) *rec-blk-cfg-dep-pg*))
(defparameter *rec-blk-cfg-epoch0* 0
  "snapshot of *rec-cfg-epoch* captured before the compiled block's CFG exit flag-liveness query")
(defparameter *rec-cfg-root-pc* 0
  "reference guest PC for the active CFG flag-liveness query (block start PC during translation, or query root PC)")
(defparameter *rec-blk-cfg-dep-pg* (make-array +rec-cfg-max-pages+ :element-type '(unsigned-byte 64) :initial-element 0)
  "distinct 4 KiB guest page numbers (pc >> 12) depended on by the compiled block's CFG exit flag-liveness")
(defparameter *rec-sl-reg* 0 "1 while emitting a diamond region exit eligible for intra-block self-loop")
(defparameter *rec-sl-max-cost* 0 "maximum per-iteration cost across arms of a diamond self-loop, 0 for single-path")
(defparameter *rec-traces* 0 "blocks compiled as linear traces across same-page jumps or leaf calls")
(defparameter *rec-tr-pc* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "per-instruction guest PC for linear trace superblocks")
(defparameter *rec-tr-word* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "per-instruction guest instruction word for linear trace superblocks")
(defparameter *rec-tr-kind* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
  "per-instruction trace kind: 0 normal, 1 elided B/RET, 2 inlined BL")
(defparameter *rec-tr-uses-snap* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
  "scratch snapshot of *rec-uses* during speculative leaf-callee probing")
(defparameter *rec-tr-first-snap* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
  "scratch snapshot of *rec-gpr-first* during speculative leaf-callee probing")
(defparameter *rec-loop-body* 0 "post-prologue offset in *rec-code* for intra-block self-loop back-edge")
(defparameter *rec-blk-loop-dirty* 0 "dirty read-first GPR alias mask carried across a self-loop back-edge")
(defparameter *rec-blk-loop-vdirty* 0 "dirty read-first vector alias mask carried across a self-loop back-edge")
(declaim (type u8 *rec-seed-ok-n*)
         (type (simple-array u32 (4)) *rec-seed-ok-off* *rec-seed-ok-mask* *rec-seed-ok-exp* *rec-seed-ok-stub*))
(defparameter *rec-seed-ok-n* 0 "number of verified seed guards cached in the current block")
(defparameter *rec-seed-ok-off* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-seed-ok-mask* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-seed-ok-exp* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-seed-ok-stub* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))

(defun rec-seed-clear ()
  "invalidate cached verified seed guards in the current block"
  (setq *rec-seed-ok-n* 0)
  (when (= *rec-fp-cur-word* +rec-fp-dyn-ftz+)
    (rec-fp-restore-chain))
  nil)

(defun rec-seed-forget (off mask sets-only)
  "the bits MASK of the dword [context + OFF] are written: a seed verified there is known no more, but where the write
   only sets bits (SETS-ONLY 1) and the seed wants them set"
  (declare (type u32 off mask) (type u8 sets-only))
  (let ((n 0))
    (declare (type u8 n))
    (dotimes (k *rec-seed-ok-n*)
      (unless (and (= (aref *rec-seed-ok-off* k) off) (/= (logand (aref *rec-seed-ok-mask* k) mask) 0)
                   (or (= sets-only 0)
                       (/= (logand (aref *rec-seed-ok-mask* k) mask (lognot (aref *rec-seed-ok-exp* k))) 0)))
        (setf (aref *rec-seed-ok-off* n) (aref *rec-seed-ok-off* k)
              (aref *rec-seed-ok-mask* n) (aref *rec-seed-ok-mask* k)
              (aref *rec-seed-ok-exp* n) (aref *rec-seed-ok-exp* k)
              (aref *rec-seed-ok-stub* n) (aref *rec-seed-ok-stub* k)
              n (1+ n))))
    (setq *rec-seed-ok-n* n))
  (when (= *rec-fp-cur-word* +rec-fp-dyn-ftz+)
    (rec-fp-restore-chain))
  nil)

(defun rec-entry-guard-ok-p (off mask exp)
  "true when ((u32 at [context + OFF]) & MASK) == EXP was verified at block entry by REC-ENTRY-GUARD.
   Entry-guarded bits are invariant across the block, so they hold across fallbacks and regions."
  (declare (type u32 off mask exp))
  (let ((gm 0) (ge 0))
    (declare (type u32 gm ge))
    (dotimes (k *rec-entry-guard-n*)
      (when (= (aref *rec-entry-guard-off* k) off)
        (setq gm (logior gm (aref *rec-entry-guard-mask* k))
              ge (logior ge (aref *rec-entry-guard-exp* k)))))
    (and (/= mask 0)
         (= (logand gm mask) mask)
         (= (logand ge mask) exp))))

(defun rec-seed-ok-p (off mask exp)
  "true when ((u32 at [context + OFF]) & MASK) == EXP was already verified earlier in this block;
   marks the verifying cold stub (kind 2) to leave the block on mismatch so execution never falls
   through into this elided check with the wrong seed"
  (declare (type u32 off mask exp))
  (when (rec-entry-guard-ok-p off mask exp)
    (return-from rec-seed-ok-p t))
  (let ((ok nil))
    (dotimes (k *rec-seed-ok-n*)
      (when (and (= (aref *rec-seed-ok-off* k) off)
                 (= (logand (aref *rec-seed-ok-mask* k) mask) mask)
                 (= (logand (aref *rec-seed-ok-exp* k) mask) exp))
        (let ((stub (aref *rec-seed-ok-stub* k)))
          (declare (type u32 stub))
          (when (and (< stub *rec-tcold-n*) (= (aref *rec-tcold-kind* stub) 0))
            (setf (aref *rec-tcold-kind* stub) 2)))
        (setq ok t)))
    ok))

(defun rec-note-seed-ok (off mask exp stub)
  "record that ((u32 at [context + OFF]) & MASK) == EXP was checked by cold stub STUB and holds until the next state-slot write or fallback"
  (declare (type u32 off mask exp stub))
  (when (< *rec-seed-ok-n* 4)
    (let ((k *rec-seed-ok-n*))
      (declare (type u8 k))
      (setf (aref *rec-seed-ok-off* k) off
            (aref *rec-seed-ok-mask* k) mask
            (aref *rec-seed-ok-exp* k) exp
            (aref *rec-seed-ok-stub* k) stub
            *rec-seed-ok-n* (1+ k))))
  nil)

(defun rec-temps-fit-p (n)
  "true when at least N unreserved, non-alias GPR scratch registers are available in this block"
  (declare (type u8 n))
  (let ((free 0) (blocked (logior *rec-reserved* *rec-alias-scratch*)))
    (declare (type u8 free) (type u32 blocked))
    (dotimes (i +rec-nscratch+)
      (unless (logbitp i blocked) (setq free (1+ free))))
    (<= n free)))
(defparameter *rec-blk-inline-flush* 0 "1 when the compiled block emitted any inline flush/reload slow path")
(defparameter *rec-self-loops* 0 "blocks emitted with an intra-block self-loop fast back-edge")
(defparameter *rec-blk-key-hi* 0 "upper 32-bit mode bits of the compiled block's table key (0 for bare-PC guests)")
(defparameter *rec-blk-key-past* 0 "1: the guest's addresses can lie past 32 bits, where its key has no room for a mode")
(defparameter *rec-reg-secondary* 0 "1 while emitting the taken secondary exit of a diamond region (suppresses direct-jmp)")
(defparameter *rec-regions* 0 "total forward-skip diamond regions committed")
(defparameter *rec-last-direct-jmp* +code-full+
  "region byte offset of the most recently committed direct E9 jmp rel32, or +code-full+ for none")
(defparameter *rec-dual-directs* 0
  "total blocks committed with dual-exit direct-jmp conditional chaining")

(declaim (notinline rec-link-chain-off rec-link-budget-imm8-p rec-cell-imm-bytes rec-aot-cache-recording-p))
(defun rec-aot-cache-recording-p ()
  "true while recording pure-native blocks into the XSAC v3 on-disk AOT cache (overridden by block.lisp)"
  nil)
(defun rec-cell-imm-bytes ()
  "byte width of the link-cell immediate sequence rewritten by rec-cell-repatch-at"
  (rec-word-bytes))
(defun rec-link-chain-off ()
  "byte offset from a target block's C entry to its post-prologue chain entry (0 when unused)"
  0)
(defun rec-link-budget-imm8-p ()
  "true when link budgets are bounded by +rec-max-insns+ (<= 127); nil for cycle-costed guests"
  t)
(defun rec-link-commit-direct (cell at)
  "register any direct-jmp known-PC exit(s) emitted for CELL (and CELL+1 when dual-direct) at AT"
  (declare (type u32 cell at))
  (when (/= cell +code-full+)
    (when (/= *rec-blk-direct-jmp* +code-full+)
      (let ((joff (+ at *rec-blk-direct-jmp*)))
        (declare (type u32 joff))
        (setq *rec-last-direct-jmp* joff)
        (host-code-link-jmp cell joff (+ at *rec-blk-direct-miss*)
                            (if (= *rec-blk-direct-cmp* +code-full+) +code-full+ (+ at *rec-blk-direct-cmp*))
                            (rec-link-chain-off) +rec-max-insns+)))
    (when (and (= *rec-blk-dual-direct* 1) (/= *rec-blk-direct-jmp2* +code-full+))
      (let ((joff2 (+ at *rec-blk-direct-jmp2*)))
        (declare (type u32 joff2))
        (setq *rec-last-direct-jmp* joff2)
        (host-code-link-jmp (1+ cell) joff2 (+ at *rec-blk-direct-miss2*)
                            (if (= *rec-blk-direct-cmp2* +code-full+) +code-full+ (+ at *rec-blk-direct-cmp2*))
                            (rec-link-chain-off) +rec-max-insns+))))
  (setq *rec-blk-direct-jmp* +code-full+ *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+
        *rec-blk-direct-jmp2* +code-full+ *rec-blk-direct-miss2* 0 *rec-blk-direct-cmp2* +code-full+)
  nil)

;; a kept block (kept.lisp) calls by the entry table what the host's first translation writes for all: until that is
;; there, none is taken
(declaim (notinline rec-host-ready-p))
(defun rec-host-ready-p ()
  "is what the host's blocks share written? (a host whose first block writes it redefines this: emitppc.lisp)"
  t)

(declaim (notinline rec-probe-stub-ensure rec-probe-stub-ensure-locked
                    rec-lcode-probe-stub-ensure rec-lcode-probe-stub-ensure-locked))
(defun rec-probe-stub-ensure-locked ()
  "the table probe's stub written once per run (caller already holds rec-lock)"
  nil)

(defun rec-probe-stub-ensure ()
  "the table probe's stub written, once per run, before a block that may call it (a host that writes one redefines
   it: emitx86.lisp, emita64.lisp); *rec-code* is free here"
  nil)

(defun rec-lcode-probe-stub-ensure-locked ()
  "the local-code fast-table probe's stub written once per run (caller already holds rec-lock)"
  nil)

(defun rec-lcode-probe-stub-ensure ()
  "the local-code fast-table probe's stub written once per run (lcode.lisp redefines it on :lcode-chain hosts)"
  nil)

(declaim (type u8 *rec-exit-varies* *rec-exit-ntargets*)
         (type u64 *rec-exit-target0* *rec-exit-target1*))
(defparameter *rec-exit-varies* 0
  "1: the normal end being written leaves a pc its block computed (a native branch wrote npc, or the guest's glue
   wrote the pc: rec-emit-end's DONE), not the address after its last instruction")
(defparameter *rec-exit-ntargets* 0
  "statically known exit targets of the block's last instruction: 0 dynamic/indirect, 1 single direct target,
   2 two-target conditional branch")
(defparameter *rec-exit-target0* 0 "first statically known exit target PC")
(defparameter *rec-exit-target1* 0 "second statically known exit target PC")

;;; ---- DEFINSN-driven inline Return Address Stack (RAS) & 1-entry indirect-branch PIC -------------
(defconstant +rec-exit-call+ 1 "exit bit: DEFINSN/DEFABI call (pushes return PC onto RAS)")
(defconstant +rec-exit-return+ 2 "exit bit: DEFINSN/DEFABI return (probes RAS before dispatcher)")
(defconstant +rec-exit-indirect+ 4 "exit bit: DEFINSN/DEFABI indirect branch (probes 1-entry PIC)")
(defconstant +rec-ras-chain-off+ 56 "byte offset of host-code-chain.ras pointer")
(defconstant +rec-ras-top-off+ 0 "byte offset of u32 ring top in *REC-RAS-BUF*")
(defconstant +rec-ras-epoch-off+ 4 "byte offset of u32 synced epoch in *REC-RAS-BUF*")
(defconstant +rec-ras-pushes-word+ 1 "u64 word index of inline RAS push counter")
(defconstant +rec-ras-hits-word+ 2 "u64 word index of inline RAS hit counter")
(defconstant +rec-ras-misses-word+ 3 "u64 word index of inline RAS miss counter")
(defconstant +rec-pic-hits-word+ 4 "u64 word index of inline PIC hit counter")
(defconstant +rec-pic-misses-word+ 5 "u64 word index of inline PIC miss counter")
(defconstant +rec-ras-ring-off+ (* 8 +rec-ras-ring-word+) "byte offset of RAS return-PC ring")
(defconstant +rec-ras-cache-off+ (* 8 +rec-ras-cache-word+) "byte offset of 32-entry RAS target cache")
(defconstant +rec-ras-pic-off+ (* 8 +rec-ras-pic-word+) "byte offset of 1-entry indirect-branch PIC slot")

(declaim (type u8 *rec-exit-kind* *rec-delay-exit-kind* *rec-ras-enabled*)
         (type u32 *rec-ras-epoch*)
         (type u64 *rec-exit-ret-pc* *rec-delay-exit-ret-pc*)
         (type (simple-array u64 (#.+rec-ras-buf-words+)) *rec-ras-buf*))
(defparameter *rec-exit-kind* 0 "DEFINSN/DEFABI exit classification bitmask for the current instruction")
(defparameter *rec-exit-ret-pc* 0 "DEFINSN-derived return guest PC for a :call exit")
(defparameter *rec-delay-exit-kind* 0 "pending delay-slot exit classification (NNPC write)")
(defparameter *rec-delay-exit-ret-pc* 0 "pending delay-slot return guest PC (NNPC :call write)")
(defparameter *rec-ras-enabled* 1 "1: enable inline RAS/PIC chaining on call/return/indirect exits")
(defparameter *rec-ras-epoch* 1 "global code-cache epoch; incremented on every flush/reset/drop")
(defparameter *rec-ras-buf* (make-array +rec-ras-buf-words+ :element-type '(unsigned-byte 64) :initial-element 0)
  "per-thread TLS inline RAS ring, 32-entry target cache, 1-entry PIC, and counters (pointed to by chain->ras)")

(defun rec-ras-pushes () (aref *rec-ras-buf* +rec-ras-pushes-word+))
(defun rec-ras-hits () (aref *rec-ras-buf* +rec-ras-hits-word+))
(defun rec-ras-misses () (aref *rec-ras-buf* +rec-ras-misses-word+))
(defun rec-pic-hits () (aref *rec-ras-buf* +rec-pic-hits-word+))
(defun rec-pic-misses () (aref *rec-ras-buf* +rec-pic-misses-word+))

(defun rec-note-exit-call (ret-pc)
  "record a DEFINSN/DEFABI :call exit returning to guest PC RET-PC"
  (declare (type u64 ret-pc))
  (setq *rec-exit-kind* (logior *rec-exit-kind* +rec-exit-call+)
        *rec-exit-ret-pc* (logand (if (= *rec-pc-bytes* 8) ret-pc (wrap 32 ret-pc)) *rec-pc-mask*))
  nil)

(defun rec-note-exit-kind (kind)
  "record DEFINSN/DEFABI exit classification bit(s) KIND (+REC-EXIT-RETURN+ / +REC-EXIT-INDIRECT+)"
  (declare (type u8 kind))
  (setq *rec-exit-kind* (logior *rec-exit-kind* kind))
  nil)

(defun rec-note-delay-exit-call (ret-pc)
  "record a delay-slot (NNPC) DEFINSN/DEFABI :call exit returning to RET-PC"
  (declare (type u64 ret-pc))
  (let ((masked (logand (if (= *rec-pc-bytes* 8) ret-pc (wrap 32 ret-pc)) *rec-pc-mask*)))
    (declare (type u64 masked))
    (setq *rec-exit-kind* (logior *rec-exit-kind* +rec-exit-call+)
          *rec-exit-ret-pc* masked
          *rec-delay-exit-kind* (logior *rec-delay-exit-kind* +rec-exit-call+)
          *rec-delay-exit-ret-pc* masked))
  nil)

(defun rec-note-delay-exit-kind (kind)
  "record a delay-slot (NNPC) DEFINSN/DEFABI exit classification bit(s) KIND"
  (declare (type u8 kind))
  (setq *rec-exit-kind* (logior *rec-exit-kind* kind)
        *rec-delay-exit-kind* (logior *rec-delay-exit-kind* kind))
  nil)

(defun rec-ras-eligible-p ()
  "true when the current block exit may emit inline RAS/PIC chaining (bare-PC, non-AOT, non-mode-keyed)"
  (and (= *rec-ras-enabled* 1) (= *rec-aot* 0) (= *rec-cell-per-inst* 0)
       (= *rec-blk-key-hi* 0) (= *rec-link-ctx-off* -1)
       (rec-link-pc-only-p) (rec-self-loop-guest-ok-p)))

(defun rec-ras-clear-local ()
  "zero this thread's TLS RAS ring, target cache, and 1-entry indirect PIC"
  (host-rec-ras-u32-set *rec-ras-buf* +rec-ras-top-off+ 0)
  (let ((i +rec-ras-ring-word+))
    (declare (type u32 i))
    (loop while (< i +rec-ras-buf-words+) do
      (setf (aref *rec-ras-buf* i) 0)
      (setq i (+ i 1))))
  nil)

(defun rec-ras-sync-epoch ()
  "ensure this thread's TLS RAS/PIC tables match the current global code-cache epoch"
  (let ((ep *rec-ras-epoch*))
    (declare (type u32 ep))
    (unless (= (host-rec-ras-u32-get *rec-ras-buf* +rec-ras-epoch-off+) ep)
      (rec-ras-clear-local)
      (host-rec-ras-u32-set *rec-ras-buf* +rec-ras-epoch-off+ ep)))
  nil)

(defun rec-ras-invalidate ()
  "invalidate all RAS/PIC entries on code-cache flush, reset, or block drop so stale host pointers are never jumped to"
  (let ((next (wrap 32 (+ *rec-ras-epoch* 1))))
    (declare (type u32 next))
    (when (= next 0) (setq next 1))
    (setq *rec-ras-epoch* next))
  (rec-ras-clear-local)
  (host-rec-ras-u32-set *rec-ras-buf* +rec-ras-epoch-off+ *rec-ras-epoch*)
  nil)

(defun rec-ras-all-zero-p ()
  "true when every RAS cache entry and PIC entry pointer in this thread's TLS buffer is 0"
  (let ((ok t))
    (dotimes (i +rec-ras-cache-size+)
      (when (/= (aref *rec-ras-buf* (+ +rec-ras-cache-word+ (* i +rec-ras-slot-words+))) 0)
        (setq ok nil)))
    (when (/= (aref *rec-ras-buf* +rec-ras-pic-word+) 0)
      (setq ok nil))
    ok))

(declaim (type u8 *rec-fused-mode* *rec-fused-cond-reg*)
         (type u32 *rec-fused-jcc* *rec-fused-inv*)
         (type u64 *rec-fused-taken* *rec-fused-fall* *rec-fused-branches* *rec-fused-flag-elided*))
(defparameter *rec-fused-mode* 0
  "fused flag-producer + conditional-branch exit state: 0 none, 1 host flags live (jcc/inv),
   2 always taken, 3 never taken, 4 condition captured in *rec-fused-cond-reg*")
(defparameter *rec-fused-jcc* 0 "host conditional jump form index for taken branch")
(defparameter *rec-fused-inv* 0 "host conditional jump form index for not-taken branch")
(defparameter *rec-fused-cond-reg* +no-reg+ "host scratch register holding captured 0/1 branch condition (mode 4)")
(defparameter *rec-fused-taken* 0 "statically known taken target PC of fused conditional branch")
(defparameter *rec-fused-fall* 0 "statically known fallthrough target PC of fused conditional branch")
(defparameter *rec-fused-branches* 0 "count of adjacent flag-producer + conditional-branch pairs fused")
(defparameter *rec-fused-flag-elided* 0 "count of fused pairs where guest flag slot materialization was elided")

(declaim (notinline rec-emit-host-jcc rec-emit-host-setcc rec-emit-host-cond-branch
                    rec-emit-fused-pack4 rec-emit-fused-self-loop-backedge))
(defun rec-emit-host-jcc (form-idx)
  "host hook: emit conditional jump FORM-IDX reading host flags -> patch position, or 0"
  (declare (type u32 form-idx) (ignore form-idx))
  0)
(defun rec-emit-host-setcc (form-idx r)
  "host hook: set host register R to 0/1 via FORM-IDX without clobbering host flags"
  (declare (type u32 form-idx) (type u8 r) (ignore form-idx r))
  nil)
(defun rec-emit-host-cond-branch (r invert)
  "host hook: branch forward when R /= 0 (INVERT 0) or R == 0 (INVERT 1) -> patch position, or 0"
  (declare (type u8 r invert) (ignore r invert))
  0)
(defun rec-emit-fused-pack4 (off width f0 f1 f2 f3 cmask)
  "host hook: pack up to 4 host-flag bits (SETcc form indices F0..F3, 0 omitted) plus constant mask CMASK
   into [context + OFF] (WIDTH bits) without modifying host flags"
  (declare (type u32 off f0 f1 f2 f3) (type u8 width cmask) (ignore off width f0 f1 f2 f3 cmask))
  nil)
(defun rec-emit-fused-self-loop-backedge (n cost invert)
  "host hook: emit self-loop back-edge using fused branch (INVERT 1 jumps out when not taken)
   -> packed u64 (not-self | (short << 32)), or 0 when unavailable"
  (declare (type u32 n cost) (type u8 invert) (ignore n cost invert))
  0)

(defun rec-emit-fused-jcc (invert)
  "emit forward conditional jump for active fused branch (INVERT 0: taken, 1: not-taken) -> patch pos"
  (declare (type u8 invert))
  (if (= *rec-fused-mode* 1)
      (rec-emit-host-jcc (if (= invert 0) *rec-fused-jcc* *rec-fused-inv*))
      (let* ((r *rec-fused-cond-reg*)
             (p (rec-emit-host-cond-branch r invert)))
        (declare (type u8 r) (type u32 p))
        (rec-temp-free r 255)
        (setq *rec-fused-cond-reg* +no-reg+)
        p)))

(defun rec-note-exit-1 (t0)
  "record a single statically known next PC T0 for the current instruction's exit"
  (declare (type u64 t0))
  (setq *rec-exit-ntargets* 1
        *rec-exit-target0* (logand (if (= *rec-pc-bytes* 8) t0 (wrap 32 t0)) *rec-pc-mask*)
        *rec-exit-target1* 0)
  nil)

(defun rec-note-exit-2 (t0 t1)
  "record two statically known next PCs (T0, T1) for a conditional branch exit"
  (declare (type u64 t0 t1))
  (let ((a (logand (if (= *rec-pc-bytes* 8) t0 (wrap 32 t0)) *rec-pc-mask*))
        (b (logand (if (= *rec-pc-bytes* 8) t1 (wrap 32 t1)) *rec-pc-mask*)))
    (declare (type u64 a b))
    (if (= a b)
        (setq *rec-exit-ntargets* 1 *rec-exit-target0* a *rec-exit-target1* 0)
        (setq *rec-exit-ntargets* 2 *rec-exit-target0* a *rec-exit-target1* b)))
  nil)

(declaim (notinline rec-link-pc-only-p))
(defun rec-link-pc-only-p ()
  "true when the active guest's block table key is its guest PC alone (so a single-target exit may elide the
   link cell's key comparison via *rec-link-known*); a mode-keyed guest (a32.lisp) redefines this to nil"
  t)
(declaim (notinline rec-link-ctx-p))
(defun rec-link-ctx-p ()
  "true when the active guest's linked exits compare its pc XORed with a context of its state, 64 bits
   (define-rec-guest's :link-ctx, *rec-link-ctx-off*): a cell then holds that whole value (rec-link-fill). The PS3's
   lle redefines this (ppc.lisp)"
  nil)
(defparameter *rec-cell-per-inst* 0
  "1: a local table's block, whose cells are one per instance (the chain record's at 40) and hold the
   instance's epoch, which must be the record's (at 48) for the exit to follow")
(declaim (type u8 *rec-step-pos*))
(defparameter *rec-step-pos* 0
  "1: an interpreted instruction's entry takes a third argument, the instructions the run ran before it (the
   blocks a linked run went through, then the block's own before it): a guest whose machine counts its time
   from where the run started (a guest through block.lisp's hooks: rec-step-pos-p)")
(declaim (type u32 *rec-native-before*))
(defparameter *rec-native-before* 0
  "of the block's instructions written so far, the native ones (a linked block counts them in the chain record)")
(declaim (type u8 *rec-prefix-exit*) (type u32 *rec-prefix-n*))
(defparameter *rec-prefix-exit* 0
  "1: the block being written may leave before any of its instructions past the first, once it ran the
   instructions its run gives it (block.lisp, the prefix exit): its frame keeps that count")
(defparameter *rec-prefix-n* 0 "the block's prefix exits written so far, whose stubs follow its end (block.lisp)")

(defmacro rec-bulk-mem-p ()
  "whether the build's host layer emits inline bulk memory plans (REC-EMIT-BULK-MEM)"
  (if (host-layer (rec-host-key) :bulk-mem) '(= *rec-mem-flat* 0) nil))

(defmacro rec-membase-active-p ()
  "true when the active host uses a dedicated membase register (not identity-mapped / flat)"
  (cond ((not (host-layer (rec-host-key) :membase)) nil)
        ((host-layer (rec-host-key) :flat-mem) '(= *rec-mem-flat* 0))
        (t t)))

(defmacro rec-begin-identity (wide)
  "when the build is identity-admissible and not in AOT mode, sync *rec-mem-flat* from runtime host identity state"
  (let ((fn (find-symbol "BUILD-IDENTITY-ADMISSIBLE-P" :core)))
    (if (and (host-layer (rec-host-key) :flat-mem)
             fn (fboundp fn) (funcall fn))
        `(when (= *rec-aot* 0)
           (setq *rec-mem-flat* ,(cond ((eql wide 1) '(host-wmem-is-identity))
                                       ((eql wide 0) '(host-mem-is-identity))
                                       (t '(if (= (host-wmem-is-identity) 1) 1 (host-mem-is-identity))))))
        nil)))

;; (define-rec-order :keeps PAIRS :barriers ((PAIRS cost form...) ...)): the order this host layer's processor keeps by
;; itself, and its barriers. It makes (rec-emit-order MASK), which writes what a guest's barrier of MASK needs here
;; (src/core/order.lisp): the cheapest that cover it, or nothing
(defmacro define-rec-order (&key keeps barriers)
  `(defun rec-emit-order (mask)
     "write the host's barriers for the pairs of accesses MASK orders"
     (declare (type u8 mask))
     ;; a run whose guest threads take turns needs none in its blocks
     (when (/= *guests-at-once* 0)
       (case mask
         ,@(loop for m from 1 to 15
                 for forms = (order-cover m keeps barriers)
                 when forms collect `(,m ,@(loop for f in forms append f)))
         (t nil)))
     nil))

(declaim (notinline rec-emit-tlb-mem-p rec-emit-tlb-mem))
(defun rec-emit-tlb-mem-p ()
  "does this host layer implement inline TLB-checked RAM load/store emission (rec-emit-tlb-mem)?"
  nil)

(defun rec-emit-tlb-mem (at i insn step-addr is-store width sign swap upd ra-zero ra rb has-rb disp rt
                         msr-off tlb-ea-off tlb-pa-off ram-lim lines-addr)
  (declare (type u64 at step-addr lines-addr) (type u32 i insn width disp msr-off tlb-ea-off tlb-pa-off ram-lim)
           (type u8 is-store sign swap upd ra-zero ra rb has-rb rt)
           (ignore at i insn step-addr is-store width sign swap upd ra-zero ra rb has-rb disp rt
                   msr-off tlb-ea-off tlb-pa-off ram-lim lines-addr))
  nil)

(defun rec-inst-cells-shift ()
  "an exit whose cells are one instance's each (*rec-cell-per-inst*) has them in a row, instance after instance:
   log2 of the bytes of one's, a pair's for an exit of two ways, a cell's where the next pc is known"
  (if (and (= *rec-link-ways* 2) (= *rec-link-known* 0)) 6 5))

(declaim (notinline rec-link-guard-regs rec-emit-link-guard rec-load-may-be-inflight-p rec-self-loop-guest-ok-p rec-emit-end-pc-keep rec-emit-br-keep))
(defun rec-link-guard-regs ()
  "the host registers (a bit each) the guest's own test before a linked block's exit writes (rec-emit-link-guard;
   its machine's glue redefines both): a callee-saved one among them is saved at the entry of a block that links,
   as one the block uses. None by default"
  0)

(defun rec-emit-link-guard ()
  "a guest's own test before a linked block's exit goes on (its machine's glue redefines it): code that keeps
   the link's chain record and cell registers and ends in a branch taken where the exit must return to the run
   loop -> where that branch ends; 0, no code: none"
  0)

(defun rec-load-may-be-inflight-p ()
  "whether a delayed load may still be in flight at a normal block exit (mips.lisp narrows this from *rec-ld*)"
  t)

(defun rec-self-loop-guest-ok-p ()
  "true when the guest's chain exit has no per-exit link guard or custom :costs accounting that an
   intra-block self-loop back-edge would bypass (redefined to nil by rec-link-guard-forms,
   define-rec-costed-step, define-rec-sets-guest, and board link-guard guests)"
  t)

(defun rec-emit-end-pc-keep (r)
  "optional host hook right after storing guest PC from R in block-end-pc: keeps R in the link PC register so
   rec-emit-link skips reloading [ctx + pc] (avoids a Load-Hit-Store stall on in-order hosts)"
  (declare (type u8 r) (ignore r))
  nil)

(defun rec-emit-br-keep (r)
  "optional host hook when a delay-branch writes its condition or register target to nnpc: keeps R (zero-extended
   32-bit) in a dedicated register across the delay slot so rec-emit-branch-select skips reloading [ctx + nnpc]"
  (declare (type u8 r) (ignore r))
  nil)

;; the prefix exit's test (block.lisp): the host layer's (emitx86.lisp, x86-64), which says so at build time
;; (rec-prefix-exit-host-p); define-rec-prefix-exit refuses a host without one, so this one is never asked
(declaim (notinline rec-emit-fit-test))
(defun rec-emit-fit-test (i)
  "before instruction I of the block: a jump taken where the block may run I instructions or fewer -> where the
   jump's displacement ends (REC-PATCH-REL32's)"
  (declare (type u32 i) (ignore i))
  0)

;; a guest's glue (a32x86.lisp, mips.lisp, ppci386.lisp) defines these again over its own state
(declaim (notinline rec-gpr-off rec-fpr-off rec-pc-off rec-npc-off))
(defmacro rec-host-be-p ()
  "compile-time predicate: true when the recompiler's host layer is big-endian"
  (and (host-layer (rec-host-key) :big-endian) t))

(defun rec-gpr-off (g)
  "the offset of the translated guest's GPR G in its state (handles split 64-bit guest regs on LE and BE 32-bit hosts)"
  (declare (type u16 g))
  (if (< g *rec-gpr-count*)
      (+ *rec-gpr-base* (* *rec-gpr-stride* g) (rec-low-part-bits (* *rec-gpr-stride* 8) (* *rec-gpr-bytes* 8)))
      (+ *rec-gpr-base* (* *rec-gpr-stride* (- g *rec-gpr-count*))
         (if (rec-host-be-p) 0 *rec-gpr-bytes*))))

(defun rec-fpr-off (f)
  "the offset of the translated guest's FPR F (its double's bits)"
  (declare (type u8 f))
  (+ *rec-fpr-base* (* 8 f)))

(defun rec-pc-off () *rec-pc-at*)
(defun rec-npc-off () *rec-npc-at*)

(declaim (type u8 *rec-npc-set* *rec-writes-npc*) (type u64 *rec-insn-pc*))
(defparameter *rec-writes-npc* 0
  "1: the variant an emitter's count pass chose writes npc (a branch: its
   block ends there)")
(defparameter *rec-npc-set* 0 "1: an instruction of the block set npc natively")
(declaim (notinline rec-emit-slot-state))
(defun rec-emit-slot-state ()
  "emit delay-slot architectural state before a trapping delay-slot fallback (redefined by MIPS block glue)"
  nil)

(declaim (type u8 *rec-no-sync* *rec-slot-exit*))
(defparameter *rec-no-sync* 0
  "1: the next interpreter call's npc and nnpc are already the guest's (a
   delay slot after its branch, which set them): no rec-npc-sync")
(defconstant +rec-entry-guard-max+ 4 "maximum per-block entry guards (REC-ENTRY-GUARD)")
(declaim (type u8 *rec-entry-guard-n*)
         (type (simple-array u32 (4)) *rec-entry-guard-jmp*
               *rec-entry-guard-off* *rec-entry-guard-mask* *rec-entry-guard-exp*))
(define-tls *rec-entry-guard-n* *rec-entry-guard-jmp*
            *rec-entry-guard-off* *rec-entry-guard-mask* *rec-entry-guard-exp*)
(defparameter *rec-entry-guard-n* 0 "number of entry guards emitted at the start of the current block")
(defparameter *rec-entry-guard-jmp* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-entry-guard-off* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-entry-guard-mask* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-entry-guard-exp* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-slot-exit* 0
  "1: rec-seed-join's slow path runs a delay-slot fallback and exits the block
   directly instead of falling through to the branch's fast-path epilogue")
(defparameter *rec-insn-pc* 0 "the guest address of the instruction being translated")
(declaim (type u8 *rec-pc-exact*))
(defparameter *rec-pc-exact* 0
  "1: the glue has the guest's pc and npc in the state at this instruction (VU1's pairs, rec/vu.lisp): a
   call (REC-EMIT-CALL) stores neither, so that a branch's goal in npc stays there (a delay slot, or a
   block entered at one)")

(defmacro rec-npc-sync (pc)
  "for a guest with delay slots (the register map's :npc-step, the bytes
   of an instruction): npc and nnpc follow PC as the guest's step leaves
   them after an instruction that does not branch, both PC + the step (its
   end moves nnpc to npc and leaves nnpc: core's STEP-END; the next step's
   begin sets nnpc again), cut to *rec-pc-mask*; nothing for another"
  (let ((k (regmap-value :npc-step 0)))
    (unless (= k 0)
      `(progn (rec-store-pc (rec-npc-off) (logand (+ ,pc ,k) *rec-pc-mask*))
              (rec-store-pc (rec-nnpc-off) (logand (+ ,pc ,k) *rec-pc-mask*))))))

;; A guest's glue may follow some fields of one state slot through a block (*REC-TRACK-OFF*, *REC-TRACK-MASK*:
;; AArch32's CPSR, its flags): each instruction's count notes the fields it writes and whether it reads the slot
;; (gen.lisp, for the slots of *REC-NOTE-SLOTS*), and the glue gives the instruction it counts and emits the
;; fields no later instruction of the block reads before one writes them (*REC-DEAD-FIELDS*): their commits are
;; left out, and a variant made under the contract that they are dead (gen.lisp's GEN-GUARD) may be chosen.
(defconstant +rec-track-max+ 4 "maximum simultaneously tracked flag/status slots per DEFINE-REC-GUEST block")
(declaim (type u32 *rec-track-n* *rec-track-off* *rec-track-mask* *rec-noted-writes* *rec-noted-read* *rec-dead-fields*)
         (type (simple-array u32 (4)) *rec-track-offs* *rec-track-masks* *rec-track-stales*
               *rec-noted-writes-v* *rec-noted-read-v* *rec-dead-fields-v*)
         (type u8 *rec-noted-mem*)
         (type u64 *rec-field-commits* *rec-field-dead* *rec-contract-natives*))
(defparameter *rec-track-n* 0 "number of simultaneously tracked flag/status slots (0: legacy single-slot mode)")
(defparameter *rec-track-offs* (make-array 4 :element-type 'u32 :initial-element #xFFFFFFFF)
  "state offsets of tracked flag/status slots")
(defparameter *rec-track-masks* (make-array 4 :element-type 'u32 :initial-element 0)
  "tracked bitmasks of tracked flag/status slots")
(defparameter *rec-track-stales* (make-array 4 :element-type 'u32 :initial-element 0)
  "bits of each tracked slot that a mid-block fault may observe stale (:stale-at-fault)")
(defparameter *rec-noted-writes-v* (make-array 4 :element-type 'u32 :initial-element 0)
  "bits of each tracked slot written by the instruction probed last")
(defparameter *rec-noted-read-v* (make-array 4 :element-type 'u32 :initial-element 0)
  "bits of each tracked slot read by the instruction probed last")
(defparameter *rec-dead-fields-v* (make-array 4 :element-type 'u32 :initial-element 0)
  "bits of each tracked slot dead after the instruction probed or emitted")
(defparameter *rec-track-off* #xFFFFFFFF "the offset of the slot a guest's glue follows, #xFFFFFFFF: none")
(defparameter *rec-track-mask* 0 "the bits of that slot it follows")
(defparameter *rec-noted-writes* 0 "the followed bits of that slot the instruction counted last writes as fields")
(defparameter *rec-noted-read* 0 "the followed bits of that slot the instruction counted last reads")
(defparameter *rec-noted-mem* 0 "1: the instruction probed last performs a guest memory load or store")
(defparameter *rec-dead-fields* 0 "the followed bits of that slot dead after the instruction counted or emitted")
(defparameter *rec-field-commits* 0 "fields of that slot committed, in the blocks translated")
(defparameter *rec-field-dead* 0 "fields of that slot whose commit was left out")
(defparameter *rec-contract-natives* 0 "instructions emitted by a variant made under a contract (dead fields)")

(defun rec-track-clear ()
  "reset all tracked flag/status slots and dead masks"
  (setq *rec-track-n* 0 *rec-track-off* #xFFFFFFFF *rec-track-mask* 0
        *rec-noted-writes* 0 *rec-noted-read* 0 *rec-noted-mem* 0 *rec-dead-fields* 0)
  (dotimes (k +rec-track-max+)
    (setf (aref *rec-track-offs* k) #xFFFFFFFF
          (aref *rec-track-masks* k) 0
          (aref *rec-track-stales* k) 0
          (aref *rec-noted-writes-v* k) 0
          (aref *rec-noted-read-v* k) 0
          (aref *rec-dead-fields-v* k) 0))
  nil)

(defun rec-track-add (off mask stale)
  "register tracked flag/status slot at state offset OFF with bitmask MASK and :stale-at-fault mask STALE"
  (declare (type u32 off mask stale))
  (let ((k *rec-track-n*))
    (declare (type u32 k))
    (when (< k +rec-track-max+)
      (setf (aref *rec-track-offs* k) off
            (aref *rec-track-masks* k) mask
            (aref *rec-track-stales* k) (logand stale mask)
            (aref *rec-noted-writes-v* k) 0
            (aref *rec-noted-read-v* k) 0
            (aref *rec-dead-fields-v* k) 0)
      (when (= k 0) (setq *rec-track-off* off *rec-track-mask* mask))
      (setq *rec-track-n* (1+ k))))
  nil)

(defun rec-noted-clear ()
  "clear per-instruction noted writes, reads, and mem-op flag across all tracked slots"
  (setq *rec-noted-writes* 0 *rec-noted-read* 0 *rec-noted-mem* 0)
  (dotimes (k *rec-track-n*)
    (setf (aref *rec-noted-writes-v* k) 0 (aref *rec-noted-read-v* k) 0))
  nil)

(defun rec-dead-clear ()
  "clear current instruction's dead-field bitmasks across all tracked slots"
  (setq *rec-dead-fields* 0)
  (dotimes (k *rec-track-n*)
    (setf (aref *rec-dead-fields-v* k) 0))
  nil)

(defun rec-track-p (off)
  "is state offset OFF one of the currently tracked flag/status slots?"
  (declare (type u32 off))
  (if (= *rec-track-n* 0)
      (= off *rec-track-off*)
      (dotimes (k *rec-track-n* nil)
        (when (= off (aref *rec-track-offs* k)) (return t)))))

(defun rec-note-field-write (off mask)
  (declare (type u32 off mask))
  (if (= *rec-track-n* 0)
      (when (= off *rec-track-off*) (setq *rec-noted-writes* (logior *rec-noted-writes* (logand mask *rec-track-mask*))))
      (dotimes (k *rec-track-n*)
        (when (= off (aref *rec-track-offs* k))
          (let ((v (logior (aref *rec-noted-writes-v* k) (logand mask (aref *rec-track-masks* k)))))
            (declare (type u32 v))
            (setf (aref *rec-noted-writes-v* k) v)
            (when (= k 0) (setq *rec-noted-writes* v)))
          (return))))
  nil)

(defun rec-field-dead-p (off mask)
  "is the field MASK of the slot at OFF one whose commit the instruction being emitted leaves out?"
  (declare (type u32 off mask))
  (if (= *rec-track-n* 0)
      (and (= off *rec-track-off*) (= (logand mask (lognot *rec-dead-fields*)) 0))
      (dotimes (k *rec-track-n* nil)
        (when (= off (aref *rec-track-offs* k))
          (return (= (logand mask (lognot (aref *rec-dead-fields-v* k))) 0))))))

(defun rec-note-slot-read-mask (off mask)
  (declare (type u32 off mask))
  (if (= *rec-track-n* 0)
      (when (= off *rec-track-off*) (setq *rec-noted-read* (logior *rec-noted-read* (logand mask *rec-track-mask*))))
      (dotimes (k *rec-track-n*)
        (when (= off (aref *rec-track-offs* k))
          (let ((v (logior (aref *rec-noted-read-v* k) (logand mask (aref *rec-track-masks* k)))))
            (declare (type u32 v))
            (setf (aref *rec-noted-read-v* k) v)
            (when (= k 0) (setq *rec-noted-read* v)))
          (return))))
  nil)

(defun rec-note-slot-read (off)
  (declare (type u32 off))
  (rec-note-slot-read-mask off #xFFFFFFFF))

;;; ---- guest registers in host registers ----------------------------------------------------------

(declaim (type u32 *rec-tfree*))
(defparameter *rec-tfree* 0 "a bit per scratch register (by its index in *rec-scratch*) that is free")

(declaim (type u8 *rec-reserved*) (type (simple-array u8 (2)) *rec-kept* *rec-loaded*))
(defparameter *rec-reserved* 0
  "scratch registers (a bit per index in *rec-scratch*) that a guest's glue
   holds across an emitter's start (rec-keep, a loaded value)")
(defparameter *rec-kept* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)
  "the registers of a plan's (:keep n) results")
(defparameter *rec-loaded* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)
  "the registers a guest's glue loaded a value into: what a plan reads as
   (:reg +loaded-reg+), its low half, and (:reg +loaded-high-reg+), its high half")

(declaim (type u32 *rec-pinned*) (type u64 *rec-vpinned*))
(defparameter *rec-pinned* 0
  "a bit per general register (by its number) holding a value later forms of the instruction read again")
(defparameter *rec-vpinned* 0 "the same for the XMM registers (vec.lisp)")

(declaim (type u32 *rec-alias-scratch*))
(defparameter *rec-alias-scratch* 0
  "the scratch registers (a bit per index in *rec-scratch*) this block holds guest registers in: a
   register the map gives both roles (regmap.lisp) is a temporary or an alias block by block
   (rec-choose-hot)")

(declaim (type u64 *rec-call-hook*)
         (type u64 *rec-insn-word*)
         (type u8 *rec-call-hook-on* *rec-call-result* *rec-insn-bytes* *rec-stack-check*))
(defparameter *rec-call-hook* 0
  "host entry (cpu insn) called right before a native defcall, or 0 for none")
(defparameter *rec-call-hook-on* 0 "1: emit the *REC-CALL-HOOK* call before a native defcall")
(defparameter *rec-stack-check* 0
  "1: a block tests, before each call into C, that the stack is as aligned as the host's ABI wants at a call
   (cdecl's 16 bytes on IA-32, which a compiler's aligned SSE spills rely on) and stops at a breakpoint where
   it is not (emitx86.lisp, rec-i386-call-check). The rec tests turn it on (r3kdiff.lisp, vrdiff.lisp); a kit
   leaves it off, its blocks without the test")
(defparameter *rec-insn-word* 0 "the word of the guest instruction being translated")
(defparameter *rec-call-result* +no-reg+ "scratch register holding the latest native defcall result")
(defparameter *rec-insn-bytes* 4 "the guest instruction's byte size, for pre-call npc")

(declaim (notinline rec-emit-entry-facts))
(defun rec-emit-entry-facts ()
  "a guest's own code at a block's entry, after its aliases are loaded (its glue redefines it): what the block's
   facts start from (mips.lisp: the guest stack pointer's host address); none by default"
  nil)

(declaim (type u8 *rec-pc-preloaded* *rec-br-kept*) (type u32 *rec-br-capture*))
(defparameter *rec-pc-preloaded* 0
  "1: the host's link PC register already holds the guest PC just stored at block-end-pc")
(defparameter *rec-br-capture* #xFFFFFFFF
  "state offset whose REC-STATE-OUT triggers REC-EMIT-BR-KEEP (#xFFFFFFFF: inactive)")
(defparameter *rec-br-kept* 0
  "1: the host's branch-keep register already holds the delay-branch nnpc value written before the delay slot")

(defun rec-begin-insn ()
  (setq *rec-ntemp* 0 *rec-nvtemp* 0 *rec-tfree* (logand (- (ash 1 +rec-nscratch+) 1) (lognot *rec-reserved*)
                                          (lognot *rec-alias-scratch*))
        *rec-pinned* 0 *rec-vpinned* 0 *rec-call-result* +no-reg+ *rec-pc-preloaded* 0
        *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0
        *rec-exit-kind* *rec-delay-exit-kind* *rec-exit-ret-pc* *rec-delay-exit-ret-pc*
        *rec-delay-exit-kind* 0 *rec-delay-exit-ret-pc* 0)
  nil)

(declaim (notinline rec-fm-begin rec-fm-quiet))
(defun rec-fm-begin ()
  "reset per-block fault-map state before emitting a block (or re-emitting on flag-track retry)"
  nil)
(defun rec-fm-quiet ()
  "the instruction begun is written as code that touches no guest memory, so no fault can be in it: for a build with
   the page faults' side table (block.lisp, DEFINE-REC-FAULT-MAP)"
  nil)

(defun rec-reserve (r)
  "scratch register R stays taken across the next emitter's start"
  (declare (type u8 r))
  (dotimes (i +rec-nscratch+)
    (when (= (aref *rec-scratch* i) r)
      (setq *rec-reserved* (logior *rec-reserved* (ash 1 i))
            *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))))
  nil)

(defun rec-keep (n r)
  "a plan's (:keep N) result in R: kept in a temporary (copied when R is an
   alias), reserved for the glue"
  (declare (type u8 n r))
  (let ((k r))
    (declare (type u8 k))
    (unless (rec-temp-p r)
      (setq k (rec-temp))
      (rec-mov k r))
    (setf (aref *rec-kept* n) k)
    (rec-reserve k))
  nil)

(defun rec-pin (r)
  "register R holds a subplan's value that another form of the instruction
   reads again (gen.lisp computes a repeated subplan once): until REC-UNPIN
   no form may take it as its result and its temporary is not freed"
  (declare (type u8 r))
  (when (< r 32) (setq *rec-pinned* (logior *rec-pinned* (ash 1 r))))
  nil)

(defun rec-unpin (r)
  "the next form is the last of the instruction to read R"
  (declare (type u8 r))
  (when (< r 32) (setq *rec-pinned* (logand *rec-pinned* (lognot (ash 1 r)))))
  nil)

(defun rec-pinned-p (r)
  (declare (type u8 r))
  (and (< r 32) (logbitp r *rec-pinned*)))

(declaim (type u8 *rec-undo* *rec-overrun*) (type u64 *rec-overruns*))
(define-tls *rec-undo* *rec-overrun*)
(defparameter *rec-undo* 0
  "1: an emitter runs whose code is taken back where it asks for a scratch register too many (gen.lisp,
   WITH-REC-UNDO)")
(defparameter *rec-overrun* 0 "what that emitter ran out of: 0 nothing, 1 general, 2 XMM, 3 opmask registers")
(defparameter *rec-overruns* 0 "instructions so taken back and interpreted, over every guest (block.lisp's summary)")

(defun rec-say-overrun (kind)
  "\" holds more registers at once than the map's ...\": KIND 1 general, 2 XMM, 3 opmask"
  (declare (type u8 kind))
  (host-write-string " holds more registers at once than the map's ")
  (host-write-udec (case kind (1 +rec-nscratch+) (2 +rec-nvscratch+) (t 7)))
  (host-write-string (case kind (1 " general scratch registers") (2 " scratch XMM") (t " opmask registers")))
  nil)

(defun rec-scratch-exhausted (kind)
  "the instruction being translated asks for a register of KIND (0 general, 1 XMM, 2 opmask) while it holds every
   one, which gen.lisp's count of its plans keeps it from. In an emitter whose code can be taken back (*REC-UNDO*)
   that is noted, and what it writes from here on is thrown away; else (a glue's own code) it is said, and the run
   stops (an index past *rec-scratch*'s end: lowered code has no other error), rather than reuse a register still
   held"
  (declare (type u8 kind))
  (if (= *rec-undo* 1)
      (when (= *rec-overrun* 0) (setq *rec-overrun* (1+ kind)))
      (progn
        (host-write-string "rec: the instruction at ")
        (host-write-hex *rec-insn-pc* 16)
        (rec-say-overrun (1+ kind))
        (host-newline)
        (setf (aref *rec-scratch* (+ +rec-nscratch+ kind)) 0)))
  nil)

(defun rec-temp-avoiding-mask (mask)
  "a scratch register for the current guest instruction that is none of the host registers whose bits MASK sets"
  (declare (type u32 mask))
  (let ((i 0))
    (declare (type u8 i))
    (loop (when (or (>= i +rec-nscratch+)
                    (and (logbitp i *rec-tfree*) (not (logbitp (aref *rec-scratch* i) mask))))
            (return))
          (setq i (1+ i)))
    (when (>= i +rec-nscratch+) (rec-scratch-exhausted 0) (setq i 0))
    (setq *rec-tfree* (logand *rec-tfree* (lognot (ash 1 i))))
    (when (>= i *rec-ntemp*) (setq *rec-ntemp* (1+ i)))
    (aref *rec-scratch* i)))

(defun rec-temp ()
  "a scratch register for the current guest instruction: the free one first in *rec-scratch*"
  (rec-temp-avoiding-mask 0))

(defun rec-temp-free (r keep)
  "register R, read by a form whose result is KEEP, holds nothing now: a
   temporary is free again (an alias or the result itself stays)"
  (declare (type u8 r keep))
  (when (and (/= r keep) (rec-temp-p r) (not (rec-pinned-p r)))
    (dotimes (i +rec-nscratch+)
      (when (= (aref *rec-scratch* i) r)
        (setq *rec-tfree* (logior *rec-tfree* (ash 1 i))))))
  nil)

(defun rec-taken-p (r)
  "does the current guest instruction hold scratch register R as a temporary?"
  (declare (type u8 r))
  (let ((taken 0))
    (declare (type u8 taken))
    (dotimes (i +rec-nscratch+)
      (when (and (= (aref *rec-scratch* i) r) (not (logbitp i *rec-tfree*)))
        (setq taken 1)))
    (= taken 1)))

(defun rec-temp-avoiding (x y)
  "a scratch register other than X and Y for the current guest instruction,
   as REC-TEMP takes one (the plan counts the two it passes over: gen.lisp's
   plan-temps)"
  (declare (type u8 x y))
  (rec-temp-avoiding-mask (logior (if (< x 32) (ash 1 x) 0) (if (< y 32) (ash 1 y) 0))))

(defun rec-temp-p (r)
  (declare (type u8 r))
  (and (< r 32) (logbitp r +rec-scratch-mask+) (not (rec-alias-scratch-p r))))

(defun rec-alias-scratch-p (r)
  "is R a scratch register this block holds a guest register in?"
  (declare (type u8 r))
  (let ((a nil))
    (dotimes (i +rec-nscratch+)
      (when (and (= (aref *rec-scratch* i) r) (logbitp i *rec-alias-scratch*)) (setq a t)))
    a))

(declaim (type u8 *rec-counting* *rec-wide*))
(defparameter *rec-wide* 0
  "1 when an instruction of the block, as its count pass takes it, has values wider than 128 bits (gen.lisp,
   KIND-CLASS): its way out and its calls leave nothing in the registers' upper halves (REC-WIDE-LEAVE)")
(defmacro rec-pool-insn-room ()
  "the pool's entries the block's next instruction may add: a wide constant takes two (REC-POOL-READ-TWICE)"
  '(* +rec-pool-insn+ (+ 1 *rec-wide*)))
(defparameter *rec-counting* 1
  "0 while a glue asks an emitter only whether an instruction is native and what it notes (a32x86.lisp's
   liveness), counting none of its registers")

(declaim (type u8 *rec-pred-uncond*))
(define-tls *rec-pred-uncond*)
(defparameter *rec-pred-uncond* 1
  "1 when the predicated instruction being counted/emitted executes unconditionally, 0 when conditional")

(declaim (notinline rec-gpr-write-sure-p))
(defun rec-gpr-write-sure-p ()
  "true when the instruction being counted executes its GPR writes unconditionally"
  (= *rec-pred-uncond* 1))

(declaim (type u64 *rec-const-valid* *rec-const-folds*)
         (type (simple-array u64 (64)) *rec-const-val*))
(define-tls *rec-const-valid* *rec-const-val* *rec-const-folds*)
(defparameter *rec-const-valid* 0
  "bitmask of guest GPRs (< 64) holding a known static constant in the current block")
(defparameter *rec-const-val* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "64-bit static constant value known to be in guest GPR G when bit G of *REC-CONST-VALID* is set")
(defparameter *rec-const-folds* 0
  "count of Pass-2 per-block constant-GPR folds performed")

(declaim (notinline rec-const-sure-p))
(defun rec-const-sure-p ()
  "true when the instruction being emitted executes unconditionally (predicated guests set *rec-pred-uncond*)"
  (= *rec-pred-uncond* 1))

(defun rec-clear-store-fwd ()
  "invalidate immediate context-store forwarding while preserving the Pass-2 constant-GPR table"
  (setq *rec-store-end* 0 *rec-store-dead* 0)
  nil)

(defun rec-clear-const-gpr ()
  "invalidate the per-block Pass-2 constant-GPR table and immediate context-store forwarding"
  (setq *rec-const-valid* 0 *rec-store-end* 0 *rec-store-dead* 0)
  nil)

(defun rec-clear-const-gpr-only ()
  "REC-CLEAR-CONST-GPR after an instruction whose code ends with a store that the next one may take from its register
   (REC-STATE-OUT-FITS, no jump to its end): the store's fact stays, but not where the instruction may be skipped"
  (if (rec-const-sure-p) (setq *rec-const-valid* 0) (rec-clear-const-gpr))
  nil)

(defun rec-const-gpr-p (g)
  "true when guest GPR G (< 64) holds a known static constant in the current block"
  (declare (type u16 g))
  (and (< g 64) (logbitp g *rec-const-valid*)))

(defun rec-const-gpr-val (g)
  "64-bit known static constant in guest GPR G (valid when REC-CONST-GPR-P is true)"
  (declare (type u16 g))
  (aref *rec-const-val* (logand g 63)))

(defun rec-note-const-gpr (g val zero-gpr)
  "record that guest GPR G (< 64) now holds static constant VAL (unless G is ZERO-GPR, AOT, or predicated)"
  (declare (type u16 g zero-gpr) (type u64 val))
  (when (< g 64)
    (if (and (= *rec-aot* 0) (= *rec-overrun* 0) (rec-const-sure-p) (< g *rec-gprs-held*) (/= g zero-gpr))
        (progn
          (setf (aref *rec-const-val* g) val)
          (setq *rec-const-valid* (logior *rec-const-valid* (ash (the u64 1) g))))
        (setq *rec-const-valid* (logandc2 *rec-const-valid* (ash (the u64 1) g)))))
  nil)

(defconstant +rec-feat-load+       1 "block contains a guest memory read")
(defconstant +rec-feat-store+      2 "block contains a guest memory write")
(defconstant +rec-feat-flag-write+ 4 "block writes a flag slot or field")
(defconstant +rec-feat-cond-br+    8 "block contains a conditional branch")
(defconstant +rec-feat-pc-const+  16 "block computes a PC-derived constant into a GPR")
(defconstant +rec-feat-self-loop+ 32 "block contains a static branch targeting its own start PC")
(defconstant +rec-feat-fallback+  64 "block contains an interpreted fallback instruction")
(defconstant +rec-idiom-req-feats+
  (logior +rec-feat-store+ +rec-feat-cond-br+ +rec-feat-self-loop+)
  "minimum Pass-1 block features required for a native self-loop copy/fill idiom")

(declaim (type u32 *rec-blk-feats*) (type u64 *rec-blk-start-pc*))
(define-tls *rec-blk-feats* *rec-blk-start-pc*)
(defparameter *rec-blk-feats* 0 "Pass-1 OR of build-time DEFINSN block-feature bits")
(defparameter *rec-blk-start-pc* 0 "guest PC at the start of the block being translated")

(defun rec-note-feat (bits)
  "OR build-time semantic feature mask BITS into *REC-BLK-FEATS* during Pass 1; also note memory ops for flag-liveness probes"
  (declare (type u32 bits))
  (when (/= (logand bits (logior +rec-feat-load+ +rec-feat-store+)) 0)
    (setq *rec-noted-mem* 1))
  (when (= *rec-counting* 1)
    (setq *rec-blk-feats* (logior *rec-blk-feats* bits)))
  nil)

(defun rec-gpr-count (g)
  "count a use of guest GPR G (the translator's first pass) without updating first-touch state"
  (declare (type u16 g))
  (when (and (= *rec-counting* 1) (< g *rec-gprs-held*) (< (aref *rec-uses* g) 255))
    (setf (aref *rec-uses* g) (+ (aref *rec-uses* g) 1)))
  nil)

(defun rec-gpr-read (g)
  "note a read or conservative touch of guest GPR G in the first pass"
  (declare (type u16 g))
  (when (and (= *rec-counting* 1) (< g *rec-gprs-held*) (= (aref *rec-gpr-first* g) 0))
    (setf (aref *rec-gpr-first* g) 1))
  nil)

(defun rec-gpr-write (g)
  "note an unconditional full-width write of guest GPR G in the first pass"
  (declare (type u16 g))
  (when (and (= *rec-counting* 1) (< g *rec-gprs-held*) (= (aref *rec-gpr-first* g) 0))
    (setf (aref *rec-gpr-first* g) (if (rec-gpr-write-sure-p) 2 1)))
  nil)

(defun rec-count (g)
  "count a use of guest GPR G (the translator's first pass; none for one no
   host register may hold, a loaded value's among them); conservatively marks read-first"
  (declare (type u16 g))
  (rec-gpr-count g)
  (rec-gpr-read g)
  nil)

(defun rec-need-temps (n)
  "an instruction of the block may take N scratch registers (the first pass)"
  (declare (type u8 n))
  (when (and (= *rec-counting* 1) (> n *rec-temps-max*)) (setq *rec-temps-max* (min n +rec-nscratch+)))
  nil)

(defun rec-gpr-in (g)
  "a host register holding guest GPR G: its alias, or a temporary loaded from the state"
  (declare (type u16 g))
  (if (>= g +loaded-reg+)
      ;; a loaded value (rec-loaded)
      (aref *rec-loaded* (if (< g +loaded-high-reg+) 0 1))
      (let ((a (aref *rec-alias* g)))
        (if (/= a +no-reg+)
            a
            (let ((r (rec-temp)))
              (rec-load-gpr r g)
              r)))))

(defun rec-const-in (v)
  "a temporary holding the constant V"
  (declare (type u64 v))
  (let ((r (rec-temp)))
    (rec-mov-imm r v)
    r))

(defun rec-const-in-want (v want)
  "a register holding constant V: WANT directly when given (+no-reg+: a fresh temporary)"
  (declare (type u64 v) (type u8 want))
  (let ((r (if (/= want +no-reg+) want (rec-temp))))
    (declare (type u8 r))
    (rec-mov-imm r v)
    r))


(defun rec-gpr-want (g)
  "where the result for guest GPR G is best computed: its alias, or +no-reg+"
  (declare (type u16 g))
  (aref *rec-alias* g))

(defun rec-dest-reg (want rwin o1 o2)
  "the register a form writes its result to, without copying RWIN into it yet"
  (declare (type u8 want rwin o1 o2))
  (cond ((and (/= want +no-reg+)
              (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
         want)
        ((and (/= rwin +no-reg+) (rec-temp-p rwin) (not (rec-pinned-p rwin)) (/= rwin o1) (/= rwin o2)) rwin)
        (t (rec-temp))))

(defun rec-dest (want rwin o1 o2)
  "the register a form writes its result to. WANT: the preferred one
   (+no-reg+: any); RWIN: the register of the input the form reads as its
   destination (two-address forms; +no-reg+ for a form that only writes it);
   O1, O2: its other register inputs. A two-address form gets its first
   input copied into the result first, so the result may not be another
   input's register"
  (declare (type u8 want rwin o1 o2))
  (let ((r (rec-dest-reg want rwin o1 o2)))
    (declare (type u8 r))
    (when (/= rwin +no-reg+) (rec-mov r rwin))
    r))

;; Optional host hooks for non-destructive 3-address address-arithmetic (such as x86/i386/m68k LEA)
;; and narrow zero-extending register copy (such as x86-64 MOV r32, r32). Returning nil falls back
;; to the tile's own 2-address form after REC-MOV.
(declaim (notinline rec-emit-mov-zext rec-emit-add-imm3 rec-emit-add-reg3))
(defun rec-emit-mov-zext (dst src width)
  "emit DST = wrap(WIDTH, SRC) zero-extended to host word width; return t if emitted, nil otherwise"
  (declare (type u8 dst src width) (ignore dst src width))
  nil)

(defun rec-emit-add-imm3 (dst src imm width)
  "emit non-destructive 3-address DST = wrap(WIDTH, SRC + IMM); return t if emitted, nil otherwise"
  (declare (type u8 dst src width) (type (signed-byte 64) imm) (ignore dst src imm width))
  nil)

(defun rec-emit-add-reg3 (dst a b width)
  "emit non-destructive 3-address DST = wrap(WIDTH, A + B); return t if emitted, nil otherwise"
  (declare (type u8 dst a b width) (ignore dst a b width))
  nil)

(defun rec-dest-avoiding (want rwin o1 o2 o3 mask)
  "REC-DEST for a form with fixed registers (MASK's bits, gen.lisp's GEN-STEPS): the register its
   result is in, WANT, else RWIN (its tied input: copied in first), else a new temporary, none of them
   one of MASK's registers, nor, but for RWIN itself, one of the other inputs O1 O2 O3 the form reads
   after the copy"
  (declare (type u8 want rwin o1 o2 o3) (type u32 mask))
  (let ((r (cond ((and (/= want +no-reg+) (not (and (< want 32) (logbitp want mask)))
                       (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want) (/= o3 want))))
                  want)
                 ((and (/= rwin +no-reg+) (rec-temp-p rwin) (not (rec-pinned-p rwin)) (not (logbitp rwin mask))
                       (/= rwin o1) (/= rwin o2) (/= rwin o3))
                  rwin)
                 (t (rec-temp-avoiding-mask mask)))))
    (declare (type u8 r))
    (when (/= rwin +no-reg+) (rec-mov r rwin))
    r))

(defun rec-copy-avoiding (v clobber mask)
  "operand register V of a form, read after a fixed register is written (CLOBBER's bits: a register
   placed or set up before it) -> V, or when V is one of those a new temporary holding it, none of
   MASK's"
  (declare (type u8 v) (type u32 clobber mask))
  (if (and (< v 32) (logbitp v clobber))
      (let ((d (rec-temp-avoiding-mask mask)))
        (declare (type u8 d))
        (rec-mov d v)
        d)
      v))

(defun rec-place-swap (x a e)
  "fixed register X = A, for a form whose result is the same with A and its operand E traded (MUL's RAX
   and r/m) -> the register the form names as its operand: A when E is X already (no move), else E"
  (declare (type u8 x a e))
  (if (and (= e x) (/= a x))
      a
      (progn (rec-mov x a) e)))

(defun rec-scalar-cc-dest (want a b)
  "the register a scalar :cc tile writes after its compare read A and B: WANT, else A or B when it is an
   unpinned temporary, else a new temporary (matches plan-temps's :cc count in gen.lisp)"
  (declare (type u8 want a b))
  (cond ((/= want +no-reg+) want)
        ((and (/= a +no-reg+) (rec-temp-p a) (not (rec-pinned-p a))) a)
        ((and (/= b +no-reg+) (rec-temp-p b) (not (rec-pinned-p b))) b)
        (t (rec-temp))))

(defun rec-gpr-out (g r)
  "guest GPR G = host register R"
  (declare (type u16 g) (type u8 r))
  (when (< g 64)
    (setq *rec-const-valid* (logandc2 *rec-const-valid* (ash (the u64 1) g))))
  (let ((a (aref *rec-alias* g)))
    (if (/= a +no-reg+)
        (progn (rec-mov a r)
               (setq *rec-dirty* (logior *rec-dirty* (ash 1 (rec-alias-slot a)))))
        (rec-store-gpr g r))
    nil))

(defun rec-alias-slot (r)
  "alias register R's place in *rec-alias-regs* (or *rec-nalias* + e for extra AOT aliases,
   or *rec-nalias* + i for dynamically borrowed JIT scratch aliases): its bit in *rec-dirty*,
   which a guest of more than 64 GPRs (the C bitcode's 256) could not give each of them"
  (declare (type u8 r))
  (let ((k 0) (found 0))
    (declare (type u8 k found))
    (dotimes (i *rec-nalias*)
      (when (= (aref *rec-alias-regs* i) r) (setq k i found 1)))
    (when (= found 0)
      (dotimes (e *rec-aot-extra-n*)
        (when (= (aref *rec-aot-extra-reg* e) r) (setq k (+ *rec-nalias* e) found 1))))
    (when (= found 0)
      (dotimes (i +rec-nscratch+)
        (when (= (aref *rec-scratch* i) r) (setq k (+ *rec-nalias* i) found 1))))
    k))

;;; ---- hot registers ---------------------------------------------------------------------------------

(defun rec-choose-hot ()
  "give the most used guest GPRs (two uses at least) the alias registers. A
   register the map gives both roles (an alias and a scratch one, regmap.lisp)
   is the block's temporary when its instructions need that many at once (the
   first pass's *rec-temps-max*: rec-temp takes the scratch registers in
   order), else an alias. In JIT blocks (*rec-aot-frame* = 0, *rec-nalias* > 0),
   unused non-fixed scratch registers above (max *rec-temps-max* 2) are also
   dynamically borrowed in reverse scratch order (never DEFINSN :fixed regs
   in +rec-fixed-scratch-mask+). A block of an ahead-of-time function's frame
   takes the function's (*rec-aot-plan*)"
  (dotimes (g *rec-gprs-held*) (setf (aref *rec-alias* g) +no-reg+))
  (setq *rec-alias-scratch* 0)
  (when (= *rec-aot-frame* 1)
    (dotimes (k *rec-nalias*)
      (let ((g (aref *rec-aot-plan* k)))
        (when (< g *rec-gprs-held*)
          (setf (aref *rec-alias* g) (aref *rec-alias-regs* k)))))
    (dotimes (e *rec-aot-extra-n*)
      (let ((g (aref *rec-aot-extra-gpr* e))
            (r (aref *rec-aot-extra-reg* e))
            (idx (aref *rec-aot-extra-idx* e)))
        (when (and (< g *rec-gprs-held*) (/= r +no-reg+) (< idx +rec-nscratch+))
          (setf (aref *rec-alias* g) r)
          (setq *rec-alias-scratch* (logior *rec-alias-scratch* (ash 1 idx))))))
    (rec-choose-vhot)
    (return-from rec-choose-hot nil))
  (dotimes (k *rec-nalias*)
    (let ((r (aref *rec-alias-regs* k)) (idx +rec-nscratch+))
      (dotimes (i +rec-nscratch+) (when (= (aref *rec-scratch* i) r) (setq idx i)))
      ;; a scratch register the block's instructions take is no alias here
      (when (or (= idx +rec-nscratch+) (>= idx *rec-temps-max*))
        (let ((best *rec-gprs-held*) (most 1))
          (dotimes (g *rec-gprs-held*)
            (when (and (> (aref *rec-uses* g) most) (= (aref *rec-alias* g) +no-reg+))
              (setq best g most (aref *rec-uses* g))))
          (when (< best *rec-gprs-held*)
            (setf (aref *rec-alias* best) r)
            (when (< idx +rec-nscratch+)
              (setq *rec-alias-scratch* (logior *rec-alias-scratch* (ash 1 idx)))))))))
  (when (and (= *rec-aot* 0) (> *rec-nalias* 0))
    (let ((keep (if (< *rec-temps-max* 2) 2 *rec-temps-max*)))
      (declare (type u8 keep))
      (dotimes (j +rec-nscratch+)
        (let ((idx (- (- +rec-nscratch+ 1) j)))
          (declare (type u8 idx))
          (when (and (>= idx keep)
                     (< (+ *rec-nalias* idx) 64)
                     (not (logbitp idx +rec-fixed-scratch-mask+))
                     (not (logbitp idx *rec-alias-scratch*)))
            (let ((r (aref *rec-scratch* idx)))
              (declare (type u8 r))
              (unless (and (< r 32) (logbitp r *rec-held-host*))
                (let ((best *rec-gprs-held*) (most 1))
                  (declare (type u16 best) (type u8 most))
                  (dotimes (g *rec-gprs-held*)
                    (when (and (> (aref *rec-uses* g) most) (= (aref *rec-alias* g) +no-reg+))
                      (setq best g most (aref *rec-uses* g))))
                  (when (< best *rec-gprs-held*)
                    (setf (aref *rec-alias* best) r)
                    (setq *rec-alias-scratch* (logior *rec-alias-scratch* (ash 1 idx))))))))))))
  (rec-choose-vhot)
  nil)

(defun rec-load-hot ()
  (rec-clear-const-gpr)
  (dotimes (g *rec-gprs-held*)
    (when (/= (aref *rec-alias* g) +no-reg+)
      (rec-load-gpr (aref *rec-alias* g) g)))
  (when (= *rec-aot-frame* 1) (rec-aot-fp-load-frame))
  (rec-vload-hot)
  nil)

(defun rec-load-hot-entry ()
  "load active GPR and vector aliases at block entry, skipping JIT GPRs unconditionally written before any read"
  (rec-clear-const-gpr)
  (dotimes (g *rec-gprs-held*)
    (when (and (/= (aref *rec-alias* g) +no-reg+)
               (or (= *rec-aot* 1) (/= (aref *rec-gpr-first* g) 2)))
      (rec-load-gpr (aref *rec-alias* g) g)))
  (when (= *rec-aot-frame* 1) (rec-aot-fp-load-frame))
  (rec-vload-entry)
  nil)

(defun rec-mark-all-dirty ()
  "mark every active GPR and writable vector alias dirty (for diamond self-loop cold exits)"
  (dotimes (g *rec-gprs-held*)
    (let ((a (aref *rec-alias* g)))
      (declare (type u8 a))
      (when (/= a +no-reg+)
        (setq *rec-dirty* (logior *rec-dirty* (ash 1 (rec-alias-slot a)))))))
  (rec-vmark-all-dirty)
  nil)

(defun rec-flush-dirty ()
  "store the aliases whose guest register was written"
  ;; first the block's floats of the C bitcode (tools/cbcaot/fpreg.lisp), whose integers and floats are one register
  ;; file: that of a register with an alias goes into the alias, which is stored after it. No other guest's float has a
  ;; GPR's number: it is in a file, and in slots of the state, of its own (vec.lisp)
  (when (and (= *rec-aot-frame* 1) (= *rec-aot-in-frame-store* 0))
    (rec-aot-fp-flush-local))
  (dotimes (g *rec-gprs-held*)
    (let ((a (aref *rec-alias* g)))
      (when (and (/= a +no-reg+) (logbitp (rec-alias-slot a) *rec-dirty*))
        (rec-store-gpr g a))))
  (setq *rec-dirty* 0)
  (when (and (= *rec-aot-frame* 1) (= *rec-aot-in-frame-store* 0))
    (rec-aot-fp-flush-all))
  (rec-vflush-dirty)
  nil)

(defun rec-flush-dirty-mask (dmask vdmask)
  "store only the dirty aliases whose bits are set in DMASK (GPR) and VDMASK (vector), clearing those bits"
  (declare (type u64 dmask) (type u32 vdmask))
  (when (/= dmask 0)
    (dotimes (g *rec-gprs-held*)
      (let ((a (aref *rec-alias* g)))
        (when (and (/= a +no-reg+) (logbitp (rec-alias-slot a) dmask))
          (rec-store-gpr g a))))
    (setq *rec-dirty* (logand *rec-dirty* (lognot dmask))))
  (when (/= vdmask 0)
    (rec-vflush-dirty-mask vdmask))
  nil)

(defun rec-fp-chain-own-p ()
  "does a block keep a float mode of its own from its entry to its exit (*REC-FP-CHAIN-WORD*)? Ahead of time none
   does: its callers are in the host's reset mode, and nothing in it loads another"
  (and (= *rec-aot* 0) (/= *rec-fp-chain-word* +rec-fp-reset+)))

(declaim (notinline rec-fp-enter-dyn-ftz))
(defun rec-fp-enter-dyn-ftz ()
  "default no-op stub for hosts without dynamic FTZ+DAZ (redefined by define-rec-block-exit)"
  nil)

(defun rec-fp-ensure (word)
  "ensure host FP control mode is WORD (+REC-FP-RESET+ for reset, +REC-FP-DYN-FTZ+ for dynamic FTZ+DAZ),
   emitting REC-FP-MODE-LOAD only on change"
  (declare (type u32 word))
  (when (= *rec-aot* 0)
    (let* ((rw (rec-fp-reset-word))
           (target (cond ((= word +rec-fp-dyn-ftz+) +rec-fp-dyn-ftz+)
                         ((or (= word +rec-fp-reset+) (= word rw)) +rec-fp-reset+)
                         (t word))))
      (declare (type u32 rw target))
      (when (/= *rec-fp-cur-word* target)
        (if (= target +rec-fp-dyn-ftz+)
            (progn
              (when (/= *rec-fp-cur-word* +rec-fp-reset+)
                (rec-fp-mode-load rw))
              (rec-fp-enter-dyn-ftz))
            (rec-fp-mode-load (if (= target +rec-fp-reset+) rw target)))
        (setq *rec-fp-cur-word* target))))
  nil)

(defun rec-fp-ensure-dyn-ftz (off bit ftz-word)
  "enter dynamic host FTZ+DAZ mode keyed on guest state bit ([ctx + OFF] & BIT) != 0 -> FTZ-WORD"
  (declare (type u32 off bit ftz-word))
  (setq *rec-fp-dyn-off* off *rec-fp-dyn-bit* bit *rec-fp-dyn-word* ftz-word)
  (rec-fp-ensure +rec-fp-dyn-ftz+)
  nil)

(defun rec-fp-restore-chain ()
  "ensure host FP control mode matches the block's chain mode (*REC-FP-CHAIN-WORD*)"
  (rec-fp-ensure *rec-fp-chain-word*))

(defun rec-fp-for-c ()
  "switch host FP control mode to reset mode before calling into C code"
  (rec-fp-ensure +rec-fp-reset+))

(defun rec-fp-after-c-to (word)
  "restore host FP control mode to WORD after a C call returns in reset mode"
  (declare (type u32 word))
  (when (= *rec-aot* 0)
    (setq *rec-fp-cur-word* +rec-fp-reset+)
    (rec-fp-ensure word))
  nil)

(defun rec-fp-note-loaded (word)
  "record that a tile (rec-fp-status-clear) loaded WORD into the host FP control register"
  (declare (type u32 word))
  (when (= *rec-aot* 0)
    (let ((rw (rec-fp-reset-word)))
      (declare (type u32 rw))
      (setq *rec-fp-cur-word* (if (or (= word +rec-fp-reset+) (= word rw)) +rec-fp-reset+ word))))
  nil)

(defun rec-fp-note-clobbered ()
  "record that a tile loaded the host's reset FP control word (alias for REC-FP-NOTE-LOADED)"
  (rec-fp-note-loaded (rec-fp-reset-word)))

;;; ---- trampolines ---------------------------------------------------------------------------------------

(declaim (type u32 *rec-held-host*))
(defparameter *rec-held-host* 0
  "the host registers (a bit each) a guest's glue holds through the whole block being translated, outside the
   aliases and the scratch (the guest stack pointer's host address, mips.lisp): its trampolines save them")

(defmacro rec-context-mask ()
  "a bit for each host context register every block holds from its entry"
  (reduce #'logior (mapcar (lambda (r) (ash 1 r)) (regmap-numbers :context))
          :initial-value 0))

(defmacro rec-base-mask ()
  "a bit for each host register every block holds from its entry: the context, and the membase where the map
   has one (a shared role, regmap.lisp)"
  (reduce #'logior (mapcar (lambda (r) (ash 1 r)) (append (regmap-numbers-opt :membase) (regmap-numbers :context)))
          :initial-value 0))

(defun rec-reg-used-p (r)
  "does the block use host register R: the context or the membase (when not flat/identity), which every block loads
   (on IA-32 the context is EBP, which cdecl's callee keeps), an alias given out, a scratch register within the most
   any of its instructions takes, or one its glue holds"
  (declare (type u8 r))
  (let* ((base-mask (if (= *rec-mem-flat* 1) (rec-context-mask) (rec-base-mask)))
         (used (and (< r 32) (or (logbitp r base-mask) (logbitp r *rec-held-host*)))))
    (dotimes (g *rec-gprs-held*) (when (= (aref *rec-alias* g) r) (setq used t)))
    (dotimes (i *rec-temps-max*) (when (= (aref *rec-scratch* i) r) (setq used t)))
    used))

(defun rec-aliases-saved ()
  "a bit for each host register the block gives a guest GPR as its alias that a called function keeps
   (*REC-SAVED*, the ABI's callee-saved): what a block entered as a function, not through a trampoline, saves
   itself (the scheduled frame, REC-SCHED-FRAME-BEGIN)"
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (g *rec-gprs-held*)
      (let ((a (aref *rec-alias* g)))
        (declare (type u8 a))
        (when (/= a +no-reg+)
          (dotimes (i (length *rec-saved*))
            (when (= (aref *rec-saved* i) a) (setq m (logior m (ash 1 a))))))))
    m))

;; the ahead-of-time output's state (aot.lisp, rec-aot-note below)
(declaim (type u8 *rec-aot*) (type u32 *rec-aot-nrel*)
         (type (simple-array u32 (512)) *rec-aot-rel-pos*) (type (simple-array u64 (512)) *rec-aot-rel-addr*)
         (type (simple-array u8 (512)) *rec-aot-rel-kind*))
(defparameter *rec-aot* 0 "1: blocks go to the ahead-of-time object (aot.lisp)")
(defparameter *rec-aot-nrel* 0 "the entry addresses the block being written holds")
(defparameter *rec-aot-rel-pos* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
  "each one's place in *rec-code*: 256 for a block's own words, 256 for a table at its end (tools/cbcaot/switch.lisp)")
(defparameter *rec-aot-rel-addr* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
  "the entry it is (its address in this program: aot.lisp names it)")
(defparameter *rec-aot-rel-kind* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
  "0 the interpreter's step for an instruction, 1 a call effect's entry (rec-emit-call)")
;; 1 while an object ahead of time is written whose guest memory's base is 0 (an image of the native memory mode, on a
;; host with native calls): its addresses go without the base, whose register is one more alias (guest.lisp's begin)
(declaim (type u8 *rec-mem-flat* *rec-aot-data-be*))
(define-tls *rec-mem-flat*)
(define-tls *rec-aot-data-be*)
(defparameter *rec-mem-flat* 0)
(defparameter *rec-aot-data-be* 0 "1 when AOT is translating a big-endian CBC image (flags bit 6) on a big-endian host")
;; an ahead-of-time object's cbc_aot_table on a host with native calls: a block's word is its offset in .text + 1
;; and what a jump to it from outside its function's frame must know (emitx86.lisp, the enter stub)
(defconstant +aot-in-fn+ #x80000000 "cbc_aot_table: the block is inside a function, not its first")
(defconstant +aot-has-slot+ #x40000000 "cbc_aot_table: the block's function has its return address at [r255]")
(defconstant +aot-off-mask+ #x3FFFFFFF "cbc_aot_table: the block's offset in .text + 1")
(declaim (type (simple-array u32 (64)) *rec-aot-ipos*))
(defparameter *rec-aot-ipos* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)
  "byte offset in *rec-code* at the start of instruction I of the current AOT block")

(defun rec-call-arg-reg (k a0 a1 a2 a3 a4)
  "the host register holding argument K (0..4) of REC-EMIT-CALL"
  (declare (type u8 k a0 a1 a2 a3 a4))
  (case k (0 a0) (1 a1) (2 a2) (3 a3) (t a4)))

(defun rec-call-result-in ()
  "a fresh temporary holding the result saved from the instruction's native call"
  (let ((r (rec-temp)))
    (rec-mov r *rec-call-result*)
    r))

(defun rec-call-result-free ()
  "release the temporary holding the native call's result, if any"
  (when (/= *rec-call-result* +no-reg+)
    (rec-temp-free *rec-call-result* +no-reg+)
    (setq *rec-call-result* +no-reg+))
  nil)

;;; ---- the block's bytes as a test sees them (tests/rec/bytes.lisp) ------------------------------------
;;; A host address in a block (a runtime entry, a link cell, a table of the run) differs from one run to the
;;; next. The host layer notes where it writes one, so that rec_bytes hashes each block's bytes without them
;;; and its golden file holds the emitters' choices alone. Both are empty in a kit: tests/rec/bytes.lisp
;;; defines them again.

(declaim (notinline rec-bytes-address rec-bytes-block))
(defun rec-bytes-address (n)
  "the N bytes before *rec-pos* hold a host address of this run"
  (declare (type u8 n))
  (rec-note-address n)
  nil)

(defun rec-bytes-block (key)
  "the block in *rec-code* (*rec-pos* bytes), for guest KEY (its address, or its mode and address), is
   committed now"
  (declare (type u64 key) (ignore key))
  nil)

;;; ---- the ahead-of-time output (aot.lisp) --------------------------------------------------------------
;;; With *rec-aot* 1 a block's code goes to an object file instead of the code region (rec-commit-block):
;;; a runtime entry it calls is a call rel32 whose place the object's relocation fills (PLT32, which a
;;; position-independent binary takes), noted here with its place in *rec-code*.

(defun rec-aot-note-at (pos addr kind)
  "record a relocation/fixup at exact *rec-code* byte offset POS to ADDR of KIND (*rec-aot-rel-kind*)"
  (declare (type u32 pos) (type u64 addr) (type u8 kind))
  (if (>= *rec-aot-nrel* 512)
      (setq *rec-aot-nrel* 513)
      (progn (setf (aref *rec-aot-rel-pos* *rec-aot-nrel*) pos
                   (aref *rec-aot-rel-addr* *rec-aot-nrel*) addr
                   (aref *rec-aot-rel-kind* *rec-aot-nrel*) kind)
             (setq *rec-aot-nrel* (+ *rec-aot-nrel* 1))))
  nil)

(defun rec-aot-note (addr kind)
  "the 4 bytes before *rec-pos* are a call's rel32 to ADDR, of KIND (*rec-aot-rel-kind*)"
  (declare (type u64 addr) (type u8 kind))
  (rec-aot-note-at (- *rec-pos* 4) addr kind))

;; the instructions an ahead-of-time block writes itself, instead of a plan or the interpreter (aot.lisp
;; redefines both: the C bitcode's hcall, a host function by SysV, and its atomics, which threads share):
;; none in a build without it
(declaim (notinline rec-aot-own-p rec-aot-own rec-aot-edge rec-aot-emit-jump rec-aot-emit-stop rec-aot-emit-divide-edge rec-aot-emit-tls-ie
                   rec-aot-emit-tls-call))
(defun rec-aot-own-p (insn)
  (declare (type u64 insn) (ignore insn))
  nil)

(defun rec-aot-own (pc i insn)
  (declare (type u64 pc insn) (type u32 i) (ignore pc i insn))
  nil)

(defun rec-aot-emit-jump (pc kind)
  (declare (type u64 pc) (type u8 kind) (ignore pc kind))
  nil)

(defun rec-aot-edge (pc insn)
  "true when an object, which has no interpreter to ask, writes itself what INSN at PC does where its native code does not
   hold (aot.lisp)"
  (declare (type u64 pc insn) (ignore pc insn))
  nil)

(defun rec-aot-emit-stop ()
  "emit the host's instruction that no program goes on from -> 1 if emitted, else 0"
  0)

(defun rec-aot-emit-divide-edge (insn)
  "emit what the divide INSN of the C bitcode does where the host's own raises: a stop for a divisor of 0, which C leaves
   undefined, and the value that wraps for the least one by -1, which goes to the state and to the alias -> 1 if emitted,
   else 0"
  (declare (type u64 insn) (ignore insn))
  0)

(defun rec-aot-emit-tls-ie (sym)
  "emit target-native Initial-Exec TLS address load for STT_TLS symbol SYM into CBC r0 -> 1 if emitted, else 0"
  (declare (type u32 sym) (ignore sym))
  0)

(defun rec-aot-emit-tls-call (sym)
  "emit Mach-O's way to a thread-local object's address, a call through SYM's descriptor, which leaves it in the
   register of a call's result -> 1 if emitted, else 0"
  (declare (type u32 sym) (ignore sym))
  0)

;; A variant with trap conditions (isel's (:trap) write: the conditions under which the instruction raises
;; on what it reads, or'ed; docs/norm.md, topic 3) is the instruction's native code only where their value
;; is 0. Every value is computed first, with every alias stored before (REC-TRAP-BEGIN: nothing is
;; committed yet, so the state is exact); then the value is tested (REC-TRAP-CHECK), before the first store
;; and the commits, and where it is not 0 the interpreter runs the instruction instead and raises
;; (REC-TRAP-JOIN, the seeds' join).

(declaim (type u8 *rec-two-ways*))
(defparameter *rec-two-ways* 0
  "1: the variant an emitter's count pass chose has a way through the
   interpreter besides its native code (a trap condition); the translator
   clears it before the pass. A guest whose step reads state its native code
   keeps for itself (AArch32's ITSTATE) makes that state exact before such
   an instruction")

(defun rec-trap-begin ()
  "before a variant with trap conditions: every alias stored, as the interpreter's way needs the state.
   Dynamic FTZ+DAZ stays live for the native FP op; REC-TRAP-JOIN restores chain FP mode on the slow branch."
  (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0)
  (rec-flush-dirty)
  nil)

(defun rec-trap-join (slow insn step)
  "after the native code of a variant with trap conditions: the
   interpreter's way (SLOW, REC-TRAP-CHECK's jump, lands there; STEP its
   entry), joined as a seed's is"
  (declare (type u32 slow) (type u64 insn step))
  (setq *rec-join-slow-restore* (if (= *rec-fp-cur-word* +rec-fp-dyn-ftz+) 1 0))
  (rec-seed-join slow insn step))

(defun rec-trap-queue (slow insn step pre-dirty pre-vdirty pre-fp kind)
  "record a deferred cold trap stub for the current instruction (SLOW lands at the stub, which calls the interpreter's
   entry STEP; stub returns to *REC-POS*)"
  (declare (type u32 slow pre-vdirty pre-fp) (type u64 insn step pre-dirty) (type u8 kind))
  (let ((k *rec-tcold-n*))
    (declare (type u32 k))
    (setf (aref *rec-tcold-jmp* k) slow
          (aref *rec-tcold-ret* k) *rec-pos*
          (aref *rec-tcold-pc* k) *rec-insn-pc*
          (aref *rec-tcold-idx* k) *rec-insn-index*
          (aref *rec-tcold-nbefore* k) *rec-native-before*
          (aref *rec-tcold-insn* k) insn
          (aref *rec-tcold-step* k) step
          (aref *rec-tcold-dirty* k) pre-dirty
          (aref *rec-tcold-vdirty* k) pre-vdirty
          (aref *rec-tcold-post-dirty* k) *rec-dirty*
          (aref *rec-tcold-post-vdirty* k) *rec-vdirty*
          (aref *rec-tcold-pre-fp* k) pre-fp
          (aref *rec-tcold-post-fp* k) *rec-fp-cur-word*
          (aref *rec-tcold-kind* k) kind
          *rec-tcold-n* (1+ k)
          *rec-br-kept* 0))
  nil)


;;; Hosts with scalar registers and two free scratch registers can use the same state and block protocol.
;;; Expand it only in the host layer that requests it. ACCESS takes byte count, load flag, register and
;;; byte offset. It must preserve a store's source even if the offset needs a register.

;; A context store preserves its source (define-rec-state's contract). When the
;; very next emitted access reloads the same slot before any other instruction
;; or branch target intervenes, forward the stored register directly (and rewind
;; a dead AOT store when fpreg.lisp marks *rec-store-dead*).
(declaim (type u32 *rec-insn-index* *rec-store-start* *rec-store-end* *rec-store-off* *rec-store-index*)
         (type u8 *rec-store-src* *rec-store-dead* *rec-store-size*))
(define-tls *rec-insn-index* *rec-store-start* *rec-store-dead* *rec-store-end*
            *rec-store-off* *rec-store-index* *rec-store-src* *rec-store-size*)
(defparameter *rec-insn-index* 0 "index of the instruction being translated in its block")
(defparameter *rec-store-start* 0)
(defparameter *rec-store-dead* 0)
(defparameter *rec-store-end* 0)
(defparameter *rec-store-off* 0)
(defparameter *rec-store-index* 0)
(defparameter *rec-store-src* 0)
(defparameter *rec-store-size* 0)

(defun rec-slot-bytes (width)
  (declare (type u8 width))
  (cond ((> width 32) 8) ((> width 16) 4) ((> width 8) 2) (t 1)))

(defmacro define-rec-state (access narrow insert scratch other &key narrow-mem custom-field custom-imm custom-u64)
  `(progn
    (defun rec-ctx-access (size load r off)
      "load (LOAD 1, zero-extended) or store SIZE bytes between R and [context + OFF], forwarding an immediately preceding store to the same slot"
      (declare (type u8 size load r) (type u32 off))
      (when (and (= load 1) (/= *rec-store-end* 0) (= *rec-pos* *rec-store-end*)
                 (= off *rec-store-off*) (= size *rec-store-size*))
        (cond ((= size (rec-word-bytes))
               (when (and (= *rec-aot-frame* 1) (= *rec-store-dead* 1)
                          (= *rec-insn-index* (+ *rec-store-index* 1)))
                 (setq *rec-pos* *rec-store-start* *rec-store-end* 0)
                 (when (< *rec-insn-index* 64)
                   (setf (aref *rec-aot-ipos* *rec-insn-index*) *rec-pos*)))
               (rec-mov r *rec-store-src*)
               (return-from rec-ctx-access nil))
              ((and (= size 4) (= *rec-aot-frame* 0) (rec-emit-mov-zext r *rec-store-src* 32))
               (return-from rec-ctx-access nil))
              ;; a narrower store is noted only when its register holds the slot's value and nothing above it
              ((and (< size 4) (= *rec-aot-frame* 0))
               (rec-mov r *rec-store-src*)
               (return-from rec-ctx-access nil))))
      (when (and (= load 0) (= *rec-aot-frame* 1) (= size (rec-word-bytes)))
        (setq *rec-store-start* *rec-pos*))
      (,access size load r off)
      (when (and (= load 0) (or (= size (rec-word-bytes)) (= size 4)))
        (setq *rec-store-end* *rec-pos* *rec-store-off* off *rec-store-size* size
              *rec-store-src* r *rec-store-index* *rec-insn-index*))
      nil)

    (defun rec-load-gpr (r g)
      (declare (type u8 r) (type u16 g))
      (rec-ctx-access *rec-gpr-bytes* 1 r (rec-gpr-off g)))

    (defun rec-store-gpr (g r)
      (declare (type u8 r) (type u16 g))
      (rec-ctx-access *rec-gpr-bytes* 0 r (rec-gpr-off g)))

    (defun rec-state-in (off width)
      "a temporary loaded with the WIDTH-bit state slot at OFF, zero-extended (rec-state-in's sizes: a byte, a
       halfword, a word or a doubleword by WIDTH)"
      (declare (type u32 off) (type u8 width))
      (let ((r (rec-temp)))
        (rec-ctx-access (rec-slot-bytes width) 1 r off)
        r))

    (defun rec-state-out-1 (off width r fits)
      "REC-STATE-OUT and REC-STATE-OUT-FITS (FITS 1)"
      (declare (type u32 off) (type u8 width r fits))
      (if (and (> width 0) (<= width 32)
               (rec-field-dead-p off (if (= width 32) #xFFFFFFFF (wrap 32 (- (ash (the u64 1) width) 1)))))
          (setq *rec-field-dead* (+ *rec-field-dead* 1))
          (let ((store (rec-slot-bytes width)) (v r))
            (declare (type u8 store v))
            (when (rec-track-p off) (setq *rec-field-commits* (+ *rec-field-commits* 1)))
            ,@(if narrow-mem
                  `((rec-ctx-access store 0 v off)
                    (when (and (= fits 0) (< width (* 8 store)))
                      (,narrow-mem store off (- (ash 1 width) 1))))
                  `((when (and (= fits 0) (< width (* 8 store)))
                      (,narrow ,scratch r width)
                      (setq v ,scratch))
                    (rec-ctx-access store 0 v off)))
            ;; the register is the slot's value whole: a read right after it takes the register
            (when (and (= fits 1) (< store 4))
              (setq *rec-store-end* *rec-pos* *rec-store-off* off *rec-store-size* store
                    *rec-store-src* v *rec-store-index* *rec-insn-index*))
            (when (and (= off *rec-br-capture*) ,(if narrow-mem `(= width (* 8 store)) t)) (rec-emit-br-keep v))
            (when (= off (rec-npc-off)) (setq *rec-npc-set* 1))))
      nil)

    (defun rec-state-out (off width r)
      "store the low WIDTH bits with zeros above them in the slot, unless all its tracked bits are dead"
      (declare (type u32 off) (type u8 width r))
      (rec-state-out-1 off width r 0))

    (defun rec-state-out-fits (off width r)
      "REC-STATE-OUT of a register that holds WIDTH bits and nothing above them (gen.lisp's PLAN-UWIDTH shows it)"
      (declare (type u32 off) (type u8 width r))
      (rec-state-out-1 off width r 1))

    ,@(unless custom-field
        `((defun rec-state-field-out (off pos width r bit)
            "insert the low WIDTH bits, unless the field is dead"
            (declare (type u32 off) (type u8 pos width r bit) (ignore bit))
            (let ((mask (wrap 32 (ash (- (ash 1 width) 1) pos))))
              (declare (type u64 mask))
              (if (rec-field-dead-p off (wrap 32 mask))
                  (setq *rec-field-dead* (+ *rec-field-dead* 1))
                  (progn
                    (when (rec-track-p off) (setq *rec-field-commits* (+ *rec-field-commits* 1)))
                    (rec-ctx-access 4 1 ,other off)
                    (,insert ,other r pos width)
                    (rec-ctx-access 4 0 ,other off))))
            nil)))

    ,@(unless custom-imm
        `((defun rec-store-state-imm (off width imm)
            "store IMM in a byte, halfword or word of guest state without taking a temporary"
            (declare (type u32 off imm) (type u8 width))
            (rec-mov-imm ,other imm)
            (rec-ctx-access (rec-slot-bytes width) 0 ,other off))))

    ,@(unless custom-u64
        `((defun rec-store-u64 (off v)
            "[context + OFF] = V, through the scratch register"
            (declare (type u32 off) (type u64 v))
            (rec-mov-imm ,scratch v)
            (rec-ctx-access 8 0 ,scratch off))))

    (defun rec-store-pc (off v)
      "the guest's pc or npc at [context + OFF] = V, at its width"
      (declare (type u32 off) (type u64 v))
      (if (= *rec-pc-bytes* 8)
          (rec-store-u64 off v)
          (let ((bits (wrap 8 (ash *rec-pc-bytes* 3))))
            (declare (type u8 bits))
            (rec-store-state-imm off bits (wrap 32 v)))))

    (defun rec-store-next-pc (r)
      "store the delayed PC without marking the block's main path as writing NPC on a side exit"
      (declare (type u8 r))
      (rec-ctx-access *rec-pc-bytes* 0 r (rec-npc-off)))

    (defun rec-load-npc (r)
      "load [context + npc] into host GPR R at *rec-pc-bytes* (capped to host word width, endian-aware)"
      (declare (type u8 r))
      (if (and (= (rec-word-bytes) 4) (= *rec-pc-bytes* 8))
          (rec-ctx-access 4 1 r (if (rec-host-be-p) (+ (rec-npc-off) 4) (rec-npc-off)))
          (rec-ctx-access *rec-pc-bytes* 1 r (rec-npc-off))))

    (defun rec-load-npc-u32 (r)
      "zero-extending 32-bit load of low 32 bits of [context + npc] into host GPR R (endian-aware)"
      (declare (type u8 r))
      (,access 4 1 r (if (and (= *rec-pc-bytes* 8) (rec-host-be-p)) (+ (rec-npc-off) 4) (rec-npc-off))))

    (defun rec-copy-npc-to-pc ()
      "pc = npc in the state (after a native branch, or a call that left the block)"
      (if (and (= (rec-word-bytes) 4) (= *rec-pc-bytes* 8))
          ;; copy high word first so OTHER finishes holding npc_lo (endian-aware on 32-bit LE and BE hosts)
          (let ((hi-n (if (rec-host-be-p) (rec-npc-off) (+ (rec-npc-off) 4)))
                (hi-p (if (rec-host-be-p) (rec-pc-off) (+ (rec-pc-off) 4)))
                (lo-n (if (rec-host-be-p) (+ (rec-npc-off) 4) (rec-npc-off)))
                (lo-p (if (rec-host-be-p) (+ (rec-pc-off) 4) (rec-pc-off))))
            (declare (type u32 hi-n hi-p lo-n lo-p))
            (rec-ctx-access 4 1 ,other hi-n)
            (rec-ctx-access 4 0 ,other hi-p)
            (rec-ctx-access 4 1 ,other lo-n)
            (rec-ctx-access 4 0 ,other lo-p))
          (progn (rec-ctx-access *rec-pc-bytes* 1 ,other (rec-npc-off))
                 (rec-ctx-access *rec-pc-bytes* 0 ,other (rec-pc-off)))))

    (defun rec-spill-gpr-store (r off)
      "store 64-bit GPR R to spill slot at [context + OFF]"
      (declare (type u8 r) (type u32 off))
      (rec-ctx-access 8 0 r off))

    (defun rec-spill-gpr-load (r off)
      "load 64-bit GPR R from spill slot at [context + OFF]"
      (declare (type u8 r) (type u32 off))
      (rec-ctx-access 8 1 r off))

    (defun rec-spill-gpr-in (slot)
      "allocate a fresh temp and load 64-bit value from guest spill slot SLOT (8-byte index)"
      (declare (type u8 slot))
      (let ((r (rec-temp)))
        (declare (type u8 r))
        (rec-spill-gpr-load r (+ *rec-spill-base* (ash slot 3)))
        r))

    (defun rec-emit-atomic-step (op wc rd ra rb)
      "run rec-aot-emit-atomic OP/WC with *rec-gpr-base* temporarily pointed at *rec-spill-base* (8-byte slots)"
      (declare (type u8 op wc rd ra rb))
      (let ((sb *rec-gpr-base*) (ss *rec-gpr-stride*) (sby *rec-gpr-bytes*))
        (declare (type u32 sb) (type u8 ss sby))
        (setq *rec-gpr-base* *rec-spill-base* *rec-gpr-stride* 8 *rec-gpr-bytes* 8)
        (rec-aot-emit-atomic op wc rd ra rb)
        (setq *rec-gpr-base* sb *rec-gpr-stride* ss *rec-gpr-bytes* sby))
      nil)

    (defun rec-emit-atomic-mem (op wc cond-r addr-r old-r new-r)
      "emit host-neutral atomic memory operation OP (#x24=:cas, #x25=:add, #x26=:and, #x27=:or, #x28=:xor, #x29=:swap)
       of width (8 << WC) at [membase + ADDR-R] via rec-aot-emit-atomic and the guest spill area.
       When COND-R /= +no-reg+ and COND-R = 0, skips memory access and leaves 0 in *REC-CALL-RESULT*;
       otherwise runs the atomic op and leaves the zero-extended previous memory value in *REC-CALL-RESULT*."
      (declare (type u8 op wc cond-r addr-r old-r new-r))
      (let ((base *rec-spill-base*))
        (declare (type u32 base))
        (rec-spill-gpr-store addr-r base)
        (when (/= old-r +no-reg+) (rec-spill-gpr-store old-r (+ base 8)))
        (rec-spill-gpr-store new-r (+ base 16))
        (rec-temp-free new-r cond-r)
        (when (/= old-r +no-reg+) (rec-temp-free old-r cond-r))
        (rec-temp-free addr-r cond-r)
        (setq *rec-blk-inline-flush* 1)
        (rec-flush-dirty)
        (if (/= cond-r +no-reg+)
            (let ((res (rec-temp)))
              (declare (type u8 res))
              (rec-mov-imm res 0)
              (let ((skip (rec-cond-skip cond-r)))
                (declare (type u32 skip))
                (rec-temp-free cond-r +no-reg+)
                (rec-emit-atomic-step op wc 1 0 2)
                (rec-spill-gpr-load res (+ base 8))
                (rec-load-hot)
                (rec-patch-rel32 skip))
              (setq *rec-call-result* res))
            (progn
              (rec-emit-atomic-step op wc 1 0 2)
              (let ((res (rec-temp)))
                (declare (type u8 res))
                (rec-spill-gpr-load res (+ base 8))
                (rec-load-hot)
                (setq *rec-call-result* res)))))
      nil)

    (defun rec-emit-cas-mem (wc cond-r addr-r old-r new-r)
      "emit guarded host-neutral atomic compare-and-swap via rec-emit-atomic-mem (#x24)"
      (declare (type u8 wc cond-r addr-r old-r new-r))
      (rec-emit-atomic-mem #x24 wc cond-r addr-r old-r new-r))))

(defmacro rec-abi-extra-arg-case (k)
  "dispatch on K (0..4) to the (K+1)-th integer argument register of DEFABI (after arg0 = cpu)"
  (let ((rest (cdr (abi-arg-numbers (host-abi)))))
    (if (null rest)
        0
        `(case ,k
           ,@(loop for r in (butlast rest) for idx from 0 collect `(,idx ,r))
           (t ,(car (last rest)))))))

(defun rec-sysv-arg-reg (k)
  "the host ABI integer register number for call argument K after cpu in arg0 (DEFABI :args)"
  (declare (type u8 k) (ignorable k))
  (rec-abi-extra-arg-case k))

(defmacro define-rec-self-loop-backedge (&key cmp-npc-ne load-chain cmp-left-lt credit)
  "Host-neutral intra-block self-loop fast back-edge (emitted before rec-flush-dirty):
   picks two free non-alias scratch registers s0/s1, checks NPC == *REC-BLK-START-PC*
   (when 2-way) and chain->left >= 2*cost, credits (total += n, left -= cost, native += n),
   flushes dirty write-first hot GPRs (preserving iter-2+ fault-map recovery), and jumps
   straight to *REC-LOOP-BODY* with all hot GPR and vector aliases live in host registers."
  `(progn
     (defun rec-emit-self-loop-backedge (n cost)
       (declare (type u32 n cost))
       (let ((s0 +no-reg+) (s1 +no-reg+)
             (blocked (logior *rec-reserved* *rec-alias-scratch*))
             (need (if (> *rec-sl-max-cost* cost) (+ cost *rec-sl-max-cost*) (* 2 cost)))
             (not-self 0) (short 0))
         (declare (type u8 s0 s1) (type u32 blocked need not-self short) (ignorable need))
         (dotimes (k +rec-nscratch+)
           (unless (logbitp k blocked)
             (let ((r (aref *rec-scratch* k)))
               (declare (type u8 r))
               (cond ((= s0 +no-reg+) (setq s0 r))
                     ((= s1 +no-reg+) (setq s1 r))))))
         (when (and (/= s0 +no-reg+) (/= s1 +no-reg+))
           (when (and (= *rec-npc-set* 1) (= *rec-exit-ntargets* 2))
             (setq not-self ,cmp-npc-ne))
           ,load-chain
           (setq short ,cmp-left-lt)
           ,credit
           (let ((ld 0))
             (declare (type u64 ld))
             (dotimes (g *rec-gprs-held*)
               (let ((r (aref *rec-alias* g)))
                 (declare (type u8 r))
                 (when (/= r +no-reg+)
                   (let ((slot (rec-alias-slot r)))
                     (declare (type u8 slot))
                     (when (logbitp slot *rec-dirty*)
                       (if (= (aref *rec-gpr-first* g) 2)
                           (rec-store-gpr g r)
                           (setq ld (logior ld (ash (the u64 1) slot)))))))))
             (setq *rec-blk-loop-dirty* (logior *rec-blk-loop-dirty* ld)
                   *rec-blk-loop-vdirty* (logior *rec-blk-loop-vdirty* (rec-vdirty-read-first))))
           (rec-vflush-write-first)
           (rec-emit-jmp *rec-loop-body*)
           (unless (= not-self 0) (rec-patch-rel32 not-self))
           (rec-patch-rel32 short)
           (setq *rec-blk-self-loop* 1)))
       nil)

     (defun rec-emit-fused-self-loop-backedge (n cost invert)
       "Host-neutral fused self-loop back-edge using REC-EMIT-FUSED-JCC directly -> (not-self | (short << 32)), or 0"
       (declare (type u32 n cost) (type u8 invert))
       (let ((s1 +no-reg+)
             (blocked (logior *rec-reserved* *rec-alias-scratch*))
             (need (if (> *rec-sl-max-cost* cost) (+ cost *rec-sl-max-cost*) (* 2 cost)))
             (not-self 0) (short 0))
         (declare (type u8 s1) (type u32 blocked need not-self short) (ignorable need))
         (dotimes (k +rec-nscratch+)
           (unless (logbitp k blocked)
             (let ((r (aref *rec-scratch* k)))
               (declare (type u8 r))
               (when (and (= s1 +no-reg+) (/= r *rec-fused-cond-reg*))
                 (setq s1 r)))))
         (if (= s1 +no-reg+)
             0
             (progn
               (setq not-self (rec-emit-fused-jcc invert))
               ,load-chain
               (setq short ,cmp-left-lt)
               ,credit
               (let ((ld 0))
                 (declare (type u64 ld))
                 (dotimes (g *rec-gprs-held*)
                   (let ((r (aref *rec-alias* g)))
                     (declare (type u8 r))
                     (when (/= r +no-reg+)
                       (let ((slot (rec-alias-slot r)))
                         (declare (type u8 slot))
                         (when (logbitp slot *rec-dirty*)
                           (if (= (aref *rec-gpr-first* g) 2)
                               (rec-store-gpr g r)
                               (setq ld (logior ld (ash (the u64 1) slot)))))))))
                 (setq *rec-blk-loop-dirty* (logior *rec-blk-loop-dirty* ld)
                       *rec-blk-loop-vdirty* (logior *rec-blk-loop-vdirty* (rec-vdirty-read-first))))
               (rec-vflush-write-first)
               (rec-emit-jmp *rec-loop-body*)
               (logior (the u64 not-self) (ash (the u64 short) 32))))))))

(defun rec-prologue-begin ()
  "reset block emission state, choose callee-saved registers, emit the early-exit epilogue at offset 0 -> entry offset.
   Ahead of time (*rec-aot* = 1) blocks share one cold epilogue at the end of .text instead of repeating it at 0."
  (setq *rec-pos* 0 *rec-dirty* 0 *rec-exit* 0 *rec-npc-set* 0 *rec-aot-nrel* 0 *rec-aot-ended* 0 *rec-eh-n* 0
        *rec-scold-n* 0 *rec-tcold-n* 0 *rec-fp-cur-word* *rec-fp-chain-word* *rec-pc-preloaded* 0
        *rec-br-capture* #xFFFFFFFF *rec-br-kept* 0 *rec-cell-imm* 0
        *rec-exit-probes* 0 *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0
        *rec-exit-kind* 0 *rec-exit-ret-pc* 0 *rec-delay-exit-kind* 0 *rec-delay-exit-ret-pc* 0
        *rec-fused-mode* 0 *rec-fused-jcc* 0 *rec-fused-inv* 0 *rec-fused-cond-reg* +no-reg+
        *rec-fused-taken* 0 *rec-fused-fall* 0
        *rec-blk-known* 0 *rec-blk-dual-direct* 0 *rec-blk-exit-n* 0 *rec-blk-exit-t0* 0 *rec-blk-exit-t1* 0
        *rec-blk-direct-jmp* +code-full+ *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+
        *rec-cell-imm2* 0 *rec-blk-direct-jmp2* +code-full+ *rec-blk-direct-miss2* 0 *rec-blk-direct-cmp2* +code-full+
        *rec-const-valid* 0 *rec-pred-uncond* 1
        *rec-store-end* 0 *rec-store-dead* 0
        *rec-blk-hook* 0 *rec-loop-body* 0 *rec-blk-self-loop* 0 *rec-blk-inline-flush* 0
        *rec-sl-reg* 0 *rec-sl-max-cost* 0
        *rec-blk-loop-dirty* 0 *rec-blk-loop-vdirty* 0 *rec-seed-ok-n* 0 *rec-entry-guard-n* 0)
  (rec-fm-begin)
  (rec-choose-saved)
  (when (= *rec-aot* 0)
    (rec-emit-epilogue))
  *rec-pos*)

(defun rec-prologue-finish (entry)
  "load hot aliases, emit entry facts, mark the AOT inner entry when in a function frame -> ENTRY"
  (declare (type u32 entry))
  (if (= *rec-aot-frame* 1) (rec-aot-load-hot-entry) (rec-load-hot-entry))
  (rec-emit-entry-facts)
  (setq *rec-loop-body* *rec-pos* *rec-store-end* 0 *rec-store-dead* 0)
  ;; a block of an ahead-of-time function's frame is entered here from the function's other blocks, which
  ;; may have written any alias: each is stored at an exit (aot.lisp)
  (when (= *rec-aot-frame* 1)
    (setq *rec-aot-inner* *rec-pos* *rec-dirty* (1- (ash 1 (+ *rec-nalias* *rec-aot-extra-n*)))))
  entry)

(defun rec-sched-exit (n)
  "leave a scheduled-frame block returning N"
  (declare (type u32 n))
  (rec-exit-with n)
  nil)

(defmacro emit-rec-two-way-link (&key begin zero-ret load-cell guard-byte step-inst load-pc
                                      load-entry-zero test-key epoch-prep epoch-page
                                      test-short emit-hit advance-way1 store-missed probe
                                      direct-cmp direct-jmp ras)
  "host-neutral 2-way inline block-chaining exit with optional single-target direct-jmp fast path,
   per-thread inline RAS/PIC (loaded from [chain + 56], zero C calls, zero ASLR pointers), and table probe."
  (let* ((r-chain (getf ras :chain))
         (r-cell  (getf ras :cell))
         (r-pc    (getf ras :pc))
         (r-entry (getf ras :entry))
         (r-tmp   (getf ras :tmp))
         (r-mem   (getf ras :mem))
         (r-bz    (getf ras :bz))
         (r-bne   (getf ras :bne))
         (r-addi  (getf ras :add-imm))
         (r-andi  (getf ras :and-imm))
         (r-add   (getf ras :add))
         (r-shl   (getf ras :shl))
         (r-shr   (getf ras :shr))
         (r-z64   (getf ras :zero64)))
    (flet ((probe-way (none other stale0 stale1 short check-known-p)
             `((setq ,none ,load-entry-zero)
               ,@(if check-known-p
                     `((unless (= *rec-link-known* 1)
                         (setq ,other ,test-key)))
                     `((setq ,other ,test-key)))
               (when (= *rec-cell-per-inst* 1)
                 ,epoch-prep
                 (setq ,stale0 (,epoch-page 20))
                 (setq ,stale1 (,epoch-page 21)))
               (setq ,short ,test-short)))
           (emit-ras-inc (word-idx)
             `((,r-mem 8 1 ,r-cell ,r-chain +rec-ras-chain-off+)
               (,r-mem 8 1 ,r-tmp ,r-cell (* 8 ,word-idx))
               (,r-addi ,r-tmp ,r-tmp 1)
               (,r-mem 8 0 ,r-tmp ,r-cell (* 8 ,word-idx)))))
      `(progn
         ,begin
         (when (= *rec-cell-now* +code-full+)
           ,zero-ret
           (rec-emit-jmp *rec-exit*)
           (return-from rec-emit-link nil))
         ;; Inline per-thread RAS push on :call exits (zero C calls, zero ASLR pointers; runs even on direct-jmp).
         ,@(when ras
             `((when (and (rec-ras-eligible-p)
                          (/= (logand *rec-exit-kind* +rec-exit-call+) 0))
                 (,r-mem 8 1 ,r-cell ,r-chain +rec-ras-chain-off+)
                 (let ((skip (,r-bz ,r-cell)))
                   (declare (type u32 skip))
                   (,r-mem 4 1 ,r-entry ,r-cell +rec-ras-top-off+)
                   (,r-addi ,r-entry ,r-entry 1)
                   (,r-andi ,r-entry ,r-entry +rec-ras-mask+)
                   (,r-mem 4 0 ,r-entry ,r-cell +rec-ras-top-off+)
                   (,r-shl ,r-entry ,r-entry 3)
                   (,r-add ,r-entry ,r-cell ,r-entry)
                   (rec-mov-imm ,r-tmp *rec-exit-ret-pc*)
                   (,r-mem 8 0 ,r-tmp ,r-entry +rec-ras-ring-off+)
                   (,r-mem 8 1 ,r-tmp ,r-cell (* 8 +rec-ras-pushes-word+))
                   (,r-addi ,r-tmp ,r-tmp 1)
                   (,r-mem 8 0 ,r-tmp ,r-cell (* 8 +rec-ras-pushes-word+))
                   (rec-patch-rel32 skip)))))
         ,@(when (and direct-cmp direct-jmp)
             `((when (and (= *rec-link-known* 1) (= *rec-blk-known* 1) (= *rec-cell-per-inst* 0)
                          (< *rec-chain-guard* 0) (rec-link-pc-only-p) (rec-link-budget-imm8-p))
                 (setq *rec-guard-own* (rec-emit-link-guard))
                 (unless (= *rec-guard-own* 0) (setq *rec-blk-guard* 1))
                 (let ((short0 ,direct-cmp) (jmp-end 0))
                   (declare (type u32 short0 jmp-end))
                   (setq jmp-end ,direct-jmp)
                   (setq *rec-blk-direct-miss* *rec-pos*)
                   (rec-patch-rel32 short0)
                   (rec-patch-rel32 jmp-end)
                   (unless (= *rec-guard-own* 0) (rec-patch-rel32 *rec-guard-own*))
                   (rec-cell-address ,load-cell)
                   (setq *rec-cell-imm* *rec-pos*)
                   ,store-missed
                   ,zero-ret
                   (rec-emit-jmp *rec-exit*)
                   (return-from rec-emit-link nil)))))
         (let ((guard 0) (none0 0) (other0 0) (stale0 0) (stale1 0) (short0 0) (hit 0)
               (none1 0) (other1 0) (stale10 0) (stale11 0) (short1 0) (ras-short 0)
               (ras-mode (cond
                           ((not (and (= *rec-link-known* 0) (rec-ras-eligible-p))) 0)
                           ((/= (logand *rec-exit-kind* +rec-exit-return+) 0) 1)
                           ((/= (logand *rec-exit-kind* +rec-exit-indirect+) 0) 2)
                           (t 0))))
           (declare (type u32 guard none0 other0 stale0 stale1 short0 hit none1 other1 stale10 stale11 short1 ras-short)
                    (type u8 ras-mode) (ignorable ras-mode ras-short))
           (when (>= *rec-chain-guard* 0)
             (setq *rec-guard-jump* ,guard-byte
                   guard *rec-guard-jump*))
           ;; Inline per-thread RAS pop+cache (:return, mode 1) or 1-entry PIC (:indirect, mode 2).
           ,@(when ras
               `((when (/= ras-mode 0)
                   ,@(when load-pc (list load-pc))
                   (,r-mem 8 1 ,r-cell ,r-chain +rec-ras-chain-off+)
                   (let ((ras-off (,r-bz ,r-cell)) (ras-mispred 0) (ras-none 0) (ras-other 0))
                     (declare (type u32 ras-off ras-mispred ras-none ras-other))
                     (if (= ras-mode 1)
                         (progn
                           (,r-mem 4 1 ,r-entry ,r-cell +rec-ras-top-off+)
                           (,r-addi ,r-tmp ,r-entry +rec-ras-mask+)
                           (,r-andi ,r-tmp ,r-tmp +rec-ras-mask+)
                           (,r-mem 4 0 ,r-tmp ,r-cell +rec-ras-top-off+)
                           (,r-shl ,r-entry ,r-entry 3)
                           (,r-add ,r-entry ,r-cell ,r-entry)
                           (,r-mem 8 1 ,r-tmp ,r-entry +rec-ras-ring-off+)
                           (,r-z64 ,r-entry +rec-ras-ring-off+)
                           (setq ras-mispred (,r-bne ,r-tmp ,r-pc))
                           (if (> (rec-slot-shift) 0)
                               (,r-shr ,r-tmp ,r-pc (rec-slot-shift))
                               (rec-mov ,r-tmp ,r-pc))
                           (,r-andi ,r-tmp ,r-tmp +rec-ras-cache-mask+)
                           (,r-shl ,r-tmp ,r-tmp 5)
                           (,r-addi ,r-cell ,r-cell +rec-ras-cache-off+)
                           (,r-add ,r-cell ,r-cell ,r-tmp))
                         (,r-addi ,r-cell ,r-cell +rec-ras-pic-off+))
                     (setq ras-none ,load-entry-zero)
                     (setq ras-other ,test-key)
                     (setq ras-short ,test-short)
                     (if (= ras-mode 1)
                         (progn ,@(emit-ras-inc '+rec-ras-hits-word+))
                         (progn ,@(emit-ras-inc '+rec-pic-hits-word+)))
                     ,emit-hit
                     (unless (= ras-mispred 0) (rec-patch-rel32 ras-mispred))
                     (rec-patch-rel32 ras-none)
                     (rec-patch-rel32 ras-other)
                     (if (= ras-mode 1)
                         (progn ,@(emit-ras-inc '+rec-ras-misses-word+))
                         (progn ,@(emit-ras-inc '+rec-pic-misses-word+)))
                     (rec-patch-rel32 ras-off)))))
           (rec-cell-address ,load-cell)
           (setq *rec-cell-imm* *rec-pos*)
           (when (= *rec-cell-per-inst* 1)
             ,step-inst)
           (setq *rec-guard-own* (rec-emit-link-guard))
           (unless (= *rec-guard-own* 0) (setq *rec-blk-guard* 1))
           ,@(when load-pc
               `((unless (or (= *rec-link-known* 1) ,(if ras '(/= ras-mode 0) nil))
                   ,load-pc)))
           ;; Way 0: at [cell + 0]
           ,@(probe-way 'none0 'other0 'stale0 'stale1 'short0 t)
           ;; hit: jump directly to target block's post-prologue chain entry
           (setq hit *rec-pos*)
           ,emit-hit
           ;; Way 1 (in the same 64-byte cache line, at [cell + 32]): checked when Way 0 held another pc
           (when (and (= *rec-link-ways* 2) (= *rec-link-known* 0))
             (rec-patch-rel32 other0)
             ,advance-way1
             ,@(probe-way 'none1 'other1 'stale10 'stale11 'short1 nil)
             (rec-emit-jmp hit))
           ;; the table probe: from the last way's other block, only for truly dynamic exits
           ,@(when probe
               `((when (and (= *rec-link-probe* 1) (= *rec-exit-varies* 1) (= *rec-link-known* 0)
                            (not (and (> *rec-exit-ntargets* 0) (<= *rec-exit-ntargets* *rec-link-ways*))))
                   (rec-patch-rel32 (if (= *rec-link-ways* 2) other1 other0))
                   (setq other1 0 other0 (if (= *rec-link-ways* 2) other0 0))
                   (setq *rec-exit-probes* 1)
                   ,probe)))
           (rec-patch-rel32 none0)
           (unless (= *rec-guard-own* 0) (rec-patch-rel32 *rec-guard-own*))
           (unless (= stale0 0) (rec-patch-rel32 stale0))
           (unless (= stale1 0) (rec-patch-rel32 stale1))
           (rec-patch-rel32 short0)
           (cond ((= *rec-link-known* 1) nil)
                 ((= *rec-link-ways* 2)
                  (rec-patch-rel32 none1)
                  (unless (= other1 0) (rec-patch-rel32 other1))
                  (unless (= stale10 0) (rec-patch-rel32 stale10))
                  (unless (= stale11 0) (rec-patch-rel32 stale11))
                  (rec-patch-rel32 short1))
                 (t (unless (= other0 0) (rec-patch-rel32 other0))))
           ,store-missed
           (unless (= guard 0) (rec-patch-rel32 guard))
           (unless (= ras-short 0) (rec-patch-rel32 ras-short))
           ,zero-ret
           (rec-emit-jmp *rec-exit*))))))

(defmacro define-rec-block-exit (result skip &optional ret-imm)
  (let ((set-ret (if ret-imm `(,ret-imm n) `(rec-mov-imm ,result n))))
    `(progn
      (defun rec-emit-skip ()
        "emit a forward unconditional jump and return its patch position for rec-patch-rel32"
        (,skip)
        *rec-pos*)

      ,@(if (fboundp 'rec-emit-cmp-u32-branch)
            `((defun rec-diamond-host-p () t)
              (defun rec-emit-npc-ge-u32 (imm)
                "zero-extend low 32 bits of [context + npc] into RESULT and branch forward when >= IMM -> patch pos"
                (declare (type u32 imm))
                (rec-load-npc-u32 ,result)
                (rec-emit-cmp-u32-branch ,result imm 1)))
            `((defun rec-diamond-host-p () nil)
              (defun rec-emit-npc-ge-u32 (imm)
                (declare (type u32 imm) (ignore imm))
                0)))

      ;; an ahead-of-time block's end, its pc stored (and after a native branch in the register rec-copy-npc-to-pc
      ;; loads it into): host-neutral aot.lisp redefines it; here, a return.
      (declaim (notinline rec-aot-end))
      (defun rec-aot-end (pc n)
        (declare (type u64 pc) (type u32 n) (ignore pc))
        ,set-ret
        (rec-emit-epilogue)
        nil)

      (defun rec-trap-flush-cold ()
        "emit deferred trap fallback stubs out of line (interpreter fallback path) before space cold stubs and pool"
        (when (> *rec-tcold-n* 0)
          (let ((n *rec-tcold-n*)
                (prev-on *rec-tcold-on*)
                (saved-pc *rec-insn-pc*) (saved-idx *rec-insn-index*)
                (saved-word *rec-insn-word*) (saved-nb *rec-native-before*))
            (declare (type u32 n saved-idx saved-nb) (type u8 prev-on) (type u64 saved-pc saved-word))
            (setq *rec-tcold-n* 0 *rec-tcold-on* 0)
            (rec-seed-clear)
            (dotimes (k n)
              (rec-patch-rel32 (aref *rec-tcold-jmp* k))
              (setq *rec-dirty* (if (= *rec-blk-self-loop* 1)
                                    (logior (aref *rec-tcold-dirty* k) *rec-blk-loop-dirty*)
                                    (aref *rec-tcold-dirty* k))
                    *rec-vdirty* (if (= *rec-blk-self-loop* 1)
                                     (logior (aref *rec-tcold-vdirty* k) *rec-blk-loop-vdirty*)
                                     (aref *rec-tcold-vdirty* k))
                    *rec-fp-cur-word* (aref *rec-tcold-pre-fp* k)
                    *rec-insn-pc* (aref *rec-tcold-pc* k)
                    *rec-insn-index* (aref *rec-tcold-idx* k)
                    *rec-native-before* (aref *rec-tcold-nbefore* k)
                    *rec-insn-word* (aref *rec-tcold-insn* k))
              (if (= (aref *rec-tcold-kind* k) 2)
                  (rec-emit-fallback (aref *rec-tcold-pc* k) (aref *rec-tcold-idx* k) (aref *rec-tcold-insn* k)
                                     (aref *rec-tcold-step* k) 1)
                  (progn
                    (rec-emit-fallback (aref *rec-tcold-pc* k) (aref *rec-tcold-idx* k) (aref *rec-tcold-insn* k)
                                       (aref *rec-tcold-step* k))
                    (rec-fp-ensure (aref *rec-tcold-post-fp* k))
                    (rec-emit-jmp (aref *rec-tcold-ret* k)))))
            (setq *rec-dirty* 0 *rec-vdirty* 0 *rec-tcold-on* prev-on
                  *rec-insn-pc* saved-pc *rec-insn-index* saved-idx
                  *rec-insn-word* saved-word *rec-native-before* saved-nb)))
        nil)

      ;; optional host hook for intra-block self-loop fast back-edge (emit.lisp):
      ;; default no-op on hosts that have not invoked DEFINE-REC-SELF-LOOP-BACKEDGE yet.
      (declaim (notinline rec-emit-self-loop-backedge))
      (defun rec-emit-self-loop-backedge (n cost)
        (declare (type u32 n cost) (ignore n cost))
        nil)

      (defun rec-self-loop-eligible-p (pc n done cost)
        "true when the current block is a clean chained self-loop whose back-edge can jump
         directly to *REC-LOOP-BODY* with hot GPR/vector aliases live in host registers"
        (declare (type u64 pc) (type u32 n cost))
        (and (= *rec-chain* 1)
             (= *rec-aot* 0)
             (= *rec-aot-frame* 0)
             (= *rec-prefix-exit* 0)
             (= *rec-chain-guard* -1)
             (= *rec-link-ctx-off* -1)
             (= *rec-held-host* 0)
             (= *rec-blk-idiom* 0)
             (= *rec-blk-devirt* 0)
             (= *rec-blk-hook* 0)
             (= *rec-blk-inline-flush* 0)
             (/= *rec-cell-now* +code-full+)
             (or (= *rec-pc-bytes* 4) (= *rec-pc-bytes* 8))
             (rec-link-pc-only-p)
             (= (rec-link-guard-regs) 0)
             (rec-self-loop-guest-ok-p)
             (not done)
             (> *rec-loop-body* 0)
             (<= (+ *rec-pos* 80 (* 8 (+ *rec-nalias* +rec-nscratch+)) (* 12 *rec-valias-n*)) *rec-code-limit*)
             (> n 0)
             (> cost 0)
             (< cost #x40000000)
             (= *rec-native-before* n)
             (= *rec-fp-cur-word* *rec-fp-chain-word*)
             (or (and (= *rec-npc-set* 1)
                      (or (and (= *rec-exit-ntargets* 1) (= *rec-exit-target0* *rec-blk-start-pc*))
                          (and (= *rec-exit-ntargets* 2)
                               (or (= *rec-exit-target0* *rec-blk-start-pc*)
                                   (= *rec-exit-target1* *rec-blk-start-pc*)))))
                 (and (= *rec-npc-set* 0) (= pc *rec-blk-start-pc*)))))

      (defun rec-emit-end-exit (pc n done &optional (cost n))
        "the block's normal exit (without cold stubs or pool flush): store what was written, pc = npc = PC, N run"
        (declare (type u64 pc) (type u32 n cost))
        (when (= *rec-aot-ended* 1)
          (return-from rec-emit-end-exit nil))
        (let ((fused-const-p 0))
          (declare (type u8 fused-const-p))
        (when (or (= *rec-fused-mode* 2) (= *rec-fused-mode* 3))
          (let ((tgt (if (= *rec-fused-mode* 2) *rec-fused-taken* *rec-fused-fall*)))
            (declare (type u64 tgt))
            (setq *rec-fused-mode* 0 *rec-npc-set* 1 fused-const-p 1)
            (rec-note-exit-1 tgt)))
        (let ((fused-dyn (or (= *rec-fused-mode* 1) (= *rec-fused-mode* 4)))
              (dual-ok ,(if (rec-i386-p)
                            nil
                            '(and (= *rec-chain* 1) (= *rec-aot* 0) (not (rec-aot-cache-recording-p))
                                  (not done) (= *rec-npc-set* 1)
                                  (/= *rec-cell-now* +code-full+)
                                  (= *rec-exit-ntargets* 2)
                                  (/= *rec-exit-target0* *rec-exit-target1*)
                                  (= *rec-reg-secondary* 0) (= *rec-link-known* 0)
                                  (= *rec-cell-per-inst* 0) (< *rec-chain-guard* 0)
                                  (= *rec-link-ways* 2)
                                  (rec-diamond-host-p) (rec-link-pc-only-p) (rec-link-budget-imm8-p)))))
          (when fused-dyn
            (when (and (rec-self-loop-eligible-p pc n done cost) dual-ok
                       (<= (+ *rec-pos* 220 (* 16 (+ *rec-nalias* +rec-nscratch+)) (* 24 *rec-valias-n*))
                           *rec-code-limit*))
              (let* ((self-is-taken (= *rec-fused-taken* *rec-blk-start-pc*))
                     (self-pc *rec-blk-start-pc*)
                     (other-pc (if self-is-taken *rec-fused-fall* *rec-fused-taken*))
                     (d0 *rec-dirty*) (vd0 *rec-vdirty*))
                (declare (type u64 self-pc other-pc) (type u64 d0) (type u32 vd0))
                (let* ((pair (rec-emit-fused-self-loop-backedge n cost (if self-is-taken 1 0)))
                       (not-self (the u32 (logand pair #xFFFFFFFF)))
                       (short (the u32 (ash pair -32))))
                  (declare (type u64 pair) (type u32 not-self short))
                  (when (/= short 0)
                    (let ((c0 *rec-cell-now*) (cimm0 0) (djmp0 +code-full+) (dmiss0 0) (dcmp0 +code-full+))
                      (declare (type u32 c0 cimm0 djmp0 dmiss0 dcmp0))
                      (setq *rec-fused-mode* 0 *rec-blk-self-loop* 1 *rec-exit-varies* 1)
                      (rec-patch-rel32 not-self)
                      (setq *rec-dirty* d0 *rec-vdirty* vd0)
                      (when (= *rec-sl-reg* 1) (rec-mark-all-dirty))
                      (unless (= *rec-aot-frame* 1) (rec-flush-dirty))
                      ;; Arm 0 (other-pc -> cell)
                      (rec-store-pc (rec-pc-off) other-pc)
                      (rec-store-pc (rec-npc-off) other-pc)
                      (rec-npc-sync other-pc)
                      (setq *rec-link-known* 1 *rec-blk-known* 1)
                      (rec-emit-link n cost)
                      (setq cimm0 *rec-cell-imm* djmp0 *rec-blk-direct-jmp*
                            dmiss0 *rec-blk-direct-miss* dcmp0 *rec-blk-direct-cmp*)
                      ;; Arm 1 (self-pc budget exhausted -> cell + 1)
                      (rec-patch-rel32 short)
                      (setq *rec-dirty* d0 *rec-vdirty* vd0)
                      (when (= *rec-sl-reg* 1) (rec-mark-all-dirty))
                      (unless (= *rec-aot-frame* 1) (rec-flush-dirty))
                      (rec-store-pc (rec-pc-off) self-pc)
                      (rec-store-pc (rec-npc-off) self-pc)
                      (rec-npc-sync self-pc)
                      (setq *rec-cell-now* (if (= c0 +code-full+) +code-full+ (+ c0 1))
                            *rec-cell-imm* 0 *rec-blk-direct-jmp* +code-full+
                            *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+)
                      (rec-emit-link n cost)
                      (setq *rec-cell-imm2* *rec-cell-imm* *rec-blk-direct-jmp2* *rec-blk-direct-jmp*
                            *rec-blk-direct-miss2* *rec-blk-direct-miss* *rec-blk-direct-cmp2* *rec-blk-direct-cmp*
                            *rec-cell-now* c0 *rec-cell-imm* cimm0 *rec-blk-direct-jmp* djmp0
                            *rec-blk-direct-miss* dmiss0 *rec-blk-direct-cmp* dcmp0
                            *rec-link-known* 0 *rec-blk-known* 0 *rec-blk-dual-direct* 1
                            *rec-blk-exit-n* 2 *rec-blk-exit-t0* other-pc *rec-blk-exit-t1* self-pc))
                    (return-from rec-emit-end-exit nil)))))
            (when (rec-self-loop-eligible-p pc n done cost)
              ;; Non-dual-direct self-loop: materialize npc via host jcc before back-edge
              (let ((br (rec-emit-fused-jcc 0)) (skip 0))
                (declare (type u32 br skip))
                (setq *rec-fused-mode* 0)
                (rec-store-pc (rec-npc-off) *rec-fused-fall*)
                (setq skip (rec-emit-skip))
                (rec-patch-rel32 br)
                (rec-store-pc (rec-npc-off) *rec-fused-taken*)
                (rec-patch-rel32 skip))
              (setq fused-dyn nil)))
          (when fused-dyn
            (when (and (= *rec-sl-reg* 1) (= *rec-blk-self-loop* 1))
              (rec-mark-all-dirty))
            (unless (= *rec-aot-frame* 1)
              (rec-flush-dirty))
            (setq *rec-exit-varies* 1)
            (when dual-ok
              (let ((c0 *rec-cell-now*)
                    (br (rec-emit-fused-jcc 0))
                    (cimm0 0) (djmp0 +code-full+) (dmiss0 0) (dcmp0 +code-full+))
                (declare (type u32 c0 br cimm0 djmp0 dmiss0 dcmp0))
                (setq *rec-fused-mode* 0)
                ;; Arm 0 (fallthrough -> cell)
                (rec-store-pc (rec-pc-off) *rec-fused-fall*)
                (rec-store-pc (rec-npc-off) *rec-fused-fall*)
                (rec-npc-sync *rec-fused-fall*)
                (setq *rec-link-known* 1 *rec-blk-known* 1)
                (rec-emit-link n cost)
                (setq cimm0 *rec-cell-imm* djmp0 *rec-blk-direct-jmp*
                      dmiss0 *rec-blk-direct-miss* dcmp0 *rec-blk-direct-cmp*)
                ;; Arm 1 (taken -> cell + 1)
                (rec-patch-rel32 br)
                (rec-store-pc (rec-pc-off) *rec-fused-taken*)
                (rec-store-pc (rec-npc-off) *rec-fused-taken*)
                (rec-npc-sync *rec-fused-taken*)
                (setq *rec-cell-now* (if (= c0 +code-full+) +code-full+ (+ c0 1))
                      *rec-cell-imm* 0 *rec-blk-direct-jmp* +code-full+
                      *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+)
                (rec-emit-link n cost)
                (setq *rec-cell-imm2* *rec-cell-imm* *rec-blk-direct-jmp2* *rec-blk-direct-jmp*
                      *rec-blk-direct-miss2* *rec-blk-direct-miss* *rec-blk-direct-cmp2* *rec-blk-direct-cmp*
                      *rec-cell-now* c0 *rec-cell-imm* cimm0 *rec-blk-direct-jmp* djmp0
                      *rec-blk-direct-miss* dmiss0 *rec-blk-direct-cmp* dcmp0
                      *rec-link-known* 0 *rec-blk-known* 0 *rec-blk-dual-direct* 1
                      *rec-blk-exit-n* 2 *rec-blk-exit-t0* *rec-fused-fall* *rec-blk-exit-t1* *rec-fused-taken*))
              (return-from rec-emit-end-exit nil))
            ;; General / unchained / keyed exit: store pc and npc directly via host jcc (0 guest flag loads)
            (let ((br (rec-emit-fused-jcc 0)) (skip 0))
              (declare (type u32 br skip))
              (setq *rec-fused-mode* 0)
              (rec-store-pc (rec-pc-off) *rec-fused-fall*)
              (rec-store-pc (rec-npc-off) *rec-fused-fall*)
              (rec-npc-sync *rec-fused-fall*)
              (setq skip (rec-emit-skip))
              (rec-patch-rel32 br)
              (rec-store-pc (rec-pc-off) *rec-fused-taken*)
              (rec-store-pc (rec-npc-off) *rec-fused-taken*)
              (rec-npc-sync *rec-fused-taken*)
              (rec-patch-rel32 skip)
              (setq done t)))
          (unless fused-dyn
            (rec-fp-restore-chain)
            (when (rec-self-loop-eligible-p pc n done cost)
              (rec-emit-self-loop-backedge n cost))
            (when (and (= *rec-sl-reg* 1) (= *rec-blk-self-loop* 1))
              (rec-mark-all-dirty))
            (unless (= *rec-aot-frame* 1)
              (rec-flush-dirty))
            (when (and (not done) (= *rec-npc-set* 0))
              (rec-note-exit-1 pc))
            (setq *rec-exit-varies* (if (or done (= *rec-npc-set* 1)) 1 0))
            ;; Dual-exit direct-jmp chaining for 2-target conditional branches (same upper-32 4 GiB segment):
            ;; splits npc into lo (cell) vs hi (cell+1) via rec-emit-npc-ge-u32, eliminating rec-copy-npc-to-pc,
            ;; PC reload STLF stall, link-cell key/len loads, and indirect jmp rax.
            ,@(unless (rec-i386-p)
                '((when (and dual-ok
                             (= (ash *rec-exit-target0* -32) (ash *rec-exit-target1* -32)))
                    (let* ((t0 *rec-exit-target0*)
                           (t1 *rec-exit-target1*)
                           (lo (if (< t0 t1) t0 t1))
                           (hi (if (< t0 t1) t1 t0))
                           (c0 *rec-cell-now*)
                           (br 0)
                           (cimm0 0) (djmp0 +code-full+) (dmiss0 0) (dcmp0 +code-full+))
                      (declare (type u64 t0 t1 lo hi)
                               (type u32 c0 br cimm0 djmp0 dmiss0 dcmp0))
                      (rec-fp-restore-chain)
                      (setq br (rec-emit-npc-ge-u32 (wrap 32 hi)))
                      ;; Arm 0 (npc == lo -> cell)
                      (rec-store-pc (rec-pc-off) lo)
                      (setq *rec-link-known* 1 *rec-blk-known* 1)
                      (rec-emit-link n cost)
                      (setq cimm0 *rec-cell-imm*
                            djmp0 *rec-blk-direct-jmp*
                            dmiss0 *rec-blk-direct-miss*
                            dcmp0 *rec-blk-direct-cmp*)
                      ;; Arm 1 (npc == hi -> cell + 1)
                      (rec-patch-rel32 br)
                      (rec-store-pc (rec-pc-off) hi)
                      (setq *rec-cell-now* (if (= c0 +code-full+) +code-full+ (+ c0 1))
                            *rec-cell-imm* 0
                            *rec-blk-direct-jmp* +code-full+
                            *rec-blk-direct-miss* 0
                            *rec-blk-direct-cmp* +code-full+)
                      (rec-emit-link n cost)
                      (setq *rec-cell-imm2* *rec-cell-imm*
                            *rec-blk-direct-jmp2* *rec-blk-direct-jmp*
                            *rec-blk-direct-miss2* *rec-blk-direct-miss*
                            *rec-blk-direct-cmp2* *rec-blk-direct-cmp*
                            *rec-cell-now* c0
                            *rec-cell-imm* cimm0
                            *rec-blk-direct-jmp* djmp0
                            *rec-blk-direct-miss* dmiss0
                            *rec-blk-direct-cmp* dcmp0
                            *rec-link-known* 0
                            *rec-blk-known* 0
                            *rec-blk-dual-direct* 1
                            *rec-blk-exit-n* 2
                            *rec-blk-exit-t0* lo
                            *rec-blk-exit-t1* hi))
                    (return-from rec-emit-end-exit nil))))))
        (cond (done nil)
              ((and (= *rec-npc-set* 0) (rec-aot-frame-pc-p pc)) nil)
              ((and (= *rec-npc-set* 1) (= *rec-exit-ntargets* 1))
               (rec-store-pc (rec-pc-off) *rec-exit-target0*)
               (when (= fused-const-p 1)
                 (rec-store-pc (rec-npc-off) *rec-exit-target0*)
                 (rec-npc-sync *rec-exit-target0*)))
              ((= *rec-npc-set* 1) (rec-copy-npc-to-pc))
              (t (rec-store-pc (rec-pc-off) pc)
                 (rec-store-pc (rec-npc-off) pc)
                 (rec-npc-sync pc)))
        (cond ((= *rec-chain* 1)
               (let ((auto-known ,(if (rec-i386-p)
                                      nil
                                      '(and (= *rec-reg-secondary* 0) (= *rec-link-known* 0)
                                            (= *rec-exit-ntargets* 1) (rec-link-pc-only-p)))))
                 (when (= *rec-link-known* 0)
                   (setq *rec-blk-exit-n* *rec-exit-ntargets*
                         *rec-blk-exit-t0* *rec-exit-target0*
                         *rec-blk-exit-t1* *rec-exit-target1*))
                 (when auto-known
                   (setq *rec-link-known* 1 *rec-blk-known* 1))
                 (rec-emit-link n cost)
                 (when auto-known
                   (setq *rec-link-known* 0))))
              ((= *rec-aot* 1) (rec-aot-end pc n))
              (t ,set-ret
                 (rec-emit-epilogue))))
        nil)

      (defun rec-fp-enter-dyn-ftz ()
        "emit inline test of ([ctx + *rec-fp-dyn-off*] & *rec-fp-dyn-bit*): load *rec-fp-dyn-word* when set"
        (let ((skip (rec-seed-check *rec-fp-dyn-off* *rec-fp-dyn-bit* *rec-fp-dyn-bit*)))
          (declare (type u32 skip))
          (rec-fp-mode-load *rec-fp-dyn-word*)
          (rec-patch-rel32 skip))
        nil)

      (defun rec-entry-guard (off &optional (mask #xFFFFFFFF) (expect 0))
        "the block runs only while ((u32 at [context + OFF]) & MASK) == EXPECT: tested where its links come in,
         before anything of it ran. Where it is not, the block is left with nothing run (REC-ENTRY-GUARD-FLUSH),
         and its guest says what is next. A loop inside the block goes back behind the test: nothing in a block
         may write the guarded bits, so REC-ENTRY-GUARD-OK-P holds for the whole block."
        (declare (type u32 off mask expect))
        (when (< *rec-entry-guard-n* +rec-entry-guard-max+)
          (let ((k *rec-entry-guard-n*))
            (declare (type u8 k))
            (setf (aref *rec-entry-guard-jmp* k) (rec-seed-check off mask expect)
                  (aref *rec-entry-guard-off* k) off
                  (aref *rec-entry-guard-mask* k) mask
                  (aref *rec-entry-guard-exp* k) (logand expect mask)
                  *rec-entry-guard-n* (+ k 1))
            (setq *rec-loop-body* *rec-pos* *rec-store-end* 0)))
        nil)

      (defun rec-entry-guard-flush ()
        "the way out of REC-ENTRY-GUARD's tests, behind the block: pc and npc are the block's start"
        (when (> *rec-entry-guard-n* 0)
          (dotimes (k *rec-entry-guard-n*)
            (rec-patch-rel32 (aref *rec-entry-guard-jmp* k)))
          (setq *rec-entry-guard-n* 0 *rec-dirty* 0 *rec-vdirty* 0 *rec-fp-cur-word* *rec-fp-chain-word*)
          (rec-store-pc (rec-pc-off) *rec-blk-start-pc*)
          (rec-store-pc (rec-npc-off) *rec-blk-start-pc*)
          (rec-exit-with 0))
        nil)

      (defun rec-emit-end-tail ()
        "flush remaining trap cold stubs, space-store cold stubs, and the block's constant pool"
        (rec-entry-guard-flush)
        (rec-trap-flush-cold)
        (rec-space-flush-cold)
        (rec-pool-flush)
        nil)

      (defun rec-emit-end (pc n done &optional (cost n))
        "the block's normal end: store what was written, pc = npc = PC, N run; after a native branch (it set npc),
         pc = npc; DONE true: the guest's glue wrote the pc. A linked block takes COST from its run's budget
         (rec-emit-link). An ahead-of-time block goes straight on to the block its next pc names (rec-aot-end,
         aot.lisp's host part); in a function's frame the aliases stay for its own blocks, and an instruction the
         object writes itself may have ended the block with its own jumps (*rec-aot-ended*)"
        (declare (type u64 pc) (type u32 n cost))
        (rec-emit-end-exit pc n done cost)
        (rec-emit-end-tail)
        nil)

      (defun rec-seed-join (slow insn step)
        "after a seeded variant's native code: a branch past the interpreter's way, that way (SLOW lands there; STEP is
         the entry of the guest's own interpreter for INSN), and the two joined"
        (declare (type u32 slow) (type u64 insn step))
        ;; the aliases the code wrote. A float home (tools/cbcaot/fpreg.lisp) was stored before the branch to SLOW, and
        ;; the slot of the one the instruction writes has its result by now: rec-aot-post-insn loads it from there
        (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0 *rec-aot-in-frame-store* 1)
        (rec-flush-dirty)
        (setq *rec-aot-in-frame-store* 0)
        (rec-fp-restore-chain)
        (,skip)
        (let ((done *rec-pos*) (kept *rec-br-kept*))
          (declare (type u32 done) (type u8 kept))
          (rec-patch-rel32 slow)
          (if (/= *rec-join-slow-restore* 0)
              (progn
                (setq *rec-join-slow-restore* 0
                      *rec-fp-cur-word* +rec-fp-dyn-ftz+)
                (rec-fp-restore-chain))
              (setq *rec-fp-cur-word* *rec-fp-chain-word*))
          (when (= *rec-slot-exit* 1)
            (rec-emit-slot-state)
            (setq *rec-no-sync* 1))
          (rec-emit-fallback *rec-insn-pc* *rec-insn-index* insn step)
          (when (= *rec-slot-exit* 1)
            (when (= *rec-chain* 1)
              (rec-emit-chain-add-native *rec-native-before*))
            (rec-exit-with (+ *rec-insn-index* 1))
            (setq *rec-br-kept* kept))
          (rec-fp-restore-chain)
          (rec-patch-rel32 done))
        nil))))

(defmacro define-rec-scalar-calls (arg0 arg1 arg2 result save restore continue-if-false continue-if-clear
                                   &key ret-imm insn-arg fallback-call fallback-patch fallback-chain
                                        chain-pos call-hook call-invoke call-chain)
  (let ((set-ret (if ret-imm `(,ret-imm n) `(rec-mov-imm ,result n)))
        (patch-fb (or fallback-patch 'rec-patch-rel32)))
    `(progn
      (defun rec-insn-arg (insn)
        "the guest instruction word in the second argument register"
        (declare (type u64 insn))
        ,(if insn-arg
             `(,insn-arg insn)
             `(rec-mov-imm ,arg1 (if (= *rec-insn-bytes* 8) insn (ldb (byte 32 0) insn)))))

      (defun rec-exit-with (n)
        "return the number of instructions run"
        (declare (type u32 n))
        (let ((saved-fp *rec-fp-cur-word*))
          (declare (type u32 saved-fp))
          (when (and (= *rec-aot* 0) (not (rec-fp-chain-own-p)) (/= saved-fp *rec-fp-chain-word*))
            (rec-fp-restore-chain))
          ,set-ret
          (if (= *rec-aot* 1)
              (rec-aot-emit-jump 0 6)
              (rec-emit-jmp *rec-exit*))
          (setq *rec-fp-cur-word* saved-fp))
        nil)

      (defun rec-emit-fallback (pc i insn step &optional (leave 0))
        "guest instruction I of the block (at PC, the word INSN) through the interpreter: the state made exact,
         the guest's step entry for INSN (at STEP, which every caller names: a machine has more than one CPU)
         called with the state and the word (and with *rec-step-pos* the instructions run before it); a nonzero
         C bool (or LEAVE /= 0) leaves the block with I + 1 run."
        (declare (type u64 pc step insn) (type u32 i) (type u8 leave))
        ;; an instruction an ahead-of-time object writes itself (aot.lisp): its own code instead
        (when (and (= *rec-aot* 1) (rec-aot-own-p insn))
          (return-from rec-emit-fallback (rec-aot-own pc i insn)))
        (when (and (= *rec-aot* 1) (rec-aot-edge pc insn))
          (return-from rec-emit-fallback nil))
        (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0 *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)
        (rec-clear-const-gpr)
        (rec-flush-dirty)
        (let ((saved-fp *rec-fp-cur-word*))
          (declare (type u32 saved-fp))
          (rec-fp-for-c)
          (rec-store-pc (rec-pc-off) pc)
          (if (= *rec-no-sync* 1)
              (setq *rec-no-sync* 0)
              (rec-npc-sync pc))
          ,(if fallback-call
               `(,fallback-call i insn step)
               `(progn
                  (rec-mov ,arg0 (rec-reg :context))
                  (rec-insn-arg insn)
                  (when (= *rec-step-pos* 1)
                    ,(if chain-pos
                         `(if (= *rec-chain* 1) (,chain-pos ,arg2 i) (rec-mov-imm ,arg2 i))
                         `(rec-mov-imm ,arg2 i)))
                  (rec-emit-entry-call step 0)))
          (if (/= leave 0)
              (progn
                ,@(when fallback-chain
                    '((when (= *rec-chain* 1) (rec-emit-chain-add-native *rec-native-before*))))
                (rec-exit-with (1+ i)))
              (progn
                (let ((cont (,continue-if-false)))
                  (declare (type u32 cont))
                  ,@(when fallback-chain
                      '((when (= *rec-chain* 1) (rec-emit-chain-add-native *rec-native-before*))))
                  (rec-exit-with (1+ i))
                  (,patch-fb cont))
                ;; the instruction may have written any guest register
                (rec-load-hot)
                (rec-fp-after-c-to saved-fp))))
        nil)

      (defun rec-emit-io-read-call (addr-reg dst-reg pos-reg entry i)
        "call ENTRY(cpu, addr, pos) -> u64 result in DST-REG, preserving aliases across caller-saved alias regs"
        (declare (type u8 addr-reg dst-reg pos-reg) (type u64 entry) (type u32 i))
        (let ((saved-fp *rec-fp-cur-word*) (saved-dirty *rec-dirty*))
          (declare (type u32 saved-fp) (type u64 saved-dirty))
          (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0)
          (rec-flush-dirty)
          (rec-fp-for-c)
          ,(if chain-pos
               `(if (= *rec-chain* 1) (,chain-pos pos-reg i) (rec-mov-imm pos-reg i))
               `(rec-mov-imm pos-reg i))
          (,save 2 addr-reg pos-reg 0 0 0)
          ,(if call-invoke
               `(,call-invoke entry 2)
               `(progn
                  (,restore 2)
                  (rec-mov ,arg0 (rec-reg :context))
                  (rec-emit-entry-call entry 1)))
          (rec-mov dst-reg ,result)
          (rec-load-hot)
          (setq *rec-dirty* saved-dirty)
          (rec-fp-after-c-to saved-fp))
        nil)

      (defun rec-emit-io-write-call (addr-reg val-reg pos-reg entry pc i)
        "call ENTRY(cpu, addr, val, pos) -> C bool (nonzero: advance pc and leave block)"
        (declare (type u8 addr-reg val-reg pos-reg) (type u64 entry pc) (type u32 i))
        (let ((saved-fp *rec-fp-cur-word*) (saved-dirty *rec-dirty*))
          (declare (type u32 saved-fp) (type u64 saved-dirty))
          (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0)
          (rec-flush-dirty)
          (rec-fp-for-c)
          ,(if chain-pos
               `(if (= *rec-chain* 1) (,chain-pos pos-reg i) (rec-mov-imm pos-reg i))
               `(rec-mov-imm pos-reg i))
          (,save 3 addr-reg val-reg pos-reg 0 0)
          ,(if call-invoke
               `(,call-invoke entry 3)
               `(progn
                  (,restore 3)
                  (rec-mov ,arg0 (rec-reg :context))
                  (rec-emit-entry-call entry 1)))
          (let ((cont (,continue-if-false)) (go-dirty 0) (go-done 0))
            (declare (type u32 cont go-dirty go-done))
            (setq go-dirty (rec-emit-skip))
            (,patch-fb cont)
            (setq go-done (rec-emit-skip))
            (rec-patch-rel32 go-dirty)
            (rec-store-pc (rec-pc-off) (wrap 64 (+ pc *rec-insn-bytes*)))
            (rec-npc-sync (wrap 64 (+ pc *rec-insn-bytes*)))
            ,@(when fallback-chain
                '((when (= *rec-chain* 1) (rec-emit-chain-add-native *rec-native-before*))))
            (rec-exit-with (1+ i))
            (rec-patch-rel32 go-done))
          (rec-load-hot)
          (setq *rec-dirty* saved-dirty)
          (rec-fp-after-c-to saved-fp))
        nil)

      (defun rec-emit-unit-call (addr insn)
        "after the native code of the block's instruction *REC-INSN-INDEX*, INSN: the entry at ADDR with the word
         and the instructions of the run before it. The entry reads no pc, and no trace hook sees it."
        (declare (type u64 addr) (type u32 insn))
        (let ((w (rec-temp)) (p (rec-temp))
              (exact *rec-pc-exact*) (hook *rec-call-hook-on*))
          (declare (type u8 w p exact hook))
          (rec-mov-imm w insn)
          (rec-emit-place p)
          (setq *rec-pc-exact* 1 *rec-call-hook-on* 0)
          (rec-emit-call addr 0 0 0 2 w p 255 255 255 0)
          (setq *rec-pc-exact* exact *rec-call-hook-on* hook))
        nil)

      (defun rec-emit-place (r)
        "register R <- the instructions that the run has done before this one"
        (declare (type u8 r))
        ,(if chain-pos
             `(if (= *rec-chain* 1) (,chain-pos r *rec-insn-index*) (rec-mov-imm r *rec-insn-index*))
             `(rec-mov-imm r *rec-insn-index*))
        nil)

      (defun rec-emit-call (addr has-ret exit-off exit-mask nargs a0 a1 a2 a3 a4 place)
        "save arguments across the hook, call the entry and reload the aliases. PLACE: 1 more than the number of the
         argument that is the instruction's place in the run (DEFCALL's :PLACE), 0 for none"
        (declare (type u64 addr) (type u32 exit-off exit-mask) (type u8 has-ret nargs a0 a1 a2 a3 a4 place))
        (when (/= place 0) (rec-emit-place (rec-call-arg-reg (1- place) a0 a1 a2 a3 a4)))
        (setq *rec-blk-inline-flush* 1 *rec-seed-ok-n* 0)
        (rec-flush-dirty)
        (let ((saved-fp *rec-fp-cur-word*))
          (declare (type u32 saved-fp))
          (rec-fp-for-c)
          (,save nargs a0 a1 a2 a3 a4)
          (when (= *rec-pc-exact* 0)
            (rec-store-pc (rec-pc-off) *rec-insn-pc*)
            (rec-store-pc (rec-npc-off) (wrap 64 (+ *rec-insn-pc* *rec-insn-bytes*))))
          (when (/= *rec-call-hook-on* 0)
            ,(if call-hook
                 `(,call-hook nargs)
                 `(progn
                    (rec-mov ,arg0 (rec-reg :context))
                    (rec-insn-arg *rec-insn-word*)
                    (rec-emit-entry-call *rec-call-hook* 1))))
          ,(if call-invoke
               `(,call-invoke addr nargs)
               `(progn
                  (,restore nargs)
                  (rec-mov ,arg0 (rec-reg :context))
                  (rec-emit-entry-call addr 1)))
          (dotimes (k nargs)
            (rec-temp-free (rec-call-arg-reg k a0 a1 a2 a3 a4) +no-reg+))
          (when (= has-ret 1)
            (let ((res (rec-temp)))
              (declare (type u8 res))
              (rec-mov res ,result)
              (setq *rec-call-result* res)))
          (when (/= exit-mask 0)
            (let ((cont (,continue-if-clear exit-off exit-mask)))
              (declare (type u32 cont))
              (rec-copy-npc-to-pc)
              ,@(when call-chain
                  '((when (= *rec-chain* 1) (rec-emit-chain-add-native (+ *rec-native-before* 1)))))
              (rec-exit-with (+ *rec-insn-index* 1))
              (rec-patch-rel32 cont)))
          (rec-load-hot)
          (rec-fp-after-c-to saved-fp))
        nil))))

(defmacro emit-rec-aot-indirect-link (ctx-arg mem-arg &key range-check align-check load-entry-zero compute-target jump-target)
  "host-neutral inline dense-table AOT tail-jump (shared by emitx86, emita64, emitrv64, emitppc, etc.):
   bounds-checks npc against [base, base + 8*ncode), optionally checks alignment/high-bits, loads table[(npc - base) >> 3],
   checks entry /= 0, computes text + entry - 1, passes context/membase when ABI uses register args, pops frame,
   jumps to target, and patches past/odd/none."
  (let* ((args (abi-args (host-abi) :int))
         (has-membase (host-layer (rec-host-key) :membase)))
    `(let ((past ,range-check) ,@(when align-check `((odd 0))) (none 0))
       (declare (type u32 past ,@(when align-check `(odd)) none))
       ,@(when align-check `((setq odd ,align-check)))
       (setq none ,load-entry-zero)
       ,compute-target
       ,@(when args `((rec-mov ,ctx-arg (rec-reg :context))))
       ,@(when (and (second args) has-membase) `((when (= *rec-mem-flat* 0) (rec-mov ,mem-arg (rec-reg :membase)))))
       (rec-emit-pops)
       ,jump-target
       (rec-patch-rel32 past)
       ,@(when align-check `((rec-patch-rel32 odd)))
       (rec-patch-rel32 none))))

(defmacro define-rec-sched (&key (wrap 'progn) (wrap-u32 wrap) state-reg stack-reg mem-at acc tmp arg0 arg1 arg2
                                 imm64 imm32 load-mem store-mem add-u32 sub-u32 and-u32
                                 cmp-base-gt cmp-u8-ne cmp-u32-eq store-u8 store-u32 add-u64
                                 ring32-store ring32-load sat-sub-ge zero-acc)
  "host-neutral scheduled-frame block helpers (shared by emitx86 x86-64 and emita64):
   call1/call2/call3, copy16, store-acc64, store-base, copy-u32, ring32-idx/load/store,
   advance-pc, retire-pc, cmp/store/add/sat-sub."
  `(progn
     (defun rec-sched-store-acc64 (off)
       "slot64[state + OFF] = accumulator"
       (declare (type u32 off) (ignorable off))
       (,wrap (,store-mem 8 ,acc ,state-reg off))
       nil)

     (defun rec-sched-membase ()
       "the membase register = guest memory, which the frame keeps at [stack + MEM-AT] (rec-sched-frame-begin)"
       (when (= *rec-mem-flat* 0)
         (,wrap (,load-mem 8 (rec-reg :membase) ,stack-reg ,mem-at)))
       nil)

     (defun rec-sched-call1 (addr)
       "call entry at ADDR with (state)"
       (declare (type u64 addr) (ignorable addr))
       (,wrap (rec-mov ,arg0 ,state-reg)
              (rec-emit-entry-call addr 0))
       nil)

     (defun rec-sched-call2 (addr a1 a1-wide)
       "call entry at ADDR with (state, A1): A1 32 bits, or 64 with A1-WIDE 1"
       (declare (type u64 addr a1) (type u8 a1-wide) (ignorable addr a1 a1-wide))
       (,wrap (rec-mov ,arg0 ,state-reg)
              (if (= a1-wide 1)
                  (,imm64 ,arg1 a1)
                  (,imm32 ,arg1 (ldb (byte 32 0) a1)))
              (rec-emit-entry-call addr 0))
       nil)

     (defun rec-sched-call3 (addr a1 a2)
       "call entry at ADDR with (state, A1, A2) (both 64-bit)"
       (declare (type u64 addr a1 a2) (ignorable addr a1 a2))
       (,wrap (rec-mov ,arg0 ,state-reg)
              (,imm64 ,arg1 a1)
              (,imm64 ,arg2 a2)
              (rec-emit-entry-call addr 0))
       nil)

     (defun rec-sched-copy16 (from-stack from to-stack to)
       "copy 16 bytes between state (0) / frame scratch (1) offsets"
       (declare (type u8 from-stack to-stack) (type u32 from to) (ignorable from-stack from to-stack to))
       (,wrap (let ((fb (if (= from-stack 1) ,stack-reg ,state-reg))
                    (tb (if (= to-stack 1) ,stack-reg ,state-reg)))
                (declare (type u8 fb tb))
                (dotimes (h 2)
                  (,load-mem 8 ,acc fb (+ from (* 8 h)))
                  (,store-mem 8 ,acc tb (+ to (* 8 h))))))
       nil)

     (defun rec-sched-store-base (off k)
       "slot64[state + OFF] = base + K"
       (declare (type u32 off k))
       (rec-sched-load-base k)
       (rec-sched-store-acc64 off))

     (defun rec-sched-copy-u32 (src-off dst-off)
       "slot32[state + DST-OFF] = slot32[state + SRC-OFF]"
       (declare (type u32 src-off dst-off) (ignorable src-off dst-off))
       (,wrap (,load-mem 4 ,tmp ,state-reg src-off)
              (,store-mem 4 ,tmp ,state-reg dst-off))
       nil)

     (defun rec-sched-ring32-idx (k mask)
       "set ring index accumulator = (u32)(base + K) & MASK"
       (declare (type u32 k mask) (ignorable k mask))
       (,wrap (rec-sched-load-base k)
              (,and-u32 ,acc mask))
       nil)

     (defun rec-sched-advance-pc (npc-off tpc-off nnpc-off owed mask)
       "advance scheduled block PC slots by OWED 8-byte pairs, setting nnpc = npc + 8"
       (declare (type u32 npc-off tpc-off nnpc-off owed mask) (ignorable npc-off tpc-off nnpc-off owed mask))
       (,wrap (,load-mem 4 ,acc ,state-reg npc-off)
              (unless (= owed 0)
                (,add-u32 ,acc (* 8 owed))
                (,store-mem 4 ,acc ,state-reg npc-off)
                (,sub-u32 ,tmp ,acc 8)
                (,and-u32 ,tmp mask)
                (,store-mem 4 ,tmp ,state-reg tpc-off))
              (,add-u32 ,acc 8)
              (,store-mem 4 ,acc ,state-reg nnpc-off))
       nil)

     (defun rec-sched-retire-pc (npc-off tpc-off nnpc-off mask)
       "retire scheduled block PC slots: tpc = npc & MASK, npc = nnpc"
       (declare (type u32 npc-off tpc-off nnpc-off mask) (ignorable npc-off tpc-off nnpc-off mask))
       (,wrap (,load-mem 4 ,acc ,state-reg npc-off)
              (,and-u32 ,acc mask)
              (,load-mem 4 ,tmp ,state-reg nnpc-off)
              (,store-mem 4 ,acc ,state-reg tpc-off)
              (,store-mem 4 ,tmp ,state-reg npc-off))
       nil)

     (defun rec-sched-cmp-base-gt (off k)
       "branch out when slot64[state + OFF] > base + K (unsigned) -> patch"
       (declare (type u32 off k) (ignorable off k))
       (,wrap-u32 (rec-sched-load-base k) ,cmp-base-gt))

     (defun rec-sched-cmp-u8-ne (off imm)
       "branch out when slot8[state + OFF] != IMM -> patch"
       (declare (type u32 off) (type u8 imm) (ignorable off imm))
       (,wrap-u32 ,cmp-u8-ne))

     (defun rec-sched-cmp-u32-eq (off imm)
       "branch out when slot32[state + OFF] == IMM -> patch"
       (declare (type u32 off imm) (ignorable off imm))
       (,wrap-u32 ,cmp-u32-eq))

     (defun rec-sched-store-u8 (off imm)
       "slot8[state + OFF] = IMM"
       (declare (type u32 off) (type u8 imm) (ignorable off imm))
       (,wrap ,(or store-u8 `(progn (,imm32 ,acc imm) (,store-mem 1 ,acc ,state-reg off))))
       nil)

     (defun rec-sched-store-u32 (off imm)
       "slot32[state + OFF] = IMM"
       (declare (type u32 off imm) (ignorable off imm))
       (,wrap ,(or store-u32 `(progn (,imm32 ,acc imm) (,store-mem 4 ,acc ,state-reg off))))
       nil)

     (defun rec-sched-add-u64 (off imm)
       "slot64[state + OFF] += IMM"
       (declare (type u32 off imm) (ignorable off imm))
       (,wrap ,add-u64)
       nil)

     (defun rec-sched-ring32-store (src-off ring-off)
       "ring32[state + RING-OFF + 4 * idx] = slot32[state + SRC-OFF]"
       (declare (type u32 src-off ring-off) (ignorable src-off ring-off))
       (,wrap (,load-mem 4 ,tmp ,state-reg src-off) ,ring32-store)
       nil)

     (defun rec-sched-ring32-load (ring-off dst-off)
       "slot32[state + DST-OFF] = ring32[state + RING-OFF + 4 * idx]"
       (declare (type u32 ring-off dst-off) (ignorable ring-off dst-off))
       (,wrap ,ring32-load (,store-mem 4 ,tmp ,state-reg dst-off))
       nil)

     (defun rec-sched-sat-sub-u8 (off imm)
       "slot8[state + OFF] = max(0, slot8[state + OFF] - IMM)"
       (declare (type u32 off imm) (ignorable off imm))
       (,wrap (,load-mem 1 ,acc ,state-reg off)
              (let ((ok ,sat-sub-ge))
                (declare (type u32 ok))
                ,(or zero-acc `(,imm32 ,acc 0))
                (rec-patch-rel32 ok))
              (,store-mem 1 ,acc ,state-reg off))
       nil)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-field-key (f)
    (intern (symbol-name f) :keyword))

  (defun rec-form-word (encoder insn tile dest rd vals)
    "the encoder form (as code) of a form tile with its result register RD and its operands VALS (code), in the
     order of the tile's params"
    (let* ((fields (getf tile :fields))
           (by-field (loop for f in fields for v in vals collect (cons f v)))
           (args nil))
      ;; the tied first operand is the result register
      (loop for (f . v) in by-field
            unless (string= (symbol-name f) (symbol-name dest))
              do (unless (find (symbol-name f) (getf tile :exprs) :key (lambda (e) (symbol-name (car e))) :test #'string=)
                   ;; a field the tile names that the encoding has (a pseudo immediate, ROL's k, has none)
                   (when (find (symbol-name f) (insn-fields insn)
                               :key (lambda (x) (symbol-name (first x))) :test #'string=)
                     (setq args (list* v (rec-field-key f) args)))))
      ;; the fields that repeat the first of :same
      (let ((same (getf tile :same)))
        (dolist (f (rest same))
          (setq args (list* (cdr (assoc (first same) by-field)) (rec-field-key f) args))))
      ;; the fields computed from the immediates
      (dolist (e (getf tile :exprs))
        (setq args (list* (sublis by-field (cdr e)) (rec-field-key (car e)) args)))
      ;; the fixed fields
      (loop for (f . v) in (getf tile :fixed)
            do (setq args (list* v (rec-field-key f) args)))
      (let ((word `(,encoder ,(getf tile :insn) ,dest ,rd ,@(reverse args))))
        (if (getf tile :bits)
            `(logior (logand ,word ,(logandc2 #xFFFFFFFF (loop for (b . v) in (getf tile :bits) sum (ash 1 b))))
                     ,(loop for (b . v) in (getf tile :bits) sum (ash v b)))
            word))))

  (defun rec-scalar-leaf (x kind &optional (want 255))
    "the form and its type for a scalar plan leaf"
    (when (eq kind :v128) (error "no vector register for ~S" x))
    (values
     (case (and (consp x) (car x))
       (:reg `(rec-gpr-in ,(second x)))
       (:word `(rec-word-in ,(second x)))
       (:fpr `(rec-state-in (rec-fpr-off ,(second x)) 64))
       (:slot `(rec-state-in (rec-state-off ,(second x)) (rec-state-width ,(second x))))
       (:rf (unless (cddr x) (error "missing register index in ~S" x))
            `(rec-state-in (rec-file-off ,(second x) ,(third x)) (rec-file-width ,(second x))))
       (:call-result '(rec-call-result-in))
       (:spill-u64 `(rec-spill-gpr-in ,(second x)))
       (:held (second x)) ; a register of the form around it, pinned there
       (t (when (and (consp x) (keywordp (car x))) (error "no scalar emitter for ~S" x))
          (unless (eq kind :i64) (return-from rec-scalar-leaf (values `(wrap 64 ,x) 'u64)))
          (if (eql want 255)
              `(rec-const-in (wrap 64 ,x))
              `(rec-const-in-want (wrap 64 ,x) ,want))))
     'u8)))

(defmacro define-rec-scalar-host ()
  '(progn
    (eval-when (:compile-toplevel :load-toplevel :execute)
      (defconstant +rec-nvscratch+ 0 "the vector scratch registers (none)")
      (defconstant +rec-nvalias-extra+ 0 "the extra vector aliases (none)")
      (defconstant +rec-pool-insn+ 0 "the 128-bit constants one instruction's plans may read (none)")
      (defconstant +rec-pool-insn-loads+ 0 "their reads (none)")
      (defconstant +rec-pool-max+ 512 "the pool's room: a block never fills an empty pool")
      (defconstant +rec-pool-loads+ 0 "their reads in a block (none)"))

    (declaim (type u32 *rec-npool* *rec-nfix* *rec-vdirty* *rec-valias-slots*)
             (type u8 *rec-valias-n* *rec-vtemps-max*))
    (define-tls *rec-npool* *rec-nfix* *rec-vdirty* *rec-valias-n* *rec-vtemps-max* *rec-valias-slots*)
    (defparameter *rec-npool* 0 "the block's 128-bit constants (none)")
    (defparameter *rec-nfix* 0 "their reads (none)")
    (defparameter *rec-vdirty* 0 "the vector aliases written and not stored (none)")
    (defparameter *rec-valias-n* 0 "the block's active vector aliases (none)")
    (defparameter *rec-vtemps-max* 0 "peak vector scratch count for the current block (none)")
    (defparameter *rec-valias-slots* 0 "vector scratch slots held as aliases (none)")

    (defun rec-vbegin-block ()
      (dotimes (g *rec-gprs-held*) (setf (aref *rec-gpr-first* g) 0))
      nil)
    (defun rec-need-vtemps (n) (declare (type u8 n) (ignore n)) nil)
    (defun rec-vcount (g) (declare (type u16 g) (ignore g)) nil)
    (defun rec-vread (g) (declare (type u16 g) (ignore g)) nil)
    (defun rec-vwrite (g) (declare (type u16 g) (ignore g)) nil)
    (defun rec-vslot-count (off) (declare (type u32 off) (ignore off)) nil)
    (defun rec-vslot-read (off) (declare (type u32 off) (ignore off)) nil)
    (defun rec-vslot-write (off) (declare (type u32 off) (ignore off)) nil)
    (defun rec-vslot-ban (off) (declare (type u32 off) (ignore off)) nil)
    (defun rec-vconst-count (hi lo n) (declare (type u64 hi lo) (type u8 n) (ignore hi lo n)) nil)
    (defun rec-choose-vhot () nil)
    (defun rec-vload-hot () nil)
    (defun rec-vload-entry () nil)
    (defun rec-vmark-all-read () nil)
    (defun rec-vmark-all-dirty () nil)
    (defun rec-vflush-dirty () nil)
    (defun rec-vflush-dirty-mask (vdmask) (declare (type u32 vdmask) (ignore vdmask)) nil)
    (defun rec-vflush-write-first () nil)
    (defun rec-vslot-flush-range (off bytes) (declare (type u32 off bytes) (ignore off bytes)) nil)
    (defun rec-vdirty-read-first () 0)
    (defun rec-vtemps-fit-p (n) (declare (type u8 n)) (= n 0))
    (defmacro with-rec-valiases-away (form &optional (stored 0)) (declare (ignore form stored)) nil)
    (defun rec-fp-mode-load (word) (declare (type u32 word) (ignore word)) nil)
    (defun rec-vtrap-or (d r) (declare (type u8 d r) (ignore d)) r)
    (defun rec-vtrap-check (r) (declare (type u8 r) (ignore r)) 0)
    (defun rec-vknown-pass () nil)
    (defun rec-pool-flush () nil)))

(defmacro define-rec-link-helpers (&key (wrap 'progn) write-from-at)
  "host-neutral direct-link cell repatch and table probe stub helpers shared across emit{x86,a64,rv64,ppc}.lisp"
  `(progn
     (defun rec-cell-repatch (cell)
       "rewrite the current block's link cell address(es) to CELL (and CELL+1 when dual-direct)"
       (declare (type u32 cell))
       (when (/= cell +code-full+)
         (when (> *rec-cell-imm* 0)
           (rec-cell-repatch-at *rec-cell-imm* cell))
         (when (and (= *rec-blk-dual-direct* 1) (> *rec-cell-imm2* 0))
           (rec-cell-repatch-at *rec-cell-imm2* (1+ cell)))))

     ,@(when write-from-at
         `((declaim (notinline rec-probe-stub-write))
           (defun rec-probe-stub-write ()
             "table probe stub for block.lisp's table in *rec-code* from 0 -> its length; a guest whose exits look
              their links' keys up (DEFINE-REC-LINK-TABLE) has it read that table"
             (rec-probe-stub-write-at (host-rec-tags-at *rec-tag*) (host-rec-entries-at *rec-entry*)
                                      (host-rec-bytes-at *rec-len*) (host-rec-bytes-at *rec-hook*) (host-code-base)
                                      (rec-slot-shift) +rec-slot-bits+
                                      ,@(when (eq write-from-at :ibtc)
                                          '((host-rec-ibtc-at *rec-ibtc*)))))))

     (defun rec-probe-stub-ensure-locked ()
       "ensure the table probe stub is materialized once per run (*rec-code* free, caller holds rec-lock)"
       (,wrap
         (when (= *rec-probe-stub* 0)
           (when (= *rec-probe-stub-global* 0)
             (setq *rec-probe-stub-global* (host-code-stub *rec-code* (rec-probe-stub-write)) *rec-pos* 0)
             (when (/= *rec-probe-stub-global* 0)
               (rec-entry-put +rec-ent-probe+ *rec-probe-stub-global*)
               (when (> *rec-probe-stub-keyed-off* 0)
                 (rec-entry-put +rec-ent-probe-keyed+ (+ *rec-probe-stub-global* *rec-probe-stub-keyed-off*)))))
           (setq *rec-probe-stub* *rec-probe-stub-global*)))
       nil)

     (defun rec-probe-stub-ensure ()
       "ensure the table probe stub is materialized once per run (*rec-code* free, takes rec-lock once per thread)"
       (,wrap
         (when (= *rec-probe-stub* 0)
           (rec-lock)
           (rec-probe-stub-ensure-locked)
           (host-rec-unlock)))
       nil)))

(defmacro define-rec-fixed-frame-aot (ind-target-reg &key custom-stack-args custom-choose-saved custom-host-pointer
                                                   custom-direct-entry)
  "host-neutral fixed-frame save helper and non-native-call AOT hooks shared by emit{a64,rv64,ppc}.lisp"
  `(progn
     ;; no unwind tables without the host's calls
     (defun rec-aot-eh-enter () nil)
     (defun rec-aot-eh-leave () nil)
     (defun rec-aot-eh-note (start kind a b)
       (declare (type u32 start a b) (type u8 kind) (ignore start kind a b)) nil)
     (defun rec-aot-emit-landing (kind a pad)
       (declare (type u8 kind) (type u32 a) (type u64 pad) (ignore kind a pad)) nil)
     ,@(unless custom-choose-saved
         `((defun rec-choose-saved ()
             "fixed-frame host saves all callee-saved registers in prologue; no dynamic push list"
             (setq *rec-npush* 0)
             nil)))

     (defun rec-aot-native-call-p () nil)

     (defun rec-aot-load-ind-target (g)
       "load guest GPR G into IND-TARGET-REG, from its alias if hot else from [context + off]"
       (declare (type u16 g))
       (let ((a (aref *rec-alias* g)))
         (declare (type u8 a))
         (if (/= a +no-reg+)
             (rec-mov ,ind-target-reg a)
             (rec-load-gpr ,ind-target-reg g)))
       nil)

     (defun rec-aot-load-ind-imm (v)
       "load 64-bit immediate V into IND-TARGET-REG for indirect-jump stub 10"
       (declare (type u64 v))
       (rec-mov-imm ,ind-target-reg v)
       nil)

     (defun rec-aot-load-ind-npc ()
       "load [context + npc] into IND-TARGET-REG for indirect-jump stub 10"
       (rec-load-npc ,ind-target-reg)
       nil)

     (defun rec-aot-emit-unwind-pops () (when (= *rec-aot-object* 0) (rec-emit-pops)) nil)
     (defun rec-aot-emit-leaf-marker () nil)
     (defun rec-aot-emit-slot-store (frame pc)
       (declare (type u32 frame) (type u64 pc) (ignore frame pc)) nil)
     (defun rec-aot-emit-slot-in (frame) (declare (type u32 frame) (ignore frame)) nil)
     (defun rec-aot-emit-slot-load (frame) (declare (type u32 frame) (ignore frame)) nil)
     (defun rec-aot-emit-slot-put (frame) (declare (type u32 frame) (ignore frame)) nil)
     (defun rec-aot-emit-tail-unlink (target) (declare (type u64 target) (ignore target)) nil)
     (defun rec-aot-emit-tail-direct (target kind test late)
       (declare (type u64 target) (type u8 kind test) (type u32 late) (ignore target kind test late)) nil)
     (defun rec-aot-emit-link-push () nil)
     (defun rec-aot-emit-call-direct (target ret-pc kind test)
       (declare (type u64 target ret-pc) (type u8 kind test) (ignore target ret-pc kind test)) nil)
     (defun rec-aot-emit-callr-direct (base ncode table-sym text-sym ret-pc ra-hreg in-frame has-host-sig)
       (declare (type u64 base ncode ret-pc) (type u32 table-sym text-sym) (type u8 ra-hreg in-frame has-host-sig)
                (ignore base ncode table-sym text-sym ret-pc ra-hreg in-frame has-host-sig))
       0)
     (defun rec-aot-hcall-deref (reg bytes)
       (declare (type u8 reg bytes) (ignore reg bytes)) nil)
     (defun rec-aot-hcall-deref-pair (r0 r1)
       (declare (type u8 r0 r1) (ignore r0 r1)) nil)
     (defun rec-aot-part (load sse bytes reg base disp)
       (declare (type u8 load sse bytes reg base) (type u32 disp) (ignore load sse bytes reg base disp)) nil)
     (defun rec-aot-hcall-store-agg-ret (bytes)
       (declare (type u8 bytes) (ignore bytes)) nil)
     (defun rec-aot-hcall-store-pair-ret () nil)
     ,@(unless custom-direct-entry
         '((defun rec-aot-thunk-fp-arg (double v g)
           (declare (type u8 double v) (type u16 g) (ignore double v g)) nil)
         (defun rec-aot-thunk-fp-arg-off (double v off)
           (declare (type u8 double v) (type u32 off) (ignore double v off)) nil)
         (defun rec-aot-direct-thunk-supported-p () nil)
         (defun rec-aot-direct-enter (total-bytes sp-off)
           (declare (type u32 total-bytes sp-off) (ignore total-bytes sp-off)) nil)
         (defun rec-aot-direct-leave (total-bytes)
           (declare (type u32 total-bytes) (ignore total-bytes)) nil)
         (defun rec-aot-direct-lea-ctx (g off)
           (declare (type u16 g) (type u32 off) (ignore g off)) nil)
         (defun rec-aot-direct-store-ctx-off (off reg)
           (declare (type u32 off) (type u8 reg) (ignore off reg)) nil)
         (defun rec-aot-direct-load-stack-to-ctx (ctx-off slot-idx total-bytes)
           (declare (type u32 ctx-off slot-idx total-bytes) (ignore ctx-off slot-idx total-bytes)) nil)
         (defun rec-aot-direct-lea-stack (g slot-idx total-bytes)
           (declare (type u16 g) (type u32 slot-idx total-bytes) (ignore g slot-idx total-bytes)) nil)
         (defun rec-aot-direct-lea-ctx-to-off (dst-off off)
           (declare (type u32 dst-off off) (ignore dst-off off)) nil)
         (defun rec-aot-direct-lea-stack-to-off (dst-off slot-idx total-bytes)
           (declare (type u32 dst-off slot-idx total-bytes) (ignore dst-off slot-idx total-bytes)) nil)
         (defun rec-aot-direct-load-ctx-ret (off bytes)
           (declare (type u32 off) (type u8 bytes) (ignore off bytes)) nil)
         (defun rec-aot-direct-local-call (stub target-off)
           (declare (type u32 stub target-off) (ignore stub target-off)) nil)
         (defun rec-aot-direct-trampoline-call (stub blk-off tramp-off)
           (declare (type u32 stub blk-off tramp-off) (ignore stub blk-off tramp-off)) nil)
         (defun rec-aot-fresh-enter (bytes slot)
           (declare (type u32 bytes slot) (ignore bytes slot)) nil)
         (defun rec-aot-fresh-leave (bytes)
           (declare (type u32 bytes) (ignore bytes)) nil)
         (defun rec-aot-emit-pcrel-addr (reg addr)
           (declare (type u8 reg) (type u64 addr) (ignore reg addr)) nil)
         (defun rec-aot-fresh-call (target kind)
           (declare (type u64 target) (type u8 kind) (ignore target kind)) nil)))
     (defun rec-aot-callr-host-post () nil)
     ,@(unless custom-stack-args
         '((defun rec-aot-stack-arg-pad (count)
             (declare (type u32 count) (ignore count)) nil)
           (defun rec-aot-stack-arg-push (g indirect deref-bytes wide)
             (declare (type u16 g deref-bytes) (type u8 indirect wide) (ignore g indirect deref-bytes wide)) nil)))
     ,@(unless custom-host-pointer
         '((defun rec-aot-hcall-indirect-call () nil)
           (defun rec-aot-hcall-va-gpr (dst g)
             (declare (type u8 dst) (type u16 g) (ignore dst g)) nil)
           (defun rec-aot-hcall-va-fp (double v g)
             (declare (type u8 double v) (type u16 g) (ignore double v g)) nil)))
     (defun rec-aot-emit-ret (kept) (declare (type u8 kept) (ignore kept)) nil)
     (defun rec-aot-emit-jr-check (fn-lo fn-size far)
       (declare (type u64 fn-lo fn-size) (type u8 far) (ignore fn-lo fn-size far)) nil)))

(defmacro define-rec-reloc-patcher (host-key isa-sym &key (roles '(:jump :cond-branch :far-hi :far-lo :literal)) entries on-overflow)
  "derive REC-AOT-PATCH-BRANCH and REC-PATCH-REL32 from DEFABI-RELOCS (or auto-derived ENTRIES) and
   ISA-SYM's DEFINSN encodings (opcode masks, field positions, bit slices, signed reach, alignment, width and byte order)"
  (let* ((isa-sym (if (consp isa-sym) (eval isa-sym) isa-sym))
         (abi-name (abi-of-host host-key))
         (be-p (eq (core::isa-endian (core::find-isa isa-sym)) :big))
         (pbytes (or (core:abi-reloc-elf abi-name :patch-bytes) 4))
         (load-word (if be-p
                        `(logior ,@(loop for k below pbytes
                                         for sh = (* 8 (- pbytes 1 k))
                                         for b = (if (= k 0) '(aref *rec-code* p) `(aref *rec-code* (+ p ,k)))
                                         collect (if (= sh 0) b `(ash ,b ,sh))))
                        `(logior ,@(loop for k below pbytes
                                         for sh = (* 8 k)
                                         for b = (if (= k 0) '(aref *rec-code* p) `(aref *rec-code* (+ p ,k)))
                                         collect (if (= sh 0) b `(ash ,b ,sh))))))
         (store-word (if be-p
                         `(setf ,@(loop for k below pbytes
                                        for sh = (* 8 (- pbytes 1 k))
                                        append `(,(if (= k 0) '(aref *rec-code* p) `(aref *rec-code* (+ p ,k)))
                                                 (ldb (byte 8 ,sh) nw))))
                         `(dotimes (k ,pbytes)
                            (setf (aref *rec-code* (+ p k)) (ldb (byte 8 (* 8 k)) nw))))))
    `(progn
       (defun rec-aot-patch-branch (w at target)
         "patch branch/relocation word W at AT to TARGET from DEFABI-RELOCS + DEFINSN -> u64 (bit 32 = overflow)"
         (declare (type u64 w) (type u32 at target))
         ,(reloc-dispatch-form abi-name isa-sym 'w 'at 'target :roles roles :entries entries))

       (defun rec-patch-rel32 (at)
         "patch the branch ending at AT in *rec-code* to *rec-pos* via DEFABI-RELOCS + DEFINSN"
         (declare (type u32 at))
         (setq *rec-store-end* 0 *rec-store-dead* 0)
         (let* ((p (- at ,pbytes))
                (target *rec-pos*)
                (w ,load-word)
                (nw (rec-aot-patch-branch w p target)))
           (declare (type u32 p target) (type u64 w nw))
           ,(if on-overflow
                `(if (/= (ash nw -32) 0)
                     ,on-overflow
                     ,store-word)
                store-word))
         nil))))

(defmacro rec-patch-code-reloc (host-key isa-sym reloc-name at-expr target-expr &key on-overflow)
  "patch the single 32-bit word at AT-EXPR in *rec-code* to TARGET-EXPR using named relocation RELOC-NAME
   derived from DEFABI-RELOCS and ISA-SYM's DEFINSN"
  (let* ((isa-sym (if (consp isa-sym) (eval isa-sym) isa-sym))
         (abi-name (abi-of-host host-key))
         (entry (or (abi-reloc abi-name reloc-name)
                    (error "rec-patch-code-reloc: no reloc ~S on ABI ~S" reloc-name abi-name)))
         (resolved (reloc-resolve entry isa-sym))
         (be-p (eq (getf resolved :endian) :big))
         (p-var (gensym "P"))
         (t-var (gensym "T"))
         (w-var (gensym "W"))
         (nw-var (gensym "NW"))
         (load-word (if be-p
                        `(logior (ash (aref *rec-code* ,p-var) 24)
                                 (ash (aref *rec-code* (+ ,p-var 1)) 16)
                                 (ash (aref *rec-code* (+ ,p-var 2)) 8)
                                 (aref *rec-code* (+ ,p-var 3)))
                        `(logior (aref *rec-code* ,p-var)
                                 (ash (aref *rec-code* (+ ,p-var 1)) 8)
                                 (ash (aref *rec-code* (+ ,p-var 2)) 16)
                                 (ash (aref *rec-code* (+ ,p-var 3)) 24))))
         (store-word (if be-p
                         `(setf (aref *rec-code* ,p-var)       (ldb (byte 8 24) ,nw-var)
                                (aref *rec-code* (+ ,p-var 1)) (ldb (byte 8 16) ,nw-var)
                                (aref *rec-code* (+ ,p-var 2)) (ldb (byte 8 8)  ,nw-var)
                                (aref *rec-code* (+ ,p-var 3)) (ldb (byte 8 0)  ,nw-var))
                         `(dotimes (b 4)
                            (setf (aref *rec-code* (+ ,p-var b)) (ldb (byte 8 (* 8 b)) ,nw-var))))))
    `(let* ((,p-var ,at-expr)
            (,t-var ,target-expr)
            (,w-var ,load-word)
            (,nw-var ,(reloc-patch-word-form resolved w-var p-var t-var :check-range (not (null on-overflow)))))
       (declare (type u32 ,p-var ,t-var) (type u64 ,w-var ,nw-var))
       ,(if on-overflow
            `(if (/= (ash ,nw-var -32) 0)
                 ,on-overflow
                 ,store-word)
            store-word)
       nil)))

(defmacro define-rec-interp-counts (prefix entries &key also)
  "Per-instruction interpreter-fallback counters and top-10 summary printer for PREFIX.
   ENTRIES is a list of (flat-index . lowercase-name) pairs; zero overhead on native instructions.
   ALSO: forms that the summary's printer ends with."
  (let* ((p (symbol-name prefix))
         (counts (intern (format nil "*~A-INTERP-COUNTS*" p) :rec))
         (top10 (intern (format nil "*~A-INTERP-TOP10*" p) :rec))
         (write-name (intern (format nil "~A-WRITE-INTERP-NAME" p) :rec))
         (reset-fn (intern (format nil "~A-RESET-INTERP-COUNTS" p) :rec))
         (say-fn (intern (format nil "~A-SAY-INTERP-TOP10" p) :rec))
         (n (if entries (1+ (reduce #'max entries :key #'car)) 1))
         (lbl (if (string= p "REC")
                  "run: most interpreted: "
                  (format nil "run: ~(~A~) most interpreted: " p))))
    `(progn
       (declaim (type (simple-array u64 (,n)) ,counts)
                (type (simple-array u32 (10)) ,top10))
       (defparameter ,counts (make-array ,n :element-type 'u64 :initial-element 0)
         "per-instruction interpreter fallback counts")
       (defparameter ,top10 (make-array 10 :element-type 'u32 :initial-element 0)
         "scratch indices of the top 10 interpreted instructions for the run summary")
       (defun ,write-name (idx)
         (declare (type u32 idx))
         (case idx
           ,@(loop for (idx . nm) in entries collect `(,idx (host-write-string ,nm)))
           (t (host-write-string "unknown")))
         nil)
       (defun ,reset-fn ()
         "zero all per-instruction interpreter fallback counters"
         (dotimes (i ,n) (setf (aref ,counts i) 0))
         nil)
       (defun ,say-fn ()
         "print the top 10 most-interpreted instructions when any instruction fell back"
         (let ((found 0))
           (declare (type u32 found))
           (dotimes (rank 10)
             (let ((best-i 0) (best-c 0))
               (declare (type u32 best-i) (type u64 best-c))
               (dotimes (i ,n)
                 (let ((c (aref ,counts i)))
                   (declare (type u64 c))
                   (when (> c best-c)
                     (let ((seen 0))
                       (declare (type u8 seen))
                       (dotimes (j found)
                         (when (= (aref ,top10 j) i)
                           (setq seen 1)))
                       (when (= seen 0)
                         (setq best-i i best-c c))))))
               (when (= best-c 0) (return))
               (setf (aref ,top10 found) best-i)
               (setq found (1+ found))))
           (when (> found 0)
             (host-write-string ,lbl)
             (dotimes (j found)
               (let ((idx (aref ,top10 j)))
                 (declare (type u32 idx))
                 (when (> j 0) (host-write-string ", "))
                 (,write-name idx)
                 (host-write-string " ")
                 (host-write-udec (aref ,counts idx))))
             (host-newline))
           ,@also
           nil)))))
