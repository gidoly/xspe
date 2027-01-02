;;;; block.lisp - translating blocks, and the block table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest declared with define-rec-guest (guest.lisp: the PS3's PPU and
;;;; SPU) has a translator of its own, which writes a block and commits it
;;;; here (rec-commit-block); its lookup probes this table. A guest that gives
;;;; the hooks below instead (its pair glue: a32x86.lisp, mips.lisp) goes
;;;; through rec-lookup-key and rec-translate-key:
;;;; (rec-fetch addr) its instruction word at ADDR, (rec-insn-bytes insn) its
;;;; length, (rec-count-one insn) and (rec-emit-one at i insn) the first and
;;;; second pass of one instruction (its emitters, gen.lisp, or an
;;;; interpreter call: rec-emit-one -> true when native),
;;;; (rec-ends-block-p insn), (rec-hook-p insn) (an instruction its run loop
;;;; dispatches itself, which only starts a block), (rec-outside-p insn) (an
;;;; instruction no block holds: its run loop always steps it; a MIPS
;;;; branch, whose delay slot follows), (rec-block-begin key)
;;;; (the mode a block is translated in: a block is keyed by its address and
;;;; that key, which holds the address), (rec-block-counted n) (after the
;;;; first pass read the block's N instructions, before the alias registers
;;;; are chosen: a glue that counts its instructions from the last, each
;;;; under what the ones after it leave dead, counts them there -> the
;;;; block's instructions, N or fewer),
;;;; (rec-insn-done insn fallback) (after each instruction of a pass: its
;;;; static state follows),
;;;; (rec-block-end-sync at) (the state made exact before the block's end,
;;;; AT the address after it), (rec-block-end-pc at) (true when it wrote the
;;;; guest's pc for the block's end itself: after a branch whose delay slot
;;;; the block holds), (rec-delay-branch-p at insn) (a branch at AT that a
;;;; block holds with its delay slot, the next instruction, which must be
;;;; neither outside nor such a branch: the two end the block),
;;;; and the hooks emit.lisp lists.
;;;;
;;;; A block is the straight run of guest instructions from its address up
;;;; to the first that may change the flow of control (rec-ends-block-p), at
;;;; most +rec-max-insns+. Its translation takes two passes: one counts the
;;;; guest GPRs the native instructions use and gives the most used ones the
;;;; alias registers, the other writes the code. Blocks are kept in a
;;;; hash table keyed by guest address and mode (rec-block-begin's key;
;;;; open addressing, linear probing): a block stays found as long as its
;;;; code is in the region, so it is translated once until the region or the
;;;; table is full, when everything is dropped. Guest code is assumed not to change once run (no invalidation
;;;; yet; rec-reset drops every block). A drop empties only the slots of the blocks put in since the last
;;;; one (*rec-held-at*, a dropped block's tombstone among them), so it costs the blocks held, not the
;;;; table's size: a guest that drops every block when its code is written (cpuloop.lisp) pays per
;;;; block. A block put in takes the first tombstone on its key's way (rec-slot), so the slots that are not empty
;;;; follow the most blocks alive at one time and not the number of drops: a block that the guest writes and runs
;;;; over and over keeps one slot. The table's size is the smaller of the machine's (:rec-slot-bits,
;;;; XSPE_MACHINE_REC_SLOT_BITS) and the host's (:slot-bits, 16 with REC-SMALL), no more than twice a small guest's
;;;; instruction starts (regmap.lisp, rec-derived-keys).
;;;;
;;;; Several host threads may run blocks at once (hosts.lisp): a lookup reads
;;;; the table without a lock, and a translation takes the translation lock
;;;; (rec-lock), looks again (another thread may have just made the block)
;;;; and puts the block in with its tag stored last, so a lookup that finds
;;;; the tag finds the block whole. rec-reset reuses the region: it runs only
;;;; while no other thread runs or looks up a block. A block that does not
;;;; fit is dropped, and its lookup, the translation lock let go, has the
;;;; others stop (rec-stop-world, the system's thread machinery) while every
;;;; block is dropped, then translates it again (rec-room). The run counters
;;;; are each host thread's own, summed when read (rec-entered and the others).
;;;;
;;;; A guest whose blocks link (define-rec-guest :chain t) gives each block a
;;;; cell (hosts.lisp) its normal exit jumps through to the next block; the
;;;; run loop fills it (rec-link-last). A drop empties nothing in place: the
;;;; cells are given out again from 0, each emptied as it is given, and the
;;;; generation tells a run loop that a drop came between a run and its fill.
;;;;
;;;; A guest through the hooks links its blocks when its machine's glue says
;;;; so, redefining (rec-links-p) to true: rec-translate-key then gives each
;;;; block a cell, and the run loop runs it with host-code-run-chain within
;;;; what is left of its budget, filling the cell its run returned from with
;;;; the next block (rec-link-after, rec-count-chain). Its machine drops one
;;;; block where the guest wrote its code (rec-drop): every cell that names
;;;; that block is emptied before the next run (rec-unlink-dropped), or an
;;;; exit would go on into the old code. Its normal exits must leave the
;;;; state its run loop asks of a block's start: an exit that may not ends
;;;; early (an interpreted instruction that leaves), which no cell follows.
;;;; With (rec-step-pos-p) true its interpreted instructions' entries take
;;;; their place in the run as a third argument (emit.lisp, *rec-step-pos*):
;;;; a machine that counts time from the run's start knows it there, with
;;;; the run gone through several blocks.

(in-package :rec)

;; Every block in the region stays in the table, so each is translated once
;; per region: a game runs hundreds of thousands of block addresses, which
;; a table indexed by address bits cannot keep apart. The slot count is the
;; smaller of the machine's (:rec-slot-bits, XSPE_MACHINE_REC_SLOT_BITS) and
;; the host's (the register map's :slot-bits, 16 with REC-SMALL): 2^20 slots
;; take 21 MiB, which a 16 MiB i486 or a small guest does not need.
(defconstant +rec-slot-bits+ (rec-slot-bits))
(defconstant +rec-slots+ (ash 1 +rec-slot-bits+))
;; at most half full, where a hit takes 1.5 probes on average; a full table
;; drops every block, as a full region does
(defconstant +rec-held-max+ (ash +rec-slots+ -1))
;; The direct-mapped cache of an indirect branch's targets (IBTC). Each 64-bit word packs
;; (tag[63:36] | entry[35:7] | len[6:0]) for single-load atomic lookup on polymorphic RET/BLR/BR probes
;; without touching the 4 main hash-table arrays, a line of memory each. Indexed by the address, it has an
;; entry for every block that the table holds: two targets take turns in one only when they are that many
;; instructions apart, and what a run keeps in the host's caches is the entries it uses, however long the table.
;; A key with a mode (REC-KEY-IN-MODE) has bit 0 set, so its block has no entry: its probe is the block table's.
(declaim (type (simple-array u64 (#.(ash 1 (rec-ibtc-bits)))) *rec-ibtc*))
(defparameter *rec-ibtc* (make-array +rec-ibtc-size+ :element-type 'u64 :initial-element 0)
  "direct-mapped indirect-branch target cache (packed tag|entry|len, 0 empty)")

(declaim (inline rec-ibtc-slot))
(defun rec-ibtc-slot (key)
  "the place in *rec-ibtc* of the block of KEY (the probe's stub finds it so too: emitcore.lisp)"
  (declare (type u64 key))
  (the u32 (logand (ash key (- (rec-slot-shift))) (- +rec-ibtc-size+ 1))))

(defun rec-ibtc-entries ()
  "count of currently populated slots in *rec-ibtc*"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i +rec-ibtc-size+ n)
      (unless (= (aref *rec-ibtc* i) 0)
        (setq n (1+ n))))))

(defmacro define-rec-table ()
  "the block table's SoA arrays (logical +rec-slots+ elements, channel-decorrelated via core:dram-decorrelated-length)"
  (let* ((n (ash 1 (rec-slot-bits)))
         (m (rec-code-links))
         (pad-fn (and (fboundp 'dram-decorrelated-length) #'dram-decorrelated-length))
         (n64 (if pad-fn (funcall pad-fn n 8) n))
         (n32 (if pad-fn (funcall pad-fn n 4) n))
         (n8  (if pad-fn (funcall pad-fn n 1) n))
         (m64 (if pad-fn (funcall pad-fn m 8) m))
         (m32 (if pad-fn (funcall pad-fn m 4) m))
         (m8  (if pad-fn (funcall pad-fn m 1) m))
         (h (ash n -1)))
    `(progn
       (declaim (type (simple-array u64 (,n64)) *rec-tag* *rec-mask*)
                (type (simple-array u32 (,n32)) *rec-entry* *rec-cell* *rec-slot-in-head* *rec-tr-span* *rec-slot-dep-head*)
                (type (simple-array u32 (,h)) *rec-held-at*)
                (type (simple-array u32 (,m32)) *rec-cell-to* *rec-cell-in-prev* *rec-cell-in-next*)
                (type (simple-array u64 (,m64)) *rec-cell-key*)
                (type (simple-array u8 (,m8)) *rec-cell-way*)
                (type (simple-array u8 (,n8)) *rec-len* *rec-hook*))
       ,@(when (fboundp 'define-aligned)
           '((define-aligned *rec-ibtc* 64)
             (define-aligned *rec-tag* 64)
             (define-aligned *rec-entry* 64)
             (define-aligned *rec-len* 64)
             (define-aligned *rec-hook* 64)
             (define-aligned *rec-mask* 64)
             (define-aligned *rec-cell* 64)
             (define-aligned *rec-cell-to* 64)
             (define-aligned *rec-slot-in-head* 64)
             (define-aligned *rec-cell-in-prev* 64)
             (define-aligned *rec-cell-in-next* 64)))
       (defparameter *rec-tag* (make-array ,n64 :element-type '(unsigned-byte 64) :initial-element 0)
         "the key (the guest address, and its mode) + 1 of the block in each slot (0: none)")
       (defparameter *rec-entry* (make-array ,n32 :element-type '(unsigned-byte 32) :initial-element 0)
         "the block's entry, an offset in the code region")
       (defparameter *rec-len* (make-array ,n8 :element-type '(unsigned-byte 8) :initial-element 0)
         "the block's guest instructions")
       (defparameter *rec-hook* (make-array ,n8 :element-type '(unsigned-byte 8) :initial-element 0)
         "1 when the block's first instruction is a hook (rec-hook-p)")
       (defparameter *rec-mask* (make-array ,n64 :element-type '(unsigned-byte 64) :initial-element 0)
         "which of the block's guest instructions are native (bit i: the i-th)")
       (defparameter *rec-cell* (make-array ,n32 :element-type '(unsigned-byte 32) :initial-element 0)
         "the link cell of the block in each slot (a guest whose blocks link)")
       (defparameter *rec-held-at* (make-array ,h :element-type '(unsigned-byte 32) :initial-element 0)
         "each slot that is not empty, once, in the order they were first filled since the last drop (the first
          *rec-held*): a drop empties these slots alone, and costs the blocks held, not the table's size")
       (defparameter *rec-cell-to* (make-array ,m32 :element-type '(unsigned-byte 32) :initial-element 0)
         "the slot + 1 of the block each link cell names, as the run loop filled it (rec-link-fill), 0 for none")
       (defparameter *rec-slot-in-head* (make-array ,n32 :element-type '(unsigned-byte 32) :initial-element 0)
         "head cell + 1 of the doubly-linked reverse-link list of cells targeting each slot, 0 for none")
       (defparameter *rec-tr-span* (make-array ,n32 :element-type '(unsigned-byte 32) :initial-element 0)
         "packed same-page byte span (lo12 | (hi12 << 12)) for non-contiguous traced blocks, 0 for contiguous")
       (defparameter *rec-slot-dep-head* (make-array ,n32 :element-type '(unsigned-byte 32) :initial-element 0)
         "1-based head edge index of the CFG code-page dependency list owned by each block slot, 0 for none")
       (defparameter *rec-cell-in-prev* (make-array ,m32 :element-type '(unsigned-byte 32) :initial-element 0)
         "previous cell + 1 in its target slot's reverse-link list, 0 if head or unlinked")
       (defparameter *rec-cell-in-next* (make-array ,m32 :element-type '(unsigned-byte 32) :initial-element 0)
         "next cell + 1 in its target slot's reverse-link list, 0 if tail or unlinked")
       (defparameter *rec-cell-key* (make-array ,m64 :element-type '(unsigned-byte 64) :initial-element 0)
         "the key that each cell that names a block was filled with, where a context is in it (rec-link-ctx-p)")
       (defparameter *rec-cell-way* (make-array ,m8 :element-type '(unsigned-byte 8) :initial-element 0)
         "there too: 1 for a pair's second cell; 2 for a pair's first while the second was filled last (rec-link-place)"))))

(define-rec-table)

;;; ---- memoized multi-hop CFG flag-liveness cache & page-dependency index (DOD, bounded) --------
(defconstant +rec-cfg-ways+ 4 "associativity of the per-(pc, mode) CFG flag-liveness memo table")
(defconstant +rec-cfg-max-depth+ 16 "maximum iterative DFS stack depth (hops) per CFG liveness query")
(defconstant +rec-cfg-max-nodes+ 32 "maximum distinct basic-block nodes visited per CFG liveness query")
(defconstant +rec-cfg-max-steps+ 128 "maximum total guest instructions probed per CFG liveness query")
(defconstant +rec-cfg-max-block-insns+ 32 "maximum straight-line instructions scanned per CFG node")

(declaim (notinline rec-cfg-code-ok-p))
(defun rec-cfg-code-ok-p (pc)
  "true when guest address PC may be fetched safely by the CFG flag-liveness analyzer.
   Defaults to the 4 KiB page of *REC-CFG-ROOT-PC* (the block being translated, or the standalone
   query root) so speculative cross-page fetches cannot fault on unmapped or host-guarded pages
   unless a machine or test registers a safe cross-page predicate."
  (declare (type u64 pc))
  (and (/= pc 0)
       (/= *rec-cfg-root-pc* 0)
       (= (ash pc -12) (ash *rec-cfg-root-pc* -12))))

(defmacro define-rec-cfg-liveness ()
  "Data-Oriented fixed-capacity memo table, block-page reverse-dependency pool, and TLS DFS workspace
   for multi-hop CFG flag-liveness analysis (0 = invalid/empty, u32 indices, explicit upper bounds)"
  (let* ((small (< (rec-slot-bits-value) 18))
         (sets (if small 256 1024))
         (slots (* sets 4))
         (buckets (if small 1024 4096))
         (nodes (if small 16384 65536)))
    `(progn
       (defconstant +rec-cfg-sets+ ,sets)
       (defconstant +rec-cfg-slots+ ,slots)
       (defconstant +rec-cfg-dep-buckets+ ,buckets)
       (defconstant +rec-cfg-dep-nodes+ ,nodes)
       (declaim (type u8 *rec-cfg-liveness* *rec-dep-overflow*
                      *rec-cfg-out-pgn* *rec-cfg-out-cap*)
                (type u32 *rec-cfg-epoch* *rec-cfg-active* *rec-dep-used* *rec-dep-free* *rec-dep-live*)
                (type u64 *rec-cfg-queries* *rec-cfg-hits* *rec-cfg-misses* *rec-cfg-dead-exits*
                      *rec-cfg-invals* *rec-cfg-inval-scans* *rec-cfg-pg-lo* *rec-cfg-pg-hi*
                      *rec-cfg-dep-drops* *rec-dep-drop-lo* *rec-dep-drop-hi*)
                (type (simple-array u64 (,slots)) *rec-cfg-tag*)
                (type (simple-array u32 (,(* 4 slots))) *rec-cfg-live*)
                (type (simple-array u8 (,slots)) *rec-cfg-pgn*)
                (type (simple-array u64 (,(* 8 slots))) *rec-cfg-pg*)
                (type (simple-array u8 (,sets)) *rec-cfg-rr*)
                (type (simple-array u32 (,buckets)) *rec-dep-bhead*)
                (type (simple-array u64 (,nodes)) *rec-dep-page*)
                (type (simple-array u32 (,nodes)) *rec-dep-slot* *rec-dep-bprev* *rec-dep-bnext* *rec-dep-snext*)
                ;; TLS iterative DFS workspace & query outputs
                (type (simple-array u32 (4)) *rec-cfg-out-live* *rec-cfg-tmp-live*)
                (type (simple-array u64 (8)) *rec-cfg-out-pg* *rec-cfg-tmp-pg*)
                (type (simple-array u64 (32)) *rec-cfg-n-key* *rec-cfg-n-succ0* *rec-cfg-n-succ1*)
                (type (simple-array u32 (128)) *rec-cfg-n-gen* *rec-cfg-n-kill* *rec-cfg-n-live*)
                (type (simple-array u8 (32)) *rec-cfg-n-succn* *rec-cfg-n-next* *rec-cfg-n-state*
                      *rec-cfg-n-depth* *rec-cfg-n-back* *rec-cfg-n-cap* *rec-cfg-n-pgn*)
                (type (simple-array u64 (256)) *rec-cfg-n-pg*)
                (type (simple-array u32 (16)) *rec-cfg-stack*))
       (define-tls *rec-cfg-out-live* *rec-cfg-out-pg* *rec-cfg-out-pgn* *rec-cfg-out-cap*
                   *rec-cfg-tmp-live* *rec-cfg-tmp-pg*
                   *rec-cfg-n-key* *rec-cfg-n-succ0* *rec-cfg-n-succ1*
                   *rec-cfg-n-gen* *rec-cfg-n-kill* *rec-cfg-n-live*
                   *rec-cfg-n-succn* *rec-cfg-n-next* *rec-cfg-n-state*
                   *rec-cfg-n-depth* *rec-cfg-n-back* *rec-cfg-n-cap* *rec-cfg-n-pgn*
                   *rec-cfg-n-pg* *rec-cfg-stack*)
       (defparameter *rec-cfg-liveness* 1
         "1: enable memoized multi-hop CFG exit flag-liveness analysis (0: intra-block liveness only)")
       (defparameter *rec-cfg-epoch* 0
         "monotonic invalidation epoch bumped on every SMC code-range/line invalidation or reset")
       (defparameter *rec-cfg-active* 0 "number of populated entries in *rec-cfg-tag*")
       (defparameter *rec-cfg-queries* 0 "total CFG exit liveness queries performed")
       (defparameter *rec-cfg-hits* 0 "memo table hits in CFG liveness queries")
       (defparameter *rec-cfg-misses* 0 "memo table misses requiring iterative DFS")
       (defparameter *rec-cfg-dead-exits* 0 "block exits where CFG liveness proved >= 1 tracked bit dead")
       (defparameter *rec-cfg-invals* 0 "memo entries invalidated by SMC")
       (defparameter *rec-cfg-inval-scans* 0 "full memo-table scans performed by rec-cfg-inval-range")
       (defparameter *rec-cfg-pg-lo* #xFFFFFFFFFFFFFFFF
         "lowest 4 KiB page number among populated CFG memo entries (#xFFFFFFFFFFFFFFFF when empty)")
       (defparameter *rec-cfg-pg-hi* 0
         "highest 4 KiB page number among populated CFG memo entries (0 when empty)")
       (defparameter *rec-cfg-dep-drops* 0 "compiled blocks dropped due to CFG code-page dependencies on SMC")
       (defparameter *rec-dep-drop-lo* #xFFFFFFFFFFFFFFFF)
       (defparameter *rec-dep-drop-hi* 0)
       (defparameter *rec-cfg-tag* (make-array ,slots :element-type '(unsigned-byte 64) :initial-element 0)
         "key + 1 for each 4-way set-associative CFG memo entry (0: empty)")
       (defparameter *rec-cfg-live* (make-array ,(* 4 slots) :element-type '(unsigned-byte 32) :initial-element 0)
         "memoized live-in bitmasks per tracked slot (entry * 4 + s)")
       (defparameter *rec-cfg-pgn* (make-array ,slots :element-type '(unsigned-byte 8) :initial-element 0)
         "number of distinct 4 KiB pages depended on by each memo entry")
       (defparameter *rec-cfg-pg* (make-array ,(* 8 slots) :element-type '(unsigned-byte 64) :initial-element 0)
         "distinct 4 KiB page numbers depended on by each memo entry (entry * 8 + k)")
       (defparameter *rec-cfg-rr* (make-array ,sets :element-type '(unsigned-byte 8) :initial-element 0)
         "round-robin victim way (0..3) per memo set")
       (defparameter *rec-dep-bhead* (make-array ,buckets :element-type '(unsigned-byte 32) :initial-element 0)
         "1-based head edge index in each page-hash bucket (0: empty)")
       (defparameter *rec-dep-page* (make-array ,nodes :element-type '(unsigned-byte 64) :initial-element 0)
         "4 KiB guest page number (pc >> 12) for each dependency edge")
       (defparameter *rec-dep-slot* (make-array ,nodes :element-type '(unsigned-byte 32) :initial-element 0)
         "block table slot index for each dependency edge")
       (defparameter *rec-dep-bprev* (make-array ,nodes :element-type '(unsigned-byte 32) :initial-element 0)
         "1-based previous edge in the same page-hash bucket (0: head)")
       (defparameter *rec-dep-bnext* (make-array ,nodes :element-type '(unsigned-byte 32) :initial-element 0)
         "1-based next edge in the same page-hash bucket (0: tail)")
       (defparameter *rec-dep-snext* (make-array ,nodes :element-type '(unsigned-byte 32) :initial-element 0)
         "1-based next edge owned by the same block slot or free-list (0: tail)")
       (defparameter *rec-dep-used* 1 "next bump-allocated edge index (0 is reserved as invalid/empty)")
       (defparameter *rec-dep-free* 0 "1-based head of recycled dependency edge free-list (0: empty)")
       (defparameter *rec-dep-live* 0 "number of active block-page dependency edges")
       (defparameter *rec-dep-overflow* 0 "1: dependency edge pool exhausted; next SMC drops all blocks")
       ;; TLS scratch arrays
       (defparameter *rec-cfg-out-live* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *rec-cfg-out-pg* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-out-pgn* 0)
       (defparameter *rec-cfg-out-cap* 0)
       (defparameter *rec-cfg-tmp-live* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *rec-cfg-tmp-pg* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-n-key* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-n-succ0* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-n-succ1* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-n-gen* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *rec-cfg-n-kill* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *rec-cfg-n-live* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *rec-cfg-n-succn* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-next* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-state* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-depth* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-back* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 255))
       (defparameter *rec-cfg-n-cap* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-pgn* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
       (defparameter *rec-cfg-n-pg* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *rec-cfg-stack* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

       (declaim (inline rec-cfg-set-idx rec-dep-bucket))
       (defun rec-cfg-set-idx (key)
         (declare (type u64 key))
         (let ((h (wrap 64 (* (logxor key (ash key -32)) #x9E3779B97F4A7C15))))
           (declare (type u64 h))
           (the u32 (logand (ash h -48) ,(1- sets)))))

       (defun rec-dep-bucket (pg)
         (declare (type u64 pg))
         (let ((h (wrap 64 (* pg #x9E3779B97F4A7C15))))
           (declare (type u64 h))
           (the u32 (logand (ash h -48) ,(1- buckets)))))

       (defun rec-cfg-count-stat (miss)
         "thread-safe increment of *REC-CFG-QUERIES* (and *REC-CFG-MISSES* when MISS = 1)"
         (declare (type u8 miss))
         (if (= (host-rec-shared-tls) 0)
             (progn
               (rec-lock)
               (setq *rec-cfg-queries* (wrap 64 (+ *rec-cfg-queries* 1)))
               (when (= miss 1) (setq *rec-cfg-misses* (wrap 64 (+ *rec-cfg-misses* 1))))
               (host-rec-unlock))
             (progn
               (setq *rec-cfg-queries* (wrap 64 (+ *rec-cfg-queries* 1)))
               (when (= miss 1) (setq *rec-cfg-misses* (wrap 64 (+ *rec-cfg-misses* 1))))))
         nil)

       (defun rec-cfg-memo-get-locked (key out-live out-pg count-p)
         "probe the 4-way CFG memo table for KEY (rec-lock held or single-threaded) -> pgn (1..8) on hit, 0 on miss.
          When COUNT-P = 1 (root query), updates *REC-CFG-QUERIES* and *REC-CFG-MISSES* under the same lock."
         (declare (type u64 key)
                  (type (simple-array u32 (4)) out-live)
                  (type (simple-array u64 (8)) out-pg)
                  (type u8 count-p))
         (when (= count-p 1)
           (setq *rec-cfg-queries* (wrap 64 (+ *rec-cfg-queries* 1))))
         (let ((base (ash (rec-cfg-set-idx key) 2))
               (tag (wrap 64 (1+ key))))
           (declare (type u32 base) (type u64 tag))
           (dotimes (w 4)
             (let ((e (+ base w)))
               (declare (type u32 e))
               (when (= (aref *rec-cfg-tag* e) tag)
                 (let ((pgn (aref *rec-cfg-pgn* e))
                       (lb (ash e 2))
                       (pb (ash e 3)))
                   (declare (type u8 pgn) (type u32 lb pb))
                   (when (and (> pgn 0) (<= pgn 8))
                     (dotimes (s 4)
                       (setf (aref out-live s) (aref *rec-cfg-live* (+ lb s))))
                     (dotimes (k pgn)
                       (setf (aref out-pg k) (aref *rec-cfg-pg* (+ pb k))))
                     (setq *rec-cfg-hits* (wrap 64 (+ *rec-cfg-hits* 1)))
                     (return-from rec-cfg-memo-get-locked pgn)))))))
         (when (= count-p 1)
           (setq *rec-cfg-misses* (wrap 64 (+ *rec-cfg-misses* 1))))
         0)

       (defun rec-cfg-memo-get (key out-live out-pg &optional (count-p 0))
         "thread-safe probe of the CFG memo table for KEY -> pgn (1..8) on hit, 0 on miss"
         (declare (type u64 key)
                  (type (simple-array u32 (4)) out-live)
                  (type (simple-array u64 (8)) out-pg)
                  (type u8 count-p))
         (if (= (host-rec-shared-tls) 0)
             (progn
               (rec-lock)
               (let ((r (rec-cfg-memo-get-locked key out-live out-pg count-p)))
                 (declare (type u8 r))
                 (host-rec-unlock)
                 r))
             (rec-cfg-memo-get-locked key out-live out-pg count-p)))

       (defun rec-cfg-memo-put-locked (key epoch0 lbase pgn pbase)
         "insert node live[lbase..lbase+3] and pg[pbase..pbase+pgn-1] into the 4-way CFG memo table if epoch matches"
         (declare (type u64 key) (type u32 epoch0 lbase pbase) (type u8 pgn))
         (when (and (= *rec-cfg-epoch* epoch0) (> pgn 0) (<= pgn 8))
           (let* ((set (rec-cfg-set-idx key))
                  (base (ash set 2))
                  (tag (wrap 64 (1+ key)))
                  (slot +rec-cfg-slots+))
             (declare (type u32 set base slot) (type u64 tag))
             (dotimes (w 4)
               (let* ((e (+ base w))
                      (et (aref *rec-cfg-tag* e)))
                 (declare (type u32 e) (type u64 et))
                 (cond ((= et tag) (setq slot e) (return))
                       ((and (= et 0) (= slot +rec-cfg-slots+)) (setq slot e)))))
             (when (= slot +rec-cfg-slots+)
               (let ((v (aref *rec-cfg-rr* set)))
                 (declare (type u8 v))
                 (setq slot (+ base v))
                 (setf (aref *rec-cfg-rr* set) (logand (1+ v) 3))))
             (when (= (aref *rec-cfg-tag* slot) 0)
               (setq *rec-cfg-active* (+ *rec-cfg-active* 1)))
             (let ((lb (ash slot 2))
                   (pb (ash slot 3)))
               (declare (type u32 lb pb))
               (dotimes (s 4)
                 (setf (aref *rec-cfg-live* (+ lb s)) (aref *rec-cfg-n-live* (+ lbase s))))
               (dotimes (k pgn)
                 (let ((p (aref *rec-cfg-n-pg* (+ pbase k))))
                   (declare (type u64 p))
                   (setf (aref *rec-cfg-pg* (+ pb k)) p)
                   (when (< p *rec-cfg-pg-lo*) (setq *rec-cfg-pg-lo* p))
                   (when (> p *rec-cfg-pg-hi*) (setq *rec-cfg-pg-hi* p))))
               (setf (aref *rec-cfg-pgn* slot) pgn
                     (aref *rec-cfg-tag* slot) tag))))
         nil)

       (defun rec-cfg-memo-put (key epoch0 lbase pgn pbase)
         "thread-safe insert of a completed DFS node into the CFG memo table"
         (declare (type u64 key) (type u32 epoch0 lbase pbase) (type u8 pgn))
         (if (= (host-rec-shared-tls) 0)
             (progn
               (rec-lock)
               (rec-cfg-memo-put-locked key epoch0 lbase pgn pbase)
               (host-rec-unlock))
             (rec-cfg-memo-put-locked key epoch0 lbase pgn pbase))
         nil)

       (defun rec-cfg-inval-range (pg-lo pg-hi)
         "invalidate every memoized CFG entry depending on any 4 KiB page in [PG-LO, PG-HI] (rec-lock held)"
         (declare (type u64 pg-lo pg-hi))
         (setq *rec-cfg-epoch* (wrap 32 (+ *rec-cfg-epoch* 1)))
         (when (and (> *rec-cfg-active* 0)
                    (<= pg-lo pg-hi)
                    (>= pg-hi *rec-cfg-pg-lo*)
                    (<= pg-lo *rec-cfg-pg-hi*))
           (setq *rec-cfg-inval-scans* (wrap 64 (+ *rec-cfg-inval-scans* 1)))
           (let ((new-lo #xFFFFFFFFFFFFFFFF) (new-hi 0))
             (declare (type u64 new-lo new-hi))
             (dotimes (e +rec-cfg-slots+)
               (when (/= (aref *rec-cfg-tag* e) 0)
                 (let ((pgn (aref *rec-cfg-pgn* e))
                       (pb (ash e 3))
                       (e-lo #xFFFFFFFFFFFFFFFF)
                       (e-hi 0)
                       (hit 0))
                   (declare (type u8 pgn hit) (type u32 pb) (type u64 e-lo e-hi))
                   (dotimes (k pgn)
                     (let ((p (aref *rec-cfg-pg* (+ pb k))))
                       (declare (type u64 p))
                       (when (and (>= p pg-lo) (<= p pg-hi))
                         (setq hit 1)
                         (return))
                       (when (< p e-lo) (setq e-lo p))
                       (when (> p e-hi) (setq e-hi p))))
                   (if (= hit 1)
                       (progn
                         (setf (aref *rec-cfg-tag* e) 0
                               (aref *rec-cfg-pgn* e) 0)
                         (setq *rec-cfg-active* (- *rec-cfg-active* 1)
                               *rec-cfg-invals* (wrap 64 (+ *rec-cfg-invals* 1))))
                       (progn
                         (when (< e-lo new-lo) (setq new-lo e-lo))
                         (when (> e-hi new-hi) (setq new-hi e-hi)))))))
             (setq *rec-cfg-pg-lo* new-lo *rec-cfg-pg-hi* new-hi)))
         nil)

       (defun rec-dep-alloc ()
         "allocate one dependency edge index in 1..+REC-CFG-DEP-NODES+-1, or 0 when exhausted (rec-lock held)"
         (cond ((/= *rec-dep-free* 0)
                (let ((e *rec-dep-free*))
                  (declare (type u32 e))
                  (setq *rec-dep-free* (aref *rec-dep-snext* e))
                  e))
               ((< *rec-dep-used* +rec-cfg-dep-nodes+)
                (let ((e *rec-dep-used*))
                  (declare (type u32 e))
                  (setq *rec-dep-used* (1+ e))
                  e))
               (t 0)))

       (defun rec-dep-clear-slot (slot)
         "unlink and recycle every CFG code-page dependency edge owned by block SLOT (rec-lock held)"
         (declare (type u32 slot))
         (let ((e (aref *rec-slot-dep-head* slot)))
           (declare (type u32 e))
           (when (/= e 0)
             (setf (aref *rec-slot-dep-head* slot) 0)
             (loop
               (when (= e 0) (return))
               (let ((sn (aref *rec-dep-snext* e))
                     (b (rec-dep-bucket (aref *rec-dep-page* e)))
                     (prev (aref *rec-dep-bprev* e))
                     (next (aref *rec-dep-bnext* e)))
                 (declare (type u32 sn b prev next))
                 (if (= prev 0)
                     (setf (aref *rec-dep-bhead* b) next)
                     (setf (aref *rec-dep-bnext* prev) next))
                 (when (/= next 0)
                   (setf (aref *rec-dep-bprev* next) prev))
                 (setf (aref *rec-dep-bprev* e) 0
                       (aref *rec-dep-bnext* e) 0
                       (aref *rec-dep-snext* e) *rec-dep-free*
                       *rec-dep-free* e
                       *rec-dep-live* (- *rec-dep-live* 1)
                       e sn)))))
         nil)

       (defun rec-dep-register (slot dep-n dep-pg)
         "register DEP-N distinct 4 KiB pages from DEP-PG as SMC dependencies of block SLOT (rec-lock held)"
         (declare (type u32 slot) (type u8 dep-n) (type (simple-array u64 (8)) dep-pg))
         (rec-dep-clear-slot slot)
         (dotimes (k dep-n)
           (let ((e (rec-dep-alloc)))
             (declare (type u32 e))
             (when (= e 0)
               (setq *rec-dep-overflow* 1)
               (return))
             (let* ((pg (aref dep-pg k))
                    (b (rec-dep-bucket pg))
                    (old-bh (aref *rec-dep-bhead* b)))
               (declare (type u64 pg) (type u32 b old-bh))
               (setf (aref *rec-dep-page* e) pg
                     (aref *rec-dep-slot* e) slot
                     (aref *rec-dep-bprev* e) 0
                     (aref *rec-dep-bnext* e) old-bh
                     (aref *rec-dep-bhead* b) e)
               (when (/= old-bh 0)
                 (setf (aref *rec-dep-bprev* old-bh) e))
               (setf (aref *rec-dep-snext* e) (aref *rec-slot-dep-head* slot)
                     (aref *rec-slot-dep-head* slot) e
                     *rec-dep-live* (+ *rec-dep-live* 1)))))
         nil)

       (defun rec-dep-hits-p (pg-lo pg-hi)
         "true when any live compiled block depends via CFG flag-liveness on a 4 KiB page in [PG-LO, PG-HI] (rec-lock held)"
         (declare (type u64 pg-lo pg-hi))
         (when (= *rec-dep-overflow* 1) (return-from rec-dep-hits-p t))
         (when (= *rec-dep-live* 0) (return-from rec-dep-hits-p nil))
         (let ((npages (+ (- pg-hi pg-lo) 1)))
           (declare (type u64 npages))
           (if (<= npages 64)
               (dotimes (k (the u32 npages) nil)
                 (let* ((pg (+ pg-lo (the u64 k)))
                        (e (aref *rec-dep-bhead* (rec-dep-bucket pg))))
                   (declare (type u64 pg) (type u32 e))
                   (loop
                     (when (= e 0) (return))
                     (when (and (= (aref *rec-dep-page* e) pg)
                                (> (host-rec-tag *rec-tag* (aref *rec-dep-slot* e)) 1))
                       (return-from rec-dep-hits-p t))
                     (setq e (aref *rec-dep-bnext* e)))))
               (dotimes (b +rec-cfg-dep-buckets+ nil)
                 (let ((e (aref *rec-dep-bhead* b)))
                   (declare (type u32 e))
                   (loop
                     (when (= e 0) (return))
                     (let ((p (aref *rec-dep-page* e)))
                       (declare (type u64 p))
                       (when (and (>= p pg-lo) (<= p pg-hi)
                                  (> (host-rec-tag *rec-tag* (aref *rec-dep-slot* e)) 1))
                         (return-from rec-dep-hits-p t)))
                     (setq e (aref *rec-dep-bnext* e))))))))

       (defun rec-dep-drop-range (pg-lo pg-hi ib)
         "drop every live compiled block depending on any 4 KiB page in [PG-LO, PG-HI], updating
          *REC-DEP-DROP-LO* and *REC-DEP-DROP-HI* for link-cell unlinking (world stopped, rec-lock held)"
         (declare (type u64 pg-lo pg-hi) (type u32 ib))
         (setq *rec-dep-drop-lo* #xFFFFFFFFFFFFFFFF *rec-dep-drop-hi* 0)
         (when (= *rec-dep-overflow* 1)
           (rec-reset)
           (return-from rec-dep-drop-range nil))
         (when (= *rec-dep-live* 0)
           (return-from rec-dep-drop-range nil))
         (let ((npages (+ (- pg-hi pg-lo) 1)))
           (declare (type u64 npages))
           (if (<= npages 64)
               (dotimes (k (the u32 npages))
                 (let* ((pg (+ pg-lo (the u64 k)))
                        (b (rec-dep-bucket pg))
                        (e (aref *rec-dep-bhead* b)))
                   (declare (type u64 pg) (type u32 b e))
                   (loop
                     (when (= e 0) (return))
                     (if (= (aref *rec-dep-page* e) pg)
                         (let* ((s (aref *rec-dep-slot* e))
                                (tag (aref *rec-tag* s)))
                           (declare (type u32 s) (type u64 tag))
                           (if (> tag 1)
                               (let* ((key (1- tag))
                                      (pc (rec-key-pc key))
                                      (pc1 (wrap 64 (+ pc ib))))
                                 (declare (type u64 key pc pc1))
                                 (rec-drop key)
                                 (setq *rec-cfg-dep-drops* (wrap 64 (+ *rec-cfg-dep-drops* 1)))
                                 (when (< pc *rec-dep-drop-lo*) (setq *rec-dep-drop-lo* pc))
                                 (when (> pc1 *rec-dep-drop-hi*) (setq *rec-dep-drop-hi* pc1)))
                               (rec-dep-clear-slot s))
                           (setq e (aref *rec-dep-bhead* b)))
                         (setq e (aref *rec-dep-bnext* e))))))
               (dotimes (b +rec-cfg-dep-buckets+)
                 (let ((e (aref *rec-dep-bhead* b)))
                   (declare (type u32 e))
                   (loop
                     (when (= e 0) (return))
                     (let ((p (aref *rec-dep-page* e)))
                       (declare (type u64 p))
                       (if (and (>= p pg-lo) (<= p pg-hi))
                           (let* ((s (aref *rec-dep-slot* e))
                                  (tag (aref *rec-tag* s)))
                             (declare (type u32 s) (type u64 tag))
                             (if (> tag 1)
                                 (let* ((key (1- tag))
                                        (pc (rec-key-pc key))
                                        (pc1 (wrap 64 (+ pc ib))))
                                   (declare (type u64 key pc pc1))
                                   (rec-drop key)
                                   (setq *rec-cfg-dep-drops* (wrap 64 (+ *rec-cfg-dep-drops* 1)))
                                   (when (< pc *rec-dep-drop-lo*) (setq *rec-dep-drop-lo* pc))
                                   (when (> pc1 *rec-dep-drop-hi*) (setq *rec-dep-drop-hi* pc1)))
                                 (rec-dep-clear-slot s))
                             (setq e (aref *rec-dep-bhead* b)))
                           (setq e (aref *rec-dep-bnext* e)))))))))
         nil)

       (defun rec-cfg-reset ()
         "clear the CFG flag-liveness memo table and block dependency pool (called on rec-reset)"
         (setq *rec-cfg-epoch* (wrap 32 (+ *rec-cfg-epoch* 1)))
         (when (> *rec-cfg-active* 0)
           (dotimes (e +rec-cfg-slots+)
             (setf (aref *rec-cfg-tag* e) 0
                   (aref *rec-cfg-pgn* e) 0))
           (setq *rec-cfg-active* 0))
         (setq *rec-cfg-pg-lo* #xFFFFFFFFFFFFFFFF *rec-cfg-pg-hi* 0)
         (when (or (> *rec-dep-live* 0) (/= *rec-dep-overflow* 0))
           (dotimes (b +rec-cfg-dep-buckets+)
             (setf (aref *rec-dep-bhead* b) 0)))
         (setq *rec-dep-used* 1 *rec-dep-free* 0 *rec-dep-live* 0 *rec-dep-overflow* 0)
         nil))))

(define-rec-cfg-liveness)
(defconstant +rec-dropped-cap+ 256
  "bounded queue of dropped slots for O(1) incremental unlinking before falling back to full scan")
(declaim (type (simple-array u32 (256)) *rec-dropped-q*)
         (type u32 *rec-held* *rec-cells* *rec-gen* *rec-dropped-qn* *rec-traces-held*)
         (type u8 *rec-unlinks-due* *rec-dropped-overflow*)
         (type u64 *rec-blocks* *rec-native* *rec-fallback* *rec-entered* *rec-ran* *rec-ran-native*
               *rec-resets* *rec-lock-waits* *rec-generation* *rec-unlinked*))

(defparameter *rec-dropped-q* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
  "slots dropped since the last rec-unlink-dropped, when *rec-dropped-overflow* is 0")
(defparameter *rec-traces-held* 0 "number of currently held slots with non-zero *rec-tr-span*")
(defparameter *rec-dropped-qn* 0 "number of slots queued in *rec-dropped-q*")
(defparameter *rec-dropped-overflow* 0
  "1: more than +rec-dropped-cap+ slots dropped since last unlink; fall back to full scan")

(defparameter *rec-held* 0 "slots of the table that are not empty: its blocks, and the tombstones no block took yet")
(defparameter *rec-cells* 0 "link cells given out since the last drop")
(declaim (type u8 *rec-cells-once*))
(defparameter *rec-cells-once* 0
  "1: an exit written since the last drop links through a cell with no key test (guest.lisp's guarded call), which
   names only the block at its pc as long as no other exit takes it: until the next drop no block that took a cell
   again (*rec-cells* past +code-links+, its count wrapped) goes in (rec-full-cause 4)")
(defparameter *rec-gen* 0 "drops so far")
(defparameter *rec-unlinks-due* 0 "1: rec-drop dropped a block since the cells were last checked")
(defparameter *rec-unlinked* 0 "cells emptied because the block they named was dropped (rec-unlink-dropped)")
(defconstant +rec-count-linked+ 9 "runs that went on through a link past their first block (after lcode.lisp's counters)")
(defconstant +rec-count-probed+ 12
  "exits whose cells named other blocks and that went on through the table instead (the table probe, emit.lisp)")
(declaim (type u64 *rec-cleared*))
(defparameter *rec-cleared* 0 "slots a drop of every block emptied, over the run (rec-reset: the blocks held)")
(defparameter *rec-resets* 0 "times the region or the table was full and every block was dropped")
(defparameter *rec-blocks* 0 "blocks translated")
(defparameter *rec-native* 0 "guest instructions translated to native code")
(defparameter *rec-fallback* 0 "guest instructions translated to interpreter calls")
(defparameter *rec-lock-waits* 0 "translations that waited for another thread's (rec-lock)")
;; a guest through block.lisp's hooks (one host thread) counts its runs in these; a define-rec-guest
;; guest's are each host thread's own (host-rec-count-add)
(defparameter *rec-entered* 0 "blocks run")
(defparameter *rec-ran* 0 "guest instructions run by blocks")
(defparameter *rec-ran-native* 0 "of those, natively")

;; the run counters, each host thread's own (host-rec-count-add); a kit's second recompiler, which runs on one, keeps its
;; own beside them
(defconstant +rec-count-entered+ 0 "blocks run")
(defconstant +rec-count-ran+ 1 "guest instructions run by blocks")
(defconstant +rec-count-ran-native+ 2 "of those, natively")

(defmacro define-rec-counts ()
  (if (rec-second-p)
      '(progn
         (declaim (type (simple-array u64 (16)) *rec-counts*))
         (defparameter *rec-counts* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
         (defun rec-counter-add (k n)
           (declare (type u32 k) (type u64 n))
           (if (rec-main-p)
               (host-rec-count-add k n)
               (setf (aref *rec-counts* k) (wrap 64 (+ (aref *rec-counts* k) n))))
           nil)
         (defun rec-counter (k)
           (declare (type u32 k))
           (if (rec-main-p) (host-rec-count k) (aref *rec-counts* k))))
      '(progn
         (defmacro rec-counter-add (k n) `(host-rec-count-add ,k ,n))
         (defmacro rec-counter (k) `(host-rec-count ,k)))))
(define-rec-counts)

(defun rec-linked () (rec-counter +rec-count-linked+))
(defun rec-probed () (rec-counter +rec-count-probed+))
(defun rec-entered () (rec-counter +rec-count-entered+))
(defun rec-ran () (rec-counter +rec-count-ran+))
(defun rec-ran-native () (rec-counter +rec-count-ran-native+))

(defun rec-lock ()
  "take the translation lock, counting a wait for another thread"
  (when (= (host-rec-lock) 1)
    (setq *rec-lock-waits* (+ *rec-lock-waits* 1)))
  nil)

;; why the region was emptied, the numbers at the last time of each cause (the run's summary)
(declaim (type u32 *rec-region-limit* *rec-reset-used* *rec-reset-held*)
         (type u64 *rec-resets-region* *rec-resets-table* *rec-resets-local* *rec-resets-cells*))
(defparameter *rec-region-limit* +code-size+
  "bytes of the code region the blocks may take: a reset comes when the next block would pass them (one
   block always goes in after a reset, whatever the limit)")
(defparameter *rec-resets-region* 0 "resets because a block did not fit in the region")
(defparameter *rec-resets-table* 0 "resets because the table was half full")
(defparameter *rec-resets-local* 0 "resets because a local code table was full (lcode.lisp)")
(declaim (type u64 *rec-resets-fault-map*) (type u32 *rec-reset-mapped*))
(defparameter *rec-resets-fault-map* 0 "resets because the page faults' side table was full (DEFINE-REC-FAULT-MAP)")
(defparameter *rec-reset-mapped* 0 "the table's blocks at the last reset for that side table")
(defparameter *rec-resets-cells* 0
  "resets because a block took a link cell again while an exit with no key test lived (*rec-cells-once*)")
(defparameter *rec-reset-used* 0 "the region's bytes in use at the last reset for the region")
(defparameter *rec-reset-held* 0 "the table's blocks at the last reset for the table")

(defmacro rec-world-counts-p ()
  "is the calling host thread one that the thread machinery counts as in its code: a guest's, a unit's, or the main
   thread inside an unlocked stream (*SCHED-MAIN-UNLOCKED*)?"
  (flet ((of (n) (find-symbol n :sched)))
    `(or (/= (,(of "HOST-SCHED-SELF")) ,(of "THREAD-MAX")) (> ,(of "*SCHED-MAIN-UNLOCKED*") 0))))

(defmacro define-rec-world ()
  "rec-stop-world and rec-resume-world: while the region is reset, every
   other host thread that runs blocks stops, through the thread machinery's
   stop-the-world (src/core/sched, loaded before the recompiler); a build without
   it, or whose guest's threads are not the machinery's (:boot-direct: the console's
   own kernel runs, and units alone have host threads), runs blocks on one thread,
   and they do nothing. Nor do they for a caller that the machinery does not count among the threads in their code:
   the main thread of a machine with a loop of its own, whose stream units run no blocks"
  (let ((stop (and (not (build-has :boot-direct)) (find-package :sched) (find-symbol "SCHED-STOP-WORLD" :sched)))
        (resume (and (not (build-has :boot-direct)) (find-package :sched) (find-symbol "SCHED-RESUME-WORLD" :sched))))
    `(progn
       (defun rec-stop-world () ,(if stop `(when (rec-world-counts-p) (,stop)) nil) nil)
       (defun rec-resume-world () ,(if resume `(when (rec-world-counts-p) (,resume)) nil) nil))))

(declaim (notinline rec-stop-world rec-resume-world)) ; a machine's glue defines them again (n64.lisp)
(define-rec-world)

(defmacro rec-host-threads-p ()
  "true when guest threads may run on several host threads at once (sched:sched-host-mode-p)"
  (let ((p (find-package :sched)))
    (if (and p (find-symbol "SCHED-HOST-MODE-P" p))
        `(,(find-symbol "SCHED-HOST-MODE-P" p))
        nil)))

;; the other tables of blocks in the region (lcode.lisp's) drop theirs with
;; this one's, in the same pause of the other threads
(declaim (notinline rec-reset-others))
(defun rec-reset-others () nil)

;; the region's bytes by the kind of table that holds their blocks: in use
;; since the last reset, and made since the run began (dropped ones too)
(defconstant +rec-by-address+ 0 "blocks found by guest address (this table)")
(defconstant +rec-by-content+ 1 "blocks found by content in a guest's own memory (lcode.lisp)")
(declaim (type (simple-array (unsigned-byte 32) (2)) *rec-used-by*)
         (type (simple-array (unsigned-byte 64) (2)) *rec-made-by*))
(defparameter *rec-used-by* (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-made-by* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0))

(defun rec-code-commit (kind)
  "the block in *rec-code* (*rec-pos* bytes) copied to the region and
   counted for KIND (+rec-by-address+ or +rec-by-content+) -> its offset"
  (declare (type u8 kind))
  (let* ((u0 (host-code-used)) (at (host-code-commit *rec-code* *rec-pos*)) (n (- (host-code-used) u0)))
    (declare (type u32 u0 at n))
    (setf (aref *rec-used-by* kind) (+ (aref *rec-used-by* kind) n)
          (aref *rec-made-by* kind) (wrap 64 (+ (aref *rec-made-by* kind) n)))
    at))

;; threads that come to one new block at once translate it side by side, no lock held; the first to be done puts its own in
(declaim (type (simple-array (unsigned-byte 64) (2)) *rec-twice-by* *rec-twice-bytes-by*))
(defparameter *rec-twice-by* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
  "translations thrown away, as another thread had put the same block in by their end, by its table's kind")
(defparameter *rec-twice-bytes-by* (make-array 2 :element-type '(unsigned-byte 64) :initial-element 0)
  "the bytes of code in them, to be held against *REC-MADE-BY*")
(defun rec-twice (kind)
  "this thread's translation, for KIND, is one too many (the translation lock held)"
  (declare (type u8 kind))
  (setf (aref *rec-twice-by* kind) (wrap 64 (+ (aref *rec-twice-by* kind) 1))
        (aref *rec-twice-bytes-by* kind) (wrap 64 (+ (aref *rec-twice-bytes-by* kind) *rec-pos*)))
  nil)

;; mid-block page-fault metadata (DEFINE-REC-FAULT-MAP): no-op stubs unless a machine glue declares it
(declaim (notinline rec-fm-begin rec-fm-mark rec-fm-pop rec-fm-full-p rec-fm-reset rec-fm-commit
                    rec-fm-active-p rec-fm-cur-pack rec-fm-cur-unpack))
(defun rec-fm-active-p ()
  "1 when DEFINE-REC-FAULT-MAP is active for this build, 0 otherwise"
  0)
(defun rec-fm-cur-pack (buf pos n)
  "serialize current block's fault-map metadata into BUF at POS -> new POS"
  (declare (type (simple-array u8 (#.+rec-aot-cache-cap+)) buf) (type u32 pos n) (ignore buf n))
  pos)
(defun rec-fm-cur-unpack (buf pos n key ib)
  "restore current block's fault-map metadata from BUF at POS -> new POS"
  (declare (type (simple-array u8 (#.+rec-aot-cache-cap+)) buf) (type u32 pos n ib) (type u64 key)
           (ignore buf n key ib))
  pos)
(defun rec-fm-mark (i pos at)
  "record instruction I's byte offset POS in *REC-CODE* and guest PC AT during pass 2"
  (declare (type u32 i pos) (type u64 at) (ignore i pos at))
  nil)
(defun rec-fm-pop ()
  "discard the last REC-FM-MARK entry when native emission aborts or falls back"
  nil)
(defun rec-fm-full-p ()
  "true when the fault metadata side-table cannot accept one more block"
  nil)
(defun rec-fm-reset ()
  "clear the fault metadata side-table when every block is dropped"
  nil)
(defun rec-fm-commit (at entry end-pos n)
  "record the block committed at region offset AT (entry AT+ENTRY, end AT+END-POS, N instructions)"
  (declare (type u32 at entry end-pos n) (ignore at entry end-pos n))
  nil)

(defmacro define-rec-fault-map (&key (vec t))
  "sorted per-block host-offset -> guest-PC and live-alias side-table for exact mid-block page-fault contexts. It holds
   the instructions whose code may touch guest memory (REC-FM-QUIET), the aliases live at one of them, and no block
   without one. It has a place for every block the table holds, and eight instructions and four aliases for each: full
   before the table is, it drops every block too, and says so (REC-FULL-CAUSE). VEC nil: the guest's fault wants the
   pc and the general registers alone, and no vector alias has a place in it"
  (let* ((blocks (ash 1 (- (rec-slot-bits-value) 1)))
         (insns (* 8 blocks))
         (aliases (* 4 blocks))
         (cur-max (+ +rec-max-insns+ 16))
         (has-vec (and (boundp '*rec-valias-n*) (boundp '*rec-valias-xmm*))))
    (unless has-vec (setq vec nil))
    `(progn
       (defconstant +rec-fm-blocks+ ,blocks)
       (defconstant +rec-fm-insns+ ,insns)
       (defconstant +rec-fm-aliases+ ,aliases)
       (defconstant +rec-fm-cur-max+ ,cur-max)
       (declaim (type (simple-array u32 (,blocks)) *rec-fm-start* *rec-fm-end* *rec-fm-iat* *rec-fm-aat*
                      ,@(when vec '(*rec-fm-vat*)))
                (type (simple-array u64 (,blocks)) *rec-fm-pc*)
                (type (simple-array u8 (,blocks)) *rec-fm-in* *rec-fm-an* ,@(when vec '(*rec-fm-vn*)))
                (type (simple-array u32 (,insns)) *rec-fm-ioff* *rec-fm-ivalid* ,@(when vec '(*rec-fm-ivvalid*)))
                (type (simple-array u16 (,insns)) *rec-fm-idpc*)
                (type (simple-array u8 (,insns)) *rec-fm-iidx*)
                (type (simple-array u16 (,aliases)) *rec-fm-alias* ,@(when vec '(*rec-fm-vreg*)))
                ,@(when vec
                    `((type (simple-array u32 (,aliases)) *rec-fm-voff*)
                      (type u32 *rec-fm-val-used*)))
                (type u32 *rec-fm-n* *rec-fm-in-used* *rec-fm-al-used* *rec-fm-at* *rec-fm-cur-n*)
                (type (simple-array u32 (,cur-max)) *rec-fm-cur-ioff* *rec-fm-cur-ivalid* *rec-fm-cur-ivvalid*)
                (type (simple-array u64 (,cur-max)) *rec-fm-cur-ipc*)
                (type (simple-array u8 (,cur-max)) *rec-fm-cur-iidx*))
       (define-tls *rec-fm-cur-ioff* *rec-fm-cur-ipc* *rec-fm-cur-iidx*
                   *rec-fm-cur-ivalid* *rec-fm-cur-ivvalid* *rec-fm-at* *rec-fm-cur-n*)
       (defparameter *rec-fm-start* (make-array ,blocks :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-end* (make-array ,blocks :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-pc* (make-array ,blocks :element-type 'u64 :initial-element 0))
       (defparameter *rec-fm-iat* (make-array ,blocks :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-aat* (make-array ,blocks :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-in* (make-array ,blocks :element-type 'u8 :initial-element 0))
       (defparameter *rec-fm-an* (make-array ,blocks :element-type 'u8 :initial-element 0))
       (defparameter *rec-fm-ioff* (make-array ,insns :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-idpc* (make-array ,insns :element-type 'u16 :initial-element 0))
       (defparameter *rec-fm-iidx* (make-array ,insns :element-type 'u8 :initial-element 0)
         "the instruction's place in its block")
       (defparameter *rec-fm-ivalid* (make-array ,insns :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-alias* (make-array ,aliases :element-type 'u16 :initial-element 0))
       ,@(when vec
           `((defparameter *rec-fm-vat* (make-array ,blocks :element-type 'u32 :initial-element 0))
             (defparameter *rec-fm-vn* (make-array ,blocks :element-type 'u8 :initial-element 0))
             (defparameter *rec-fm-ivvalid* (make-array ,insns :element-type 'u32 :initial-element 0))
             (defparameter *rec-fm-voff* (make-array ,aliases :element-type 'u32 :initial-element 0))
             (defparameter *rec-fm-vreg* (make-array ,aliases :element-type 'u16 :initial-element 0))
             (defparameter *rec-fm-val-used* 0)))
       (defparameter *rec-fm-n* 0)
       (defparameter *rec-fm-in-used* 0)
       (defparameter *rec-fm-al-used* 0)
       (defparameter *rec-fm-at* 0 "the instruction that REC-FM-MARK marked last")
       (defparameter *rec-fm-cur-n* 0 "number of REC-FM-MARK entries recorded for the current block")
       (defparameter *rec-fm-cur-ioff* (make-array ,cur-max :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-cur-ipc* (make-array ,cur-max :element-type 'u64 :initial-element 0))
       (defparameter *rec-fm-cur-iidx* (make-array ,cur-max :element-type 'u8 :initial-element 0))
       (defparameter *rec-fm-cur-ivalid* (make-array ,cur-max :element-type 'u32 :initial-element 0))
       (defparameter *rec-fm-cur-ivvalid* (make-array ,cur-max :element-type 'u32 :initial-element 0))

       (defun rec-fm-begin ()
         (setq *rec-fm-cur-n* 0 *rec-fm-at* 0)
         nil)

       (defun rec-fm-active-p () 1)

       (defun rec-fm-cur-pack (buf pos n)
         (declare (type (simple-array u8 (#.+rec-aot-cache-cap+)) buf) (type u32 pos n))
         (dotimes (g 32)
           (setf (aref buf (+ pos g))
                 (if (< g *rec-gprs-held*) (aref *rec-alias* g) +no-reg+)))
         (setq pos (+ pos 32))
         ,@(if has-vec
               `((let ((vn (min *rec-valias-n* 32)))
                   (declare (type u8 vn))
                   (setf (aref buf pos) vn)
                   (setq pos (1+ pos))
                   (dotimes (s 32)
                     (let ((off (if (and (< s vn) (/= (aref *rec-valias-gpr* s) 255) (= (aref *rec-valias-width* s) 128))
                                    (aref *rec-valias-off* s) #xFFFFFFFF))
                           (xr (if (< s vn) (aref *rec-valias-xmm* s) +no-reg+)))
                       (declare (type u32 off) (type u8 xr))
                       (setf (aref buf pos) (logand off #xFF)
                             (aref buf (1+ pos)) (logand (ash off -8) #xFF)
                             (aref buf (+ pos 2)) (logand (ash off -16) #xFF)
                             (aref buf (+ pos 3)) (logand (ash off -24) #xFF)
                             (aref buf (+ pos 4)) xr)
                       (setq pos (+ pos 5))))))
               `((setf (aref buf pos) 0)
                 (setq pos (1+ pos))
                 (dotimes (s 32)
                   (setf (aref buf pos) #xFF (aref buf (1+ pos)) #xFF
                         (aref buf (+ pos 2)) #xFF (aref buf (+ pos 3)) #xFF
                         (aref buf (+ pos 4)) +no-reg+)
                   (setq pos (+ pos 5)))))
         (dotimes (i n)
           (let ((ioff (aref *rec-fm-cur-ioff* i))
                 (iv (aref *rec-fm-cur-ivalid* i))
                 (ivv (aref *rec-fm-cur-ivvalid* i)))
             (declare (type u32 ioff iv ivv))
             (setf (aref buf pos) (logand ioff #xFF)
                   (aref buf (1+ pos)) (logand (ash ioff -8) #xFF)
                   (aref buf (+ pos 2)) (logand (ash ioff -16) #xFF)
                   (aref buf (+ pos 3)) (logand (ash ioff -24) #xFF)
                   (aref buf (+ pos 4)) (logand iv #xFF)
                   (aref buf (+ pos 5)) (logand (ash iv -8) #xFF)
                   (aref buf (+ pos 6)) (logand (ash iv -16) #xFF)
                   (aref buf (+ pos 7)) (logand (ash iv -24) #xFF)
                   (aref buf (+ pos 8)) (logand ivv #xFF)
                   (aref buf (+ pos 9)) (logand (ash ivv -8) #xFF)
                   (aref buf (+ pos 10)) (logand (ash ivv -16) #xFF)
                   (aref buf (+ pos 11)) (logand (ash ivv -24) #xFF))
             (setq pos (+ pos 12))))
         pos)

       (defun rec-fm-cur-unpack (buf pos n key ib)
         (declare (type (simple-array u8 (#.+rec-aot-cache-cap+)) buf) (type u32 pos n ib) (type u64 key))
         (dotimes (g 32)
           (when (< g *rec-gprs-held*)
             (setf (aref *rec-alias* g) (aref buf (+ pos g)))))
         (setq pos (+ pos 32))
         (let ((vn (min (aref buf pos) 32)))
           (declare (type u8 vn) (ignorable vn))
           (setq pos (1+ pos))
           ,@(when has-vec '((setq *rec-valias-n* vn)))
           (dotimes (s 32)
             (let ((off (logior (the u32 (aref buf pos))
                                (ash (the u32 (aref buf (1+ pos))) 8)
                                (ash (the u32 (aref buf (+ pos 2))) 16)
                                (ash (the u32 (aref buf (+ pos 3))) 24)))
                   (xr (aref buf (+ pos 4))))
               (declare (type u32 off) (type u8 xr) (ignorable off xr))
               ,@(when has-vec
                   `((when (< s vn)
                       (setf (aref *rec-valias-off* s) off
                             (aref *rec-valias-xmm* s) xr
                             (aref *rec-valias-gpr* s) (if (= off #xFFFFFFFF) 255 128)
                             (aref *rec-valias-width* s) 128))))
               (setq pos (+ pos 5)))))
         (dotimes (i n)
           (let ((ioff (logior (the u32 (aref buf pos))
                               (ash (the u32 (aref buf (1+ pos))) 8)
                               (ash (the u32 (aref buf (+ pos 2))) 16)
                               (ash (the u32 (aref buf (+ pos 3))) 24)))
                 (iv (logior (the u32 (aref buf (+ pos 4)))
                             (ash (the u32 (aref buf (+ pos 5))) 8)
                             (ash (the u32 (aref buf (+ pos 6))) 16)
                             (ash (the u32 (aref buf (+ pos 7))) 24)))
                 (ivv (logior (the u32 (aref buf (+ pos 8)))
                              (ash (the u32 (aref buf (+ pos 9))) 8)
                              (ash (the u32 (aref buf (+ pos 10))) 16)
                              (ash (the u32 (aref buf (+ pos 11))) 24))))
             (declare (type u32 ioff iv ivv))
             (setf (aref *rec-fm-cur-ioff* i) ioff
                   (aref *rec-fm-cur-ipc* i) (wrap 64 (+ key (* (the u64 i) (the u64 ib))))
                   (aref *rec-fm-cur-iidx* i) (the u8 i)
                   (aref *rec-fm-cur-ivalid* i) iv
                   (aref *rec-fm-cur-ivvalid* i) ivv)
             (setq pos (+ pos 12))))
         (setq *rec-fm-cur-n* n)
         pos)

       (defun rec-fm-mark (idx pos at)
         (declare (type u32 idx pos) (type u64 at))
         (let ((k *rec-fm-cur-n*))
           (declare (type u32 k))
           (if (< k +rec-fm-cur-max+)
               (let ((valid 0) (vvalid 0))
                 (declare (type u32 valid vvalid))
                 (dotimes (g (min *rec-gprs-held* 32))
                   (let ((r (aref *rec-alias* g)))
                     (declare (type u8 r))
                     (when (and (/= r +no-reg+)
                                (or (= *rec-aot* 1)
                                    (/= (aref *rec-gpr-first* g) 2)
                                    (logbitp (rec-alias-slot r) *rec-dirty*)))
                       (setq valid (logior valid (ash 1 g))))))
                 ,@(when has-vec
                     `((dotimes (s (min *rec-valias-n* 32))
                         (when (and (/= (aref *rec-valias-gpr* s) 255)
                                    (= (aref *rec-valias-width* s) 128)
                                    (or (= *rec-aot* 1)
                                        (/= (aref *rec-valias-first* s) 2)
                                        (logbitp s *rec-vdirty*)))
                           (setq vvalid (logior vvalid (ash 1 s)))))))
                 (setq *rec-fm-at* k *rec-fm-cur-n* (1+ k))
                 (setf (aref *rec-fm-cur-ioff* k) pos
                       (aref *rec-fm-cur-ipc* k) at
                       (aref *rec-fm-cur-iidx* k) (the u8 idx)
                       (aref *rec-fm-cur-ivalid* k) valid
                       (aref *rec-fm-cur-ivvalid* k) vvalid))
               (setq *rec-fm-at* +rec-fm-cur-max+)))
         nil)

       (defun rec-fm-pop ()
         (when (and (> *rec-fm-cur-n* 0)
                    (= *rec-fm-at* (- *rec-fm-cur-n* 1))
                    (= (aref *rec-fm-cur-ipc* *rec-fm-at*) *rec-insn-pc*))
           (setq *rec-fm-cur-n* (- *rec-fm-cur-n* 1)
                 *rec-fm-at* +rec-fm-cur-max+))
         nil)

       ;; an instruction that no fault can be in has no place in the block's code: +CODE-FULL+
       (defun rec-fm-quiet ()
         (when (and (< *rec-fm-at* *rec-fm-cur-n*)
                    (= (aref *rec-fm-cur-ipc* *rec-fm-at*) *rec-insn-pc*))
           (setf (aref *rec-fm-cur-ioff* *rec-fm-at*) +code-full+))
         nil)

       (defun rec-fm-full-p ()
         (or (>= *rec-fm-n* +rec-fm-blocks+)
             (> (+ *rec-fm-in-used* +rec-fm-cur-max+) +rec-fm-insns+)
             (> (+ *rec-fm-al-used* 32) +rec-fm-aliases+)
             ,@(when vec '((> (+ *rec-fm-val-used* 32) +rec-fm-aliases+)))))

       (defun rec-fm-reset ()
         (setq *rec-fm-n* 0 *rec-fm-in-used* 0 *rec-fm-al-used* 0 ,@(when vec '(*rec-fm-val-used* 0)))
         nil)

       (defun rec-fm-commit (at entry end-pos n)
         (declare (type u32 at entry end-pos n) (ignore n))
         (when (and (/= at +code-full+) (> *rec-fm-cur-n* 0) (<= *rec-fm-cur-n* +rec-fm-cur-max+) (not (rec-fm-full-p)))
           (let ((b *rec-fm-n*)
                 (iat *rec-fm-in-used*)
                 (aat *rec-fm-al-used*)
                 (pc0 (aref *rec-fm-cur-ipc* 0))
                 (in 0) (live 0)
                 (an 0)
                 ,@(when vec '((vat *rec-fm-val-used*) (vlive 0) (vn 0))))
             (declare (type u32 b iat aat live ,@(when vec '(vat vlive))) (type u64 pc0) (type u8 in an ,@(when vec '(vn))))
             (dotimes (k *rec-fm-cur-n*)
               (unless (= (aref *rec-fm-cur-ioff* k) +code-full+)
                 (let ((dst (+ iat in)))
                   (declare (type u32 dst))
                   (setf (aref *rec-fm-ioff* dst) (+ at (aref *rec-fm-cur-ioff* k))
                         (aref *rec-fm-idpc* dst)
                         (the u16 (logand (wrap 64 (- (aref *rec-fm-cur-ipc* k) pc0)) #xFFFF))
                         (aref *rec-fm-iidx* dst) (aref *rec-fm-cur-iidx* k)
                         (aref *rec-fm-ivalid* dst) (aref *rec-fm-cur-ivalid* k)
                         live (logior live (aref *rec-fm-cur-ivalid* k))
                         ,@(when vec
                             '((aref *rec-fm-ivvalid* dst) (aref *rec-fm-cur-ivvalid* k)
                               vlive (logior vlive (aref *rec-fm-cur-ivvalid* k))))
                         in (1+ in)))))
             (when (= in 0) (return-from rec-fm-commit nil))
             (setf (aref *rec-fm-start* b) (+ at entry)
                   (aref *rec-fm-end* b) (+ at end-pos)
                   (aref *rec-fm-pc* b) pc0
                   (aref *rec-fm-iat* b) iat
                   (aref *rec-fm-in* b) in
                   (aref *rec-fm-aat* b) aat
                   ,@(when vec '((aref *rec-fm-vat* b) vat)))
             (dotimes (g (min *rec-gprs-held* 32))
               (let ((r (aref *rec-alias* g)))
                 (declare (type u8 r))
                 (when (and (logbitp g live) (/= r +no-reg+) (< r 32) (< an 32))
                   (setf (aref *rec-fm-alias* (+ aat an)) (logior (ash g 8) r))
                   (setq an (1+ an)))))
             ,@(when vec
                 `((dotimes (s (min *rec-valias-n* 32))
                     (let ((off (aref *rec-valias-off* s))
                           (xr (aref *rec-valias-xmm* s)))
                       (declare (type u32 off) (type u8 xr))
                       (when (and (logbitp s vlive)
                                  (/= (aref *rec-valias-gpr* s) 255)
                                  (= (aref *rec-valias-width* s) 128)
                                  (/= off #xFFFFFFFF) (< xr 32) (< vn 32))
                         (setf (aref *rec-fm-voff* (+ vat vn)) off
                               (aref *rec-fm-vreg* (+ vat vn)) (logior (ash s 8) xr))
                         (setq vn (1+ vn)))))))
             (setf (aref *rec-fm-an* b) an ,@(when vec '((aref *rec-fm-vn* b) vn)))
             (setq *rec-fm-n* (1+ b)
                   *rec-fm-in-used* (+ iat in)
                   *rec-fm-al-used* (+ aat an)
                   ,@(when vec '(*rec-fm-val-used* (+ vat vn))))))
         nil)

       (defun rec-fm-find (host-off)
         "binary search *REC-FM-START*..*REC-FM-END* for HOST-OFF (under rec-lock) -> block index, or +REC-FM-BLOCKS+"
         (declare (type u32 host-off))
         (let ((lo 0) (hi *rec-fm-n*))
           (declare (type u32 lo hi))
           (loop
             (when (>= lo hi) (return +rec-fm-blocks+))
             (let* ((mid (ash (+ lo hi) -1))
                    (s (aref *rec-fm-start* mid))
                    (e (aref *rec-fm-end* mid)))
               (declare (type u32 mid s e))
               (cond ((< host-off s) (setq hi mid))
                     ((>= host-off e) (setq lo (1+ mid)))
                     (t (return mid)))))))

       (defun rec-fm-block-index (b host-off)
         "which of the instructions kept of fault-map block B, counted from 0, HOST-OFF is in (under rec-lock)"
         (declare (type u32 b host-off))
         (let ((iat (aref *rec-fm-iat* b))
               (in (aref *rec-fm-in* b))
               (best 0))
           (declare (type u32 iat best) (type u8 in))
           (dotimes (i in)
             (if (<= (aref *rec-fm-ioff* (+ iat i)) host-off)
                 (setq best i)
                 (return)))
           best))

       (defun rec-fm-block-insn (b host-off)
         "0-based instruction index of HOST-OFF inside fault-map block B (under rec-lock)"
         (declare (type u32 b host-off))
         (aref *rec-fm-iidx* (+ (aref *rec-fm-iat* b) (rec-fm-block-index b host-off))))

       (defun rec-fm-block-pc (b host-off)
         "exact guest PC of HOST-OFF inside fault-map block B (under rec-lock)"
         (declare (type u32 b host-off))
         (let ((iat (aref *rec-fm-iat* b))
               (pc0 (aref *rec-fm-pc* b))
               (best (rec-fm-block-index b host-off)))
           (declare (type u32 iat best) (type u64 pc0))
           (wrap 64 (+ pc0 (sext 16 (aref *rec-fm-idpc* (+ iat best)))))))

       (defun rec-fm-block-valid (b host-off)
         "32-bit mask of guest GPRs whose host alias is initialized at HOST-OFF in block B (under rec-lock)"
         (declare (type u32 b host-off))
         (aref *rec-fm-ivalid* (+ (aref *rec-fm-iat* b) (rec-fm-block-index b host-off))))

       ,@(when vec
           '((defun rec-fm-block-vvalid (b host-off)
               "32-bit mask of vector alias slots initialized at HOST-OFF in block B (under rec-lock)"
               (declare (type u32 b host-off))
               (aref *rec-fm-ivvalid* (+ (aref *rec-fm-iat* b) (rec-fm-block-index b host-off)))))))))

;;; ---- the heatmap: which instructions the blocks ran, and which chains of two and three ---------------------------
;;; In a kit with the guest-profile switch (REC-HEAT-P) each block that DEFINE-REC-GUEST's translator makes starts with
;;; a call that counts its entry, from the run loop and through a link alike. Linked blocks add only a run's sums to
;;; the chain record, which do not say which blocks ran. The rest is worked out from the counts: a block's
;;; instructions are kept with what each is (its number in the ISA, native or not, the price of the plan taken, as the
;;; search has it: docs/cost.md), and entries times instructions are added to the totals when every block is dropped
;;; (REC-RESET; a block dropped alone keeps its count until then) and when the summary is said.
;;;
;;; A block left before its end counts whole; the summary says how far that is off, from what the exits say they ran
;;; (REC-RAN). An entry is added with no lock: two host threads in one block at once can lose one, which the same
;;; line shows. A kit without the switch has none of this, in its own code or in the blocks'.

(defmacro rec-heat (&body body)
  "BODY in a kit that counts its blocks' instructions, nothing in another"
  (and (rec-heat-p) `(progn ,@body)))

(defmacro rec-heat-or (test heat)
  "TEST, or HEAT too in such a kit; in another TEST alone, whose C is then the same as with no heatmap"
  (if (rec-heat-p) `(or ,test ,heat) test))

(defmacro define-rec-heat ()
  (when (rec-heat-p)
    (let* ((blocks (ash 1 (- (rec-slot-bits-value) 1))) (insns (* 8 blocks)) (keys (ash 1 14)) (chains (ash 1 16)))
      `(progn
         (defconstant +rec-heat-blocks+ ,blocks)
         (defconstant +rec-heat-insns+ ,insns)
         (defconstant +rec-heat-none+ 8191 "the number of a word that no instruction decodes")
         (defconstant +rec-heat-keys+ ,keys "an instruction's key: its number in the ISA, and 8192 for a local table's")
         (defconstant +rec-heat-chains+ ,chains "places for chains, of two and of three together")
         (defconstant +rec-heat-probes+ 64 "the places one chain may take")
         (declaim (type (simple-array u64 (,blocks)) *rec-heat-runs*)
                  (type (simple-array u32 (,blocks)) *rec-heat-at*)
                  (type (simple-array u8 (,blocks)) *rec-heat-len*)
                  (type (simple-array u64 (,insns)) *rec-heat-insn*)
                  (type (simple-array u64 (#.+rec-max-insns+)) *rec-heat-cur*)
                  (type (simple-array u64 (,keys)) *rec-heat-native* *rec-heat-interp* *rec-heat-cost* *rec-heat-bare*)
                  (type (simple-array u64 (,chains)) *rec-heat-chain* *rec-heat-chain-runs* *rec-heat-chain-cost*)
                  (type (simple-array u64 (2)) *rec-heat-entries* *rec-heat-counted*)
                  (type (simple-array u64 (4)) *rec-heat-lost*)
                  (type u32 *rec-heat-n* *rec-heat-used* *rec-heat-id* *rec-heat-price* *rec-heat-top*)
                  (type u64 *rec-heat-stray* *rec-heat-top-v*))
         (declaim (type u8 *rec-heat-given*))
         (define-tls *rec-heat-cur* *rec-heat-id* *rec-heat-given* *rec-heat-price*)
         (defparameter *rec-heat-runs* (make-array ,blocks :element-type 'u64 :initial-element 0)
           "times each block was entered since its count was last added up")
         (defparameter *rec-heat-at* (make-array ,blocks :element-type 'u32 :initial-element 0)
           "its first instruction in *REC-HEAT-INSN*")
         (defparameter *rec-heat-len* (make-array ,blocks :element-type 'u8 :initial-element 0)
           "its instructions; 0: never put in the table")
         (defparameter *rec-heat-insn* (make-array ,insns :element-type 'u64 :initial-element 0)
           "an instruction of a block: its key, 2^14 when native, 2^32 times 1 + its plan's price (0: none known)")
         (defparameter *rec-heat-cur* (make-array +rec-max-insns+ :element-type 'u64 :initial-element 0)
           "those of the block being translated")
         (defparameter *rec-heat-id* 0 "the place of the block being translated")
         (defparameter *rec-heat-given* 0 "1: *REC-HEAT-ID* is the next translation's already")
         (defparameter *rec-heat-price* 0 "1 + the price of the plan just written, 0 for none")
         (defparameter *rec-heat-n* 1 "places given out; 0 is no block's")
         (defparameter *rec-heat-used* 0 "instructions kept in *REC-HEAT-INSN*")
         (defparameter *rec-heat-native* (make-array ,keys :element-type 'u64 :initial-element 0)
           "times each instruction ran natively")
         (defparameter *rec-heat-interp* (make-array ,keys :element-type 'u64 :initial-element 0)
           "times the blocks called the interpreter for it")
         (defparameter *rec-heat-cost* (make-array ,keys :element-type 'u64 :initial-element 0)
           "its native runs, each times its plan's price")
         (defparameter *rec-heat-bare* (make-array ,keys :element-type 'u64 :initial-element 0)
           "its native runs whose code is no plan's, so with no price")
         (defparameter *rec-heat-chain* (make-array ,chains :element-type 'u64 :initial-element 0)
           "a chain's keys, the first lowest, 14 bits each, and 2 or 3 from bit 42 on")
         (defparameter *rec-heat-chain-runs* (make-array ,chains :element-type 'u64 :initial-element 0))
         (defparameter *rec-heat-chain-cost* (make-array ,chains :element-type 'u64 :initial-element 0))
         (defparameter *rec-heat-lost* (make-array 4 :element-type 'u64 :initial-element 0)
           "element 2, 3: runs of chains of so many that found no place")
         (defparameter *rec-heat-entries* (make-array 2 :element-type 'u64 :initial-element 0)
           "entries counted, of the address table's blocks and of a local one's")
         (defparameter *rec-heat-counted* (make-array 2 :element-type 'u64 :initial-element 0) "their instructions")
         (defparameter *rec-heat-stray* 0 "entries of blocks with no place")
         (defparameter *rec-heat-top* 0 "REC-HEAT-NEXT's place")
         (defparameter *rec-heat-top-v* 0 "and its value")

         (defun rec-heat-full-p ()
           "no room for one more block's instructions? Then every block is dropped (REC-FULL-CAUSE)"
           (or (>= *rec-heat-n* +rec-heat-blocks+) (> (+ *rec-heat-used* +rec-max-insns+) +rec-heat-insns+)))

         (defun rec-heat-begin (locked)
           "a place for the block about to be translated, LOCKED 1 with the translation lock held. A lookup that
            translates under the lock takes the place first and says so (*REC-HEAT-GIVEN*)"
           (declare (type u8 locked))
           (when (= *rec-heat-given* 1)
             (setq *rec-heat-given* 0)
             (return-from rec-heat-begin nil))
           (when (= locked 0) (rec-lock))
           (setq *rec-heat-id* 0)
           (unless (rec-heat-full-p)
             (setq *rec-heat-id* *rec-heat-n* *rec-heat-n* (+ *rec-heat-n* 1))
             (setf (aref *rec-heat-len* *rec-heat-id*) 0))
           (when (= locked 0) (host-rec-unlock))
           nil)

         (defun rec-heat-entered (id)
           "a block with place ID was entered -> true, which ends the run, for a place there is not"
           (declare (type u64 id))
           (let ((bad (>= id +rec-heat-blocks+)))
             (unless bad (setf (aref *rec-heat-runs* id) (wrap 64 (+ (aref *rec-heat-runs* id) 1))))
             bad))

         (defun rec-heat-keep (n)
           "the block just translated, N instructions, went into its table (the translation lock held)"
           (declare (type u32 n))
           (when (/= *rec-heat-id* 0)
             (setf (aref *rec-heat-at* *rec-heat-id*) *rec-heat-used*
                   (aref *rec-heat-len* *rec-heat-id*) n)
             (dotimes (i n) (setf (aref *rec-heat-insn* (+ *rec-heat-used* i)) (aref *rec-heat-cur* i)))
             (setq *rec-heat-used* (+ *rec-heat-used* n)))
           nil)

         (defun rec-heat-chain-add (key runs price)
           "RUNS more of the chain KEY, PRICE for each"
           (declare (type u64 key runs price))
           (let ((h (wrap 32 (ash (wrap 64 (* key #x9E3779B97F4A7C15)) -48))))
             (declare (type u32 h))
             (dotimes (p +rec-heat-probes+)
               (let* ((i (logand (+ h p) (- +rec-heat-chains+ 1))) (k (aref *rec-heat-chain* i)))
                 (declare (type u32 i) (type u64 k))
                 (when (or (= k key) (= k 0))
                   (setf (aref *rec-heat-chain* i) key
                         (aref *rec-heat-chain-runs* i) (wrap 64 (+ (aref *rec-heat-chain-runs* i) runs))
                         (aref *rec-heat-chain-cost* i) (wrap 64 (+ (aref *rec-heat-chain-cost* i) (* runs price))))
                   (return-from rec-heat-chain-add nil))))
             (let ((size (logand (ash key -42) 3)))
               (declare (type u32 size))
               (setf (aref *rec-heat-lost* size) (wrap 64 (+ (aref *rec-heat-lost* size) runs)))))
           nil)

         (defun rec-heat-fold ()
           "the entries counted so far added up, and counted from 0 again"
           (setq *rec-heat-stray* (wrap 64 (+ *rec-heat-stray* (aref *rec-heat-runs* 0))))
           (setf (aref *rec-heat-runs* 0) 0)
           (dotimes (b *rec-heat-n*)
             (let ((runs (aref *rec-heat-runs* b)) (at (aref *rec-heat-at* b)) (len (aref *rec-heat-len* b))
                   (k1 0) (k2 0) (c1 0) (c2 0))
               (declare (type u64 runs) (type u32 at len c1 c2) (type (unsigned-byte 14) k1 k2))
               (when (and (> runs 0) (> len 0))
                 (setf (aref *rec-heat-runs* b) 0)
                 (let ((g (if (>= (logand (aref *rec-heat-insn* at) (- +rec-heat-keys+ 1)) 8192) 1 0)))
                   (declare (type u32 g))
                   (setf (aref *rec-heat-entries* g) (wrap 64 (+ (aref *rec-heat-entries* g) runs))
                         (aref *rec-heat-counted* g) (wrap 64 (+ (aref *rec-heat-counted* g) (* runs len)))))
                 (dotimes (i len)
                   (let* ((e (aref *rec-heat-insn* (+ at i)))
                          (k (logand e (- +rec-heat-keys+ 1)))
                          (known (wrap 32 (ash e -32)))
                          (c (if (= known 0) 0 (1- known))))
                     (declare (type u64 e) (type (unsigned-byte 14) k) (type u32 known c))
                     (if (logbitp 14 e)
                         (progn
                           (setf (aref *rec-heat-native* k) (wrap 64 (+ (aref *rec-heat-native* k) runs))
                                 (aref *rec-heat-cost* k) (wrap 64 (+ (aref *rec-heat-cost* k) (* runs c))))
                           (when (= known 0)
                             (setf (aref *rec-heat-bare* k) (wrap 64 (+ (aref *rec-heat-bare* k) runs)))))
                         (setf (aref *rec-heat-interp* k) (wrap 64 (+ (aref *rec-heat-interp* k) runs))))
                     (when (>= i 1)
                       (rec-heat-chain-add (logior k1 (ash k 14) (ash 2 42)) runs (+ c1 c)))
                     (when (>= i 2)
                       (rec-heat-chain-add (logior k2 (ash k1 14) (ash k 28) (ash 3 42)) runs (+ c2 c1 c)))
                     (setq k2 k1 c2 c1 k1 k c1 c))))))
           nil)

         (defun rec-heat-reset ()
           "every block is dropped: what they ran added up, and their places free"
           (rec-heat-fold)
           (setq *rec-heat-n* 1 *rec-heat-used* 0)
           nil)

         (defun rec-heat-value (what g i)
           "the value that list WHAT of table G (0 the address table, 1 a local one) goes by at I: 0 an instruction's
            runs, 1 its cost; a chain's runs (4 of two, 6 of three) or cost (5, 7)"
           (declare (type u32 what g i))
           (if (< what 2)
               (let ((k (+ i (* 8192 g))))
                 (declare (type u32 k))
                 (if (= what 0)
                     (wrap 64 (+ (aref *rec-heat-native* k) (aref *rec-heat-interp* k)))
                     (aref *rec-heat-cost* k)))
               (let ((c (aref *rec-heat-chain* i)))
                 (declare (type u64 c))
                 (cond ((/= (ash c -42) (ash what -1)) 0)
                       ((/= (logand (ash c -13) 1) g) 0)
                       ((logbitp 0 what) (aref *rec-heat-chain-cost* i))
                       (t (aref *rec-heat-chain-runs* i))))))

         (defun rec-heat-next (what g rank)
           "the next of list WHAT of G, the highest first (RANK 0) and equals by place, in *REC-HEAT-TOP* -> false when
            there is none"
           (declare (type u32 what g rank))
           (let ((best 0) (at 0) (last-v *rec-heat-top-v*) (last-i *rec-heat-top*))
             (declare (type u64 best last-v) (type u32 at last-i))
             (dotimes (i (if (< what 2) 8192 +rec-heat-chains+))
               (let ((v (rec-heat-value what g i)))
                 (declare (type u64 v))
                 (when (and (> v best) (or (= rank 0) (< v last-v) (and (= v last-v) (> i last-i))))
                   (setq best v at i))))
             (setq *rec-heat-top-v* best *rec-heat-top* at)
             (> best 0)))))))
(define-rec-heat)

(defmacro define-rec-heat-guest (prefix state word decode g most)
  "what the heatmap has of one guest of DEFINE-REC-GUEST: P-HEAT-ENTER, which its blocks start with; P-HEAT-NOTE, an
   instruction of the block being translated; P-SAY-HEAT, the summary's lines and the file's. DECODE: its word's
   number in the ISA, MOST the highest. G: 1 for a local table's guest"
  (when (>= most 8191) (error "define-rec-heat-guest: ~S has instruction ~D, and a key holds 8190" prefix most))
  (let* ((p (symbol-name prefix)) (low (string-downcase p)))
    (flet ((n (s) (intern (format nil "~A-~A" p s) :rec))
           (str (&rest parts) `(progn ,@(loop for x in parts
                                              collect (if (stringp x) `(host-write-string ,x) `(host-write-udec ,x))))))
      (let ((name (n "WRITE-INTERP-NAME")) (chain (n "HEAT-CHAIN")) (rows (n "HEAT-ROWS")) (top (n "HEAT-TOP"))
            (ran (if (= g 1) '(lcode-ran) '(rec-ran))))
        `(progn
           (define-entry ,(n "HEAT-ENTER") ,(format nil "~A_heat_enter" (substitute #\_ #\- low)) (cpu insn)
             (declare (type ,state cpu) (type ,word insn) (ignorable cpu))
             (rec-heat-entered insn))
           (defun ,(n "HEAT-NOTE") (i insn native)
             "instruction I of the block being translated is INSN, NATIVE 1 or interpreted 0"
             (declare (type u32 i native) (type ,word insn))
             (setf (aref *rec-heat-cur* i)
                   (logior (logand (,decode insn) 8191) ,(* 8192 g) (ash native 14)
                           (wrap 64 (ash (the u64 *rec-heat-price*) 32))))
             nil)
           (defun ,chain (c first between last)
             "the names of the chain C, with the text FIRST, BETWEEN and LAST around them"
             (declare (type u64 c) (type string first between last))
             (let ((rest c))
               (declare (type u64 rest))
               (host-write-string first)
               (dotimes (k (wrap 32 (ash c -42)))
                 (when (> k 0) (host-write-string between))
                 (,name (wrap 32 (logand rest 8191)))
                 (setq rest (ash rest -14)))
               (host-write-string last))
             nil)
           (defun ,top (what)
             "the ten highest of list WHAT (REC-HEAT-VALUE), after the line's start"
             (declare (type u32 what))
             (dotimes (r 10)
               (unless (rec-heat-next what ,g r) (return))
               (when (> r 0) (host-write-string ","))
               (host-write-string " ")
               (if (< what 2)
                   (,name *rec-heat-top*)
                   (,chain (aref *rec-heat-chain* *rec-heat-top*) "" " + " ""))
               (host-write-string " ")
               ;; a price is a thousandth of a cycle
               (host-write-udec (if (logbitp 0 what) (floor *rec-heat-top-v* 1000) *rec-heat-top-v*)))
             (host-newline)
             nil)
           (defun ,rows ()
             "every count as JSON lines (docs/run.md)"
             ,(str (format nil "{\"guest\":\"~A\",\"kind\":\"total\",\"entries\":" low) `(aref *rec-heat-entries* ,g)
                   ",\"insns\":" `(aref *rec-heat-counted* ,g) ",\"ran\":" ran
                   ",\"lost2\":" '(aref *rec-heat-lost* 2) ",\"lost3\":" '(aref *rec-heat-lost* 3) "}")
             (host-newline)
             (dotimes (i 8192)
               (let ((k (+ i ,(* 8192 g))))
                 (declare (type u32 k))
                 (when (> (rec-heat-value 0 ,g i) 0)
                   (host-write-string ,(format nil "{\"guest\":\"~A\",\"kind\":\"insn\",\"names\":[\"" low))
                   (,name i)
                   ,(str "\"],\"runs\":" `(rec-heat-value 0 ,g i) ",\"interpreted\":" '(aref *rec-heat-interp* k)
                         ",\"unpriced\":" '(aref *rec-heat-bare* k) ",\"cost\":" '(aref *rec-heat-cost* k) "}")
                   (host-newline))))
             (dotimes (i +rec-heat-chains+)
               (when (or (> (rec-heat-value 4 ,g i) 0) (> (rec-heat-value 6 ,g i) 0))
                 (host-write-string ,(format nil "{\"guest\":\"~A\",\"kind\":\"chain\",\"names\":[" low))
                 (,chain (aref *rec-heat-chain* i) "\"" "\",\"" "\"")
                 ,(str "],\"runs\":" '(aref *rec-heat-chain-runs* i) ",\"cost\":" '(aref *rec-heat-chain-cost* i) "}")
                 (host-newline)))
             nil)
           (defun ,(n "SAY-HEAT") ()
             "the summary's lines of what the blocks ran, and the file's when --heatmap names one"
             (rec-lock)
             (rec-heat-fold)
             (host-rec-unlock)
             (let ((counted (aref *rec-heat-counted* ,g)) (ran ,ran))
               (declare (type u64 counted ran))
               (when (> counted 0)
                 ,(str (format nil "run: ~A blocks entered " low) `(aref *rec-heat-entries* ,g) " times, whole "
                       'counted " instructions; their exits say " 'ran ", ")
                 (if (>= counted ran)
                     ,(str '(- counted ran) " fewer (blocks left early)")
                     ,(str '(- ran counted) " more (entries two threads made at once)"))
                 (when (> *rec-heat-stray* 0) ,(str "; entries of blocks with no place " '*rec-heat-stray*))
                 (host-newline)
                 ,@(loop for (what text) in '((0 "most run:") (1 "most cost (cycles, by the plans' prices):")
                                              (4 "pairs most run:") (5 "pairs most cost:")
                                              (6 "triples most run:") (7 "triples most cost:"))
                         append `((host-write-string ,(format nil "run: ~A ~A" low text)) (,top ,what)))
                 (when (or (> (aref *rec-heat-lost* 2) 0) (> (aref *rec-heat-lost* 3) 0))
                   ,(str "run: chains with no place in the table, of two " '(aref *rec-heat-lost* 2) ", of three "
                         '(aref *rec-heat-lost* 3))
                   (host-newline))
                 (when (= (host-console-file "HEATMAP" 1) 1)
                   (,rows)
                   (host-console-file "HEATMAP" 0))))
             nil))))))

(defconstant +rec-modes-max+ 64 "modes that the table's blocks can have at once; one more, and it is emptied first")
(declaim (type (simple-array u32 (64)) *rec-modes* *rec-mode-blocks*) (type u32 *rec-modes-n*))
(defparameter *rec-modes* (make-array 64 :element-type 'u32 :initial-element 0)
  "the modes that blocks in the table have (REC-KEY-IN-MODE): [0] is the start's, 0")
(defparameter *rec-mode-blocks* (make-array 64 :element-type 'u32 :initial-element 0)
  "how many blocks were made in each of *REC-MODES* but the start's, which has the rest")
(defparameter *rec-modes-n* 1 "how many of *REC-MODES* there are")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-two-p ()
    "are there two guests' recompilers in the kit (second.lisp)?"
    rec-kit:*shared*))

(defmacro rec-main-p ()
  "in a kit with two, is this recompiler the main one?"
  `(= rec-kit:*main* ,(if (rec-second-p) 1 0)))

(declaim (type u32 *rec-region-resets*))
(defparameter *rec-region-resets* 0 "the region's resets (host-code-resets) that this table's blocks are of")

(defmacro define-rec-region-wish ()
  "what a kit's second recompiler (docs/rec.md) asks of the first, the region's owner. The second runs on the owner's host
   thread, and that may be from inside one of the owner's blocks: a device's access that lets the other CPU catch up. So it
   never empties the region, which has the block that the access returns to. It leaves the wish, and interprets what has
   no block; the owner grants it before its next lookup, where it empties the region for itself too"
  (when (and (rec-two-p) (not (rec-second-p)))
    '(progn (declaim (type u8 rec-kit:*region-full*))
            (defparameter rec-kit:*region-full* 0 "1: a block of the second recompiler did not fit in the region"))))
(define-rec-region-wish)

(defmacro rec-region-reset ()
  "the region emptied, by the recompiler that owns it: in a kit with two the other has its blocks there too, and only
   drops its table (REC-REGION-FOLLOW)"
  (if (rec-two-p)
      '(when (rec-main-p) (host-code-reset) (setq rec-kit:*region-full* 0))
      '(host-code-reset)))

(defmacro rec-region-following ()
  "in a kit with two, before a block is looked up, no lock held: the owner's REC-REGION-GRANT, the other's
   REC-REGION-FOLLOW"
  (when (rec-two-p) '(if (rec-main-p) (rec-region-grant) (rec-region-follow))))

(defmacro define-rec-words-check ((at) &key fetch (bytes 4))
  "Blocks that can be held against the guest's memory: an instruction that invalidates every cached instruction says
   that any code may be another, and most is not. Each slot keeps a digest of its block's own words. FETCH is the word
   at guest address AT, BYTES its size. The guest's lookup reads the words before it translates (REC-WORDS-READ): a
   store that comes while it does leaves a digest too old, whose block goes at the next check, where words read
   afterwards would vouch for a block of the old ones. It notes the digest as it puts the block in (REC-WORDS-NOTE),
   and the invalidation drops only a block that no longer stands (REC-WORDS-STAND-P). FETCH must reach the block's
   memory at both times, so a guest whose blocks are keyed by virtual address alone asks when the block is next
   entered. The digest covers the words from the block's start on and nothing else. A traced block, made of words from
   elsewhere too, never stands; a guest whose translation looks at any other word (the next block's, for the flags it
   reads) must count that word too before it declares this"
  `(progn
     (declaim (type (simple-array u64 (,(ash 1 (rec-slot-bits)))) *rec-words*)
              (type (simple-array u32 (#.+rec-max-insns+)) *rec-words-now*) (type u32 *rec-words-now-n*))
     (defparameter *rec-words* (make-array ,(ash 1 (rec-slot-bits)) :element-type 'u64 :initial-element 0)
       "each slot's digest of the guest words that its block was made from, 0 for a block that never stands")
     (defparameter *rec-words-now* (make-array +rec-max-insns+ :element-type 'u32 :initial-element 0)
       "the words where a block is about to be translated")
     (defparameter *rec-words-now-n* 0 "how many they are")
     (defun rec-words-mix (h w)
       "the digest H with the word W after it"
       (declare (type u64 h) (type u32 w))
       (let ((x (wrap 64 (* (logxor h (the u64 w)) #x9E3779B97F4A7C15))))
         (declare (type u64 x))
         (logxor x (ash x -32))))
     (defun rec-words-read (pc most)
       "the words from PC on, MOST at most, before the block there is translated (under the translation lock)"
       (declare (type u64 pc) (type u32 most))
       (setq *rec-words-now-n* (min most +rec-max-insns+))
       (let ((,at pc))
         (declare (type u64 ,at))
         (dotimes (i *rec-words-now-n*)
           (setf (aref *rec-words-now* i) ,fetch)
           (setq ,at (wrap 64 (+ ,at ,bytes)))))
       nil)
     (defun rec-words-note (slot n)
       "SLOT's block, just translated, is made from the first N words that REC-WORDS-READ found"
       (declare (type u32 slot n))
       (let ((h #xCBF29CE484222325))
         (declare (type u64 h))
         (dotimes (i (min n *rec-words-now-n*))
           (setq h (rec-words-mix h (aref *rec-words-now* i))))
         (setf (aref *rec-words* slot)
               (if (or (> n *rec-words-now-n*) (/= *rec-blk-trace* 0) (/= *rec-blk-tr-span* 0)) 0 h)))
       nil)
     (defun rec-words-stand-p (slot pc)
       "are the words that SLOT's block, at PC, was made from still there?"
       (declare (type u32 slot) (type u64 pc))
       (let ((h #xCBF29CE484222325) (,at pc))
         (declare (type u64 h ,at))
         (dotimes (i (aref *rec-len* slot))
           (setq h (rec-words-mix h ,fetch) ,at (wrap 64 (+ ,at ,bytes))))
         (and (/= h 0) (= (aref *rec-words* slot) h))))))

(defun rec-reset ()
  "drop every block, of every table in the region (no other thread running
   or looking up one)"
  (dotimes (k 2) (setf (aref *rec-used-by* k) 0))
  ;; every tag that is not 0 is a block's or a dropped block's tombstone (rec-drop), in a slot the list holds
  (dotimes (i *rec-held*)
    (let ((s (aref *rec-held-at* i)))
      (declare (type u32 s))
      ;; the probe's first table names held blocks alone (REC-DROP empties a dropped one's place)
      (setf (aref *rec-ibtc* (rec-ibtc-slot (wrap 64 (- (aref *rec-tag* s) 1)))) 0
            (aref *rec-tag* s) 0
            (aref *rec-slot-in-head* s) 0
            (aref *rec-tr-span* s) 0
            (aref *rec-slot-dep-head* s) 0)))
  (dotimes (c (min *rec-cells* +code-links+))
    (setf (aref *rec-cell-to* c) 0))
  (setq *rec-cleared* (wrap 64 (+ *rec-cleared* *rec-held*)))
  (setq *rec-held* 0 *rec-cells* 0 *rec-cells-once* 0 *rec-gen* (wrap 32 (+ *rec-gen* 1))
        *rec-traces-held* 0 *rec-unlinks-due* 0 *rec-dropped-qn* 0 *rec-dropped-overflow* 0
        *rec-prelink-qn* 0 *rec-modes-n* 1)
  (rec-cfg-reset)
  (rec-fm-reset)
  (rec-ras-invalidate)
  (rec-heat (rec-heat-reset))
  (rec-region-reset)
  (setq *rec-region-resets* (host-code-resets))
  (rec-reset-others)
  nil)

(defun rec-region-follow ()
  "when the region was emptied the blocks went, and the table drops them"
  (unless (= (host-code-resets) *rec-region-resets*) (rec-reset))
  nil)

(defun rec-drop (key)
  "forget the block of KEY, if there is one: its slot becomes a tombstone
   (tag 1, the key 0's, which no guest block has), which a probe passes
   over, so the blocks after it in their probe sequence stay found, until
   another block takes the slot (rec-slot). Where several threads look
   blocks up in this table, the others are stopped (rec-stop-world): one
   that found the slot would read the fields of the block that takes it"
  (declare (type u64 key))
  (let ((slot (rec-slot key)))
    (declare (type u32 slot))
    (when (= (aref *rec-tag* slot) (wrap 64 (1+ key)))
      (rec-ras-invalidate)
      (rec-dep-clear-slot slot)
      (setf (aref *rec-tag* slot) 1
            (aref *rec-ibtc* (rec-ibtc-slot key)) 0)
      (setq *rec-unlinks-due* 1)
      (when (= *rec-dropped-overflow* 0)
        (if (< *rec-dropped-qn* +rec-dropped-cap+)
            (progn
              (setf (aref *rec-dropped-q* *rec-dropped-qn*) slot)
              (setq *rec-dropped-qn* (+ *rec-dropped-qn* 1)))
            (setq *rec-dropped-overflow* 1)))))
  nil)

(defun rec-ras-prepare (pc slot mode-p)
  "sync this thread's TLS RAS/PIC epoch, arm chain->ras for bare-PC unmode-keyed runs, and seed target cache/PIC"
  (declare (type u64 pc) (type u32 slot) (type u8 mode-p))
  (rec-ras-sync-epoch)
  (if (and (= *rec-ras-enabled* 1) (= mode-p 0) (= *rec-blk-key-hi* 0)
           (rec-link-pc-only-p) (not (rec-link-ctx-p)))
      (progn
        (host-code-chain-ras-set (host-rec-ras-at *rec-ras-buf*))
        (when (and (= (aref *rec-hook* slot) 0) (> (aref *rec-len* slot) 0))
          (let* ((entry (wrap 64 (+ (host-code-base) (aref *rec-entry* slot))))
                 (len (aref *rec-len* slot))
                 (idx (logand (ash pc (- (rec-slot-shift))) +rec-ras-cache-mask+))
                 (cword (+ +rec-ras-cache-word+ (* idx +rec-ras-slot-words+))))
            (declare (type u64 entry) (type u32 len idx cword))
            (host-rec-ras-slot-set *rec-ras-buf* cword entry pc len)
            (host-rec-ras-slot-set *rec-ras-buf* +rec-ras-pic-word+ entry pc len))))
      (host-code-chain-ras-set 0))
  nil)

(defun rec-home (key)
  "the first slot the block of KEY is probed from: a multiplicative hash of
   the key from bit (rec-slot-shift) on (the instructions' alignment), so
   that code at any stride spreads over the table"
  (declare (type u64 key))
  (ash (wrap 64 (* (ash key (- (rec-slot-shift))) #x9E3779B97F4A7C15)) (- +rec-slot-bits+ 64)))

(defun rec-slot (key)
  "the slot of the block of KEY (its guest address, and its mode:
   rec-block-begin), or the slot it would take: probing linearly from its
   home (rec-home) past other keys' blocks and tombstones (rec-drop) to its
   tag or to an empty slot. No block: the first tombstone passed, or the
   empty slot when there was none. The table is at most half full
   (+rec-held-max+, tombstones counted), so a probe ends"
  (declare (type u64 key))
  (let ((s (rec-home key))
        (tag (wrap 64 (1+ key)))
        (free +rec-slots+))             ; the first tombstone passed, +rec-slots+ for none
    (declare (type u32 s free))
    (loop
      (let ((at (host-rec-tag *rec-tag* s)))
        (cond ((= at tag) (return s))
              ((= at 0) (return (if (= free +rec-slots+) s free)))
              ((and (= at 1) (= free +rec-slots+)) (setq free s))))
      (setq s (logand (1+ s) (- +rec-slots+ 1))))))

;;; A block longer than the instructions a turn has left gives way to a short block of the same code under a class in
;;; its key (the ADSP's form, src/rec/a32.lisp): class 1 has 16 instructions at the most, class 2 has 4 and class 3 has
;;; 1, so the short block always fits what is left. The a32 keeps the class in the key's top two bits; another guest
;;; mixes it into its own key.
(defun rec-short-class (left)
  "the class (1, 2 or 3) of a short block for LEFT instructions left: 1 at 16 and more, 2 at 4 to 15, 3 below 4"
  (declare (type u32 left))
  (cond ((>= left 16) 1) ((>= left 4) 2) (t 3)))

(defun rec-short-most (class)
  "the most instructions a block of CLASS may have: 64 for 0, 16, 4 or 1 for 1, 2 or 3"
  (declare (type u32 class))
  (ash +rec-max-insns+ (* -2 class)))

;;; The links' table: a guest whose table keys a block by more than its address (the A57: the physical page too) knows
;;; at an exit only what its links compare, the pc with a context in it (rec-link-ctx-p). The table probe of such a
;;; guest looks that key up here, in the first slots of a table laid out as the blocks' (the probe's stub is the same).
;;; The run loop puts the block it goes on into there where it fills a cell, and the entry holds as long as the cell
;;; would: a block that goes empties it. One host thread runs such a guest's blocks.

(defconstant +rec-links-bits+ (min 14 (rec-slot-bits)))   ; its slots are the first of arrays as long as the blocks'

(defmacro define-rec-link-table ()
  "the links' table, and the probe's stub that reads it"
  (flet ((pad (n w) (if (fboundp 'dram-decorrelated-length) (dram-decorrelated-length n w) n)))
    (let ((n (ash 1 (rec-slot-bits))))
      `(progn
         (declaim (type (simple-array u64 (,(pad n 8))) *rec-links-tag*)
                  (type (simple-array u32 (,(pad n 4))) *rec-links-entry*)
                  (type (simple-array u8 (,(pad n 1))) *rec-links-len* *rec-links-hook*)
                  (type (simple-array u32 (,(ash 1 (- +rec-links-bits+ 1)))) *rec-links-at*)
                  (type u32 *rec-links-n*))
         (defparameter *rec-links-tag* (make-array ,(pad n 8) :element-type '(unsigned-byte 64) :initial-element 0)
           "a link's key + 1 in each slot, 0 for none")
         (defparameter *rec-links-entry* (make-array ,(pad n 4) :element-type '(unsigned-byte 32) :initial-element 0)
           "its block's *REC-ENTRY*")
         (defparameter *rec-links-len* (make-array ,(pad n 1) :element-type '(unsigned-byte 8) :initial-element 0)
           "its block's *REC-LEN*")
         (defparameter *rec-links-hook* (make-array ,(pad n 1) :element-type '(unsigned-byte 8) :initial-element 0)
           "0: a link goes to no hook")
         (defparameter *rec-links-at* (make-array ,(ash 1 (- +rec-links-bits+ 1)) :element-type '(unsigned-byte 32)
                                                                                    :initial-element 0)
           "the slots that hold one, the first *REC-LINKS-N*")
         (defparameter *rec-links-n* 0)

         (defun rec-links-clear ()
           "no link: a block went"
           (dotimes (i *rec-links-n*) (setf (aref *rec-links-tag* (aref *rec-links-at* i)) 0))
           (setq *rec-links-n* 0)
           nil)

         (defun rec-links-slot (key)
           "the slot of KEY's link, or the empty one it would take"
           (declare (type u64 key))
           (let ((s (ash (wrap 64 (* (ash key (- (rec-slot-shift))) #x9E3779B97F4A7C15)) (- +rec-links-bits+ 64))))
             (declare (type u32 s))
             (loop
               (let ((at (aref *rec-links-tag* s)))
                 (when (or (= at 0) (= at (wrap 64 (1+ key)))) (return s)))
               (setq s (logand (1+ s) ,(- (ash 1 +rec-links-bits+) 1))))))

         (defun rec-links-put (key slot)
           "an exit whose links' key is KEY goes on into the block in SLOT; at most half full, then empty again"
           (declare (type u64 key) (type u32 slot))
           (let ((s (rec-links-slot key)))
             (declare (type u32 s))
             (when (= (aref *rec-links-tag* s) 0)
               (when (= *rec-links-n* ,(ash 1 (- +rec-links-bits+ 1)))
                 (rec-links-clear)
                 (setq s (rec-links-slot key)))
               (setf (aref *rec-links-at* *rec-links-n*) s)
               (setq *rec-links-n* (+ *rec-links-n* 1)))
             (setf (aref *rec-links-entry* s) (aref *rec-entry* slot)
                   (aref *rec-links-len* s) (aref *rec-len* slot)
                   (aref *rec-links-tag* s) (wrap 64 (1+ key))))
           nil)

         (defun rec-links-reference (cell key left)
           "the reference of the probe of the exit whose first cell is CELL: does it go on through KEY's link?"
           (declare (type u32 cell left) (type u64 key))
           (let ((s (rec-links-slot key)))
             (declare (type u32 s))
             (and (= (aref *ref-link-probe* cell) 1) (/= (aref *rec-links-tag* s) 0)
                  (<= (aref *rec-links-len* s) left))))

         (defun rec-probe-stub-write ()
           "table probe stub for the links' table in *rec-code* from 0 -> its length"
           (rec-probe-stub-write-at (host-rec-tags-at *rec-links-tag*) (host-rec-entries-at *rec-links-entry*)
                                    (host-rec-bytes-at *rec-links-len*) (host-rec-bytes-at *rec-links-hook*)
                                    (host-code-base) (rec-slot-shift) +rec-links-bits+))))))

(defun rec-cell-detach (cell)
  "remove CELL from its current target slot's reverse-link list, if linked"
  (declare (type u32 cell))
  (let ((to (aref *rec-cell-to* cell)))
    (declare (type u32 to))
    (unless (= to 0)
      (let ((slot (1- to))
            (prev (aref *rec-cell-in-prev* cell))
            (next (aref *rec-cell-in-next* cell)))
        (declare (type u32 slot prev next))
        (if (= prev 0)
            (setf (aref *rec-slot-in-head* slot) next)
            (setf (aref *rec-cell-in-next* (1- prev)) next))
        (unless (= next 0)
          (setf (aref *rec-cell-in-prev* (1- next)) prev))
        (setf (aref *rec-cell-in-prev* cell) 0
              (aref *rec-cell-in-next* cell) 0
              (aref *rec-cell-to* cell) 0))))
  nil)

(defun rec-cell-attach (cell slot)
  "insert unlinked CELL at the head of SLOT's reverse-link list and record *rec-cell-to*"
  (declare (type u32 cell slot))
  (let ((head (aref *rec-slot-in-head* slot)))
    (declare (type u32 head))
    (setf (aref *rec-cell-in-prev* cell) 0
          (aref *rec-cell-in-next* cell) head)
    (unless (= head 0)
      (setf (aref *rec-cell-in-prev* (1- head)) (1+ cell)))
    (setf (aref *rec-slot-in-head* slot) (1+ cell)
          (aref *rec-cell-to* cell) (1+ slot)))
  nil)

(defmacro rec-no-cell (fn)
  "in a kit with two FN gives the one that does not own the region no cell: they are the region's, so its blocks do
   not link"
  (when (rec-two-p) `(unless (rec-main-p) (return-from ,fn +code-full+))))

(defun rec-new-cell ()
  "a link cell for the block being written, emptied; +code-full+ when exhausted"
  (rec-no-cell rec-new-cell)
  (when (>= *rec-cells* +code-links+)
    (setq *rec-cells* (+ +code-links+ 1))
    (return-from rec-new-cell +code-full+))
  (let ((c *rec-cells*))
    (setq *rec-cells* (1+ c))
    (host-code-link-jmp c +code-full+ 0 +code-full+ 0 0)
    (host-code-link c +code-full+ 0 0)
    (host-code-link-probe-set c 0)
    (rec-cell-detach c)
    (when (rec-link-ctx-p) (setf (aref *rec-cell-way* c) 0))
    c))

(defun rec-new-cell-pair ()
  "two contiguous link cells for a two-way inline link cache, emptied -> the first; +code-full+ when exhausted"
  (rec-no-cell rec-new-cell-pair)
  (when (> (+ *rec-cells* 2) +code-links+)
    (setq *rec-cells* (+ +code-links+ 1))
    (return-from rec-new-cell-pair +code-full+))
  (let ((c *rec-cells*))
    (setq *rec-cells* (+ c 2))
    (host-code-link-jmp c +code-full+ 0 +code-full+ 0 0)
    (host-code-link-jmp (1+ c) +code-full+ 0 +code-full+ 0 0)
    (host-code-link c +code-full+ 0 0)
    (host-code-link (1+ c) +code-full+ 0 0)
    (host-code-link-probe-set c 0)
    (rec-cell-detach c)
    (rec-cell-detach (1+ c))
    (when (rec-link-ctx-p) (setf (aref *rec-cell-way* c) 0 (aref *rec-cell-way* (1+ c)) 1))
    c))

(defun rec-new-cells (n)
  "N link cells in a row for the block being written (a local table's: one
   per instance, hosts.lisp), emptied -> the first; +code-full+ when exhausted"
  (declare (type u32 n))
  (rec-no-cell rec-new-cells)
  (when (> (+ *rec-cells* n) +code-links+)
    (setq *rec-cells* (+ +code-links+ 1))
    (return-from rec-new-cells +code-full+))
  (let ((c *rec-cells*))
    (setq *rec-cells* (+ c n))
    (dotimes (i n)
      (host-code-link-jmp (+ c i) +code-full+ 0 +code-full+ 0 0)
      (host-code-link-own (+ c i) +code-full+ 0 0 0 0)
      (rec-cell-detach (+ c i)))
    c))

(defconstant +rec-no-room+ #xFFFFFFFE "a translation's result when its block did not fit: dropped (rec-room)")
(declaim (type u8 *rec-room-cause*))
(defparameter *rec-room-cause* 0 "why the last block dropped for room did not fit (rec-full-cause)")

(defun rec-full-cause (len local)
  "why a block of LEN bytes cannot go in now: 0 it can, 1 the region (its
   blocks would pass *rec-region-limit*, or the region's size; an empty
   region takes any block), 2 the table, 3 the local code table (LOCAL 0: the
   block goes into this table, not into a local one; 1: into a local one,
   which is full; 2: into a local one, which has room), 4 the link cells: a
   cell given out again while an exit with no key test lives
   (*rec-cells-once*), 5 the page faults' side table (DEFINE-REC-FAULT-MAP).
   A block of a local table takes no place in this one nor in the page
   faults', full or not"
  (declare (type u32 len) (type u8 local))
  (cond ((and (> (host-code-used) 0) (> (+ (host-code-used) len) (min *rec-region-limit* +code-size+))) 1)
        ((rec-heat-or (and (= local 0) (>= *rec-held* +rec-held-max+)) (rec-heat-full-p)) 2)
        ((and (= local 0) (rec-fm-full-p)) 5)
        ((> *rec-cells* +code-links+) 4)
        ((= local 1) 3)
        (t 0)))

(defmacro rec-region-wait (fn key cause)
  "in the recompiler of two that does not own the region, in the function FN, whose block of KEY did not fit for CAUSE
   (rec-full-cause): when it is the region that is full, FN leaves the wish to the region's owner and returns no block"
  (when (rec-two-p)
    `(when (and (not (rec-main-p)) (= ,cause 1))
       (setq rec-kit:*region-full* 1)
       (return-from ,fn (rec-no-block ,key)))))

(defmacro rec-region-waiting (fn key)
  "there too, where FN found no block of KEY: while the wish waits none is translated"
  (when (rec-two-p)
    `(when (and (not (rec-main-p)) (= rec-kit:*region-full* 1)) (return-from ,fn (rec-no-block ,key)))))

(defmacro define-rec-no-block ()
  (when (rec-two-p)
    '(progn
      (declaim (type u64 *rec-region-waits*))
      (defparameter *rec-region-waits* 0 "lookups that found no block and made none, as the region was full")
      (defun rec-no-block (key)
       "the slot that the block of KEY would take, with no instruction in it: the run loops interpret. Its tag stays, so the
        next lookup finds no block either"
       (declare (type u64 key))
       (let ((slot (rec-slot key)))
         (declare (type u32 slot))
         (setq *rec-region-waits* (+ *rec-region-waits* 1))
         (setf (aref *rec-len* slot) 0 (aref *rec-mask* slot) 0 (aref *rec-hook* slot) 0)
         slot)))))
(define-rec-no-block)

(defmacro rec-say-region-waits ()
  (when (rec-two-p)
    '(unless (= *rec-region-waits* 0)
      (host-write-string "run: interpreted for want of room, until the region's owner emptied it: ")
      (host-write-udec *rec-region-waits*) (host-write-string " lookups") (host-newline))))

(defun rec-reset-for (cause)
  "every block dropped for CAUSE (rec-full-cause), counted with its numbers"
  (declare (type u8 cause))
  (case cause
    (1 (setq *rec-resets-region* (+ *rec-resets-region* 1) *rec-reset-used* (host-code-used)))
    (2 (setq *rec-resets-table* (+ *rec-resets-table* 1) *rec-reset-held* *rec-held*))
    (4 (setq *rec-resets-cells* (+ *rec-resets-cells* 1)))
    (5 (setq *rec-resets-fault-map* (+ *rec-resets-fault-map* 1) *rec-reset-mapped* *rec-held*))
    (t (setq *rec-resets-local* (+ *rec-resets-local* 1))))
  (setq *rec-resets* (+ *rec-resets* 1))
  (rec-reset))

(defun rec-say-cache ()
  "the code cache's lines of a run's summary: the resets by cause with the
   numbers of the last of each, when there was one, and the room in use at
   the end, which tells a run with no reset how near one it came"
  (rec-say-region-waits)
  (unless (= *rec-resets* 0)
    (host-write-string "run: code cache resets: region full ") (host-write-udec *rec-resets-region*)
    (host-write-string " (at the last, ") (host-write-udec (floor *rec-reset-used* 1024))
    (host-write-string " KiB used of ") (host-write-udec (floor (min *rec-region-limit* +code-size+) 1024))
    (host-write-string "), table full ") (host-write-udec *rec-resets-table*)
    (host-write-string " (") (host-write-udec *rec-reset-held*) (host-write-string " blocks of ")
    (host-write-udec +rec-held-max+) (host-write-string "), a local code table full ")
    (host-write-udec *rec-resets-local*)
    (unless (= *rec-resets-cells* 0)
      (host-write-string ", link cells taken again ") (host-write-udec *rec-resets-cells*))
    (unless (= *rec-resets-fault-map* 0)
      (host-write-string ", the page faults' table full ") (host-write-udec *rec-resets-fault-map*)
      (host-write-string " (at ") (host-write-udec *rec-reset-mapped*) (host-write-string " blocks)"))
    (host-newline))
  (host-write-string "run: code cache at the end: region ") (host-write-udec (floor (host-code-used) 1024))
  (host-write-string " KiB used of ") (host-write-udec (floor (min *rec-region-limit* +code-size+) 1024))
  (host-write-string " (blocks found by address ") (host-write-udec (floor (aref *rec-used-by* +rec-by-address+) 1024))
  (host-write-string " KiB, by content ") (host-write-udec (floor (aref *rec-used-by* +rec-by-content+) 1024))
  (host-write-string " KiB), table ") (host-write-udec *rec-held*) (host-write-string " blocks of ")
  (host-write-udec +rec-held-max+) (host-newline)
  (host-write-string "run: code made in the run, dropped blocks too: found by address ")
  (host-write-udec (floor (aref *rec-made-by* +rec-by-address+) 1024))
  (host-write-string " KiB, by content ") (host-write-udec (floor (aref *rec-made-by* +rec-by-content+) 1024))
  (host-write-string " KiB") (host-newline)
  (unless (= (logior (aref *rec-twice-by* +rec-by-address+) (aref *rec-twice-by* +rec-by-content+)) 0)
    (host-write-string "run: translations of a block that another thread put in first: found by address ")
    (host-write-udec (aref *rec-twice-by* +rec-by-address+)) (host-write-string " (")
    (host-write-udec (floor (aref *rec-twice-bytes-by* +rec-by-address+) 1024)) (host-write-string " KiB), by content ")
    (host-write-udec (aref *rec-twice-by* +rec-by-content+)) (host-write-string " (")
    (host-write-udec (floor (aref *rec-twice-bytes-by* +rec-by-content+) 1024)) (host-write-string " KiB)") (host-newline))
  nil)

(defun rec-no-room-p (len local)
  "the translation lock held: can a block of LEN bytes (LOCAL as
   rec-full-cause's) not go in? Then the translation drops it, its cause kept
   for rec-room"
  (declare (type u32 len) (type u8 local))
  (let ((c (rec-full-cause len local)))
    (declare (type u8 c))
    (unless (= c 0) (setq *rec-room-cause* c) t)))

(defmacro rec-room-owned (cause)
  "in a kit with two, a recompiler that does not own the region stops the run that brings it to REC-ROOM for want of
   it: emptying its table makes no room, and its lookup would try for ever"
  (when (rec-two-p)
    `(when (and (= ,cause 1) (not (rec-main-p)))
       (host-console-error 1)
       (host-write-string "rec: the region is full and this recompiler does not own it (rec-kit:*main* = ")
       (host-write-udec rec-kit:*main*)
       (host-write-string "): a guest of DEFINE-REC-GUEST cannot leave the wish yet") (host-newline)
       (host-console-error 0)
       (host-exit-status 3))))

(declaim (type u8 *rec-world-stopped*))
(defparameter *rec-world-stopped* 0
  "1 when the caller already quiesced all other guest/host threads under its own lock (e.g. runtime PRX load)")

(defun rec-room (gen cause)
  "after a translation dropped its block for CAUSE (rec-full-cause), the
   table at generation GEN: every other host thread that runs blocks stops
   (rec-stop-world), and every block is dropped unless a reset came since.
   Never under the translation lock, which a thread the stop waits for may
   be waiting for; and the block is not kept across it, as *rec-code* is the
   next translation's. The lookup then translates it again"
  (declare (type u32 gen) (type u8 cause))
  (rec-room-owned cause)
  (if (= *rec-world-stopped* 0)
      (progn
        (rec-stop-world)
        (rec-lock)
        (when (= *rec-gen* gen) (rec-reset-for cause))
        (host-rec-unlock)
        (rec-resume-world))
      (progn
        (rec-lock)
        (when (= *rec-gen* gen) (rec-reset-for cause))
        (host-rec-unlock)))
  nil)

(defmacro define-rec-region-grant ()
  (when (rec-two-p)
    '(defun rec-region-grant ()
       "the region emptied, this table with it, when the other recompiler wished it (DEFINE-REC-REGION-WISH)"
       (let ((gen *rec-gen*))            ; read first: another thread may grant it meanwhile
         (declare (type u32 gen))
         (unless (= rec-kit:*region-full* 0) (rec-room gen 1)))
       nil)))
(define-rec-region-grant)

(declaim (type u8 *rec-stale* *rec-gone-all*) (type u32 *rec-gone-n* *rec-told*) (type u64 *rec-lines-gone*)
         (type (simple-array u64 (64)) *rec-gone-at* *rec-gone-len*) (type (simple-array u64 (16)) *rec-made-at*)
         (type (simple-array u8 (16)) *rec-made-stale*))
;; Two threads may tell of code that went at once, each under a lock of its own (the OS's, the translation lock), so
;; both only ever write 1, *REC-GONE-ALL* before *REC-STALE*, and the drop alone writes 0, the world stopped
(defparameter *rec-stale* 0 "1: blocks wait to be dropped before the next run: those of some lines, or every one")
(defparameter *rec-gone-all* 0 "1: every one of them, as guest code went that no line names (REC-CODE-GONE)")
(defconstant +rec-gone-max+ 64 "the lines or ranges that may wait for a drop; one more, and every block is dropped")
(defparameter *rec-gone-at* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "the lines or ranges that wait for the drop of their blocks, by their first address")
(defparameter *rec-gone-len* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "the byte length of each waiting line or range in *REC-GONE-AT*")
(defparameter *rec-gone-n* 0 "how many wait")
(defparameter *rec-lines-gone* 0 "lines of guest code whose blocks were dropped for new code")
(defparameter *rec-told* 0 "how many times REC-CODE-LINE-GONE was told of a line, held by a block or not")

(declaim (inline rec-block-passes-p))
(defun rec-block-passes-p (slot pc end stop)
  "does the block in SLOT, at PC and straight on to END, hold STOP past its first instruction? A traced one (*REC-TR-SPAN*)
   may, where STOP is in its span: its page's bytes from its first instruction to its last"
  (declare (type u32 slot) (type u64 pc end stop))
  (let ((sp (aref *rec-tr-span* slot)) (pg (logand pc #xFFFFFFFFFFFFF000)))
    (declare (type u32 sp) (type u64 pg))
    (if (= sp 0)
        (and (> stop pc) (< stop end))
        (let ((off (logxor stop pg))) ; STOP's place in the page, 4096 or more for one outside it
          (declare (type u64 off))
          (and (/= stop pc) (>= off (logand sp #xFFF)) (< off (ash sp -12)))))))

;; A translation holds no lock while it reads the guest's code. It is entered here before (REC-MAKING), and a line
;; told of meanwhile marks those it reaches; with the lock, as the block is put in, one that was marked is done again
;; (REC-MADE). One with no place left here is done again when any line was told of. A guest that names no lines
;; (DEFINE-REC-LINES-GONE) is never told, and enters nothing
(defconstant +rec-made-max+ 16 "the translations under way at once that have a place")
(defparameter *rec-made-at* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "the address each is made of, plus one; 0: the place is free")
(defparameter *rec-made-stale* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: a line that it may have read was told of since")
(declaim (notinline rec-making rec-made))
(defun rec-making (pc)
  "a translation of the block at PC begins -> what REC-MADE is given at its end"
  (declare (type u64 pc) (ignore pc))
  0)
(defun rec-made (pc place)
  "the translation of the block at PC ended, the translation lock held -> 1 when it may have read code that is old now"
  (declare (type u64 pc place) (ignore pc place))
  0)

(defun rec-code-gone ()
  "guest code went that no line names (an OS's OS-CODE-GONE, under whatever lock it holds): every block is dropped
   before the next run"
  (setq *rec-gone-all* 1)
  (setq *rec-stale* 1)
  nil)

;; A block whose guest has a mode that its code changes (guest.lisp, :mode) and that was translated in another than the
;; start's has the mode in its key's upper half, and bit 0 set, which no aligned address has: a key tells its address,
;; and no two blocks share one. An address past 32 bits leaves no room: its block is the start mode's in every mode.
(declaim (inline rec-key-pc rec-key-in-mode))
(defun rec-key-pc (key)
  "the address in KEY, a block's of a guest whose instructions are aligned"
  (declare (type u64 key))
  (if (= (logand key 1) 0) key (logand key #xFFFFFFFE)))
(defun rec-key-in-mode (pc mode)
  "the key of the block at PC in MODE (0: the start's)"
  (declare (type u64 pc mode))
  (if (or (= mode 0) (/= (ash pc -32) 0)) pc (logior pc (ash mode 32) 1)))
(declaim (inline rec-key-beside))
(defun rec-key-beside (key-hi pc)
  "the key of the block at PC in the mode of a block whose key has KEY-HI beside its address"
  (declare (type u64 key-hi pc))
  (if (= (ash pc -32) 0) (logior key-hi pc) pc))

(declaim (type u8 *rec-mode-check*))
(defparameter *rec-mode-check* 0
  "1: each block, however it was entered, first compares the mode in its key with the thread's (PREFIX-MODE-CHECK). Its code
   has no test of its own for a field that the key holds")

(defun rec-key-mode-seen (mode)
  "a block of MODE went into the table (the translation lock held): what drops blocks by their address looks in MODE too.
   No room for one more mode: every block goes before the next run"
  (declare (type u32 mode))
  (dotimes (i *rec-modes-n*)
    (when (= (aref *rec-modes* i) mode)
      (setf (aref *rec-mode-blocks* i) (wrap 32 (+ (aref *rec-mode-blocks* i) 1)))
      (return-from rec-key-mode-seen nil)))
  (if (= *rec-modes-n* +rec-modes-max+)
      (rec-code-gone)
      (progn (setf (aref *rec-modes* *rec-modes-n*) mode (aref *rec-mode-blocks* *rec-modes-n*) 1)
             (setq *rec-modes-n* (+ *rec-modes-n* 1))))
  nil)

(defmacro rec-line-from (at ib)
  "the lowest address a block with an instruction at AT or later can start at: a block has at most
   +REC-MAX-INSNS+ instructions of IB bytes"
  `(if (> ,at ,(* ib +rec-max-insns+)) (- ,at ,(* ib (- +rec-max-insns+ 1))) 0))

(defmacro rec-line-blocks ((slot key at bytes ib) &body body)
  "BODY for each block that holds an instruction of the BYTES bytes at AT, SLOT its slot and KEY its key, in the
   start's mode and in each other there is"
  `(let ((from (rec-line-from ,at ,ib)) (end (wrap 64 (+ ,at ,bytes))))
     (declare (type u64 from end))
     (loop for pc of-type u64 from from below end by ,ib
           do (dotimes (m *rec-modes-n*)
                (let* ((,key (rec-key-in-mode pc (aref *rec-modes* m))) (,slot (rec-slot ,key)))
                  (declare (type u64 ,key) (type u32 ,slot))
                  (when (and (= (host-rec-tag *rec-tag* ,slot) (wrap 64 (+ ,key 1)))
                             (> (wrap 64 (+ pc (* ,ib (aref *rec-len* ,slot)))) ,at))
                    ,@body))))))

(defmacro rec-traced-blocks ((key at end ib) &body body)
  "BODY for each traced block (*REC-TR-SPAN*) with an instruction in [AT, END), KEY its key. A trace stays in the page
   that it starts in: where the range's pages have fewer places for a start than the table has blocks, those are
   looked up, else the table's blocks are"
  `(when (> *rec-traces-held* 0)
     (let* ((lo ,at) (hi ,end) (page (logand lo #xFFFFFFFFFFFFF000))
            (places (* (+ (- (ash (wrap 64 (1- hi)) -12) (ash lo -12)) 1) ,(floor 4096 ib)))
            (few (< places (floor *rec-held* (max 1 *rec-modes-n*)))))
       (declare (type u64 lo hi page places))
       (dotimes (m (if few *rec-modes-n* 1))
         (dotimes (j (if few (the u32 places) *rec-held*))
           (let* ((s (if few
                         (rec-slot (rec-key-in-mode (+ page (* ,ib (the u64 j))) (aref *rec-modes* m)))
                         (aref *rec-held-at* j)))
                  (tag (host-rec-tag *rec-tag* s)) (sp (aref *rec-tr-span* s)))
             (declare (type u32 s sp) (type u64 tag))
             (when (and (> tag 1) (/= sp 0))
               (let* ((,key (1- tag)) (pg (logand (rec-key-pc ,key) #xFFFFFFFFFFFFF000)))
                 (declare (type u64 ,key pg))
                 (when (and (< (logior pg (logand sp #xFFF)) hi) (> (+ pg (ash sp -12)) lo))
                   ,@body)))))))))

(defmacro define-rec-lines-gone (bytes ib)
  "(REC-CODE-LINE-GONE EA) and (REC-DROP-LINES) for a guest whose program tells of its new code itself, by an
   instruction cache line of BYTES bytes, its instructions IB bytes, its blocks found by their address alone"
  `(progn
     (defun rec-making (pc)
       (declare (type u64 pc))
       (rec-lock)
       (let ((place (logior (ash (the u64 *rec-told*) 8) +rec-made-max+)))      ; none free: the count told so far
         (declare (type u64 place))
         (dotimes (i +rec-made-max+)
           (when (= (aref *rec-made-at* i) 0)
             (setf (aref *rec-made-at* i) (wrap 64 (1+ pc)) (aref *rec-made-stale* i) 0)
             (setq place i)
             (return)))
         (host-rec-unlock)
         place))

     (defun rec-made (pc place)
       (declare (type u64 pc place) (ignore pc))
       (let ((i (logand place #xFF)))
         (declare (type u32 i))
         (if (= i +rec-made-max+)
             (if (= (wrap 32 (ash place -8)) *rec-told*) 0 1)
             (progn (setf (aref *rec-made-at* i) 0)
                    (aref *rec-made-stale* i)))))

     (defun rec-code-line-gone (ea)
       "the code of the line that holds EA may have changed: when a block holds some of it, the line waits for the
        drop before the next run (REC-DROP-STALE); else nothing is dropped. The translation lock is held, so a block
        whose translation read the old code is in the table by now, or is marked and not put in (REC-MADE). Called
        from a block: the block must be left when *REC-STALE* is not 0"
       (declare (type u64 ea))
       (let ((at (logand ea ,(lognot (1- bytes)))) (held 0))
         (declare (type u64 at) (type u8 held))
         (rec-lock)
         (setq *rec-told* (wrap 32 (+ *rec-told* 1)))
         (let ((pg0 (ash at -12))
               (pg1 (ash (wrap 64 (+ at ,(1- bytes))) -12)))
           (declare (type u64 pg0 pg1))
           (rec-cfg-inval-range pg0 pg1)
           (when (rec-dep-hits-p pg0 pg1) (setq held 1)))
         (dotimes (i +rec-made-max+)
           (let ((made (aref *rec-made-at* i)))
             (declare (type u64 made))
             (when (and (/= made 0)
                        (or (and (>= (1- made) (rec-line-from at ,ib)) (< (1- made) (wrap 64 (+ at ,bytes))))
                            (= (ash (1- made) -12) (ash at -12))))
               (setf (aref *rec-made-stale* i) 1))))
         (rec-line-blocks (slot key at ,bytes ,ib) (setq held 1))
         (when (= held 0)
           (rec-traced-blocks (key at (wrap 64 (+ at ,bytes)) ,ib) (setq held 1)))
         (when (= held 1)
           (if (< *rec-gone-n* +rec-gone-max+)
               (progn (setf (aref *rec-gone-at* *rec-gone-n*) at
                            (aref *rec-gone-len* *rec-gone-n*) ,bytes)
                      (setq *rec-gone-n* (+ *rec-gone-n* 1))
                      (setq *rec-stale* 1))
               (rec-code-gone)))
         (host-rec-unlock))
       nil)

     (defun rec-code-range-gone (a size)
       "guest code in [A, A + SIZE) went (an OS's OS-CODE-GONE, under whatever lock it holds): when a block holds
        some of it, the range waits for the drop before the next run (REC-DROP-STALE); SIZE 0 drops every block.
        Blocks outside the range stay compiled and linked"
       (declare (type u64 a size))
       (when (= size 0)
         (rec-lock)
         (setq *rec-told* (wrap 32 (+ *rec-told* 1)))
         (rec-cfg-inval-range 0 #xFFFFFFFFFFFFFFFF)
         (rec-code-gone)
         (host-rec-unlock)
         (return-from rec-code-range-gone nil))
       (let* ((end (if (> size (- #xFFFFFFFFFFFFFFFF a)) #xFFFFFFFFFFFFFFFF (+ a size)))
              (len (- end a))
              (held 0))
         (declare (type u64 end len) (type u8 held))
         (rec-lock)
         (setq *rec-told* (wrap 32 (+ *rec-told* 1)))
         (when (> end a)
           (let ((pg0 (ash a -12))
                 (pg1 (ash (1- end) -12)))
             (declare (type u64 pg0 pg1))
             (rec-cfg-inval-range pg0 pg1)
             (when (rec-dep-hits-p pg0 pg1) (setq held 1))))
         (dotimes (i +rec-made-max+)
           (let ((made (aref *rec-made-at* i)))
             (declare (type u64 made))
             (when (and (/= made 0)
                        (or (and (>= (1- made) (rec-line-from a ,ib)) (< (1- made) end))
                            (and (>= (ash (1- made) -12) (ash a -12)) (<= (ash (1- made) -12) (ash (1- end) -12)))))
               (setf (aref *rec-made-stale* i) 1))))
         (cond ((= *rec-held* 0))
               ((<= len ,(* 4 bytes))
                (rec-line-blocks (slot key a len ,ib) (setq held 1)))
               (t
                (dotimes (j *rec-held*)
                  (let* ((s (aref *rec-held-at* j))
                         (tag (host-rec-tag *rec-tag* s)))
                    (declare (type u32 s) (type u64 tag))
                    (when (> tag 1)
                      (let ((pc (rec-key-pc (1- tag))))
                        (declare (type u64 pc))
                        (when (and (< pc end) (> (wrap 64 (+ pc (* ,ib (aref *rec-len* s)))) a))
                          (setq held 1)
                          (return))))))))
         (when (= held 0)
           (rec-traced-blocks (key a end ,ib) (setq held 1)))
         (when (= held 1)
           (if (< *rec-gone-n* +rec-gone-max+)
               (progn (setf (aref *rec-gone-at* *rec-gone-n*) a
                            (aref *rec-gone-len* *rec-gone-n*) len)
                      (setq *rec-gone-n* (+ *rec-gone-n* 1))
                      (setq *rec-stale* 1))
               (rec-code-gone)))
         (host-rec-unlock))
       nil)

     (defun rec-drop-lines ()
       "the blocks of the lines and ranges that wait dropped, and every cell that names one emptied (the other host
        threads stopped, the translation lock held): the run loops fill cells with no list of who names whom, so the
        cells given out are looked through, once for all the entries, from the lowest to the highest. A cell that
        names a block between them that stays is emptied too, and the next run fills it again"
       (let ((low #xFFFFFFFFFFFFFFFF) (high 0))
         (declare (type u64 low high))
         (dotimes (i *rec-gone-n*)
           (let* ((at (aref *rec-gone-at* i))
                  (len (aref *rec-gone-len* i))
                  (end (if (> len (- #xFFFFFFFFFFFFFFFF at)) #xFFFFFFFFFFFFFFFF (+ at len))))
             (declare (type u64 at len end))
             (if (<= len ,bytes)
                 (progn
                   (rec-line-blocks (slot key at len ,ib)
                     (rec-drop key))
                   (setq *rec-lines-gone* (+ *rec-lines-gone* 1)))
                 (dotimes (j *rec-held*)
                   (let* ((s (aref *rec-held-at* j))
                          (tag (aref *rec-tag* s)))
                     (declare (type u32 s) (type u64 tag))
                     (when (> tag 1)
                       (let ((pc (rec-key-pc (1- tag))))
                         (declare (type u64 pc))
                         (when (and (< pc end) (> (wrap 64 (+ pc (* ,ib (aref *rec-len* s)))) at))
                           (rec-drop (1- tag))))))))
             (rec-traced-blocks (key at end ,ib)
               (rec-drop key)
               (setq low (min low (rec-key-pc key)) high (max high (wrap 64 (+ (rec-key-pc key) ,ib)))))
             (when (> end at)
               (rec-dep-drop-range (ash at -12) (ash (1- end) -12) ,ib)
               (when (< *rec-dep-drop-lo* *rec-dep-drop-hi*)
                 (setq low (min low *rec-dep-drop-lo*) high (max high *rec-dep-drop-hi*))))
             (setq low (min low (rec-line-from at ,ib)) high (max high end))))
         (when (< low high)
           (host-code-unlink low high (min *rec-cells* +code-links+))))
       (rec-unlink-dropped)
       nil)))

(declaim (notinline rec-drop-lines))
(defun rec-drop-lines () "a guest that names no lines (DEFINE-REC-LINES-GONE) has none to drop" nil)

(defun rec-drop-stale-quiesced ()
  "Drop stale blocks when all other guest/host threads are already quiesced by the caller (takes rec-lock only)."
  (rec-lock)
  (unless (= *rec-stale* 0)              ; another thread that saw it too may have dropped them by now
    (if (= *rec-gone-all* 1) (rec-reset) (progn (rec-drop-lines) (setq *rec-prelink-qn* 0)))
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0))
  (host-rec-unlock)
  nil)

(defun rec-drop-stale ()
  "every block dropped, as rec-room drops them (the other host threads stopped, the translation lock held), when
   guest code went since the last drop, or the blocks of the lines that wait (REC-CODE-LINE-GONE). The table is
   keyed by address alone and the exits' cells link blocks by address: a block of code that went, or a cell into
   it, would run in place of the code that comes to the same addresses later (a PRX unloaded, ldr:ro's next NRO
   there)"
  (if (= *rec-world-stopped* 0)
      (progn
        (rec-stop-world)
        (rec-drop-stale-quiesced)
        (rec-resume-world))
      (rec-drop-stale-quiesced))
  nil)

(defun rec-commit-block (key n entry mask &optional (cell 0) (hook 0))
  "the block just written in *rec-code* (*rec-pos* bytes, ENTRY its entry
   in them) for the N guest instructions of KEY (its address, and its mode:
   rec-block-begin), MASK its native ones, CELL its link cell (0, a guest
   through block.lisp's hooks: none), HOOK 1 when the block starts with a
   hook: copied to the region and put in the table, its tag last -> its slot,
   or +rec-no-room+ when the region or the table is full (the translation lock held)"
  (declare (type u64 key mask) (type u32 n entry cell) (type u8 hook))
  (if (= *rec-aot* 1)
      (rec-aot-commit key n entry mask)
      (rec-commit-region key n entry mask cell hook)))

;; the ahead-of-time object's commit (aot.lisp redefines it): no object in a build without it
(declaim (notinline rec-aot-commit))
(defun rec-aot-commit (key n entry mask)
  (declare (type u64 key mask) (type u32 n entry) (ignore key n entry mask))
  +rec-no-room+)

;; a guest that keeps words of its own beside a block (a32.lisp's fetch costs) defines this again, to empty them
(declaim (notinline rec-slot-filled))
(defun rec-slot-filled (slot) "another block went into SLOT" (declare (type u32 slot) (ignore slot)) nil)

(defun rec-commit-region (key n entry mask cell hook)
  "rec-commit-block's work in the code region. The block may take a dropped one's slot (rec-slot): the cells that
   still name the dropped one are emptied first, as rec-unlink-dropped tells it by its tombstone"
  (declare (type u64 key mask) (type u32 n entry cell) (type u8 hook))
  (if (rec-no-room-p *rec-pos* 0)
      +rec-no-room+
      (let ((at (progn (rec-unlink-dropped) (rec-bytes-block key) (rec-code-commit +rec-by-address+)))
            (slot (rec-slot key)))
        (declare (type u32 at slot))
        (setf (aref *rec-entry* slot) (+ at entry)
              (aref *rec-len* slot) n
              (aref *rec-hook* slot) hook
              (aref *rec-mask* slot) mask
              (aref *rec-cell* slot) cell
              (aref *rec-tr-span* slot) *rec-blk-tr-span*)
        (when (/= *rec-blk-tr-span* 0)
          (setq *rec-traces-held* (+ *rec-traces-held* 1)))
        (when (= (aref *rec-tag* slot) 0) ; a tombstone's slot is in the list already
          (setf (aref *rec-held-at* *rec-held*) slot)
          (setq *rec-held* (+ *rec-held* 1)))
        (if (> *rec-blk-cfg-dep-n* 0)
            (progn (rec-dep-register slot *rec-blk-cfg-dep-n* *rec-blk-cfg-dep-pg*)
                   (setq *rec-cfg-dead-exits* (wrap 64 (+ *rec-cfg-dead-exits* 1))))
            (rec-dep-clear-slot slot))
        (setq *rec-blk-cfg-dep-n* 0)
        (rec-fm-commit at entry *rec-pos* n)
        (rec-link-commit-direct cell at)
        (rec-slot-filled slot)
        (host-rec-tag-set *rec-tag* slot (wrap 64 (1+ key)))
        (setq *rec-blocks* (+ *rec-blocks* 1))
        slot)))

(defmacro rec-link-ways-host ()
  "REC-LINK-WAYS on 64-bit hosts, 1 on IA-32 (decided at compile time from the host register map)"
  (if (rec-i386-p) 1 '(rec-link-ways)))

(defmacro rec-link-known-host-p ()
  "true on 64-bit hosts whose rec-emit-link supports *rec-link-known* single-target exits, nil on IA-32"
  (not (rec-i386-p)))

;;; ---- the prefix exit: a block that stops before any of its instructions ----------------------------------------
;;; A run loop whose budget is its machine's time (the next event) enters a block only where the block's
;;; instructions end before the budget does, and steps the interpreter otherwise. Where every native instruction of
;;; a guest costs its machine the same time, a block need not fit whole: it may run as many of its instructions as
;;; end before the budget and stop there, its state exact. A machine's glue declares that cost:
;;;
;;;   (define-rec-prefix-exit STATE :cost FORM)
;;;
;;; STATE the guest's state, FORM the time each native instruction costs (the Mega Drive's: one bus cycle). It
;;; defines (rec-prefix-exit-p) true and (rec-fit budget): the instructions of that cost that end before BUDGET of
;;; the time passes. Its blocks then take a third argument, the instructions they may run (host-code-run-upto),
;;; kept in their frame; before each instruction past the first a test compares it with the instructions run, and
;;; where they are all, a stub after the block's end stores the aliases written so far, sets pc and npc to the
;;; instruction's address and leaves with that count. A guest may declare it only when a block may stop at any of
;;; its instructions with nothing but its aliases left to store: none of its blocks leaves fields out between its
;;; instructions (dead fields, DEFINE-REC-FIELDS-BACKWARD below) and it has no delay slot (DEFCONTROL :delay); its
;;; host layer must write the test (REC-PREFIX-EXIT-HOST-P: x86-64's).
;;; The stubs' bytes count in REC-ROOM-P (guest.lisp), and a block with prefix exits ends before an instruction
;;; that might not fit with them. A block that links (rec-links-p) has none yet: its frame holds the chain record instead.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-prefix-declared* nil "the state DEFINE-REC-PREFIX-EXIT was given, nil before it")
  (defvar *rec-fields-elided* nil "true once a glue's DEFINE-REC-FIELDS-BACKWARD was expanded"))

(declaim (notinline rec-prefix-exit-p rec-prefix-room-p))
(defun rec-prefix-exit-p ()
  "may the guest through the hooks leave its blocks before any of their instructions? A machine's glue says so
   with DEFINE-REC-PREFIX-EXIT (above)"
  nil)

(defun rec-prefix-room-p ()
  "is there room for one more instruction of a block with prefix exits, the block's end and their stubs? The
   declaration makes it guest.lisp's REC-ROOM-P (a build of a guest through the hooks alone may have no guest.lisp);
   asked of a block with prefix exits only"
  t)

(defmacro define-rec-prefix-exit (state &key cost)
  "the guest through the hooks whose state is STATE has prefix exits (above), each native instruction costing its
   machine COST (a form) of the time its run loop counts"
  (when *rec-fields-elided*
    (error "define-rec-prefix-exit: ~S's blocks leave dead fields out (define-rec-fields-backward)" state))
  (let ((delay (getf (find-control state) :delay 0)))
    (unless (eql delay 0)
      (error "define-rec-prefix-exit: ~S has a delay slot (DEFCONTROL :delay ~S)" state delay)))
  (unless cost
    (error "define-rec-prefix-exit: ~S gives no :cost (the time a native instruction costs)" state))
  (unless (and (fboundp 'rec-prefix-exit-host-p) (rec-prefix-exit-host-p))
    (error "define-rec-prefix-exit: ~S: the host ~S writes no prefix exit's test (rec-emit-fit-test)" state
           (rec-host-key)))
  (setq *rec-prefix-declared* state)
  `(progn
     (defun rec-prefix-exit-p () t)
     (defun rec-prefix-room-p () (rec-room-p))
     ,@(unless (eq cost :per-insn)
         `((defun rec-fit (budget)
             "the native instructions, each its machine's COST, that end before BUDGET of its time passes: at most a
              block's"
             (declare (type u64 budget))
             (let ((n (if (= budget 0) 0 (floor (1- budget) ,cost))))
               (declare (type u64 n))
               (if (> n +rec-max-insns+) +rec-max-insns+ n)))))))

(declaim (type (simple-array u32 (#.+rec-max-insns+)) *rec-prefix-jump* *rec-prefix-ran* *rec-prefix-vdirty* *rec-prefix-fp*)
         (type (simple-array u64 (#.+rec-max-insns+)) *rec-prefix-pc* *rec-prefix-dirty*))
(define-tls *rec-prefix-jump* *rec-prefix-ran* *rec-prefix-pc* *rec-prefix-dirty* *rec-prefix-vdirty* *rec-prefix-fp*)
(defparameter *rec-prefix-jump* (make-array +rec-max-insns+ :element-type 'u32 :initial-element 0)
  "each prefix exit's test: where its jump's displacement ends")
(defparameter *rec-prefix-ran* (make-array +rec-max-insns+ :element-type 'u32 :initial-element 0)
  "the instructions run before it")
(defparameter *rec-prefix-pc* (make-array +rec-max-insns+ :element-type 'u64 :initial-element 0)
  "the guest address of the instruction it leaves before")
(defparameter *rec-prefix-dirty* (make-array +rec-max-insns+ :element-type 'u64 :initial-element 0)
  "the aliases written and not stored there (*rec-dirty*)")
(defparameter *rec-prefix-vdirty* (make-array +rec-max-insns+ :element-type 'u32 :initial-element 0)
  "the vector aliases written and not stored there (*rec-vdirty*)")
(defparameter *rec-prefix-fp* (make-array +rec-max-insns+ :element-type 'u32 :initial-element 0)
  "the host FP control state there (*rec-fp-cur-word*)")

(defun rec-prefix-check (at i)
  "before instruction I of the block (I > 0), at guest address AT: the host's test of the instructions the block may
   run (rec-emit-fit-test), whose jump goes to the stub REC-PREFIX-STUBS writes for it"
  (declare (type u64 at) (type u32 i))
  (let ((k *rec-prefix-n*))
    (declare (type u32 k))
    (setf (aref *rec-prefix-jump* k) (rec-emit-fit-test i)
          (aref *rec-prefix-ran* k) i
          (aref *rec-prefix-pc* k) at
          (aref *rec-prefix-dirty* k) *rec-dirty*
          (aref *rec-prefix-vdirty* k) *rec-vdirty*
          (aref *rec-prefix-fp* k) *rec-fp-cur-word*)
    (setq *rec-prefix-n* (1+ k)))
  nil)

(defun rec-prefix-stubs ()
  "after the block's end, the stub of each of its prefix exits: the aliases its test found written stored, pc and
   npc the address of the instruction it leaves before, the instructions before it run"
  (dotimes (k *rec-prefix-n*)
    (rec-patch-rel32 (aref *rec-prefix-jump* k))
    (setq *rec-dirty* (aref *rec-prefix-dirty* k) *rec-vdirty* (aref *rec-prefix-vdirty* k)
          *rec-fp-cur-word* (aref *rec-prefix-fp* k))
    (rec-flush-dirty)
    (rec-fp-restore-chain)
    (rec-store-pc (rec-pc-off) (aref *rec-prefix-pc* k))
    (rec-store-pc (rec-npc-off) (aref *rec-prefix-pc* k))
    (rec-exit-with (aref *rec-prefix-ran* k)))
  (setq *rec-prefix-n* 0)
  nil)

(defun rec-prefix-links (pc)
  "say that the block at PC links (rec-links-p) while its guest has prefix exits, whose count would take the chain
   record's place in its frame, and stop the run: an index past *rec-prefix-jump*'s end, as rec-scratch-exhausted
   does (lowered code has no other error)"
  (declare (type u64 pc))
  (host-write-string "rec: the block at ") (host-write-hex pc 16)
  (host-write-string " links (rec-links-p) and its guest has prefix exits (define-rec-prefix-exit): no block has both")
  (host-newline)
  (setf (aref *rec-prefix-jump* (+ +rec-max-insns+ *rec-chain*)) 0)
  nil)

(defun rec-prefix-stub-bytes ()
  "the most bytes one prefix exit's stub takes: at most 15 a form, the aliases' and the vector aliases' stores,
   FP mode restore, pc and npc (two forms each), the count and the jump"
  (* 15 (+ *rec-nalias* +rec-nscratch+ *rec-valias-n* 7)))

;;; A block that an earlier run translated comes from the disk (kept.lisp, which defines these three again): every guest
;;; through the hooks has it, for REC-BLOCK-WORD is where the translator and the guests' own glue read a word.
(declaim (notinline rec-kept-word rec-kept-take rec-kept-note))
(defun rec-kept-word (at word)
  "a translation found WORD at AT"
  (declare (type u64 at word) (ignore at word))
  nil)
(defun rec-kept-take (pc ctx)
  "is the block at PC under CTX in *REC-CODE* now, its results set?"
  (declare (type u64 pc ctx) (ignore pc ctx))
  nil)
(defun rec-kept-note () "the block just translated, for a later run" nil)
(defmacro rec-block-word (at)
  "the guest's word at AT, for a block's translation"
  (let ((a (gensym "AT")) (w (gensym "WORD")))
    `(let* ((,a ,at) (,w (rec-fetch ,a)))
       (declare (type u64 ,a))
       (rec-kept-word ,a ,w)
       ,w)))

(defun rec-block-settings (pc key)
  "what the block at PC in the mode KEY is made with, and what its commit reads of it"
  (declare (type u64 pc key))
  (setq *rec-chain* (if (rec-links-p) 1 0) *rec-step-pos* (if (rec-step-pos-p) 1 0)
        *rec-chain-guard* -1 *rec-cell-per-inst* 0
        *rec-blk-key-hi* (if (= key pc) 0 (logand key #xFFFFFFFF00000000))
        *rec-blk-start-pc* pc *rec-loop-body* 0
        *rec-link-probe* (if (and (= *rec-chain* 1) (rec-link-probe-p)) 1 0)
        *rec-link-ways* (if (= *rec-chain* 1) (rec-link-ways-host) 1)
        *rec-prefix-exit* (if (rec-prefix-exit-p) 1 0) *rec-prefix-n* 0)
  (when (and (= *rec-prefix-exit* 1) (= *rec-chain* 1)) (rec-prefix-links pc))
  nil)

(defun rec-block-new-cell ()
  "a link cell for the block in *REC-CODE*, whose code names it from here on -> the cell, or +code-full+"
  (let ((cell (if (or (= *rec-blk-known* 1) (/= *rec-link-ways* 2)) (rec-new-cell) (rec-new-cell-pair))))
    (declare (type u32 cell))
    (when (or (= *rec-blk-known* 1) (= *rec-blk-dual-direct* 1)) (setq *rec-cells-once* 1))
    (when (/= cell +code-full+)
      (rec-cell-repatch cell)
      (host-code-link-probe-set cell *rec-exit-probes*))
    cell))

(defun rec-compile-key (pc key)
  "the block at PC in the mode KEY into *REC-CODE*, its results set -> its link cell, 0 for none"
  (declare (type u64 pc key))
  (let ((n 0) (first-hook 0) (end nil) (at pc))
    (declare (type u32 n) (type u8 first-hook) (type u64 at))
    ;; pass 1: the block's extent and its register uses
    (dotimes (g *rec-gprs-held*) (setf (aref *rec-uses* g) 0 (aref *rec-gpr-first* g) 0))
    (setq *rec-temps-max* 0 *rec-blk-feats* 0 *rec-blk-start-pc* pc)
    (rec-vbegin-block)
    (loop
      (when (or end (>= n +rec-max-insns+)) (return))
      (let ((insn (rec-block-word at)))
        (setq *rec-insn-pc* at)         ; REC-OUTSIDE-P may ask where INSN is
        (cond
          ;; a branch with a delay slot the block holds: it and its slot end the block
          ((and (rec-delay-branch-p at insn) (<= (+ n 2) +rec-max-insns+)
                (let* ((sa (wrap 64 (+ at (rec-insn-bytes insn)))) (slot (rec-block-word sa)))
                  (not (or (rec-outside-p slot) (rec-hook-p slot) (rec-delay-branch-p sa slot)))))
           (dotimes (k 2)
             (let ((w (rec-block-word at)))
               (setq *rec-insn-pc* at)
               (rec-count-one w)
               (rec-insn-done w 0)
               (setq at (wrap 64 (+ at (rec-insn-bytes w))) n (1+ n))))
           (setq end t))
          ((or (and (> n 0) (rec-hook-p insn)) (rec-outside-p insn))
           (setq end t))                ; a hook starts its own block; no block holds an outside one
          (t
           (when (and (= n 0) (rec-hook-p insn)) (setq first-hook 1))
           (setq *rec-insn-pc* at)
           (rec-count-one insn)
           (setq end (rec-ends-block-p insn))
           (rec-insn-done insn 0)
           (setq at (wrap 64 (+ at (rec-insn-bytes insn))) n (1+ n))))))
    (setq n (rec-block-counted n))
    (rec-choose-hot)
    ;; pass 2: the code; a linking guest's block takes a cell, which its normal end jumps through; a guest with
    ;; prefix exits tests before each instruction past the first whether the block may run it
    (rec-block-begin key)
    (rec-block-settings pc key)
    (setq *rec-blk-hook* 0 *rec-probe-room* (if (and (= *rec-link-probe* 1) end) 1 0))
    (let ((entry (rec-emit-prologue)) (mask 0) (cell 0) (i 0))
      (declare (type u64 mask) (type u32 cell i))
      (when (and (= *rec-aot* 0) (= *rec-chain* 1) (= *rec-prefix-exit* 0) (>= n 2) (<= n 8))
        (rec-block-idiom-try-emit pc n))
      (setq at pc)
      (loop
        ;; with prefix exits, the block ends before an instruction that might not fit with their stubs
        (when (or (>= i n) (and (> i 0) (= *rec-prefix-exit* 1) (not (rec-prefix-room-p)))) (return))
        (let ((insn (rec-block-word at)))
          (when (and (> i 0) (= *rec-prefix-exit* 1)) (rec-prefix-check at i))
          (rec-begin-insn)
          (setq *rec-insn-pc* at *rec-insn-index* i *rec-native-before* (logcount mask))
          (rec-fm-mark i *rec-pos* at)
          (if (rec-emit-one at i insn)
              (progn (setq *rec-native* (+ *rec-native* 1) mask (logior mask (ash 1 i)))
                     (rec-insn-done insn 0))
              (progn (rec-fm-pop)
                     (setq *rec-fallback* (+ *rec-fallback* 1))
                     (rec-insn-done insn 1)))
          (setq at (wrap 64 (+ at (rec-insn-bytes insn)))))
        (setq i (1+ i)))
      (setq n i)
      (rec-block-end-sync at)
      (let ((end-pc (rec-block-end-pc at)))
        (when (= *rec-chain* 1)
          (let ((known (and (rec-link-known-host-p) (rec-link-pc-only-p)
                            (or (and (not end-pc) (= *rec-npc-set* 0))
                                (= *rec-exit-ntargets* 1)))))
            (setq cell (if (or known (/= *rec-link-ways* 2)) (rec-new-cell) (rec-new-cell-pair)))
            (when known (setq *rec-cells-once* 1))))
        (setq *rec-cell-now* (if (= cell +code-full+) 0 cell) *rec-native-before* (logcount mask) *rec-blk-hook* first-hook)
        (rec-emit-end-exit at n end-pc (rec-chain-cost pc n)))
      (when (and (= *rec-chain* 1) (/= cell +code-full+))
        (when (= *rec-blk-dual-direct* 1) (setq *rec-cells-once* 1))
        (host-code-link-probe-set cell *rec-exit-probes*))
      (rec-prefix-stubs)
      (rec-emit-end-tail)
      (setq *rec-blk-n* n *rec-blk-entry* entry *rec-blk-mask* mask *rec-comp-native* (logcount mask)
            *rec-comp-fallback* (- n (logcount mask)))
      cell)))

(defun rec-translate-key (pc key &optional (drop 1))
  "translate the block at guest address PC, in the guest's mode KEY (its
   instruction set, its static state: rec-block-begin) -> its slot. A block
   that does not fit: with DROP 1 (one thread) every block is dropped and
   it goes in; with 0 -> +rec-no-room+, for the caller to drop them under no
   lock (rec-room: another thread may run blocks) and translate again"
  (declare (type u64 pc key) (type u8 drop))
  ;; the probe's stub is written through *REC-CODE*, before a block is in it
  (when (and (rec-links-p) (rec-link-probe-p))
    (if (= drop 0) (rec-probe-stub-ensure-locked) (rec-probe-stub-ensure)))
  (rec-results-reset)
  (rec-block-begin key)                 ; the guest's context, before anything is asked of it
  (let ((cell 0))
    (declare (type u32 cell))
    (if (rec-kept-take pc key)
        (progn (rec-block-settings pc key)
               (when (= *rec-chain* 1) (setq cell (rec-block-new-cell)))
               (setq *rec-native* (+ *rec-native* *rec-comp-native*) *rec-fallback* (+ *rec-fallback* *rec-comp-fallback*)))
        (progn (setq cell (rec-compile-key pc key))
               (rec-kept-note)))
    ;; one thread: a block that does not fit drops the others, and goes in; a linking one takes a cell again,
    ;; the drop giving the one its code names to the next block
    (let ((slot (rec-commit-block key *rec-blk-n* *rec-blk-entry* *rec-blk-mask* cell)))
      (declare (type u32 slot))
      (when (and (= slot +rec-no-room+) (= drop 1))
        (rec-region-wait rec-translate-key key (rec-full-cause *rec-pos* 0))
        (rec-reset-for (rec-full-cause *rec-pos* 0))
        (when (= *rec-chain* 1) (setq cell (rec-block-new-cell)))
        (setq slot (rec-commit-block key *rec-blk-n* *rec-blk-entry* *rec-blk-mask* cell)))
      (when (/= slot +rec-no-room+)
        (when (and (= *rec-chain* 1) (rec-link-probe-p) (> *rec-blk-exit-n* 0))
          (rec-prelink-static cell *rec-blk-exit-n* *rec-blk-exit-t0* *rec-blk-exit-t1*
                              (if (= *rec-blk-known* 1) 1 *rec-link-ways*) 1 *rec-blk-key-hi* *rec-blk-dual-direct*))
        (when (= *rec-blk-self-loop* 1) (setq *rec-self-loops* (+ *rec-self-loops* 1)))
        (when (= *rec-blk-dual-direct* 1) (setq *rec-dual-directs* (+ *rec-dual-directs* 1))))
      slot)))

(defun rec-count-run (slot n)
  "count a run of block SLOT that ran N guest instructions (the first N)"
  (declare (type u32 n))
  (rec-counter-add +rec-count-entered+ 1)
  (rec-counter-add +rec-count-ran+ n)
  (rec-counter-add +rec-count-ran-native+
                   (logcount (if (>= n 64)
                                 (aref *rec-mask* slot)
                                 (logand (aref *rec-mask* slot) (- (ash 1 n) 1)))))
  n)

(defmacro rec-with-translate-bucket (&body body)
  "Bill BODY to :TRANSLATE time bucket when LIB's timebuck.lisp is loaded; plain PROGN otherwise."
  (let* ((p (find-package :lib))
         (m (and p (find-symbol "WITH-TIME-BUCKET" p))))
    (if (and m (macro-function m))
        `(,m (:translate) ,@body)
        `(progn ,@body))))

(defun rec-lookup-key (pc key)
  "the slot of the block at PC in the guest's mode KEY, translated if need be"
  (declare (type u64 pc key))
  (rec-region-following)
  (let ((slot (rec-slot key)) (tag (wrap 64 (1+ key))))
    (declare (type u32 slot) (type u64 tag))
    (if (= (host-rec-tag *rec-tag* slot) tag)
        slot
        (loop
          (rec-region-waiting rec-lookup-key key)
          (rec-lock)
          (let* ((s (rec-slot key))
                 (r (if (= (aref *rec-tag* s) tag)
                        s
                        (rec-with-translate-bucket (rec-translate-key pc key 0))))
                 (gen *rec-gen*) (cause *rec-room-cause*))
            (declare (type u32 s r gen) (type u8 cause))
            (host-rec-unlock)
            (unless (= r +rec-no-room+) (return r))
            (rec-region-wait rec-lookup-key key cause)
            (rec-room gen cause))))))

(declaim (notinline rec-lookup)) ; a define-rec-guest guest makes its own (ppcx86.lisp)
(defun rec-lookup (pc)
  "the slot of the block at PC (a guest of one mode through the hooks: the
   key is the address; a define-rec-guest guest named rec makes its own)"
  (declare (type u64 pc))
  (rec-lookup-key pc pc))


;;; ---- links between a hook guest's blocks (the file's header) --------------------------------------

(declaim (notinline rec-links-p rec-link-ways rec-step-pos-p rec-block-idiom-try-emit))
(defun rec-block-idiom-try-emit (pc n)
  "optional guest idiom fast-path hook for rec-translate-key -> T when a fast-path prefix was emitted"
  (declare (type u64 pc) (type u32 n) (ignore pc n))
  nil)
(defun rec-links-p ()
  "do the blocks of the guest through the hooks link? Its machine's glue redefines it (the file's header)"
  nil)

(defun rec-link-ways ()
  "inline link cache ways per exit for a linking hook guest (1 or 2; 64-bit hosts only). A machine that follows a
   run through its cells afterwards, as the PS1's REC-ACCOUNT does, must have one: nothing says which way was taken"
  1)

(declaim (notinline rec-link-probe-p))
(defun rec-link-probe-p ()
  "do the linked exits of the guest through the hooks probe the table where their cells name other blocks
   (hosts.lisp, the table probe)? Its machine's glue redefines it to true where the run loop's key is the pc, its
   budget is instructions (rec-chain-cost) and it enters any block the table holds at a normal end's pc"
  nil)

(defun rec-step-pos-p ()
  "do its interpreted instructions' entries take their place in the run (the file's header)?"
  nil)

(declaim (notinline rec-chain-cost))
(defun rec-chain-cost (pc n)
  "the share of a run's budget the block of N instructions at PC takes, which a link to it needs (rec-link-after's
   NEED) and its normal end takes from what is left: N, or the time its machine counts it in (a glue redefines it)"
  (declare (type u64 pc) (type u32 n) (ignore pc))
  n)

(defun rec-link-place (cell key)
  "the cell of an exit to fill for KEY, a context in its bits from 40 on, where the exit left from CELL: an exit with
   two leaves from the second when neither names KEY. The first is as good: an empty one goes before a full one, one of
   another context (which may be gone for good) before one of this, and else the one that was filled before the other"
  (declare (type u32 cell) (type u64 key))
  (unless (and (/= (aref *rec-cell-to* cell) 0) (= (aref *rec-cell-way* cell) 1))
    (return-from rec-link-place cell))
  (let ((first (1- cell)))
    (declare (type u32 first))
    (macrolet ((mine (c)
                 `(if (and (/= (aref *rec-cell-to* ,c) 0) (= (ash (aref *rec-cell-key* ,c) -40) (ash key -40))) 1 0)))
      (let ((m0 (mine first)) (m1 (mine cell)))
        (declare (type u32 m0 m1))
        (when (or (= (aref *rec-cell-to* first) 0) (< m0 m1)
                  (and (= m0 m1) (= (aref *rec-cell-way* first) 2)))
          (setq cell first)))
      (setf (aref *rec-cell-way* first) (if (= cell first) 0 2))))
  cell)

(defun rec-link-fill (cell slot pc need)
  "cell CELL, an exit's, names the block in SLOT at guest address PC (or its key), which a run goes on into when
   NEED is at most what is left of its budget
   (hosts.lisp); never a block of no instructions, whose exit would go on
   into itself with nothing run. One host thread runs the guest's blocks and reads their cells, so a cell that
   names another block is emptied first: once another host thread runs blocks of its own, host-code-link keeps
   a filled cell's block, and *rec-cell-to*, which rec-unlink-dropped reads, must name what the cell names.
   The exit compares the cell's address with the guest's pc. Where a key is more than the address
   (rec-link-pc-only-p nil: A32's T bit), the guest's own link guard has compared the whole key, and the cell
   holds the address alone: with the mode's bits it would equal no pc, and no exit into that mode would link.
   Where the exit compares the pc with a context in it (rec-link-ctx-p), PC is that value, kept whole, and the exit's
   cell to fill is REC-LINK-PLACE's; one that names the block by this key already was left for want of budget"
  (declare (type u32 cell slot need) (type u64 pc))
  (unless (or (rec-link-pc-only-p) (rec-link-ctx-p)) (setq pc (wrap 32 pc)))
  (when (rec-link-ctx-p)
    (when (and (= (aref *rec-cell-to* cell) (1+ slot)) (= (aref *rec-cell-key* cell) pc))
      (return-from rec-link-fill nil))
    (unless (= (aref *rec-len* slot) 0)
      (setq cell (rec-link-place cell pc))
      (setf (aref *rec-cell-key* cell) pc)))
  (unless (= (aref *rec-len* slot) 0)
    (let ((to (aref *rec-cell-to* cell)))
      (declare (type u32 to))
      (if (= to (1+ slot))
          (progn
            ;; the same block under another key (REC-LINK-CTX-P): host-code-link leaves a cell that names the block
            ;; as it is, old key and all, and no exit would follow it again
            (when (rec-link-ctx-p) (host-code-link cell +code-full+ 0 0))
            (host-code-link cell (aref *rec-entry* slot) pc need))
          (progn
            (unless (= to 0)
              (when (rec-host-threads-p) (return-from rec-link-fill nil))
              (host-code-link cell +code-full+ 0 0)
              (rec-cell-detach cell))
            (host-code-link cell (aref *rec-entry* slot) pc need)
            (rec-cell-attach cell slot)))))
  nil)

(defun rec-prelink-slot (target)
  "if a live chainable block (nonzero key, tag matches, hook 0, len > 0) already occupies TARGET in
   block.lisp's table, return its slot; else +code-full+"
  (declare (type u64 target))
  (if (= target 0)
      +code-full+
      (let ((s (rec-slot target)))
        (declare (type u32 s))
        (if (and (= (host-rec-tag *rec-tag* s) (wrap 64 (1+ target)))
                 (= (aref *rec-hook* s) 0)
                 (> (aref *rec-len* s) 0))
            s
            +code-full+))))

(defun rec-prelink-bind (cell slot target attach)
  "link CELL to block SLOT at TARGET (recording reverse-link edges when ATTACH is 1, else atomic CAS fill)"
  (declare (type u32 cell slot) (type u64 target) (type u8 attach))
  (if (= attach 1)
      (rec-link-fill cell slot target (aref *rec-len* slot))
      (host-code-link cell (aref *rec-entry* slot) target (aref *rec-len* slot)))
  nil)

(defconstant +rec-prelink-q-cap+ 16384 "max deferred static pre-link sites queued during single-threaded pre-translation")
(declaim (type u8 *rec-prelink-defer*)
         (type u32 *rec-prelink-qn* *rec-prelink-qgen*)
         (type u64 *rec-prelink-resolved*)
         (type (simple-array u32 (#.+rec-prelink-q-cap+)) *rec-plq-cell*)
         (type (simple-array u8 (#.+rec-prelink-q-cap+)) *rec-plq-flags*)
         (type (simple-array u64 (#.+rec-prelink-q-cap+)) *rec-plq-t0* *rec-plq-t1* *rec-plq-keyhi*))
(defparameter *rec-prelink-defer* 0 "1 only during single-threaded boot pre-translation before guest threads start")
(defparameter *rec-prelink-qn* 0 "queued unresolved static pre-link sites awaiting rec-prelink-resolve-all")
(defparameter *rec-prelink-qgen* 0 "*rec-gen* when the deferred pre-link queue was populated")
(defparameter *rec-prelink-resolved* 0 "total direct link cells patched by rec-prelink-resolve-all")
(defparameter *rec-plq-cell* (make-array +rec-prelink-q-cap+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rec-plq-flags* (make-array +rec-prelink-q-cap+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rec-plq-t0* (make-array +rec-prelink-q-cap+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-plq-t1* (make-array +rec-prelink-q-cap+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rec-plq-keyhi* (make-array +rec-prelink-q-cap+ :element-type '(unsigned-byte 64) :initial-element 0))

(defun rec-prelink-enqueue (cell ntargets t0 t1 ways attach key-hi)
  "Queue an unresolved static exit site during single-threaded pre-translation (*rec-prelink-defer* = 1)."
  (declare (type u32 cell) (type u8 ntargets ways attach) (type u64 t0 t1 key-hi))
  (when (and (= *rec-prelink-defer* 1) (< *rec-prelink-qn* +rec-prelink-q-cap+))
    (let ((i *rec-prelink-qn*)
          (fl (logior (logand ntargets 3)
                      (if (= ways 2) 4 0)
                      (if (= attach 1) 8 0))))
      (declare (type u32 i) (type u8 fl))
      (when (= i 0) (setq *rec-prelink-qgen* *rec-gen*))
      (setf (aref *rec-plq-cell* i) cell
            (aref *rec-plq-flags* i) fl
            (aref *rec-plq-t0* i) t0
            (aref *rec-plq-t1* i) t1
            (aref *rec-plq-keyhi* i) key-hi)
      (setq *rec-prelink-qn* (1+ i))))
  nil)

(defun rec-prelink-static (cell ntargets t0 t1 ways attach &optional (key-hi 0) (ordered 0))
  "pre-link static exit target(s) already present in block.lisp's table at commit time (under rec-lock).
   KEY-HI carries any upper 32-bit mode key bits for the table lookup while binding bare PCs T0/T1 in the cell.
   When ORDERED = 1 (dual-exit direct-jmp), T0 is bound strictly to CELL and T1 strictly to CELL+1.
   Otherwise for 2-target exits with WAYS = 2, if only one target is compiled yet, place it in Way 0 so
   Way 0 is never left empty while Way 1 holds a block"
  (declare (type u32 cell) (type u8 ntargets ways attach ordered) (type u64 t0 t1 key-hi))
  (cond
    ((= ntargets 1)
     (unless (= t0 0)
       (let ((s0 (rec-prelink-slot (rec-key-beside key-hi t0))))
         (declare (type u32 s0))
         (if (/= s0 +code-full+)
             (rec-prelink-bind cell s0 t0 attach)
             (rec-prelink-enqueue cell 1 t0 0 1 attach key-hi)))))
    ((and (= ntargets 2) (= ordered 1))
     (unless (= t0 0)
       (let ((s0 (rec-prelink-slot (rec-key-beside key-hi t0))))
         (declare (type u32 s0))
         (if (/= s0 +code-full+)
             (rec-prelink-bind cell s0 t0 attach)
             (rec-prelink-enqueue cell 1 t0 0 1 attach key-hi))))
     (when (and (= ways 2) (/= t1 0))
       (let ((s1 (rec-prelink-slot (rec-key-beside key-hi t1))))
         (declare (type u32 s1))
         (if (/= s1 +code-full+)
             (rec-prelink-bind (1+ cell) s1 t1 attach)
             (rec-prelink-enqueue (1+ cell) 1 t1 0 1 attach key-hi)))))
    ((= ntargets 2)
     (let ((s0 (if (= t0 0) +code-full+ (rec-prelink-slot (rec-key-beside key-hi t0))))
           (s1 (if (= t1 0) +code-full+ (rec-prelink-slot (rec-key-beside key-hi t1)))))
       (declare (type u32 s0 s1))
       (cond
         ((and (/= s0 +code-full+) (/= s1 +code-full+))
          (rec-prelink-bind cell s0 t0 attach)
          (when (= ways 2)
            (rec-prelink-bind (1+ cell) s1 t1 attach)))
         ((/= s0 +code-full+)
          (rec-prelink-bind cell s0 t0 attach)
          (when (and (= ways 2) (/= t1 0))
            (rec-prelink-enqueue (1+ cell) 1 t1 0 1 attach key-hi)))
         ((/= s1 +code-full+)
          (rec-prelink-bind cell s1 t1 attach)
          (when (and (= ways 2) (/= t0 0))
            (rec-prelink-enqueue (1+ cell) 1 t0 0 1 attach key-hi)))
         (t
          (when (or (/= t0 0) (/= t1 0))
            (rec-prelink-enqueue cell 2 t0 t1 ways attach key-hi)))))))
  nil)

(defun rec-prelink-resolve-all ()
  "Resolve queued forward static exit cells whose target (key-hi | pc) is now compiled.
   Must be called strictly single-threaded before guest threads start (XMC safety) -> cells patched."
  (let ((patched 0)
        (n *rec-prelink-qn*)
        (clim (min *rec-cells* +code-links+)))
    (declare (type u32 patched n clim))
    (when (and (> n 0) (= *rec-prelink-qgen* *rec-gen*))
      (dotimes (i n)
        (let* ((cell (aref *rec-plq-cell* i))
               (fl (aref *rec-plq-flags* i))
               (ntargets (logand fl 3))
               (ways (if (/= (logand fl 4) 0) 2 1))
               (attach (if (/= (logand fl 8) 0) 1 0))
               (t0 (aref *rec-plq-t0* i))
               (t1 (aref *rec-plq-t1* i))
               (key-hi (aref *rec-plq-keyhi* i)))
          (declare (type u32 cell) (type u8 fl ntargets ways attach) (type u64 t0 t1 key-hi))
          (when (< cell clim)
            (case ntargets
              (1
                (unless (= t0 0)
                  (let ((s0 (rec-prelink-slot (rec-key-beside key-hi t0))))
                    (declare (type u32 s0))
                    (when (/= s0 +code-full+)
                      (rec-prelink-bind cell s0 t0 attach)
                      (setq patched (1+ patched))))))
              (2
                (let ((s0 (if (= t0 0) +code-full+ (rec-prelink-slot (rec-key-beside key-hi t0))))
                      (s1 (if (= t1 0) +code-full+ (rec-prelink-slot (rec-key-beside key-hi t1)))))
                  (declare (type u32 s0 s1))
                  (cond
                    ((and (/= s0 +code-full+) (/= s1 +code-full+))
                     (rec-prelink-bind cell s0 t0 attach)
                     (setq patched (1+ patched))
                     (when (and (= ways 2) (< (1+ cell) clim))
                       (rec-prelink-bind (1+ cell) s1 t1 attach)
                       (setq patched (1+ patched))))
                    ((/= s0 +code-full+)
                     (rec-prelink-bind cell s0 t0 attach)
                     (setq patched (1+ patched)))
                    ((/= s1 +code-full+)
                     (rec-prelink-bind cell s1 t1 attach)
                     (setq patched (1+ patched)))))))))))
    (setq *rec-prelink-qn* 0
          *rec-prelink-resolved* (wrap 64 (+ *rec-prelink-resolved* patched)))
    patched))

;;; ---- Persistent on-disk guest AOT code cache (blobcache.h, docs/design.md) -----------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +rec-aot-blob-magic+ #x43415358 "XSAC little-endian magic")
  (defconstant +rec-aot-blob-ver+ 4 "persistent guest AOT code cache format version")
  (defconstant +rec-aot-hdr-bytes+ 16 "header bytes: magic(4) ver(4) nblocks(4) flags(4)")
  (defconstant +rec-aot-rec-bytes+ 64 "per-block header bytes")
  (defconstant +rec-aot-code-max+ 131072 "max bytes per serialized block (matches *rec-code*)")
  (defconstant +rec-aot-max-parts+ 16 "max 2 MiB blobcache parts per module (32 MiB total)"))

(defmacro rec-aot-disk-kit () "where the blocks translated ahead are kept: in the kit's one folder" '(kit-cache-id))

(declaim (type (simple-array u8 (#.+rec-aot-cache-cap+)) *rec-aot-buf*)
         (type u32 *rec-aot-pos* *rec-aot-nrec* *rec-aot-part*)
         (type u8 *rec-aot-cache-rec* *rec-aot-cache-enabled*)
         (type u64 *rec-aot-kit* *rec-aot-klo* *rec-aot-khi* *rec-aot-text-lo* *rec-aot-text-hi*
                   *rec-aot-cache-kit-override*
                   *rec-aot-cache-loaded* *rec-aot-cache-saved* *rec-aot-cache-omitted*))
(defparameter *rec-aot-buf* (make-array +rec-aot-cache-cap+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rec-aot-pos* 0 "current write offset in *rec-aot-buf*")
(defparameter *rec-aot-nrec* 0 "number of serialized blocks in *rec-aot-buf*")
(defparameter *rec-aot-part* 0 "current blobcache part index during multi-part recording")
(defparameter *rec-aot-kit* 0 "kit digest for the current recording session")
(defparameter *rec-aot-klo* 0 "key-lo for the current recording session")
(defparameter *rec-aot-khi* 0 "base key-hi for the current recording session")
(defparameter *rec-aot-text-lo* 0 "start of module .text for the current recording session")
(defparameter *rec-aot-text-hi* 0 "exclusive end of module .text for the current recording session")
(defparameter *rec-aot-cache-kit-override* 0 "nonzero overrides rec-aot-disk-kit for tests")
(defparameter *rec-aot-cache-rec* 0 "1 only during single-threaded pre-translation cache-miss recording")
(defun rec-aot-cache-recording-p ()
  "true while recording pure-native blocks into the XSAC v4 on-disk AOT cache"
  (= *rec-aot-cache-rec* 1))
(defparameter *rec-aot-cache-enabled* 1 "1 to enable persistent on-disk guest AOT code cache")
(defparameter *rec-aot-cache-loaded* 0 "total blocks restored from persistent on-disk AOT cache")
(defparameter *rec-aot-cache-saved* 0 "total blocks saved to persistent on-disk AOT cache")
(defparameter *rec-aot-cache-omitted* 0 "total blocks omitted because multi-part AOT cache hit capacity")

(defun rec-aot-put-u32 (pos v)
  (declare (type u32 pos v))
  (setf (aref *rec-aot-buf* pos) (logand v #xFF)
        (aref *rec-aot-buf* (1+ pos)) (logand (ash v -8) #xFF)
        (aref *rec-aot-buf* (+ pos 2)) (logand (ash v -16) #xFF)
        (aref *rec-aot-buf* (+ pos 3)) (logand (ash v -24) #xFF))
  (+ pos 4))

(defun rec-aot-put-u64 (pos v)
  (declare (type u32 pos) (type u64 v))
  (rec-aot-put-u32 (rec-aot-put-u32 pos (wrap 32 v)) (wrap 32 (ash v -32))))

(defun rec-aot-get-u32 (pos)
  (declare (type u32 pos))
  (logior (the u32 (aref *rec-aot-buf* pos))
          (ash (the u32 (aref *rec-aot-buf* (1+ pos))) 8)
          (ash (the u32 (aref *rec-aot-buf* (+ pos 2))) 16)
          (ash (the u32 (aref *rec-aot-buf* (+ pos 3))) 24)))

(defun rec-aot-get-u64 (pos)
  (declare (type u32 pos))
  (logior (the u64 (rec-aot-get-u32 pos))
          (ash (the u64 (rec-aot-get-u32 (+ pos 4))) 32)))

(defun rec-aot-cache-flags ()
  "XSAC v4 header flags: bit 0 = fastmem active, bit 1 = *rec-mem-flat* (identity/zero-base addressing)."
  (logior (the u32 (rec-fm-active-p)) (ash (the u32 *rec-mem-flat*) 1)))

(defun rec-aot-cache-flush-part ()
  "Persist the current *rec-aot-buf* part to blobcache under (*rec-aot-kit*, *rec-aot-klo*, khi+part) -> blocks saved."
  (let ((n *rec-aot-nrec*))
    (declare (type u32 n))
    (when (and (= *rec-aot-cache-enabled* 1) (> n 0) (< *rec-aot-part* +rec-aot-max-parts+)
               (>= *rec-aot-pos* +rec-aot-hdr-bytes+) (<= *rec-aot-pos* +rec-aot-cache-cap+))
      (rec-aot-put-u32 0 +rec-aot-blob-magic+)
      (rec-aot-put-u32 4 +rec-aot-blob-ver+)
      (rec-aot-put-u32 8 n)
      (rec-aot-put-u32 12 (rec-aot-cache-flags))
      (let ((ok (host-blobcache-kit-put *rec-aot-kit* *rec-aot-klo*
                                        (wrap 64 (+ *rec-aot-khi* *rec-aot-part*))
                                        *rec-aot-buf* *rec-aot-pos*)))
        (declare (type s32 ok))
        (setq *rec-aot-part* (+ *rec-aot-part* 1)
              *rec-aot-pos* +rec-aot-hdr-bytes+
              *rec-aot-nrec* 0)
        (when (> ok 0)
          (setq *rec-aot-cache-saved* (wrap 64 (+ *rec-aot-cache-saved* n)))
          (return-from rec-aot-cache-flush-part n))))
    (setq *rec-aot-pos* +rec-aot-hdr-bytes+ *rec-aot-nrec* 0)
    0))

(defun rec-aot-cache-begin-record (kit key-lo key-hi)
  "Start recording eligible pure-native blocks into *rec-aot-buf* during pre-translation."
  (declare (type u64 kit key-lo key-hi))
  (setq *rec-aot-kit* kit *rec-aot-klo* key-lo *rec-aot-khi* key-hi
        *rec-aot-text-lo* 0 *rec-aot-text-hi* 0
        *rec-aot-part* 0 *rec-aot-pos* +rec-aot-hdr-bytes+ *rec-aot-nrec* 0 *rec-aot-cache-rec* 1)
  nil)

(defun rec-aot-cache-set-text (text-lo text-hi)
  "Record the module .text bounds [TEXT-LO, TEXT-HI) covered by the current AOT cache key."
  (declare (type u64 text-lo text-hi))
  (setq *rec-aot-text-lo* text-lo *rec-aot-text-hi* text-hi)
  nil)

(defun rec-aot-cfg-deps-ok-p ()
  "true when the current block has no CFG flag-liveness page dependencies, or every dependency
   4 KiB page lies inside the module .text range [*rec-aot-text-lo*, *rec-aot-text-hi*) covered
   by the current AOT cache key."
  (let ((dn *rec-blk-cfg-dep-n*))
    (declare (type u8 dn))
    (when (= dn 0) (return-from rec-aot-cfg-deps-ok-p t))
    (when (or (> dn +rec-cfg-max-pages+) (>= *rec-aot-text-lo* *rec-aot-text-hi*))
      (return-from rec-aot-cfg-deps-ok-p nil))
    (let ((pg-lo (ash *rec-aot-text-lo* -12))
          (pg-hi (ash (wrap 64 (- *rec-aot-text-hi* 1)) -12)))
      (declare (type u64 pg-lo pg-hi))
      (dotimes (k dn)
        (let ((pg (aref *rec-blk-cfg-dep-pg* k)))
          (declare (type u64 pg))
          (when (or (< pg pg-lo) (> pg pg-hi))
            (return-from rec-aot-cfg-deps-ok-p nil)))))
    t))

(defun rec-aot-cache-record (key n entry mask hook need-cell known exit-n exit-t0 exit-t1
                             cell-imm djmp dmiss dcmp)
  "Append one position-independent pure-native block (still in *rec-code* before commit) to *rec-aot-buf*."
  (declare (type u64 key mask exit-t0 exit-t1)
           (type u32 n entry cell-imm djmp dmiss dcmp)
           (type u8 hook need-cell known exit-n))
  (let* ((clen *rec-pos*)
         (has-fm (rec-fm-active-p))
         (fm-bytes (if (= has-fm 1) (+ 32 1 160 (* 12 n)) 0))
         (dep-n *rec-blk-cfg-dep-n*)
         (dep-bytes (* 8 (the u32 dep-n)))
         (need (+ +rec-aot-rec-bytes+ fm-bytes dep-bytes clen)))
    (declare (type u32 clen fm-bytes dep-bytes need) (type u8 has-fm dep-n))
    (when (and (= *rec-aot-cache-rec* 1) (= *rec-mode-check* 0) (> clen 0) (<= clen +rec-aot-code-max+)
               (> n 0) (<= n +rec-max-insns+) (< entry clen) (<= dep-n +rec-cfg-max-pages+)
               (if (= need-cell 1)
                   (and (>= cell-imm (rec-cell-imm-bytes)) (<= cell-imm clen))
                   (= cell-imm 0))
               (or (= djmp +code-full+)
                   (and (< djmp clen) (<= (+ djmp 5) clen) (< dmiss clen) (or (= dcmp +code-full+) (< dcmp clen)))))
      (when (and (> need (- +rec-aot-cache-cap+ *rec-aot-pos*)) (> *rec-aot-nrec* 0)
                 (< (+ *rec-aot-part* 1) +rec-aot-max-parts+))
        (rec-aot-cache-flush-part))
      (if (and (< *rec-aot-part* +rec-aot-max-parts+) (<= need (- +rec-aot-cache-cap+ *rec-aot-pos*)))
          (let ((p *rec-aot-pos*)
                (fl (logior (if (= need-cell 1) 1 0)
                            (if (= known 1) 2 0)
                            (if (= hook 1) 4 0)
                            (ash (logand exit-n 3) 3)
                            (if (= has-fm 1) 32 0)
                            (if (and (= need-cell 1) (= known 0) (= *rec-link-ways* 2)) 64 0)
                            (ash (logand (the u32 dep-n) 15) 7))))
            (declare (type u32 p fl))
            (setq p (rec-aot-put-u64 p key)
                  p (rec-aot-put-u32 p n)
                  p (rec-aot-put-u32 p entry)
                  p (rec-aot-put-u32 p clen)
                  p (rec-aot-put-u64 p mask)
                  p (rec-aot-put-u32 p cell-imm)
                  p (rec-aot-put-u32 p djmp)
                  p (rec-aot-put-u32 p dmiss)
                  p (rec-aot-put-u32 p dcmp)
                  p (rec-aot-put-u64 p exit-t0)
                  p (rec-aot-put-u64 p exit-t1)
                  p (rec-aot-put-u32 p fl))
            (when (= has-fm 1)
              (setq p (rec-fm-cur-pack *rec-aot-buf* p n)))
            (dotimes (di dep-n)
              (setq p (rec-aot-put-u64 p (aref *rec-blk-cfg-dep-pg* di))))
            (dotimes (i clen)
              (setf (aref *rec-aot-buf* (+ p i)) (aref *rec-code* i)))
            (setq *rec-aot-pos* (+ p clen)
                  *rec-aot-nrec* (+ *rec-aot-nrec* 1)))
          (setq *rec-aot-cache-omitted* (wrap 64 (+ *rec-aot-cache-omitted* 1))))))
  nil)

(defun rec-aot-cache-save ()
  "Finalize and atomically persist any remaining recorded blocks in *rec-aot-buf* -> blocks saved in final part."
  (setq *rec-aot-cache-rec* 0 *rec-aot-text-lo* 0 *rec-aot-text-hi* 0)
  (rec-aot-cache-flush-part))

(defun rec-aot-cache-load-buf (total-bytes ib max-budget attach)
  "Validate and restore cached blocks from *rec-aot-buf*[0..TOTAL-BYTES) via rec-commit-region
   (flushing host I-cache, repatching cell_imm, registering direct-jmp, and pre-linking) -> blocks loaded."
  (declare (type u32 total-bytes ib max-budget) (type u8 attach))
  (when (or (< total-bytes +rec-aot-hdr-bytes+) (> total-bytes +rec-aot-cache-cap+) (= max-budget 0))
    (return-from rec-aot-cache-load-buf 0))
  (let ((magic (rec-aot-get-u32 0))
        (ver (rec-aot-get-u32 4))
        (nblocks (rec-aot-get-u32 8))
        (hflags (rec-aot-get-u32 12)))
    (declare (type u32 magic ver nblocks hflags))
    (when (or (/= magic +rec-aot-blob-magic+) (/= ver +rec-aot-blob-ver+)
              (= nblocks 0) (/= hflags (rec-aot-cache-flags)))
      (return-from rec-aot-cache-load-buf 0))
    (let ((p +rec-aot-hdr-bytes+)
          (loaded 0)
          (code-cap (ash (min *rec-region-limit* +code-size+) -1))
          (held-cap (ash +rec-held-max+ -1))
          (cell-cap (ash +code-links+ -1)))
      (declare (type u32 p loaded code-cap held-cap cell-cap))
      (dotimes (k nblocks)
        (when (or (>= loaded max-budget)
                  (>= (host-code-used) code-cap)
                  (>= *rec-held* held-cap)
                  (>= *rec-cells* cell-cap)
                  (< (- total-bytes p) +rec-aot-rec-bytes+))
          (return))
        (let* ((key (rec-aot-get-u64 p))
               (n (rec-aot-get-u32 (+ p 8)))
               (entry (rec-aot-get-u32 (+ p 12)))
               (clen (rec-aot-get-u32 (+ p 16)))
               (mask (rec-aot-get-u64 (+ p 20)))
               (cell-imm (rec-aot-get-u32 (+ p 28)))
               (djmp (rec-aot-get-u32 (+ p 32)))
               (dmiss (rec-aot-get-u32 (+ p 36)))
               (dcmp (rec-aot-get-u32 (+ p 40)))
               (exit-t0 (rec-aot-get-u64 (+ p 44)))
               (exit-t1 (rec-aot-get-u64 (+ p 52)))
               (fl (rec-aot-get-u32 (+ p 60)))
               (need-cell (if (/= (logand fl 1) 0) 1 0))
               (known (if (/= (logand fl 2) 0) 1 0))
               (hook (if (/= (logand fl 4) 0) 1 0))
               (exit-n (the u8 (logand (ash fl -3) 3)))
               (has-fm (if (/= (logand fl 32) 0) 1 0))
               (ways (if (/= (logand fl 64) 0) 2 1))
               (dep-n (the u8 (logand (ash fl -7) 15)))
               (fm-bytes (if (= has-fm 1) (+ 32 1 160 (* 12 n)) 0))
               (dep-bytes (* 8 (the u32 dep-n))))
          (declare (type u64 key mask exit-t0 exit-t1)
                   (type u32 n entry clen cell-imm djmp dmiss dcmp fl fm-bytes dep-bytes)
                   (type u8 need-cell known hook exit-n has-fm ways dep-n))
          (setq p (+ p +rec-aot-rec-bytes+))
          (when (or (= key 0) (= n 0) (> n +rec-max-insns+) (= clen 0) (> clen +rec-aot-code-max+)
                    (>= entry clen) (/= has-fm (rec-fm-active-p)) (> dep-n +rec-cfg-max-pages+)
                    (if (= need-cell 1)
                        (or (= cell-imm 0) (< cell-imm (rec-cell-imm-bytes)) (> cell-imm clen))
                        (/= cell-imm 0))
                    (and (/= djmp +code-full+)
                         (or (>= djmp clen) (> (+ djmp 5) clen) (>= dmiss clen) (and (/= dcmp +code-full+) (>= dcmp clen))))
                    (< (- total-bytes p) (+ fm-bytes dep-bytes clen)))
            (return))
          (let* ((fm-p p)
                 (dep-p (+ p fm-bytes))
                 (code-p (+ dep-p dep-bytes)))
            (declare (type u32 fm-p dep-p code-p))
            (setq p (+ code-p clen))
            (when (and (= (rec-prelink-slot key) +code-full+)
                       (or (= dep-n 0) (= *rec-cfg-liveness* 1)))
              (let ((cell (if (= need-cell 1)
                              (if (= ways 2)
                                  (rec-new-cell-pair)
                                  (rec-new-cell))
                              +code-full+)))
                (declare (type u32 cell))
                (when (and (= need-cell 1) (= cell +code-full+))
                  (return))
                (when (= has-fm 1)
                  (rec-fm-cur-unpack *rec-aot-buf* fm-p n key ib))
                (dotimes (i clen)
                  (setf (aref *rec-code* i) (aref *rec-aot-buf* (+ code-p i))))
                (setq *rec-pos* clen
                      *rec-blk-tr-span* 0
                      *rec-blk-cfg-dep-n* dep-n
                      *rec-blk-direct-jmp* djmp
                      *rec-blk-direct-miss* dmiss
                      *rec-blk-direct-cmp* dcmp
                      *rec-blk-dual-direct* 0
                      *rec-cell-imm2* 0
                      *rec-blk-direct-jmp2* +code-full+
                      *rec-blk-direct-miss2* 0
                      *rec-blk-direct-cmp2* +code-full+)
                (dotimes (di dep-n)
                  (setf (aref *rec-blk-cfg-dep-pg* di)
                        (rec-aot-get-u64 (+ dep-p (* 8 (the u32 di))))))
                (when (= need-cell 1)
                  (when (= known 1) (setq *rec-cells-once* 1))
                  (setq *rec-cell-imm* cell-imm)
                  (rec-cell-repatch cell)
                  (host-code-link-probe-set cell 0))
                (let ((slot (rec-commit-region key n entry mask cell hook)))
                  (declare (type u32 slot))
                  (when (= slot +rec-no-room+)
                    (setq *rec-blk-cfg-dep-n* 0
                          *rec-blk-direct-jmp* +code-full+ *rec-blk-direct-miss* 0 *rec-blk-direct-cmp* +code-full+
                          *rec-blk-dual-direct* 0 *rec-cell-imm2* 0
                          *rec-blk-direct-jmp2* +code-full+ *rec-blk-direct-miss2* 0 *rec-blk-direct-cmp2* +code-full+))
                  (when (and (/= slot +rec-no-room+) (= need-cell 1) (> exit-n 0))
                    (rec-prelink-static cell exit-n exit-t0 exit-t1 ways attach 0))
                  (when (/= slot +rec-no-room+)
                    (setq loaded (1+ loaded)))))))))
      (setq *rec-aot-cache-loaded* (wrap 64 (+ *rec-aot-cache-loaded* loaded)))
      loaded)))

(defun rec-pretrans-budget ()
  "Derived pre-translation block budget: 50% headroom of block table and link cells,
   also bounded by half of the active code region (assuming >= 256 B per block)."
  (let* ((held-cap (ash +rec-held-max+ -1))
         (cell-cap (ash +code-links+ -1))
         (code-cap (ash (min *rec-region-limit* +code-size+) -1))
         (code-blks (ash code-cap -8)))
    (declare (type u32 held-cap cell-cap code-cap code-blks))
    (min held-cap (min cell-cap (max 1 code-blks)))))

(defun rec-aot-cache-load (kit key-lo key-hi ib max-budget attach)
  "Fetch and restore multi-part persistent AOT code cache blobs for (KIT, KEY-LO, KEY-HI+part) -> blocks loaded."
  (declare (type u64 kit key-lo key-hi) (type u32 ib max-budget) (type u8 attach))
  (when (= *rec-aot-cache-enabled* 0)
    (return-from rec-aot-cache-load 0))
  (rec-begin-identity 2)
  (let ((total 0))
    (declare (type u32 total))
    (dotimes (part +rec-aot-max-parts+)
      (when (>= total max-budget) (return))
      (let ((got (host-blobcache-kit-get kit key-lo (wrap 64 (+ key-hi part))
                                         *rec-aot-buf* +rec-aot-cache-cap+)))
        (declare (type s32 got))
        (when (<= got 0) (return))
        (let ((n (rec-aot-cache-load-buf (the u32 got) ib (- max-budget total) attach)))
          (declare (type u32 n))
          (setq total (+ total n))
          (when (= n 0) (return)))))
    total))

;; the exit the last run returned from, which the next run's block fills: per host thread via DEFINE-TLS
(declaim (type u32 *rec-pend-cell* *rec-pend-gen*) (type u64 *rec-pend-pc*))
(define-tls *rec-pend-cell* *rec-pend-pc* *rec-pend-gen*)
(defparameter *rec-pend-cell* +code-full+ "the cell of the exit the last run returned from, +code-full+ for none")
(defparameter *rec-pend-pc* 0 "the guest's pc (key) that exit left it at")
(defparameter *rec-pend-gen* 0 "the drops of every block so far then (*rec-gen*)")

(defun rec-link-after (pc slot need &optional (key pc))
  "the run at PC (as rec-link-fill takes it), its first block in SLOT (NEED its share of a run's
   budget), follows the exit the last run returned from: that exit's cell names this block, unless every block
   was dropped in between. The exit is the one rec-count-chain kept (with KEY, where the block's key is more than
   its PC), used once"
  (declare (type u64 pc key) (type u32 slot need))
  (let ((cell *rec-pend-cell*) (gen *rec-pend-gen*))
    (declare (type u32 cell gen))
    (when (and (/= cell +code-full+) (= key *rec-pend-pc*) (= gen *rec-gen*))
      (if (rec-host-threads-p)
          (progn
            (rec-lock)
            (when (and (= gen *rec-gen*) (= (aref *rec-tag* slot) (wrap 64 (1+ key))))
              (rec-link-fill cell slot pc need))
            (host-rec-unlock))
          (rec-link-fill cell slot pc need))))
  (setq *rec-pend-cell* +code-full+)
  (rec-ras-prepare pc slot (if (= key pc) 0 1))
  nil)

(defun rec-link-forget ()
  "the run loop went on otherwise than into a block (a step): the exit the last run returned from fills no cell"
  (setq *rec-pend-cell* +code-full+)
  nil)

(defun rec-count-chain (len n pc)
  "count a linked run whose first block has LEN instructions, which ran N in all and left the guest at PC: the
   cell it returned from is the next run's to fill (rec-link-after) -> N"
  (declare (type u32 len n) (type u64 pc))
  (rec-counter-add +rec-count-entered+ 1)
  (when (> n len) (rec-counter-add +rec-count-linked+ 1))
  (rec-counter-add +rec-count-ran+ n)
  (rec-counter-add +rec-count-ran-native+ (host-code-chain-native))
  (rec-counter-add +rec-count-probed+ (host-code-chain-probed))
  (rec-link-pend pc)
  n)

(defun rec-link-pend (key)
  "the run that ended left the guest at KEY: the cell it returned from is the next run's to fill (rec-link-after)"
  (declare (type u64 key))
  (setq *rec-pend-cell* (host-code-last-cell) *rec-pend-pc* key *rec-pend-gen* *rec-gen*)
  nil)

(defun rec-unlink-dropped ()
  "every cell that names a block rec-drop dropped emptied, before the next run would go on into its old code:
   walks each dropped slot's reverse-link list in O(in-degree) when within +rec-dropped-cap+, falling back to a
   full cell scan on overflow"
  (unless (= *rec-unlinks-due* 0)
    (if (= *rec-dropped-overflow* 0)
        (dotimes (i *rec-dropped-qn*)
          (let* ((slot (aref *rec-dropped-q* i))
                 (head (aref *rec-slot-in-head* slot)))
            (declare (type u32 slot head))
            (setf (aref *rec-slot-in-head* slot) 0)
            (loop
              (when (= head 0) (return))
              (let* ((c (1- head))
                     (next (aref *rec-cell-in-next* c)))
                (declare (type u32 c next))
                (host-code-link c +code-full+ 0 0)
                (setf (aref *rec-cell-to* c) 0
                      (aref *rec-cell-in-prev* c) 0
                      (aref *rec-cell-in-next* c) 0)
                (setq *rec-unlinked* (+ *rec-unlinked* 1)
                      head next)))))
        (dotimes (c (min *rec-cells* +code-links+))
          (let ((to (aref *rec-cell-to* c)))
            (declare (type u32 to))
            (when (and (/= to 0) (= (aref *rec-tag* (1- to)) 1))
              (host-code-link c +code-full+ 0 0)
              (setf (aref *rec-slot-in-head* (1- to)) 0
                    (aref *rec-cell-to* c) 0
                    (aref *rec-cell-in-prev* c) 0
                    (aref *rec-cell-in-next* c) 0)
              (setq *rec-unlinked* (+ *rec-unlinked* 1))))))
    (setq *rec-unlinks-due* 0 *rec-dropped-qn* 0 *rec-dropped-overflow* 0))
  nil)

(defun rec-reference-probe (cell key)
  "the reference of the table probe (hosts.lisp) of the exit whose first cell is CELL, its cells naming other
   blocks: the slot of the block of KEY a run goes on into, counted, or +code-full+ where the exit returns (it has
   no probe; no block, a hook at its start, no instruction, or more than is left of the budget)"
  (declare (type u32 cell) (type u64 key))
  (if (= (aref *ref-link-probe* cell) 0)
      +code-full+
      (let ((slot (rec-slot key)))
        (declare (type u32 slot))
        (if (and (= (aref *rec-tag* slot) (wrap 64 (1+ key))) (= (aref *rec-hook* slot) 0)
                 (> (aref *rec-len* slot) 0) (<= (aref *rec-len* slot) *ref-chain-left*))
            (progn (setq *ref-chain-probed* (+ *ref-chain-probed* 1)) slot)
            +code-full+))))

(defmacro define-rec-reference-run (state pc key step)
  "(rec-reference-run entry cpu), the reference of host-code-run, for a Lisp that runs no machine code: what the code of
   the block at CPU's PC does, by the interpreter -> the instructions run. KEY is the block's key (a form of CPU and PC);
   STEP runs the instruction at CPU's pc as the block's interpreter entry does, with N the block's instructions before it
   (a form of CPU and N) -> true when the block must be left"
  `(defun rec-reference-run (entry cpu)
     (declare (type u32 entry) (type ,state cpu))
     (let* ((pc ,pc) (slot (rec-slot ,key)) (len (aref *rec-len* slot)) (n 0))
       (declare (ignorable pc))
       (unless (= (aref *rec-entry* slot) entry)
         (error "no block at ~X has entry ~D" ,pc entry))
       (loop
         (when (>= n len) (return n))
         (let ((leave ,step))
           (setq n (1+ n))
           (when leave (return n)))))))

(defmacro define-rec-reference-links (state pc step &optional unrun (cost 'k) (name 'rec-reference-links) (key pc))
  "(rec-reference-links entry cpu left), the reference of host-code-run-chain for a guest through the hooks
   whose state is STATE, for a Lisp that runs no machine code: the blocks run by the interpreter, one after the
   other through their cells, as their exits' code takes them. PC is CPU's pc (a form of CPU); STEP runs the
   instruction there as the block's interpreter entry does, with N the instructions the run ran before it (a
   form of CPU and N) -> true when the block must be left; UNRUN (a form) is true after an entry that left
   without running its instruction (a device's access), which ends the run early even where the instruction
   is native; COST (a form of SLOT and K, its instructions) its normal end's share of the budget, K when the
   budget is instructions (rec-chain-cost). A block's exit is normal when it ran whole and its last instruction,
   if it left, is native. NAME and KEY (a form of CPU, the key of the block at its pc): a second CPU's, whose blocks
   the table keeps under more than their pc"
  `(defun ,name (entry cpu left)
     (declare (type u32 entry left) (type ,state cpu))
     (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0
           *ref-chain-probed* 0)
     (let ((slot (rec-slot ,key)))
       (declare (type u32 slot))
       (unless (= (aref *rec-entry* slot) entry)
         (error "no block at ~X has entry ~D" ,pc entry))
       (loop
         (let ((len (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (k 0) (early nil))
           (declare (type u32 len k) (type u64 mask))
           (loop
             (when (or early (>= k len)) (return))
             (let* ((n (+ *ref-chain-total* k)) (leave ,step))
               (declare (type u32 n) (ignorable n))
               (setq k (1+ k))
               (when (and leave (or (< k len) (not (logbitp (1- k) mask)) ,(or unrun nil)))
                 (setq early t))))
           (if early
               ;; the native code counts the natives before the instruction that left
               (progn (setq *ref-chain-native* (+ *ref-chain-native* (logcount (logand mask (- (ash 1 (1- k)) 1)))))
                      (return (+ *ref-chain-total* k)))
               (setq *ref-chain-native* (+ *ref-chain-native* (logcount (if (>= k 64) mask (logand mask (- (ash 1 k) 1)))))
                     *ref-chain-total* (+ *ref-chain-total* k) *ref-chain-left* (- *ref-chain-left* ,cost)))
           ;; a block that ends with one of the guest's :no-chain has no cell: its exit returns
           (when (= (aref *rec-cell* slot) +code-full+) (return *ref-chain-total*))
           (let* ((base (aref *rec-cell* slot)) (p ,pc)
                  (cell ,(if (rec-i386-p)
                             'base
                             '(if (and (= (rec-link-ways) 2)
                                       (/= (aref *ref-link-entry* base) 0)
                                       (/= (aref *ref-link-pc* base) p))
                                  (1+ base)
                                  base)))
                  (e (aref *ref-link-entry* cell)))
             (declare (type u32 base cell e) (type u64 p))
             (cond ((and (/= e 0) (= (aref *ref-link-pc* cell) p) (<= (aref *ref-link-len* cell) *ref-chain-left*))
                    (setq slot (rec-slot ,key)))
                   ;; the last way names another block: the table probe, where the exit has one
                   ((and (/= e 0) (/= (aref *ref-link-pc* cell) p) (/= (rec-reference-probe base ,key) +code-full+))
                    (setq slot (rec-slot ,key)))
                   (t (setq *ref-chain-last* cell)
                      (return *ref-chain-total*)))))))))

;; (rec-guest-place PLACE WHAT GUEST): a declared place (ACCESSOR VAR) of GUEST's state, read from the variable CPU
;; (the strategies here and in guest.lisp take their places from DEFCONTROL and DEFEXCEPTIONS through it)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-guest-place (place what guest)
    "PLACE, a declared place (ACCESSOR VAR) of GUEST's state, read from the variable CPU"
    (unless (and (consp place) (symbolp (car place)) (= (length place) 2) (symbolp (second place)))
      (error "rec: ~S's ~A is ~S, not a slot of the state (ACCESSOR CPU)" guest what place))
    (list (car place) 'cpu)))

;;; ---- code written over: the drop of the blocks of a written line ---------------------------------------------
;;; (define-rec-lines-at MACHINE): HOST-REC-LINES-AT, the host address of MACHINE's code lines (its
;;; DEFINE-CODE-WATCH's *CODE-LINES*), which a block's store reads before it writes (a marked line goes the
;;; interpreter's way); the reference runs no machine code. A host function takes an array of one length, so the code
;;; memory of a machine's second CPU has another, HOST-REC-ALSO-LINES-AT (:host)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *rec-lines-at* nil "((machine-package-name . host-function) ...): DEFINE-REC-LINES-AT's")
  (defun rec-lines-at-of (package)
    "the host function that gives the address of the code lines of the machine in PACKAGE"
    (or (cdr (assoc (package-name package) *rec-lines-at* :test #'string=))
        (error "the code lines of ~A have no host address (DEFINE-REC-LINES-AT)" (package-name package)))))

(defmacro define-rec-lines-at (machine &key (host 'host-rec-lines-at))
  (let* ((pkg (or (find-package machine) (error "define-rec-lines-at: no package ~S" machine)))
         (w (or (cdr (assoc (package-name pkg) *code-watches* :test #'string=))
                (error "define-rec-lines-at: ~S declares no code memory (DEFINE-CODE-WATCH)" machine)))
         (prev (assoc (package-name pkg) *rec-lines-at* :test #'string=)))
    (unless (and prev (eq (cdr prev) host))
      (push (cons (package-name pkg) host) *rec-lines-at*)
      (let ((group (intern (format nil "~A-~A-ENTRIES" (package-name pkg) host) (symbol-package host)))
            (lines (or (find-symbol "*CODE-LINES*" pkg)
                       (error "define-rec-lines-at: ~S has no *CODE-LINES*" machine))))
        `(progn
           (defhost ,host ((lines (simple-array u8 (,(ash (getf w :bytes) (- (getf w :line-shift))))))) u64
             (declare (ignore lines))
             0)
           ;; the blocks' stores hold that address: an entry of the table (REC-NOTE-ADDRESS)
           (define-rec-entry-group ,group (,lines (,host ,lines))))))))

;;; (define-rec-code-check MACHINE STATE): REC-CODE-CHECK and *REC-DROPPED* for a guest whose machine declared
;;; the memory it runs code from with core's DEFINE-CODE-WATCH in its package MACHINE (src/core/mem.lisp). From
;;; that declaration (the memory's base, its lines, its views) and from STATE's DEFCONTROL :insn-bytes (:insn-align
;;; where they vary): a block
;;; holds at most +REC-MAX-INSNS+ instructions, so the blocks that may hold a written line start up to that far
;;; before it, through its end, at each view of the memory; all of them when the queue overflowed (the other
;;; threads stopped, REC-STOP-WORLD, the translation lock held, as REC-ROOM drops them). A second CPU's code memory
;;; has its own, P-CODE-CHECK and *P-DROPPED* by PREFIX: AT is where that CPU has the memory's first byte, its views
;;; over it, and KEY the bits of its blocks' keys above the address (mips.lisp, "A second CPU of the machine").
;;;
;;; KEYS: ((BITS STEP) ...), the kinds of block a CPU has at one address: the bits of each kind's key, and how far apart
;;; its blocks can start (by default one kind, KEY's, at every instruction's size). UNFINDABLE: a variable that is
;;; nonzero once a block's key holds what no address gives: a written line then drops every block, and it is zeroed.
;;; DROPPED and RESETS: the counts of lines and of whole drops (by default *P-DROPPED* and *REC-RESETS*). KEEP-MARKS: the
;;; lines stay marked when every block is dropped. AFTER: a form run once the blocks are dropped. A watch with :STORED
;;; has *CODE-STORED* cleared first; one with :LINES gives a line's address by the machine's CODE-LINE-ADDRESS.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-set-kinds (state)
    "((KEY-BITS STEP) ...): of a state of several instruction sets (DEFCONTROL :sets), what each mode puts in a block's key
     over the address, and the least bytes of an instruction there; nil for a state of one set"
    (let ((sets (core::control-sets state)) (aw (getf (find-control state) :addr-width)))
      (loop for mode in (remove-duplicates (mapcar (lambda (s) (getf (rest s) :mode)) sets))
            collect (list (ash mode aw)
                          (loop for s in sets when (eql (getf (rest s) :mode) mode) minimize (getf (rest s) :bytes))))))
  (defun rec-carried-key-shift (state)
    "the lowest bit of a block's key that holds what the instruction before it left (DEFPREDICATE :carried), nil where no
     instruction of the model leaves any"
    (let ((sets (core::control-sets state)) (c (find-control state)))
      (when (some (lambda (s) (and (getf (rest s) :carried t)
                                   (some (lambda (i) (isel::guest-predicate-carried-written (first s) i)) (isa-insn-list (first s)))))
                  sets)
        (+ (getf c :addr-width) (isel::field-position (first (first sets)) (cons :flag (first (getf c :sets))))))))
  (defun rec-most-insn-bytes (state)
    "the most bytes of an instruction of STATE"
    (let ((sets (core::control-sets state)))
      (if sets (loop for s in sets maximize (getf (rest s) :bytes)) (getf (find-control state) :insn-bytes)))))

(defmacro define-rec-code-check (machine state &key (prefix 'rec) at (key 0) keys unfindable dropped resets keep-marks after)
  "P-CODE-CHECK from MACHINE's code memory (above)"
  (let* ((pkg (or (find-package machine) (error "define-rec-code-check: no package ~S" machine)))
         (w (or (cdr (assoc (package-name pkg) *code-watches* :test #'string=))
                (error "define-rec-code-check: ~S declares no code memory (DEFINE-CODE-WATCH)" machine)))
         (c (find-control state))
         (keys (or keys (rec-set-kinds state)))
         ;; of a variable length: the unit a block goes on by (its native instructions are one unit each, and the one
         ;; that ends it is the interpreter's: DEFINE-REC-BLOCK-GUEST)
         (ib (if (eq (getf c :insn-bytes) :variable) (getf c :insn-align) (getf c :insn-bytes)))
         (shift (getf w :line-shift))
         (base (or at (getf w :base)))
         (lines (getf w :lines))
         (by-line (getf w :by-line))
         (own (null dropped))
         (dropped (or dropped (intern (format nil "*~A-DROPPED*" (symbol-name prefix)) :rec)))
         (resets (or resets '*rec-resets*))
         (sym (lambda (n) (or (find-symbol n pkg) (error "define-rec-code-check: ~S has no ~A" machine n))))
         (lines* (funcall sym "*CODE-LINES*")) (dirty (funcall sym "*CODE-DIRTY*"))
         (ndirty (funcall sym "*CODE-NDIRTY*")) (over (funcall sym "*CODE-OVERFLOW*")))
    (unless (or keys (integerp ib))
      (error "define-rec-code-check: ~S's instructions have no size or unit (DEFCONTROL :insn-bytes ~S, :insn-align ~S)"
             state (getf c :insn-bytes) (getf c :insn-align)))
    (let* ((kinds (or keys (list (list key ib))))
           (span (* (reduce #'max (mapcar #'second kinds)) +rec-max-insns+)))
      `(progn
         ,@(when own
             `((declaim (type u64 ,dropped))
               (defparameter ,dropped 0 "code lines whose blocks were dropped (P-CODE-CHECK)")))
         (defun ,(intern (format nil "~A-CODE-CHECK" (symbol-name prefix)) :rec) ()
           "drop the blocks whose code may have changed (the machine's written code lines, above)"
           ,@(when (getf w :stored) `((setq ,(funcall sym "*CODE-STORED*") 0)))
           (when ,(if unfindable
                      `(or (/= ,over 0) (and (/= ,ndirty 0) (or (/= ,unfindable 0) (/= *rec-dep-overflow* 0))))
                      `(or (/= ,over 0) (and (/= ,ndirty 0) (/= *rec-dep-overflow* 0))))
             (rec-stop-world)
             (rec-lock)
             (rec-reset)
             (host-rec-unlock)
             (rec-resume-world)
             ,@(unless keep-marks `((dotimes (i ,lines) (setf (aref ,lines* i) 0))))
             ,@(when unfindable `((setq ,unfindable 0)))
             (setq ,over 0 ,ndirty 0 ,resets (+ ,resets 1)))
           (when (> ,ndirty 0)
             (rec-lock)
             (dotimes (k ,ndirty)
               (let* ((p ,(if by-line
                              `(,(funcall sym "CODE-LINE-ADDRESS") (aref ,dirty k))
                              `(+ ,base (ash (aref ,dirty k) ,shift))))
                      (from (if (> p ,span) (- p ,span) 0)))
                 (declare (type u32 p from))
                 ,@(loop for v in (getf w :views)
                         collect `(let ((pg0 (ash (the u64 ,(if (= v 0) 'p `(logior ,v p))) -12))
                                        (pg1 (ash (the u64 ,(if (= v 0) `(+ p ,(1- (ash 1 shift))) `(logior ,v (+ p ,(1- (ash 1 shift)))))) -12)))
                                    (declare (type u64 pg0 pg1))
                                    (rec-cfg-inval-range pg0 pg1)
                                    (rec-dep-drop-range pg0 pg1 ,(reduce #'min (mapcar #'second kinds)))))
                 ,@(loop for (kind-bits step) in kinds
                         collect `(loop for a of-type u32 from from below (+ p ,(ash 1 shift)) by ,step
                                        do ,@(loop for v in (getf w :views)
                                                   for bits = (logior v kind-bits)
                                                   collect (if (= bits 0) '(rec-drop a) `(rec-drop (logior ,bits a))))))
                 (setq ,dropped (+ ,dropped 1))))
             (host-rec-unlock)
             (setq ,ndirty 0)
             (rec-unlink-dropped))
           ,@(when after (list after))
           nil)))))

;;; ---- the run loop of a slice of instructions -------------------------------------------------------------------
;;; (define-rec-slice-steps NAME STATE :run RUN :step STEP [:retired PLACE]): NAME, (NAME cpu max), the machine's
;;; run of MAX instructions at most, to the first exception -> the instructions run: blocks one after another,
;;; and those they link to, while one may run at the pc (the glue's REC-MAY-RUN-P) and fits in what is left,
;;; else one step of the interpreter (STEP); with *REC-ENABLED* 0 the interpreter's run (RUN cpu stop max). Its pc
;;; and pending exception are STATE's declared places (DEFCONTROL :pc, DEFEXCEPTIONS :place). RETIRED, when the
;;; interpreter's step counts the instructions it retired in a place of the state (a machine whose clock reads it
;;; in the middle of a slice), is that place: a run of blocks adds the instructions it ran there, from
;;; *REC-BLK-RETIRED* (the glue's: its step entry reads it too). Also
;;; *REC-ENABLED* and *REC-FIT-STEPS* (the steps run because a block did not fit).

(defmacro define-rec-slice-steps (name state &key run step retired)
  "NAME, a machine's run of a slice through blocks (above)"
  (let ((pc (rec-guest-place (getf (find-control state) :pc) "pc (DEFCONTROL :pc)" state))
        (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state)))
    `(progn
       (define-rec-switch)
       (declaim (type u64 *rec-fit-steps*))
       (defparameter *rec-fit-steps* 0 "steps run because a block did not fit in what was left of the slice")
       (defun ,name (cpu max)
         (declare (type ,state cpu) (type u32 max))
         (if (= *rec-enabled* 0)
             (,run cpu #xFFFFFFFF max)
             (let ((total 0))
               (declare (type u32 total))
               (loop
                 (when (or (>= total max) (/= ,exc 0)) (return total))
                 (rec-code-check)
                 (let ((ran 0))
                   (declare (type u32 ran))
                   (if (rec-may-run-p cpu)
                       (let* ((pc ,pc) (slot (rec-lookup pc)) (len (aref *rec-len* slot)))
                         (declare (type u32 slot len))
                         (rec-link-after pc slot len)
                         (cond ((= len 0))
                               ((> len (- max total)) (setq *rec-fit-steps* (+ *rec-fit-steps* 1)))
                               (t (setq *rec-entered* (+ *rec-entered* 1))
                                  ,@(when retired `((setq *rec-blk-retired* ,(rec-guest-place retired "retired" state))))
                                  (let ((n (with-rec-entries (,state cpu)
                                             (host-code-run-chain (aref *rec-entry* slot) cpu (- max total)))))
                                    (declare (type u32 n))
                                    (setq ran (rec-count-chain len n ,pc)))
                                  ,@(when retired
                                      `((setf ,(rec-guest-place retired "retired" state)
                                              (wrap 64 (+ *rec-blk-retired* ran))))))))
                       (rec-link-forget))
                   (when (= ran 0)
                     (,step cpu)
                     (setq ran 1))
                   (setq total (+ total ran))))))))))

;;; ---- a clean boundary ---------------------------------------------------------------------------------------
;;; (rec-boundary-clear-p STATE CPU): true when nothing a step left for the next instruction is pending in CPU, a
;;; STATE: every place of its DEFCONTROL :carried is 0 (a delay slot, a load in flight, a hazard). A block starts
;;; only there: its code computes none of them. The machine's own conditions (an interrupt to take, a DMA burst,
;;; a program of a coprocessor waiting) stay its glue's REC-MAY-RUN-P.

(defmacro rec-boundary-clear-p (state cpu)
  `(and ,@(loop for p in (getf (find-control state) :carried)
                collect `(= ,(list (car (rec-guest-place p "a carried place (DEFCONTROL :carried)" state)) cpu) 0))))

;;; ---- the summary's shared parts -----------------------------------------------------------------------------
;;; A machine's REC-SUMMARY says the counts this file keeps through these, and adds its own.

(defun rec-say-blocks ()
  "rec: blocks B (N native, F interpreter calls), resets R; where there are any, the instructions gen.lisp's
   WITH-REC-UNDO took back"
  (host-write-string "rec: blocks ") (host-write-udec *rec-blocks*)
  (host-write-string " (") (host-write-udec *rec-native*) (host-write-string " native, ")
  (host-write-udec *rec-fallback*) (host-write-string " interpreter calls), resets ") (host-write-udec *rec-resets*)
  (unless (= *rec-overruns* 0)
    (host-write-string ", ") (host-write-udec *rec-overruns*)
    (host-write-string " instructions interpreted for want of scratch registers"))
  nil)

(defun rec-say-chains ()
  "entered blocks E times (L went on through links; cells emptied for a dropped block U), ran I instructions (N
   native"
  (host-write-string "entered blocks ") (host-write-udec (rec-entered)) (host-write-string " times (")
  (host-write-udec (rec-linked)) (host-write-string " went on through links; cells emptied for a dropped block ")
  (host-write-udec *rec-unlinked*) (host-write-string "), ran ")
  (host-write-udec (rec-ran)) (host-write-string " instructions (") (host-write-udec (rec-ran-native))
  (host-write-string " native")
  nil)

;;; ---- dead fields: the backward pass over a block -------------------------------------------------------------
;;; Fields of a state slot that emit.lisp follows (*REC-TRACK-OFF*, *REC-TRACK-MASK*: a guest's flags) are dead
;;; after an instruction when every instruction after it in the block writes them before anything reads them; the
;;; block's end reads them all. (rec-fields-backward N), after the first pass noted the block's N instructions,
;;; goes from the last to the first and leaves in *REC-DEAD-FIELDS-AT* the fields dead after each -> the block's
;;; instructions: one that the first pass took as native but that is interpreted under its own dead fields and
;;; would end its block when interpreted ends it there (the fields after it are then all live). What it asks of
;;; the guest's glue, by these hooks:
;;;   (rec-field-mask)          the followed fields (from the description's flag fields: isel)
;;;   (rec-field-probe i dead)  instruction I as the first pass read it, with the fields DEAD after it, its writes
;;;                             and read of the slot noted (*REC-NOTED-WRITES*, *REC-NOTED-READ*) -> true when native
;;;   (rec-writes-sure-p)       are the writes the probe noted made whatever the state (an instruction under a
;;;                             condition that may fail writes nothing)?
;;;   (rec-predicate-reads)     fields read by the condition when the writes are not certain
;;;   (rec-ends-interpreted-p i) would instruction I end its block, interpreted?
;;; (define-rec-fields-backward) in that glue makes both.

(defmacro define-rec-fields-backward ()
  "*REC-DEAD-FIELDS-AT* and REC-FIELDS-BACKWARD (above), in the glue of a guest that gives the hooks; its blocks
   leave fields out between their instructions, so they have no prefix exit (DEFINE-REC-PREFIX-EXIT)"
  (when *rec-prefix-declared*
    (error "define-rec-fields-backward: ~S has prefix exits (define-rec-prefix-exit), which need every field"
           *rec-prefix-declared*))
  (setq *rec-fields-elided* t)
  `(progn
     (declaim (type (simple-array u32 (,+rec-max-insns+)) *rec-dead-fields-at*)
              (type (simple-array u32 (,(* 4 +rec-max-insns+))) *rec-dead-fields-at-v*)
              (type (simple-array u32 (4)) *rec-fields-exit-live* *rec-fields-live-in-v* *rec-fields-killed-v*)
              (type u32 *rec-fields-live-in*))
     (define-tls *rec-dead-fields-at* *rec-dead-fields-at-v*
                 *rec-fields-exit-live* *rec-fields-live-in-v* *rec-fields-killed-v* *rec-fields-live-in*)
     (defparameter *rec-dead-fields-at* (make-array ,+rec-max-insns+ :element-type 'u32 :initial-element 0)
       "the followed fields of slot 0 dead after each instruction of the block (REC-FIELDS-BACKWARD)")
     (defparameter *rec-dead-fields-at-v* (make-array ,(* 4 +rec-max-insns+) :element-type 'u32 :initial-element 0)
       "the followed fields of each tracked slot dead after each instruction of the block (s * +REC-MAX-INSNS+ + i)")
     (defparameter *rec-fields-exit-live* (make-array 4 :element-type 'u32 :initial-element 0)
       "per-tracked-slot bits live on exit from the block")
     (defparameter *rec-fields-live-in-v* (make-array 4 :element-type 'u32 :initial-element 0)
       "per-tracked-slot bits live on entry to instruction 0 after REC-FIELDS-BACKWARD")
     (defparameter *rec-fields-killed-v* (make-array 4 :element-type 'u32 :initial-element 0)
       "per-tracked-slot bits killed during forward direct-exit successor lookahead")
     (defparameter *rec-fields-live-in* 0
       "the followed fields of slot 0 live on entry to instruction 0 after REC-FIELDS-BACKWARD")
     (defun rec-fields-backward (n &optional (exit-live (rec-field-mask)) (fm-active (rec-fm-active-p)))
       "the fields dead after each of the block's N instructions, from the last to the first (above) -> its end"
       (declare (type u32 n exit-live) (type u8 fm-active))
       (let ((end n) (i n))
         (declare (type u32 end i))
         (setq *rec-counting* 0)
         (if (= *rec-track-n* 0)
             (let ((live (logand exit-live (rec-field-mask))))
               (declare (type u32 live))
               (loop
                 (when (= i 0) (return))
                 (setq i (1- i))
                 (let* ((dead (logand (rec-field-mask) (lognot live)))
                        (native (progn
                                  (setq *rec-noted-mem* 0)
                                  (rec-field-probe i dead)))
                        (mem-op (= *rec-noted-mem* 1)))
                   (declare (type u32 dead))
                   (setf (aref *rec-dead-fields-at* i) dead)
                   (cond ((and (not native) (< (1+ i) end) (rec-ends-interpreted-p i))
                          ;; the block ends after it: the fields after it are live, and interpreted it reads them all
                          (setq end (1+ i) live (rec-field-mask))
                          (setf (aref *rec-dead-fields-at* i) 0))
                         ((and (= fm-active 1) mem-op)
                          ;; Mid-block fault recovery requires exact architectural flags at any faulting memory op.
                          (setq live (rec-field-mask)))
                         (native
                          ;; A failed predicate preserves every live output; an unconditional write kills its bits,
                          ;; then any bits read by this instruction become live.
                          (let ((after (if (rec-writes-sure-p)
                                           (logand live (lognot *rec-noted-writes*))
                                           (logior live (rec-predicate-reads)))))
                            (declare (type u32 after))
                            (setq live (logior after (logand *rec-noted-read* (rec-field-mask))))))
                         (t (setq live (rec-field-mask))))))
               (setq *rec-fields-live-in* live))
             (progn
               (dotimes (s *rec-track-n*)
                 (let ((ex (if (= s 0) exit-live (aref *rec-fields-exit-live* s))))
                   (declare (type u32 ex))
                   (setf (aref *rec-fields-live-in-v* s) (logand ex (aref *rec-track-masks* s)))))
               (loop
                 (when (= i 0) (return))
                 (setq i (1- i))
                 (rec-noted-clear)
                 (dotimes (s *rec-track-n*)
                   (let* ((ms (aref *rec-track-masks* s))
                          (ds (logand ms (lognot (aref *rec-fields-live-in-v* s)))))
                     (declare (type u32 ms ds))
                     (setf (aref *rec-dead-fields-v* s) ds
                           (aref *rec-dead-fields-at-v* (+ (* s ,+rec-max-insns+) i)) ds)
                     (when (= s 0) (setf (aref *rec-dead-fields-at* i) ds))))
                 (let* ((dead0 (aref *rec-dead-fields-v* 0))
                        (native (rec-field-probe i dead0))
                        (mem-op (= *rec-noted-mem* 1))
                        (fm-on (and (= fm-active 1) mem-op)))
                   (declare (type u32 dead0))
                   ;; When fm-on narrows dead bits on any tracked slot (including st=0 slots whose dropped
                   ;; dead-field contract's full variant may read another slot's :stale-at-fault bits),
                   ;; re-probe under the narrowed dead mask so full-variant reads are captured.
                   (when (and native fm-on)
                     (let ((need-reprobe 0))
                       (declare (type u8 need-reprobe))
                       (dotimes (s *rec-track-n*)
                         (let* ((ds (aref *rec-dead-fields-v* s))
                                (st (aref *rec-track-stales* s))
                                (keep (logand ds st)))
                           (declare (type u32 ds st keep))
                           (when (/= keep ds)
                             (setq need-reprobe 1))))
                       (when (= need-reprobe 1)
                         (dotimes (s *rec-track-n*)
                           (let ((keep (logand (aref *rec-dead-fields-v* s) (aref *rec-track-stales* s))))
                             (declare (type u32 keep))
                             (setf (aref *rec-dead-fields-v* s) keep)))
                         (rec-noted-clear)
                         (setq native (rec-field-probe i (aref *rec-dead-fields-v* 0))))))
                   (let ((ends-interp (and (not native) (< (1+ i) end) (rec-ends-interpreted-p i))))
                     (when ends-interp (setq end (1+ i)))
                     (dotimes (s *rec-track-n*)
                       (let* ((ms (aref *rec-track-masks* s))
                              (st (aref *rec-track-stales* s))
                              (live (aref *rec-fields-live-in-v* s))
                              (ds (aref *rec-dead-fields-v* s))
                              (at (+ (* s ,+rec-max-insns+) i)))
                         (declare (type u32 ms st live ds at))
                         (cond ((not native)
                                (when ends-interp
                                  (setf (aref *rec-dead-fields-at-v* at) 0)
                                  (when (= s 0) (setf (aref *rec-dead-fields-at* i) 0)))
                                (setq live ms))
                             (fm-on
                              ;; Fault recovery requires exact architectural bits except those declared :stale-at-fault.
                              (let* ((after (if (rec-writes-sure-p)
                                                (logand live (lognot (aref *rec-noted-writes-v* s)))
                                                (logior live (if (= s 0) (rec-predicate-reads) 0))))
                                     (keep (logand ds st)))
                                (declare (type u32 after keep))
                                (setf (aref *rec-dead-fields-at-v* at) keep)
                                (when (= s 0) (setf (aref *rec-dead-fields-at* i) keep))
                                (setq live (logior after
                                                   (logand (aref *rec-noted-read-v* s) ms)
                                                   (logand ms (lognot st))))))
                             (t
                              (let ((after (if (rec-writes-sure-p)
                                               (logand live (lognot (aref *rec-noted-writes-v* s)))
                                               (logior live (if (= s 0) (rec-predicate-reads) 0)))))
                                (declare (type u32 after))
                                (setq live (logior after (logand (aref *rec-noted-read-v* s) ms))))))
                       (setf (aref *rec-fields-live-in-v* s) live))))))
               (setq *rec-fields-live-in* (aref *rec-fields-live-in-v* 0))))
         (setq *rec-counting* 1)
         end))))
