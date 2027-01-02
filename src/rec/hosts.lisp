;;;; hosts.lisp - the code cache, as host interfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Recompiled code lives in an executable region the platform provides
;;;; (unix resolute: one memory mapped twice, read-execute where code runs and
;;;; read-write where it is written, so no page is writable and executable at
;;;; once, and a block being written never stops another thread's code).
;;;;
;;;;   (host-mem-base)              the host address of guest memory's offset
;;;;                                0 (32 bits: an IA-32 host's, which a block
;;;;                                adds to an offset; 0 in a Lisp)
;;;;   (host-code-reset)            forget every block
;;;;   (host-code-used)             the bytes of the region in use
;;;;   (host-code-commit buf len)   copy LEN bytes of BUF into the region ->
;;;;                                their offset (16-byte aligned), or
;;;;                                +code-full+ when the region is full
;;;;
;;;; Running a block, host-code-run, takes the guest's state, so each guest
;;;; declares it (the pair glue, ppcx86.lisp); the C is the same for all (a void *).
;;;; A guest with prefix exits (block.lisp, define-rec-prefix-exit) runs its blocks
;;;; with (host-code-run-upto entry cpu fit): FIT, the most instructions the block
;;;; may run, its third argument -> those it ran.
;;;; A guest whose memory is the wide space (space.lisp, define-rec-wide-space:
;;;; A64) runs its blocks with host-code-run-wide and host-code-run-chain-wide,
;;;; which give them the wide space's base as membase where the others give the
;;;; flat memory's.
;;;;
;;;; Several host threads may run blocks at once (a host mode of the thread
;;;; machinery), so translating is one thread at a time and a block is found
;;;; only once it is whole:
;;;;
;;;;   (host-rec-lock)              take the translation lock -> 1 when it
;;;;                                had to wait for another thread
;;;;   (host-rec-unlock)            let it go
;;;;   (host-rec-tag tags i)        TAGS's element I, read before anything
;;;;                                the store that made it published
;;;;   (host-rec-tag-set tags i v)  TAGS's element I made V after every
;;;;                                write before it (the block's other
;;;;                                fields): a reader that sees V sees them
;;;;   (host-rec-count-add k n)     add N to counter K of this host thread
;;;;   (host-rec-count k)           counter K summed over every host thread
;;;;                                (exact once they stopped)

(in-package :rec)

;; address space: a page costs memory only once code is written to it, and a
;; game's blocks (PPU + SPU jobs) pass 256 MiB. A host that gives its memory
;; whole (REC-SMALL: a PS3's LV2) has tables for 32768 blocks, and what its build says is left (:CODE-SIZE,
;; cmake/lv2mem.cmake): when it is full every block is made again, and each costs that CPU 80 microseconds
(defconstant +code-size+ (or (build-value :code-size) (* 512 1024 1024)))
(defconstant +code-full+ #xFFFFFFFF)
(defconstant +code-block-max+ 131072)

(defvar *ref-code-used* 0 "reference only: bytes of the region in use")
(defvar *ref-code-resets* 0 "reference only: times the region was reset")

(defhost host-code-reset () nil
  (setq *ref-code-used* 0 *ref-code-resets* (wrap 32 (+ *ref-code-resets* 1)))
  nil)

(defhost host-code-resets () u32
  *ref-code-resets*)

(defhost host-code-used () u32
  *ref-code-used*)

(defhost host-code-fault-off () u32
  +code-full+)

(defhost host-code-fault-reg ((r u32)) u64
  (declare (ignore r))
  0)

(defhost host-code-fault-retired () u32
  0)

(defhost host-code-fault-vreg-lo ((r u32)) u64
  (declare (ignore r))
  0)

(defhost host-code-fault-vreg-hi ((r u32)) u64
  (declare (ignore r))
  0)

(defhost host-code-fastmem-set ((on u8)) nil
  (declare (ignore on))
  nil)

(defhost host-code-commit ((buf (simple-array (unsigned-byte 8) (131072))) (len u32)) u32
  (declare (ignore buf))
  (let ((at *ref-code-used*))
    (if (> (+ at len) +code-size+)
        +code-full+
        (progn (setq *ref-code-used* (* 16 (ceiling (+ at len) 16)))
               at))))

(defconstant +rec-aot-cache-cap+ 2097152 "2 MiB static staging buffer for persistent guest AOT code cache")

(defhost host-blobcache-kit-get ((kit u64) (key-lo u64) (key-hi u64)
                                 (dst (simple-array (unsigned-byte 8) (#.+rec-aot-cache-cap+)))
                                 (cap u32)) s32
  (declare (ignore kit key-lo key-hi dst cap))
  0)

(defhost host-blobcache-kit-put ((kit u64) (key-lo u64) (key-hi u64)
                                 (src (simple-array (unsigned-byte 8) (#.+rec-aot-cache-cap+)))
                                 (len u32)) s32
  (declare (ignore kit key-lo key-hi src len))
  0)
(host-does :blobcache host-blobcache-kit-get host-blobcache-kit-put)

(define-host-setting "HEATMAP" "FILE"
  "write which guest instructions and chains of them the recompiled blocks ran, as JSON lines, to FILE (docs/run.md)"
  :when :guest-profile)

;; the console text that follows goes to the file the setting NAME gives (ON 1; made at the first call, then added to)
;; -> 1, or 0 when there is none; or the text is the run's again (ON 0)
(defmacro define-rec-heat-hosts ()
  (when (rec-heat-p)
    '(defhost host-console-file ((name string) (on u8)) u8
       (declare (ignore name on))
       0)))
(define-rec-heat-hosts)

(defhost host-mem-base () u32
  0)

;; the reference has one thread: the lock never waits, a tag is an element
(defhost host-rec-lock () u8
  0)

(defhost host-rec-unlock () nil
  nil)

(defmacro define-rec-tag-hosts ()
  "a tag of block.lisp's table, sized with DRAM channel-decorrelating padding (core:dram-decorrelated-length)"
  (let* ((raw-n (ash 1 (rec-slot-bits)))
         (n (if (fboundp 'dram-decorrelated-length)
                (dram-decorrelated-length raw-n 8)
                raw-n)))
    `(progn
       (defhost host-rec-tag ((tags (simple-array u64 (,n))) (i u32)) u64
         (aref tags i))
       (defhost host-rec-tag-set ((tags (simple-array u64 (,n))) (i u32) (v u64)) nil
         (setf (aref tags i) v)
         nil))))

(define-rec-tag-hosts)

(defhost host-rec-one-thread () u8
  1)

(defhost host-rec-shared-tls () u8
  1)

;;; The table probe (emit.lisp, rec-emit-link): an exit whose next pc a native branch wrote, and whose cells name
;;; other blocks, looks that pc up in block.lisp's table from its own code, as REC-SLOT does, and goes on into the
;;; block it finds. Its code reads the table at these addresses, which stay put for the run:
;;;
;;;   (host-rec-tags-at tags)       the host address of *rec-tag*'s first element
;;;   (host-rec-entries-at e)       of *rec-entry*'s
;;;   (host-rec-bytes-at b)         of *rec-len*'s or *rec-hook*'s
;;;   (host-code-base)              the host address of the code region's offset 0, where an entry is
;;;   (host-code-stub buf len)      a stub's code put where it stays for the run -> its host address
;;;   (host-code-chain-probed)      of the exits the last run went through, those the probe took
;;;   (host-code-link-probe-set cell v)
;;;                                 the reference's: the exit of cell CELL probes (V 1) or not (0)
(defmacro define-rec-probe-hosts ()
  (flet ((pad (n w) (if (fboundp 'dram-decorrelated-length) (dram-decorrelated-length n w) n)))
    (let ((n (ash 1 (rec-slot-bits))))
      `(progn
         (defhost host-rec-tags-at ((tags (simple-array u64 (,(pad n 8))))) u64
           (declare (ignore tags))
           0)
         (defhost host-rec-entries-at ((e (simple-array u32 (,(pad n 4))))) u64
           (declare (ignore e))
           0)
         (defhost host-rec-bytes-at ((b (simple-array u8 (,(pad n 1))))) u64
           (declare (ignore b))
           0)
         (defhost host-rec-ibtc-at ((ibtc (simple-array u64 (,(ash 1 (rec-ibtc-bits)))))) u64
           (declare (ignore ibtc))
           0)))))

(define-rec-probe-hosts)

(defconstant +rec-entry-tab-cap+ 4096
  "slots in *REC-ENTRY-TAB* (4096 * 8 = 32768 B: fits single-instruction scaled LDR on A64 and LD on PPC64)")

(defhost host-rec-entry-tab-at ((tab (simple-array u64 (4096)))) u64
  (declare (ignore tab))
  0)
(defhost host-rec-entry-lock ((mu (simple-array u32 (1)))) nil
  (declare (ignore mu))
  nil)
(defhost host-rec-entry-unlock ((mu (simple-array u32 (1)))) nil
  (declare (ignore mu))
  nil)
(defhost host-rec-entry-flag-load ((f (simple-array u32 (1)))) u32
  (aref f 0))
(defhost host-rec-entry-flag-store ((f (simple-array u32 (1))) (v u32)) nil
  (setf (aref f 0) v)
  nil)
(defhost host-rec-entry-tab-load ((a (simple-array u64 (4096))) (i u32)) u64
  (aref a i))
(defhost host-rec-entry-tab-store ((a (simple-array u64 (4096))) (i u32) (v u64)) nil
  (setf (aref a i) v)
  nil)
(defhost host-rec-entry-hkey-load ((a (simple-array u64 (8192))) (i u32)) u64
  (aref a i))
(defhost host-rec-entry-hkey-store ((a (simple-array u64 (8192))) (i u32) (v u64)) nil
  (setf (aref a i) v)
  nil)

;; the probe's first table as the emitters know it (block.lisp, *REC-IBTC*)
(defconstant +rec-ibtc-bits+ (rec-ibtc-bits))
(defconstant +rec-ibtc-size+ (ash 1 +rec-ibtc-bits+))

(defhost host-code-base () u64
  0)

;; (host-code-stub buf len): the LEN bytes of BUF copied to the stubs' memory, which no drop of blocks resets ->
;; their host address. A Lisp runs no machine code: the reference keeps none, and says 1
(defhost host-code-stub ((buf (simple-array (unsigned-byte 8) (131072))) (len u32)) u64
  (declare (ignore buf len))
  1)

(defconstant +rec-counts+ 16 "counters host-rec-count-add keeps (the unix resolute's REC_COUNTS)")

(defvar *ref-counts* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)
  "reference only: the counters")

(defhost host-rec-count-add ((k u32) (n u64)) nil
  (setf (aref *ref-counts* k) (wrap 64 (+ (aref *ref-counts* k) n)))
  nil)

(defhost host-rec-count ((k u32)) u64
  (aref *ref-counts* k))

;;; ---- links between blocks ----------------------------------------------------------------
;;; A guest whose blocks link (define-rec-guest :chain t) gives each block a cell its normal exit
;;; jumps through: when the cell names a block, the guest's pc is that block's and the budget left
;;; covers it, the exit goes straight to the block's entry instead of returning. The run loop fills
;;; the cell of the exit a run returned from with the block at the pc it left (block.lisp).
;;;
;;;   The chain record is each host thread's own: the instructions run so far
;;;   (u32 at 0), the budget left (u32 at 4), the cell the run returned from (u64
;;;   at 8, 0 for an early exit), of the instructions run those run natively (u32
;;;   at 16). host-code-run-chain passes its address to the block as a third
;;;   argument, which the block keeps in its frame (emit.lisp) and hands on to
;;;   the block it goes on to.
;;;   (host-code-link-at cell)      the address of cell CELL: the entry (u64 at 0, 0 for
;;;                                 none), the guest pc (u64 at 8), the instructions (u32 at 16)
;;;   (host-code-link cell entry pc len)
;;;                                 cell CELL names the block at ENTRY (+code-full+: none)
;;;   (host-code-unlink lo hi n)    of the first N cells, those that name a block at a guest address in [LO, HI)
;;;                                 emptied (no other thread runs blocks meanwhile) -> how many
;;;   (host-code-run-chain entry cpu left)
;;;                                 run the block at ENTRY and those its exits link to, within
;;;                                 LEFT instructions -> those run (the guest's glue declares
;;;                                 it, as host-code-run)
;;;   (host-code-last-cell)         the cell the last run returned from, +code-full+ when it
;;;                                 left early
;;;   (host-code-chain-native)      of the instructions the last run ran, those run natively
;;;   (host-rec-pending-set cell pc gen)
;;;                                 this host thread's exit to fill: the cell the last run returned
;;;                                 from, the pc it left, block.lisp's generation then
;;;   (host-rec-pending-cell) (host-rec-pending-pc) (host-rec-pending-gen)
;;;
;;; A cell is filled with its entry stored last: the exit reads the entry first, and a thread that
;;; reads it reads the guest pc and length stored before it. An exit whose next pc varies (a blr, a
;;; bctr) has its cell filled again for each new pc while one host thread runs blocks; once several
;;; do, a filled cell keeps its block until it is emptied, or one thread could read another's new pc
;;; with the old entry and run the wrong block.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-code-links ()
    "number of link cells in the table: at most 4 per block-table slot (2-way cells and local instances), capped by
     the host's link table (2^16 with REC-SMALL, 2^20 on IA-32, 2^22 on 64-bit hosts)"
    (let ((host (cond ((member :rec-small (getf (find-model 'build nil) :features)) (ash 1 16))
                      ((rec-i386-p) (ash 1 20))
                      (t (ash 1 22))))
          (want (ash 1 (+ (rec-slot-bits-value) 2))))
      (min host want))))

(defconstant +code-links+ (rec-code-links))

(defmacro define-rec-ref-links ()
  (let ((n (rec-code-links)))
    `(progn
       (declaim (type (simple-array u32 (,n)) *ref-link-entry* *ref-link-len* *ref-link-pages*)
                (type (simple-array u64 (,n)) *ref-link-pc* *ref-link-epoch*)
                (type (simple-array u8 (,n)) *ref-link-probe*)
                (type u32 *ref-chain-total* *ref-chain-left* *ref-chain-last* *ref-chain-native* *ref-chain-inst*
                      *ref-chain-probed*))
       (defparameter *ref-link-entry* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
         "reference only: each cell's entry + 1, 0 for none")
       (defparameter *ref-link-pc* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *ref-link-len* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0))
       (defparameter *ref-link-epoch* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
         "reference only: each cell's epoch")
       (defparameter *ref-link-pages* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
         "reference only: the images of each cell's target pages, v0 | (v1 << 8)")
       (defparameter *ref-link-probe* (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)
         "reference only: 1 where the exit of the cell probes the table when its cells name other blocks"))))

(define-rec-ref-links)
(defparameter *ref-chain-total* 0)
(defparameter *ref-chain-left* 0)
(defparameter *ref-chain-last* +code-full+)
(defparameter *ref-chain-native* 0)
(defparameter *ref-chain-probed* 0)
(defparameter *ref-chain-inst* 0)
(declaim (type u32 *ref-pending-cell* *ref-pending-gen*) (type u64 *ref-pending-pc*))
(defparameter *ref-pending-cell* +code-full+)
(defparameter *ref-pending-pc* 0)
(defparameter *ref-pending-gen* 0)

(defhost host-rec-pending-set ((cell u32) (pc u64) (gen u32)) nil
  (setq *ref-pending-cell* cell *ref-pending-pc* pc *ref-pending-gen* gen)
  nil)

(defhost host-rec-pending-cell () u32
  *ref-pending-cell*)

(defhost host-rec-pending-pc () u64
  *ref-pending-pc*)

(defhost host-rec-pending-gen () u32
  *ref-pending-gen*)

(defconstant +rec-ras-size+ 16 "entries in the per-thread inline Return Address Stack ring (power of 2)")
(defconstant +rec-ras-mask+ (- +rec-ras-size+ 1) "index mask for +REC-RAS-SIZE+")
(defconstant +rec-ras-cache-size+ 32 "entries in the per-thread direct-mapped RAS target cache (power of 2)")
(defconstant +rec-ras-cache-mask+ (- +rec-ras-cache-size+ 1) "index mask for +REC-RAS-CACHE-SIZE+")
(defconstant +rec-ras-slot-words+ 4 "u64 words per 32-byte code_link-layout RAS/PIC slot")
(defconstant +rec-ras-hdr-words+ 8 "u64 header words in *REC-RAS-BUF* (64-byte aligned)")
(defconstant +rec-ras-ring-word+ +rec-ras-hdr-words+ "word offset of the RAS return-PC ring in *REC-RAS-BUF*")
(defconstant +rec-ras-cache-word+ (+ +rec-ras-ring-word+ +rec-ras-size+) "word offset of the RAS target cache")
(defconstant +rec-ras-pic-word+ (+ +rec-ras-cache-word+ (* +rec-ras-cache-size+ +rec-ras-slot-words+))
  "word offset of the 1-entry indirect-branch PIC slot in *REC-RAS-BUF*")
(defconstant +rec-ras-buf-words+ (+ +rec-ras-pic-word+ +rec-ras-slot-words+) "total u64 words in *REC-RAS-BUF*")

(defhost host-code-chain-ras-set ((p u64)) nil
  (declare (ignore p))
  nil)
(defhost host-rec-ras-at ((buf (simple-array u64 (#.+rec-ras-buf-words+)))) u64
  (declare (ignore buf))
  0)
(defhost host-rec-ras-slot-set ((buf (simple-array u64 (#.+rec-ras-buf-words+)))
                                (word-off u32) (entry u64) (pc u64) (len u32)) nil
  (setf (aref buf word-off) entry
        (aref buf (+ word-off 1)) pc
        (aref buf (+ word-off 2)) (the u64 len)
        (aref buf (+ word-off 3)) 0)
  nil)
(defhost host-rec-ras-u32-set ((buf (simple-array u64 (#.+rec-ras-buf-words+))) (byte-off u32) (v u32)) nil
  (let* ((w (ash byte-off -3)) (sh (* (logand byte-off 7) 8))
         (cur (aref buf w)))
    (declare (type u32 w sh) (type u64 cur))
    (setf (aref buf w) (logior (logand cur (lognot (ash #xFFFFFFFF sh)))
                               (ash (the u64 v) sh))))
  nil)
(defhost host-rec-ras-u32-get ((buf (simple-array u64 (#.+rec-ras-buf-words+))) (byte-off u32)) u32
  (let ((w (ash byte-off -3)) (sh (* (logand byte-off 7) 8)))
    (declare (type u32 w sh))
    (ldb (byte 32 sh) (aref buf w))))

(defhost host-code-link-at ((cell u32)) u64
  (declare (ignore cell))
  0)

(defhost host-code-link ((cell u32) (entry u32) (pc u64) (len u32)) nil
  (setf (aref *ref-link-entry* cell) (if (= entry +code-full+) 0 (wrap 32 (1+ entry)))
        (aref *ref-link-pc* cell) pc (aref *ref-link-len* cell) len)
  nil)

;; register (or clear, when JMP-OFF is +CODE-FULL+) an x86-64 direct-jmp rel32 patch site for CELL:
;; disp32 at JMP-OFF + 1 must be 4-byte aligned; MISS-OFF is the inline miss handler, CMP-OFF the imm8
;; budget byte (patched only while code_runners <= 1; stays static at MAX-NEED when multithreaded),
;; CHAIN-OFF the target's post-prologue offset, and MAX-NEED the static budget cap (+rec-max-insns+).
;; host-code-reset clears only up to the high-water registered cell index.
(defhost host-code-link-jmp ((cell u32) (jmp-off u32) (miss-off u32) (cmp-off u32) (chain-off u32) (max-need u32)) nil
  (declare (ignore cell jmp-off miss-off cmp-off chain-off max-need))
  nil)

(defhost host-code-unlink ((lo u64) (hi u64) (n u32)) u32
  (let ((k 0))
    (dotimes (c n k)
      (when (and (/= (aref *ref-link-entry* c) 0) (<= lo (aref *ref-link-pc* c)) (< (aref *ref-link-pc* c) hi))
        (setf (aref *ref-link-entry* c) 0)
        (setq k (1+ k))))))

(defhost host-code-last-cell () u32
  *ref-chain-last*)

;; A local table's blocks (lcode.lisp, :chain t) have cells per instance (one or two ways, 32 bytes each),
;; and a cell holds the instance's epoch it was filled in and what the target block's two code pages
;; held then, the names of their images (v0 | (v1 << 8), lcode-names): an exit follows it while neither
;; name is stamped later than that epoch (emit.lisp, rec-emit-link); an image that is away is
;; stamped all ones. The run names its instance and its stamp table (host-code-chain-ctx in
;; lcode.lisp: the chain record's u32 at 40 and u64 pointer at 48), and fills a cell of its own
;; instance, which no other host thread reads, whenever it changes (host-code-link-own).

(defhost host-code-link-own ((cell u32) (entry u32) (pc u64) (len u32) (epoch u64) (pages u32)) nil
  (setf (aref *ref-link-entry* cell) (if (= entry +code-full+) 0 (wrap 32 (1+ entry)))
        (aref *ref-link-pc* cell) pc (aref *ref-link-len* cell) len
        (aref *ref-link-epoch* cell) epoch (aref *ref-link-pages* cell) pages)
  nil)

(defhost host-rec-u32-at ((p (simple-array u32 (2)))) u64
  (declare (ignore p))
  0)

(defhost host-code-chain-native () u32
  *ref-chain-native*)

(defhost host-code-chain-probed () u32
  *ref-chain-probed*)

(defhost host-code-link-probe-set ((cell u32) (v u8)) nil
  (setf (aref *ref-link-probe* cell) v)
  nil)
