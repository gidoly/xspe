;;;; aoteh.lisp - the ahead-of-time object's unwind tables: .eh_frame, .gcc_except_table and the landing stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An image xcc made with --native -fexceptions (flag bit 3) is one the host's unwinder goes through: a C++
;;;; exception of a function the image calls, or a forced unwind (pthread_exit, cancellation), runs the image's
;;;; cleanups and goes on. On x86-64 ELF the bitcode's calls are the host's (aot.lisp, "the calls' native
;;;; frames"), so the tables are the psABI's [X86PSABI], in the form of [LSB-EH], read by the Itanium ABI's
;;;; unwinder [ITANIUMEH] with GCC's C personality:
;;;;
;;;;   .eh_frame          a CIE's frame everywhere says that the return address is not to be had, so that an
;;;;                      unwind that meets a place with no table ends there, and never reads a frame wrongly. A
;;;;                      function's FDE gives the frame at each of its calls; the enter and frame stubs' and
;;;;                      the thunks' give theirs, the enter stub's the host's callee-saved registers too.
;;;;   .gcc_except_table  a function with calls inside cleanup regions: each call's range and its landing stub.
;;;;                      The personality is __gcc_personality_v0, which runs cleanups and catches nothing.
;;;;   landing stubs      after the function's blocks: what the unwinder leaves (rsp as at the call, the
;;;;                      exception object in rax) made into what the landing pad's block takes: the pushes
;;;;                      made before the call popped (:context, :membase, r255's register), r0 the object.
;;;;
;;;; What an unwinding image may not do is refused: a frame dropped under a running function (the native stack's
;;;; limit is not tested, and no setjmp), another object format or ABI than x86-64 System V ELF, a call outside a
;;;; function's frame. A call the blocks make into the runtime for one instruction (aot_rec_step, sys) has no
;;;; table: an unwind that starts below one ends there.

(in-package :rec)

(defconstant +aot-eh-max+ 65536 "the most calls of one function with a table's entry")

(declaim (type u64 *aot-eh-sites* *aot-eh-nsites* *aot-eh-lo*)
         (type u32 *aot-eh-n* *aot-eh-text-sym* *aot-eh-lsda-sym* *aot-eh-ref-sym* *aot-eh-cie* *aot-eh-ciep*)
         (type u8 *aot-eh-have-cie* *aot-eh-have-ciep*)
         (type (simple-array u32 (#.+aot-eh-max+)) *aot-eh-start* *aot-eh-end* *aot-eh-a* *aot-eh-b*)
         (type (simple-array u8 (#.+aot-eh-max+)) *aot-eh-kind*)
         (type (simple-array u64 (#.+aot-eh-max+)) *aot-eh-pad*))
(defparameter *aot-eh-sites* 0 "the image's call sites (return address, landing pad as word indices), in memory")
(defparameter *aot-eh-nsites* 0)
(defparameter *aot-eh-lo* 0 "1 + the .text offset of the function's first block, 0 before it")
(defparameter *aot-eh-n* 0 "the function's calls so far")
(defparameter *aot-eh-text-sym* 0)
(defparameter *aot-eh-lsda-sym* 0)
(defparameter *aot-eh-ref-sym* 0)
(defparameter *aot-eh-cie* 0 "where the CIE without a personality is in .eh_frame")
(defparameter *aot-eh-ciep* 0)
(defparameter *aot-eh-have-cie* 0)
(defparameter *aot-eh-have-ciep* 0)
(defparameter *aot-eh-start* (make-array +aot-eh-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *aot-eh-end* (make-array +aot-eh-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *aot-eh-a* (make-array +aot-eh-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *aot-eh-b* (make-array +aot-eh-max+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *aot-eh-kind* (make-array +aot-eh-max+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *aot-eh-pad* (make-array +aot-eh-max+ :element-type '(unsigned-byte 64) :initial-element 0))

;;; ---- the image's call sites -----------------------------------------------------------------------------

(defun aot-eh-refuse-build (exec)
  "1 after refusing an output that has no unwind tables of an image that needs them"
  (declare (type u32 exec))
  (cond ((and (aot-host-is :x86-64) (= *aot-format* 0) (= *aot-abi* 0) (= *aot-standalone* 0) (= exec #xFFFFFFFF))
         0)
        (t (aot-refuse-start)
           (host-write-string "the image unwinds (xcc -fexceptions), which only an ELF object for x86-64 System V says to the host's unwinder: not --exec, another format, ABI or CPU")
           (host-newline)
           1)))

(defun aot-eh-load (at end)
  "the trailer CBCUNWD1 at AT, before END -> where it ends, or 0 after saying why"
  (declare (type u64 at end))
  (unless (and (<= (+ at 16) end) (= (aot-word at) #x3144574E55434243))
    (aot-refuse-start) (host-write-string "the image's flags say it unwinds, and it has no CBCUNWD1 table")
    (host-newline)
    (return-from aot-eh-load 0))
  (let ((n (aot-word (+ at 8))) (last 0))
    (declare (type u64 n last))
    (unless (<= n (floor (- end at 16) 16))
      (aot-refuse-start) (host-write-string "the image's CBCUNWD1 table is cut short") (host-newline)
      (return-from aot-eh-load 0))
    (dotimes (i n)
      (let ((ra (aot-word (+ at 16 (* 16 i)))) (pad (aot-word (+ at 24 (* 16 i)))))
        (declare (type u64 ra pad))
        (unless (and (> ra last) (< ra *aot-ncode*) (< pad *aot-ncode*))
          (aot-refuse-start) (host-write-string "the image's CBCUNWD1 table is not of calls in the code's order")
          (host-newline)
          (return-from aot-eh-load 0))
        (setq last ra)))
    (setq *aot-eh-sites* (+ at 16) *aot-eh-nsites* n)
    (+ at 16 (* 16 n))))

(defun aot-eh-mark ()
  "a landing pad is entered from outside its function's flow: a block with its own way in"
  (dotimes (i *aot-eh-nsites*)
    (aot-mark-ext (+ *aot-base* (* 8 (aot-word (+ *aot-eh-sites* 8 (* 16 i)))))))
  nil)

(defun aot-eh-landing (ret-pc)
  "the landing pad's pc of the call that returns to RET-PC, 0 for none"
  (declare (type u64 ret-pc))
  (let ((ra (floor (- ret-pc *aot-base*) 8)) (lo 0) (hi *aot-eh-nsites*))
    (declare (type u64 ra lo hi))
    (loop while (< lo hi)
          do (let* ((mid (ash (+ lo hi) -1)) (r (aot-word (+ *aot-eh-sites* (* 16 mid)))))
               (declare (type u64 mid r))
               (cond ((< r ra) (setq lo (+ mid 1)))
                     ((> r ra) (setq hi mid))
                     (t (return-from aot-eh-landing
                          (+ *aot-base* (* 8 (aot-word (+ *aot-eh-sites* 8 (* 16 mid))))))))))
    0))

;;; ---- the bytes of the tables ----------------------------------------------------------------------------

(defun eh-byte (b)
  (declare (type u8 b))
  (elfout:elf-eh-byte b))

(defun eh-word (v)
  (declare (type u32 v))
  (dotimes (i 4) (eh-byte (ldb (byte 8 (* 8 i)) v)))
  nil)

(defun eh-uleb (v)
  (declare (type u64 v))
  (loop (let ((b (logand v 127)))
          (setq v (ash v -7))
          (if (= v 0) (progn (eh-byte b) (return)) (eh-byte (logior b 128)))))
  nil)

(defun lsda-uleb (v)
  (declare (type u64 v))
  (loop (let ((b (logand v 127)))
          (setq v (ash v -7))
          (if (= v 0) (progn (elfout:elf-lsda-byte b) (return)) (elfout:elf-lsda-byte (logior b 128)))))
  nil)

(defun aot-uleb-size (v)
  (declare (type u64 v))
  (let ((n 1))
    (declare (type u32 n))
    (loop while (>= v 128) do (setq v (ash v -7) n (+ n 1)))
    n))

(defun eh-pcrel (sym addend)
  "4 bytes of .eh_frame: SYM + ADDEND less their own address"
  (declare (type u32 sym) (type u64 addend))
  (elfout:elf-reloc elfout:+elf-eh+ elfout:*elf-neh* sym elfout:+r-x86-64-pc32+ addend)
  (eh-word 0))

(defun eh-close (at)
  "the CIE or FDE begun with its length's 4 bytes at AT: padded with DW_CFA_nop to 8, its length put"
  (declare (type u64 at))
  (loop while (/= (logand (- elfout:*elf-neh* at) 7) 0) do (eh-byte 0))
  (elfout:elf-eh-put4 at (wrap 32 (- elfout:*elf-neh* at 4)))
  nil)

(defun eh-cie (pers)
  "a CIE, with PERS 1 the one that names the personality and whose FDEs name a table -> its offset. The frame it
   starts from: CFA = rsp + 8, and no return address (DW_CFA_undefined rip)"
  (declare (type u8 pers))
  (let ((at elfout:*elf-neh*))
    (declare (type u64 at))
    (eh-word 0) (eh-word 0) (eh-byte 1)
    (eh-byte (aot-ch #\z))
    (when (= pers 1) (eh-byte (aot-ch #\P)) (eh-byte (aot-ch #\L)))
    (eh-byte (aot-ch #\R)) (eh-byte 0)
    (eh-uleb 1) (eh-byte #x78) (eh-byte 16)
    (if (= pers 1)
        ;; the personality through a pointer in .data (indirect, pcrel, sdata4), the table and code pcrel
        (progn (eh-uleb 7) (eh-byte #x9B) (eh-pcrel *aot-eh-ref-sym* 0) (eh-byte #x1B) (eh-byte #x1B))
        (progn (eh-uleb 1) (eh-byte #x1B)))
    (eh-byte #x0C) (eh-uleb 7) (eh-uleb 8)
    (eh-byte #x07) (eh-uleb 16)
    (eh-close at)
    (wrap 32 at)))

(defun eh-fde-begin (pc len lsda)
  "an FDE of the LEN bytes at .text's PC, with its table at .gcc_except_table's LSDA - 1 (LSDA 0: none) -> its
   offset, for EH-CLOSE"
  (declare (type u32 pc len lsda))
  (let ((pers (if (/= lsda 0) 1 0)))
    (declare (type u8 pers))
    (when (and (= pers 0) (= *aot-eh-have-cie* 0))
      (setq *aot-eh-cie* (eh-cie 0) *aot-eh-have-cie* 1))
    (when (and (= pers 1) (= *aot-eh-have-ciep* 0))
      (setq *aot-eh-ciep* (eh-cie 1) *aot-eh-have-ciep* 1))
    (let ((at elfout:*elf-neh*))
      (declare (type u64 at))
      (eh-word 0)
      (eh-word (wrap 32 (- elfout:*elf-neh* (if (= pers 1) *aot-eh-ciep* *aot-eh-cie*))))
      (eh-pcrel *aot-eh-text-sym* pc)
      (eh-word len)
      (if (= pers 1)
          (progn (eh-uleb 4) (eh-pcrel *aot-eh-lsda-sym* (- lsda 1)))
          (eh-uleb 0))
      (wrap 32 at))))

(defun eh-advance (from to)
  "DW_CFA_advance_loc4"
  (declare (type u32 from to))
  (eh-byte #x04) (eh-word (- to from))
  nil)

(defun eh-ra-saved ()
  "DW_CFA_offset rip: the return address at CFA - 8"
  (eh-byte #x90) (eh-uleb 1)
  nil)

(defun eh-ra-lost ()
  (eh-byte #x07) (eh-uleb 16)
  nil)

(defun eh-cfa-rsp (off)
  (declare (type u32 off))
  (eh-byte #x0C) (eh-uleb 7) (eh-uleb off)
  nil)

(defun eh-cfa-saved-rsp (off more)
  "DW_CFA_def_cfa_expression: *(rsp + OFF) + MORE, the rsp a call into C kept (REC-AOT-HCALL-SAVE)"
  (declare (type u32 off more))
  (eh-byte #x0F)
  ;; OFF and MORE are below 2^13: DW_OP_breg7's operand is signed
  (let ((noff (if (< off 64) 1 (if (< off 8192) 2 3))))
    (declare (type u32 noff))
    (eh-uleb (+ 1 noff 1 1 (aot-uleb-size more)))
    (eh-byte #x77)
    (if (< off 64)
        (eh-byte off)
        (progn (eh-byte (logior (logand off 127) 128))
               (if (< off 8192)
                   (eh-byte (ash off -7))
                   (progn (eh-byte (logior (logand (ash off -7) 127) 128)) (eh-byte (ash off -14))))))
    (eh-byte #x06)
    (eh-byte #x23) (eh-uleb more))
  nil)

;;; ---- the object -----------------------------------------------------------------------------------------

(defun aot-eh-begin ()
  "the symbols the tables name, and .data's pointer to the personality"
  (loop while (/= (logand elfout:*elf-ndata* 7) 0) do (elfout:elf-data-byte 0))
  (let ((at elfout:*elf-ndata*))
    (declare (type u32 at))
    (aot-data-word 0)
    (elfout:elf-reloc elfout:+elf-data+ at (aot-symbol "__gcc_personality_v0" elfout:+elf-undef+ 0 0 elfout:+elf-func+ 1)
                      (aot-abs64) 0)
    (setq *aot-eh-ref-sym* (aot-symbol "DW.ref.__gcc_personality_v0" elfout:+elf-data+ at 8 elfout:+elf-object+ 0)))
  ;; the object says that it unwinds, and needs the runtime that goes with it (runtime.c)
  (aot-symbol "cbc_aot_unwinds" elfout:+elf-data+ elfout:*elf-ndata* 1 elfout:+elf-object+ 1)
  (elfout:elf-data-byte 1)
  (loop while (/= (logand elfout:*elf-ndata* 7) 0) do (elfout:elf-data-byte 0))
  (let ((at elfout:*elf-ndata*))
    (declare (type u32 at))
    (aot-data-word 0)
    (elfout:elf-reloc elfout:+elf-data+ at (aot-symbol "cbc_aot_eh_runtime" elfout:+elf-undef+ 0 0 elfout:+elf-object+ 1)
                      (aot-abs64) 0))
  (setq *aot-eh-text-sym* (aot-symbol "cbc_eh_text" elfout:+elf-text+ 0 0 elfout:+elf-object+ 0)
        *aot-eh-lsda-sym* (aot-symbol "cbc_eh_lsda" elfout:+elf-lsda+ 0 0 elfout:+elf-object+ 0)
        *aot-eh-have-cie* 0 *aot-eh-have-ciep* 0 *aot-eh-lo* 0 *aot-eh-n* 0)
  nil)

(defun aot-eh-block (key at)
  "the block at guest pc KEY, its bytes at .text's AT, has been written: its calls' records onto the function's"
  (declare (type u64 key) (type u32 at))
  (when (> *rec-eh-n* 0)
    (when (= *rec-aot-frame* 0)
      (aot-refuse-start) (host-write-string "the block at ") (host-write-hex key 8)
      (host-write-string " calls outside a function's frame, which no unwind table of this object describes")
      (host-newline)
      (return-from aot-eh-block nil))
    (dotimes (i *rec-eh-n*)
      (let ((k *aot-eh-n*)
            ;; a function that keeps its link in the state has it pushed: 8 bytes more in every frame
            (link (if (= *aot-fn-kept* 0) 8 0)))
        (declare (type u32 k link))
        (when (>= k +aot-eh-max+)
          (aot-refuse-start) (host-write-string "a function has more than ") (host-write-udec +aot-eh-max+)
          (host-write-string " calls for its unwind table") (host-newline)
          (return-from aot-eh-block nil))
        (setf (aref *aot-eh-start* k) (+ at (aref *rec-eh-start* i))
              (aref *aot-eh-end* k) (+ at (aref *rec-eh-end* i))
              (aref *aot-eh-kind* k) (aref *rec-eh-kind* i)
              (aref *aot-eh-a* k) (+ (aref *rec-eh-a* i) (if (= (aref *rec-eh-kind* i) 0) link 0))
              (aref *aot-eh-b* k) (+ (aref *rec-eh-b* i) link)
              (aref *aot-eh-pad* k) (aref *rec-eh-pad* i)
              *aot-eh-n* (+ k 1)))))
  nil)

(defun aot-eh-stub (k)
  "the landing stub of the function's call K -> its offset in .text"
  (declare (type u32 k))
  (setq *rec-pos* 0 *rec-aot-nrel* 0)
  (rec-aot-emit-landing (aref *aot-eh-kind* k) (aref *aot-eh-a* k) (aref *aot-eh-pad* k))
  (let ((at elfout:*elf-ntext*))
    (declare (type u32 at))
    (dotimes (i *rec-pos*) (elfout:elf-text-byte (aref *rec-code* i)))
    (dotimes (j *rec-aot-nrel*)
      (aot-fix (+ at (aref *rec-aot-rel-pos* j)) (aref *rec-aot-rel-addr* j) (aref *rec-aot-rel-kind* j)))
    at))

(defun aot-eh-function-end ()
  "the function's blocks are written, *aot-eh-lo* its first: the landing stubs, its table and its FDE"
  (when (= *aot-eh-lo* 0)
    (return-from aot-eh-function-end nil))
  ;; the last block's jump stays: what follows is no block
  (setq *aot-last-fall-ok* 0 *aot-last-j5-pos* #xFFFFFFFF)
  (let ((lo (- *aot-eh-lo* 1)) (nland 0) (lsda 0) (size 0))
    (declare (type u32 lo nland lsda size))
    (dotimes (k *aot-eh-n*)
      (when (/= (aref *aot-eh-pad* k) 0) (setq nland (+ nland 1))))
    (when (> nland 0)
      ;; each call's stub, its offset from the function's start kept where its pad was
      (dotimes (k *aot-eh-n*)
        (when (/= (aref *aot-eh-pad* k) 0)
          (let ((off (- (aot-eh-stub k) lo)))
            (declare (type u32 off))
            (setf (aref *aot-eh-pad* k) off)
            (setq size (+ size (aot-uleb-size (- (aref *aot-eh-start* k) lo))
                          (aot-uleb-size (- (aref *aot-eh-end* k) (aref *aot-eh-start* k)))
                          (aot-uleb-size off) 1)))))
      ;; LPStart and TType omitted; the call sites' fields uleb128; each with action 0, a cleanup
      (setq lsda (+ elfout:*elf-nlsda* 1))
      (elfout:elf-lsda-byte #xFF) (elfout:elf-lsda-byte #xFF) (elfout:elf-lsda-byte #x01)
      (lsda-uleb size)
      (dotimes (k *aot-eh-n*)
        (when (/= (aref *aot-eh-pad* k) 0)
          (lsda-uleb (- (aref *aot-eh-start* k) lo))
          (lsda-uleb (- (aref *aot-eh-end* k) (aref *aot-eh-start* k)))
          (lsda-uleb (aref *aot-eh-pad* k))
          (lsda-uleb 0))))
    (let ((fde (eh-fde-begin lo (- elfout:*elf-ntext* lo) lsda))
          (loc lo))
      (declare (type u32 fde loc))
      (dotimes (k *aot-eh-n*)
        (eh-advance loc (aref *aot-eh-start* k))
        (if (= (aref *aot-eh-kind* k) 0)
            (eh-cfa-rsp (aref *aot-eh-a* k))
            (eh-cfa-saved-rsp (aref *aot-eh-a* k) (aref *aot-eh-b* k)))
        (eh-ra-saved)
        (eh-advance (aref *aot-eh-start* k) (aref *aot-eh-end* k))
        (eh-ra-lost)
        (setq loc (aref *aot-eh-end* k)))
      (eh-close fde)))
  (setq *aot-eh-lo* 0 *aot-eh-n* 0)
  nil)

(defun aot-eh-stubs (at)
  "the FDE of the frame stub's call (.text's AT the stubs' start): above it the pc pushed, the enter stub's room
   and the host's callee-saved registers"
  (declare (type u32 at))
  (let* ((cfa (+ 8 (rec-stack-pad) 32 (* 8 *rec-npush*) 8))
         (fde (eh-fde-begin (+ at *rec-aot-stub-frame*) (- *rec-aot-stub-frame-end* *rec-aot-stub-frame*) 0)))
    (declare (type u32 cfa fde))
    (eh-cfa-rsp cfa)
    (eh-ra-saved)
    (dotimes (i *rec-npush*)
      (let* ((r (aref *rec-push* i))
             ;; the DWARF number of x86 register R [X86PSABI]
             (d (cond ((= r 1) 2) ((= r 2) 1) ((= r 5) 6) ((= r 6) 4) ((= r 7) 5) (t r))))
        (declare (type u8 r d))
        (eh-byte (logior #x80 d))
        ;; pushed i-th, below the return address: CFA - 16 - 8i
        (eh-uleb (+ 2 i))))
    (eh-close fde))
  nil)

(defun aot-eh-thunk (at len)
  "the FDE of the thunk of LEN bytes at .text's AT"
  (declare (type u32 at len))
  (let ((fde (eh-fde-begin at len 0)))
    (declare (type u32 fde))
    (eh-ra-saved)
    (eh-advance 0 *rec-aot-thunk-sub*)
    (eh-byte #x0E) (eh-uleb 128)                ; DW_CFA_def_cfa_offset
    (eh-advance *rec-aot-thunk-sub* *rec-aot-thunk-add*)
    (eh-byte #x0E) (eh-uleb 8)
    (eh-close fde))
  nil)
