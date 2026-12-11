;;;; space.lisp - a guest's declared memory space in recompiled code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest whose DEFMEM declares a space held in its state (:space BITS
;;;; :slot ACCESSOR: the SPU's local store) says so once in its pair glue:
;;;;
;;;;   (define-rec-space spu)
;;;;
;;;; which makes what gen.lisp's emitters call for a plan's (:smem form)
;;;; nodes:
;;;;
;;;;   (rec-x86-space form reg addr vvvv imm)
;;;;                          the form with the r/m [context + slot + addr]:
;;;;                          the space's byte at the address in register
;;;;                          ADDR. isel proved the access stays inside the
;;;;                          space (docs/isel.md, "A declared space")
;;;;   (rec-space-store-check)
;;;;                          after an instruction that stored there
;;;;                          (rec-space-stored kept the address register and
;;;;                          the size): the space's write hook (DEFMEM's
;;;;                          <state>-mem-wrote) called with the state, the
;;;;                          address and the bytes, as the interpreter's
;;;;                          store calls it. A true result (code was written
;;;;                          over: its blocks are dropped) leaves the block,
;;;;                          the instruction counted and pc = npc = the next
;;;;                          one, as a fallback's does
;;;;
;;;; and the entry the call goes to (rec_space_wrote). The call is the
;;;; fallback's sequence: the aliases written are stored first and reloaded
;;;; after, membase and context saved around it. A space whose DEFMEM has a
;;;; :write-filter has the store's own plan mark the pages it wrote and set
;;;; its :wanted register (core/mem.lisp): the call is then made only when
;;;; that register, in the state once the instruction's writes are, is not
;;;; 0; the aliases are stored on both paths, so the block goes on with the
;;;; same registers whichever was taken.
;;;;
;;;; On IA-32 loads are native and rec-space-store-check emits the cdecl call
;;;; sequence to rec_space_wrote (context is callee-saved EBP, 4-byte stack pad
;;;; keeps ESP 16-aligned across the 3 pushed arguments); stores into the SPU's
;;;; local store currently run in the interpreter (src/isel/spui386.lisp).
;;;;
;;;; A guest whose DEFMEM is the wide space (:space BITS with no :slot: A64,
;;;; src/core/mem.lisp) says instead
;;;;
;;;;   (define-rec-wide-space a64)
;;;;
;;;; Its blocks get the wide space's base as membase (the glue runs them with
;;;; host-code-run-wide, hosts.lisp), so a plan's (:smem form) is the form
;;;; with the r/m [membase + addr]: isel masked the address to the space's
;;;; bits, and the host reserves a page past the space's end for an access
;;;; at its top. A 64-bit space (the C bitcode's native memory) masks
;;;; nothing, so a base plus an offset is (:smem form :disp), the r/m
;;;; [membase + addr + disp32]. A store there calls nothing: the wide space's write hook is
;;;; DEFMEM's own, which does nothing, and no table keeps code by content in
;;;; the wide space (its blocks are found by address, as the PPU's are).

(in-package :rec)

(declaim (type u8 *rec-store-reg* *rec-store-bytes* *rec-store-pending*))
(defparameter *rec-store-reg* 0 "the register holding the address of the instruction's store into the space")
(defparameter *rec-store-bytes* 0 "its size")
(defparameter *rec-store-pending* 0 "1: the instruction stored into the space, the hook has not heard yet")

(defun rec-vec-begin ()
  "the start of an instruction that uses XMM registers or the space"
  (setq *rec-vfree* (logand (- (ash 1 +rec-nvscratch+) 1) (lognot *rec-valias-slots*))
        *rec-kfree* #xFE
        *rec-kpinned* 0
        *rec-store-pending* 0)
  nil)

(defun rec-space-stored (addr nbytes)
  "the instruction stored NBYTES at the space address in register ADDR"
  (declare (type u8 addr nbytes))
  (setq *rec-store-reg* addr *rec-store-bytes* nbytes *rec-store-pending* 1)
  nil)

(defmacro define-rec-space (state)
  "STATE's declared space for recompiled code (the file's header)"
  (let* ((m (core::find-mem state))
         (acc (getf m :slot))
         (hook (getf m :write-hook))
         (c (find-control state))
         (prefix (concatenate 'string (symbol-name state) "-"))
         (slot (and acc (intern (subseq (symbol-name acc) (length prefix)) (symbol-package state))))
         (filter (getf m :write-filter))
         (wanted-f (and filter
                        (find (getf filter :wanted) (gethash state core::*regs*)
                              :key #'core::rf-name :test #'core::same-name-p)))
         (wanted (and filter
                      (progn (unless wanted-f
                               (error "define-rec-space: ~S's :write-filter names ~S, no register file of it (DEFREGS)"
                                      state (getf filter :wanted)))
                             (intern (subseq (symbol-name (core::rf-slot wanted-f)) (length prefix))
                                     (symbol-package state)))))
         (wanted-bits (and wanted-f (core::rf-width wanted-f)))
         (pc-bits (or (getf c :storage) (getf c :addr-width)))
         (next `(wrap ,(getf c :addr-width) (+ *rec-insn-pc* ,(getf c :insn-bytes)))))
    (unless (and (getf m :space) acc hook)
      (error "define-rec-space: ~S declares no space held in its state (DEFMEM :space :slot)" state))
    (flet ((store-pc (off)
             (if (<= pc-bits 32)
                 `(rec-x86-ctx-imm (rec-form mov.r/m32.imm32) ,off ,next)
                 `(rec-store-u64 ,off ,next))))
      `(progn
         (defun rec-x86-space (form reg addr vvvv imm disp)
           "form FORM with the memory operand [context + the space + ADDR + DISP] (DISP 0: no tile of a
            space narrower than 64 bits has one)"
           (declare (type u32 form) (type u8 reg addr vvvv) (type u64 imm) (type (signed-byte 64) disp))
           (rec-emit-m form reg (rec-reg :context) addr 1 (+ (slot-offset ,state ,slot) disp) vvvv imm)
           nil)
         ;; the space's write hook, called from recompiled code: true when
         ;; the block must be left
         (define-entry rec-space-wrote "rec_space_wrote" (cpu addr nbytes)
           (declare (type ,state cpu) (type u32 addr nbytes))
           (if (,hook cpu addr nbytes) t nil))
         (defun rec-space-store-check ()
           "the write hook's call for the instruction's store (the file's header)"
           (when (= *rec-store-pending* 1)
             (setq *rec-store-pending* 0)
             (let ((skip 0) (saved-dirty *rec-dirty*) (saved-vdirty *rec-vdirty*))
               (rec-host-case
                 :x86-64
                 (,@(when wanted
                      ;; the filter's register 0: no page the hook hears of was written
                      `((rec-x86-ctx-imm (rec-form cmp.r/m64.imm8) (slot-offset ,state ,wanted) 0)
                        (rec-x86 (rec-form je.rel32) 0 0 0 0)
                        (setq skip *rec-pos*)))
                  (rec-flush-dirty)
                  ;; SysV: membase and context are caller-saved; two pushes keep rsp aligned
                  (rec-x86 (rec-form push.r64) 0 (rec-reg :membase) 0 0)
                  (rec-x86 (rec-form push.r64) 0 (rec-reg :context) 0 0)
                  (rec-mov 6 *rec-store-reg*)                           ; esi: the address
                  (rec-mov 7 (rec-reg :context))                        ; rdi: the state
                  (rec-x86 (rec-form mov.r32.imm32) 0 2 0 *rec-store-bytes*) ; edx: the bytes
                  (rec-x86 (rec-form mov.r64.imm64) 0 0 0 (entry-address rec-space-wrote))
                  (rec-x86 (rec-form call.r/m64) 0 0 0 0)
                  (rec-x86 (rec-form pop.r64) 0 (rec-reg :context) 0 0)
                  (rec-x86 (rec-form pop.r64) 0 (rec-reg :membase) 0 0))
                 ;; cdecl: 4-byte pad keeps esp 16-aligned across 3 pushed args; context (ebp) is callee-saved
                 :i386
                 (,@(when wanted
                      (if (<= wanted-bits 32)
                          `((rec-x86-ctx-imm (rec-form cmp.r/m32.imm8) (slot-offset ,state ,wanted) 0)
                            (rec-x86 (rec-form je.rel32) 0 0 0 0)
                            (setq skip *rec-pos*))
                          `((rec-x86-ctx-imm (rec-form cmp.r/m32.imm8) (slot-offset ,state ,wanted) 0)
                            (rec-x86 (rec-form jne.rel32) 0 0 0 0)
                            (let ((hi-nz *rec-pos*))
                              (rec-x86-ctx-imm (rec-form cmp.r/m32.imm8) (+ (slot-offset ,state ,wanted) 4) 0)
                              (rec-x86 (rec-form je.rel32) 0 0 0 0)
                              (setq skip *rec-pos*)
                              (rec-patch-rel32 hi-nz)))))
                  (rec-flush-dirty)
                  (rec-x86 (rec-form sub.r/m32.imm8) 0 4 0 4)
                  (rec-x86 (rec-form push.imm32) 0 0 0 *rec-store-bytes*)
                  (rec-x86 (rec-form push.r32) 0 *rec-store-reg* 0 0)
                  (rec-x86 (rec-form push.r32) 0 (rec-reg :context) 0 0)
                  (rec-x86 (rec-form mov.r32.imm32) 0 0 0 (wrap 32 (entry-address rec-space-wrote)))
                  (rec-x86 (rec-form call.r/m32) 0 0 0 0)
                  (rec-x86 (rec-form add.r/m32.imm8) 0 4 0 16)))
               (rec-x86 (rec-form test.r/m8.r8) 0 0 0 0)                ; the result is a C bool in al
               (rec-x86 (rec-form je.rel8) 0 0 0 0)
               (let ((patch (- *rec-pos* 1)))
                 ,(store-pc '(rec-pc-off))
                 ,(store-pc '(rec-npc-off))
                 (rec-x86 (rec-form mov.r32.imm32) 0 0 0 (+ *rec-insn-index* 1))
                 (rec-emit-jmp *rec-exit*)
                 (setf (aref *rec-code* patch) (- *rec-pos* (+ patch 1))))
               ;; the hook may have written any guest register
               (rec-load-hot)
               (unless (= skip 0)
                 (setq *rec-dirty* saved-dirty *rec-vdirty* saved-vdirty)
                 (let ((d (- *rec-pos* skip)))
                   (dotimes (k 4) (setf (aref *rec-code* (+ (- skip 4) k)) (ldb (byte 8 (* 8 k)) d)))))))
           nil)))))

(defmacro define-rec-wide-space (state)
  "STATE's memory, the wide space, for recompiled code (the file's header)"
  (let ((m (core::find-mem state)))
    (unless (and (getf m :space) (null (getf m :slot)))
      (error "define-rec-wide-space: ~S's memory is not the wide space (DEFMEM :space with no :slot): ~S"
             state m))
    `(progn
       (defun rec-x86-space (form reg addr vvvv imm disp)
         "form FORM with the memory operand [membase + ADDR + DISP]: the wide space's byte at the address
          in register ADDR, which the plan masked to the space's bits, plus a 32-bit displacement (a
          64-bit space's base and offset, isel's (:smem name :disp))"
         (declare (type u32 form) (type u8 reg addr vvvv) (type u64 imm) (type (signed-byte 64) disp))
         (rec-host-case
           :x86-64 ((rec-emit-m form reg (rec-reg :membase) addr 1 disp vvvv imm))
           :i386 ((error "rec-x86-space: no base of the wide space on IA-32 (host-code-run-wide is x86-64's)")))
         nil)
       (defun rec-space-store-check ()
         "after a native store into the wide space: its write hook, DEFMEM's, does nothing, so no call"
         (setq *rec-store-pending* 0)
         nil))))
