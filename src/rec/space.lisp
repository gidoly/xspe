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
;;;; On IA-32 only the loads are native: a store into the space runs in the
;;;; interpreter (src/isel/spui386.lisp), so there is no IA-32 call
;;;; sequence yet.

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
         (wanted (and filter
                      (let ((f (find (getf filter :wanted) (gethash state core::*regs*)
                                     :key #'core::rf-name :test #'core::same-name-p)))
                        (unless f
                          (error "define-rec-space: ~S's :write-filter names ~S, no register file of it (DEFREGS)"
                                 state (getf filter :wanted)))
                        (intern (subseq (symbol-name (core::rf-slot f)) (length prefix)) (symbol-package state)))))
         (pc-bits (or (getf c :storage) (getf c :addr-width)))
         (next `(wrap ,(getf c :addr-width) (+ *rec-insn-pc* ,(getf c :insn-bytes)))))
    (unless (and (getf m :space) acc hook)
      (error "define-rec-space: ~S declares no space held in its state (DEFMEM :space :slot)" state))
    (flet ((store-pc (off)
             (if (<= pc-bits 32)
                 `(setq *rec-pos* (x86-emit-mem *rec-code* *rec-pos* (x86-form-index 'mov.r/m32.imm32) 0
                                                (rec-reg :context) 16 1 ,off 0 ,next))
                 `(rec-store-u64 ,off ,next))))
      `(progn
         (defun rec-x86-space (form reg addr vvvv imm)
           "form FORM with the memory operand [context + the space + ADDR]"
           (declare (type u32 form) (type u8 reg addr vvvv) (type u64 imm))
           (rec-emit-m form reg (rec-reg :context) addr 1 (slot-offset ,state ,slot) vvvv imm)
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
             (rec-host-case
              ;; IA-32: no plan stores into a space yet (src/isel/spui386.lisp: a store runs in
              ;; the interpreter), so no call sequence for the hook
              :i386 ((error "rec-space-store-check: no native store into a declared space on IA-32 yet"))
              :x86-64
              ((let ((skip 0) (saved-dirty *rec-dirty*) (saved-vdirty *rec-vdirty*))
               ,@(when wanted
                   ;; the filter's register 0: no page the hook hears of was written
                   `((rec-x86-ctx-imm (x86-form-index 'cmp.r/m64.imm8) (slot-offset ,state ,wanted) 0)
                     (rec-x86 (x86-form-index 'je.rel32) 0 0 0 0)
                     (setq skip *rec-pos*)))
               (rec-flush-dirty)
             ;; SysV: membase and context are caller-saved; two pushes keep rsp aligned
             (rec-x86 (x86-form-index 'push.r64) 0 (rec-reg :membase) 0 0)
             (rec-x86 (x86-form-index 'push.r64) 0 (rec-reg :context) 0 0)
             (rec-mov 6 *rec-store-reg*)                              ; esi: the address
             (rec-mov 7 (rec-reg :context))                           ; rdi: the state
             (rec-x86 (x86-form-index 'mov.r32.imm32) 0 2 0 *rec-store-bytes*) ; edx: the bytes
             (rec-x86 (x86-form-index 'mov.r64.imm64) 0 0 0 (entry-address rec-space-wrote))
             (rec-x86 (x86-form-index 'call.r/m64) 0 0 0 0)
             (rec-x86 (x86-form-index 'pop.r64) 0 (rec-reg :context) 0 0)
             (rec-x86 (x86-form-index 'pop.r64) 0 (rec-reg :membase) 0 0)
             (rec-x86 (x86-form-index 'test.r/m8.r8) 0 0 0 0)         ; the result is a C bool in al
             (rec-x86 (x86-form-index 'je.rel8) 0 0 0 0)
             (let ((patch (- *rec-pos* 1)))
               ,(store-pc '(rec-pc-off))
               ,(store-pc '(rec-npc-off))
               (rec-x86 (x86-form-index 'mov.r32.imm32) 0 0 0 (+ *rec-insn-index* 1))
               (rec-emit-jmp *rec-exit*)
               (setf (aref *rec-code* patch) (- *rec-pos* (+ patch 1))))
             ;; the hook may have written any guest register
             (rec-load-hot)
             (unless (= skip 0)
               (setq *rec-dirty* saved-dirty *rec-vdirty* saved-vdirty)
               (let ((d (- *rec-pos* skip)))
                 (dotimes (k 4) (setf (aref *rec-code* (+ (- skip 4) k)) (ldb (byte 8 (* 8 k)) d)))))))))
           nil)))))
