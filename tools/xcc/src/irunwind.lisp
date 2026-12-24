;;;; irunwind.lisp - the shared IR: unwinding (cleanups, handlers, unwind edges, raise, resume)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A front end says what must happen (ir.md, "Unwinding"). How a stack unwinds is a fact of the target's ABI
;;;; (src/core/abi.lisp, :unwind), read as TG-UNWIND:
;;;;
;;;;   tables  A call that returns runs no word for unwinding. The image holds a table with, for each call, its
;;;;           return address, where the caller takes an unwind over (its landing, 0 for none) and the caller's
;;;;           exit. A function that an unwind only passes through leaves by its own epilogue, which gives its
;;;;           caller's registers back: its return address is first set to the trampoline at the image's end,
;;;;           which looks the old one up.
;;;;   flag    A word of the thread block says that an unwind runs. Each call that can unwind tests it.
;;;;
;;;; The unwind slot, at the thread pointer: the flag, the raised identity, the raised value, and the return
;;;; address that the trampoline looks up.
;;;;
;;;; NATIVE (EH-NATIVE) is a third way, for an image that the host enters and that an ahead-of-time translator
;;; makes (tools/cbcaot): the frames get the host ABI's own unwind tables, so that the host's unwinder, its
;;; exceptions and its forced unwinds go through them. The image holds, for each call inside a region, its return
;;; address and the landing pad, which the translator enters with the host's exception object in R(0); it gives
;;; the frame its registers back itself. A function with a pad saves every callee-saved register, as the frames an
;;; unwind skipped did not give theirs back. There is no raise and no handler here: a front end of such an image
;;; has cleanups only.
;;;
;;; An image in which no front end raises or catches has none of this: every operation here then writes no word.
;;;; The first raise or region found starts the first pass again, so that the calls before it have their edges.
;;;; The optimizers do not see a table's unwind edge yet, so with tables a function with a landing pad is not
;;;; optimised, and a pinned exit keeps the passes that leave a function with a pinned label alone out of every
;;;; function of such an image.

(in-package :xcc)

(defconstant +eh-flag+ 0)
(defconstant +eh-identity+ 8)
(defconstant +eh-value+ 16)
(defconstant +eh-return+ 24)
(defconstant +eh-bytes+ 32)
(defconstant +eh-status+ 134 "the status of a program that ends by an unwind that nothing takes")

(defun ir-unwind-reset ()
  "a new image: nothing unwinds, but with native unwinding every frame may be unwound"
  (setf (lw unwinds) (if (= (lw eh-native) 1) 2 0) (lw site-off) +nooff+ (lw eh-off) 0 (lw tramp-lab) 0))

(defun ir-uses-unwind ()
  "a front end raises or catches: the target's ABI must say how"
  (when (= (lw unwinds) 0)
    (if (= (tg-unwind (lw tg)) 0)
        (lrefuse "unwinding for a target whose ABI declares no way to unwind (src/core/abi.lisp, :unwind)")
        (let ((at (ir-tls-place +eh-bytes+ 8)))
          (declare (type (unsigned-byte 32) at))
          (setf (lw unwinds) 1 (lw eh-off) at (lw big-new) 1)))))

(defun ir-tables-p () (= (tg-unwind (lw tg)) 1))

;;; a front end that lowers a region's cleanup on another path says how many of the regions it is in enclose it
(defun ir-region-keep (n)
  "with native unwinding, only the outermost N regions enclose what follows -> what IR-REGION-BACK takes"
  (declare (type (unsigned-byte 32) n))
  (let ((was (lw nregion)))
    (declare (type (unsigned-byte 32) was))
    (when (ir-native-p) (setf (lw nregion) n))
    was))

(defun ir-region-back (was)
  "the regions that IR-REGION-KEEP left out enclose what follows again"
  (declare (type (unsigned-byte 32) was))
  (setf (lw nregion) was)
  0)

(defun ir-native-p () (= (lw unwinds) 2))

(defun ir-eh-slot (way r field)
  "R to the unwind slot's FIELD (+ir-save+) or from it (+ir-restore+)"
  (declare (type (unsigned-byte 32) way r field))
  (let ((off (+ (lw eh-off) field)))
    (declare (type (unsigned-byte 32) off))
    (if (<= off 32767)
        (ir-transfer way 3 r +r-tp+ off)
        (progn (ir-const +r-scr+ off)
               (ir-add 3 +r-scr+ +r-tp+ +r-scr+)
               (ir-transfer way 3 r +r-scr+ 0)))))

;;; ---- a function -----------------------------------------------------------------------------------------

(defun ir-unwind-function ()
  "a function's words start: no region, no landing"
  (setf (lw nregion) 0 (lw outermost) 0 (lw nstub) 0 (lw nstubw) 0 (lw term-lab) 0))

(defun ir-exit-new ()
  "a label for the function's exit: what gives the callee-saved registers back, then IR-EPILOGUE"
  (let ((l (ir-new-label)))
    (declare (type (unsigned-byte 32) l))
    (setf (lw exit-lab) l)
    l))

(defun ir-exit-here ()
  "the exit is here. With tables the unwinder enters it too, where no branch may reach it"
  (ir-label (lw exit-lab))
  (when (and (= (lw unwinds) 1) (ir-tables-p)) (ir-pin-label (lw exit-lab))))

(defun ir-outermost ()
  "no function that called this one takes an unwind over: the program's entry, a thread's"
  (setf (lw outermost) 1))

(defun ir-term-label ()
  "where a flag's unwind ends the program: in this function, as the optimizers take each branch to stay in its
   function (IR-STUBS writes it)"
  (when (= (lw term-lab) 0) (setf (lw term-lab) (ir-new-label)))
  (lw term-lab))

(defun ir-region-begin (pad)
  "from here to IR-REGION-END, an unwind goes to the landing pad at the label PAD (IR-PAD)"
  (declare (type (unsigned-byte 32) pad))
  (ir-uses-unwind)
  (if (>= (lw nregion) +regions-cap+)
      (lrefuse "unwind regions " (:udec +regions-cap+) " deep")
      (setf (lw region (lw nregion)) pad (lw nregion) (+ (lw nregion) 1)))
  ;; a flag's edges are branches, which the optimizers follow; a table's are not
  (when (and (lw-ok) (or (ir-native-p) (ir-tables-p))) (setf (opt active) 0)))

(defun ir-region-end ()
  (when (> (lw nregion) 0) (setf (lw nregion) (- (lw nregion) 1))))

(defun ir-pad-here ()
  "the innermost region's landing pad, 0 outside every region"
  (if (> (lw nregion) 0) (lw region (- (lw nregion) 1)) 0))

;;; ---- unwind edges ---------------------------------------------------------------------------------------

(defun ir-site-here ()
  "just after a call's word: its return address, where the table needs it"
  (if (or (and (= (lw unwinds) 1) (ir-tables-p)) (and (ir-native-p) (/= (ir-pad-here) 0)))
      (let ((l (ir-new-label)))
        (declare (type (unsigned-byte 32) l))
        (ir-label l)
        (ir-pin-label l)
        l)
      0))

(defun ir-site-add (ra land exit)
  (declare (type (unsigned-byte 32) ra land exit))
  (if (>= (lw nsite) +sites-cap+)
      (lw-full)
      (let ((i (lw nsite)))
        (declare (type (unsigned-byte 32) i))
        (setf (lw site-ra i) ra (lw site-land i) land (lw site-exit i) exit (lw nsite) (+ i 1)))))

(defun ir-stub (from pad)
  "a landing that does what the words from FROM to here did after the call, then goes to PAD -> its label. The
   words are written after the function's end (IR-STUBS)"
  (declare (type (unsigned-byte 32) from pad))
  (let ((n (- (lw nw) from)) (l (ir-new-label)))
    (declare (type (unsigned-byte 32) n l))
    (if (or (>= (lw nstub) +stubs-cap+) (> (+ (lw nstubw) n) +stubw-cap+))
        (lw-full)
        (let ((i (lw nstub)))
          (declare (type (unsigned-byte 32) i))
          (setf (lw stub-lab i) l (lw stub-pad i) pad (lw stub-at i) (lw nstubw) (lw stub-len i) n)
          (dotimes (k n) (setf (lw stubw (+ (lw nstubw) k)) (lw w (+ from k))))
          (setf (lw nstubw) (+ (lw nstubw) n) (lw nstub) (+ i 1))))
    l))

(defun ir-terminate ()
  "the program ends: an unwind that nothing takes"
  (ir-const32 0 +eh-status+)
  (ir-sys 0)
  (ir-halt))

(defun ir-stubs ()
  "the landings of the function's calls, after its end"
  (dotimes (i (lw nstub))
    (ir-label (lw stub-lab i))
    (dotimes (k (lw stub-len i))
      (let ((v (lw stubw (+ (lw stub-at i) k))))
        (declare (type (unsigned-byte 64) v))
        (word (ldb (byte 8 56) v) (ldb (byte 4 52) v) (ldb (byte 16 32) v) (ldb (byte 16 16) v)
              (ldb (byte 16 0) v))))
    (ir-br (lw stub-pad i)))
  (when (/= (lw term-lab) 0)
    (ir-label (lw term-lab))
    (ir-terminate))
  0)

(defun ir-unwind-edge (site from d)
  "the call whose return address is SITE (IR-SITE-HERE) can leave by unwinding. The words from FROM to here
   brought its values back; R(d + 1) is free"
  (declare (type (unsigned-byte 32) site from d))
  ;; native: the pad itself is the landing, as no value of the call is brought back there
  (when (and (ir-native-p) (/= (ir-pad-here) 0))
    (ir-site-add site (ir-pad-here) 0))
  (when (= (lw unwinds) 1)
    (let ((pad (ir-pad-here)))
      (declare (type (unsigned-byte 32) pad))
      (if (ir-tables-p)
          (ir-site-add site (if (and (/= pad 0) (/= from (lw nw))) (ir-stub from pad) pad) (lw exit-lab))
          (progn (deep (+ d 2))
                 (ir-eh-slot +ir-restore+ (rr (+ d 1)) +eh-flag+)
                 (ir-br-nz (rr (+ d 1)) (cond ((/= pad 0) pad)
                                              ((= (lw outermost) 1) (ir-term-label))
                                              (t (lw exit-lab)))))))))

(defmacro ir-call-back (d restore)
  "just after a call that returns: what IR-BRING-BACK does, and the call's unwind edge"
  `(let ((site (ir-site-here)) (from (lw nw)))
     (declare (type (unsigned-byte 32) site from))
     (ir-bring-back ,d ,restore)
     (ir-unwind-edge site from ,d)))

(defun ir-call-away (d)
  "just after a call that never returns: its unwind edge"
  (declare (type (unsigned-byte 32) d))
  (ir-unwind-edge (ir-site-here) (lw nw) d))

;;; ---- raise, resume and the landing pad ------------------------------------------------------------------

(defun ir-unwind-go (d)
  "unwind from here; R(d) is free"
  (declare (type (unsigned-byte 32) d))
  (let ((pad (ir-pad-here)) (tables (ir-tables-p)))
    (declare (type (unsigned-byte 32) pad))
    (unless tables
      (ir-const32 (rr d) 1)
      (ir-eh-slot +ir-save+ (rr d) +eh-flag+))
    (cond ((/= pad 0) (ir-br pad))
          ((not tables) (ir-br (if (= (lw outermost) 1) (ir-term-label) (lw exit-lab))))
          (t
           ;; leave by the exit, to the trampoline, which looks the return address up
           (ir-load 3 (rr d) +r-sp+ 0)
           (ir-eh-slot +ir-save+ (rr d) +eh-return+)
           (ir-addr (rr d) (ir-code-address (lw tramp-lab)))
           (ir-store 3 (rr d) +r-sp+ 0)
           (ir-br (lw exit-lab))))))

(defun ir-raise (identity value d)
  "start an unwind: IDENTITY and VALUE are registers, the front end's identity of what is raised and one word of
   it. R(d) is free"
  (declare (type (unsigned-byte 32) identity value d))
  (ir-uses-unwind)
  (when (ir-native-p)
    (lrefuse "a raise in an image with native unwinding, whose front end has cleanups only"))
  (when (lw-ok)
    (ir-eh-slot +ir-save+ identity +eh-identity+)
    (ir-eh-slot +ir-save+ value +eh-value+)
    (ir-unwind-go d)))

(defun ir-pad (pad at d)
  "the landing pad at the label PAD starts, a cleanup or a handler: what was raised goes to the 16 bytes of the
   frame's place AT, and no unwind runs until IR-RESUME. R(d) is free"
  (declare (type (unsigned-byte 32) pad at d))
  (ir-label pad)
  (when (ir-native-p)
    ;; the host's exception object, which IR-RESUME gives back to the host's unwinder
    (ir-store 3 0 +r-sp+ (ir-frame-off at))
    (return-from ir-pad 0))
  (ir-eh-slot +ir-restore+ (rr d) +eh-identity+)
  (ir-store 3 (rr d) +r-sp+ (ir-frame-off at))
  (ir-eh-slot +ir-restore+ (rr d) +eh-value+)
  (ir-store 3 (rr d) +r-sp+ (ir-frame-off (+ at 8)))
  (unless (ir-tables-p)
    (ir-const32 (rr d) 0)
    (ir-eh-slot +ir-save+ (rr d) +eh-flag+)))

(defun ir-pad-match (at filter other d)
  "a handler's filter: to the label OTHER unless what was raised at AT has the identity in the register FILTER,
   which is not R(d). A handler of everything says nothing here"
  (declare (type (unsigned-byte 32) at filter other d))
  (when (ir-native-p)
    (lrefuse "a handler in an image with native unwinding, whose front end has cleanups only"))
  (ir-load 3 (rr d) +r-sp+ (ir-frame-off at))
  (ir-eq 3 (rr d) (rr d) filter)
  (ir-br-z (rr d) other))

(defun ir-pad-value (r at)
  "R = the value raised, of the pad at AT"
  (declare (type (unsigned-byte 32) r at))
  (ir-load 3 r +r-sp+ (ir-frame-off (+ at 8))))

(defun ir-resume (at d)
  "after a cleanup, or a handler that does not take it: the unwind of the pad at AT goes on. R(d) is free"
  (declare (type (unsigned-byte 32) at d))
  (when (ir-native-p)
    (ir-native-resume at)
    (return-from ir-resume 0))
  (ir-load 3 (rr d) +r-sp+ (ir-frame-off at))
  (ir-eh-slot +ir-save+ (rr d) +eh-identity+)
  (ir-load 3 (rr d) +r-sp+ (ir-frame-off (+ at 8)))
  (ir-eh-slot +ir-save+ (rr d) +eh-value+)
  (ir-unwind-go d))

(defun ir-native-resume (at)
  "the host's unwind goes on: to the enclosing region's pad, or out of the function by the host's _Unwind_Resume,
   which comes back to no one"
  (declare (type (unsigned-byte 32) at))
  (let ((pad (ir-pad-here)))
    (declare (type (unsigned-byte 32) pad))
    (ir-load 3 0 +r-sp+ (ir-frame-off at))
    (if (/= pad 0)
        (ir-br pad)
        (let ((sig (lw nsigs)) (name (lit-sym "_Unwind_Resume")))
          (declare (type (unsigned-byte 32) sig name))
          (if (> (+ sig 4) +sigs-cap+)
              (lw-full)
              (progn
                (setf (lw sigs sig) 118 (lw sigs (+ sig 1)) 58 (lw sigs (+ sig 2)) 105 (lw sigs (+ sig 3)) 0)
                (ir-call-host (ir-host-function name sig 0))
                (ir-halt))))))
  0)

;;; ---- the image ------------------------------------------------------------------------------------------

(defun ir-trampoline ()
  "an unwind has left a function by its exit, which gave the caller's registers and frame back: the caller's
   landing for the return address in the slot, or its own exit and the same again. Registers r16 to r19 are free:
   nothing of the expression that the unwind cut is read"
  (let ((top (ir-new-label)) (found (ir-new-label)) (pass (ir-new-label)) (none (ir-new-label)))
    (declare (type (unsigned-byte 32) top found pass none))
    (ir-label (lw tramp-lab))
    (ir-eh-slot +ir-restore+ (rr 0) +eh-return+)
    (ir-addr (rr 1) (if (= (lw site-off) +nooff+) 0 (ir-data-address (lw site-off))))
    (ir-load 3 (rr 2) (rr 1) 0)
    (ir-lea (rr 1) (rr 1) 8)
    (ir-label top)
    (ir-br-z (rr 2) none)
    (ir-load 3 (rr 3) (rr 1) 0)
    (ir-eq 3 (rr 3) (rr 3) (rr 0))
    (ir-br-nz (rr 3) found)
    (ir-lea (rr 1) (rr 1) 24)
    (ir-lea (rr 2) (rr 2) -1)
    (ir-br top)
    (ir-label found)
    (ir-load 3 (rr 3) (rr 1) 8)
    (ir-br-z (rr 3) pass)
    (ir-jump (rr 3))
    (ir-label pass)
    (ir-load 3 (rr 2) (rr 1) 16)
    (ir-load 3 (rr 3) +r-sp+ 0)
    (ir-eh-slot +ir-save+ (rr 3) +eh-return+)
    (ir-addr (rr 3) (ir-code-address (lw tramp-lab)))
    (ir-store 3 (rr 3) +r-sp+ 0)
    (ir-jump (rr 2))
    (ir-label none)
    (ir-terminate)))

(defun ir-unwind-pass-begin ()
  "a pass over the program starts"
  (setf (lw nsite) 0)
  (when (= (lw unwinds) 1)
    (setf (lw tramp-lab) (ir-new-label))))

(defun ir-unwind-end-pass ()
  "after the functions: the unwinder's words, and the table's place in the data (the first pass) and its
   entries (the second)"
  (when (and (= (lw unwinds) 1) (ir-tables-p))
    (ir-trampoline)
    (when (and (= (lw site-off) +nooff+) (= (lw big-new) 0))
      (let ((at (ir-data-room (+ 8 (* 24 (lw nsite))) 8)))
        (declare (type (unsigned-byte 32) at))
        (when (lw-ok) (setf (lw site-off) at))))
    (when (and (= (lw pass) 2) (/= (lw site-off) +nooff+))
      (let ((at (lw site-off)))
        (declare (type (unsigned-byte 32) at))
        (ir-data-put (lw nsite) 8 at 0)
        (dotimes (i (lw nsite))
          (let ((e (+ at 8 (* 24 i))))
            (declare (type (unsigned-byte 32) e))
            (ir-data-put (ir-code-address (lw site-ra i)) 8 e 0)
            (ir-data-put (if (= (lw site-land i) 0) 0 (ir-code-address (lw site-land i))) 8 (+ e 8) 0)
            (ir-data-put (ir-code-address (lw site-exit i)) 8 (+ e 16) 0)))))))
