;;;; fifo.lisp - the command processor: GET chases PUT through the command buffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PPU writes commands into the command buffer (IO memory) and moves
;;;; PUT; the RSX reads from GET up to PUT and moves GET. Both are IO offsets
;;;; in the control registers (state.lisp). A command is a header word, one of
;;;; RSX-FIFO's below, and its arguments.
;;;;
;;;; The method field is the byte address in the 64 KiB method space; its
;;;; top three bits are the subchannel, and the RSX's classes sit one per
;;;; subchannel (NV4097 at 0, NV0039 at #x2000, ...), so the address alone
;;;; names the method. One level of call is supported, as on the RSX.
;;;;
;;;; RSX-RUN processes whole commands. A command whose arguments are not
;;;; all before PUT yet waits. A semaphore acquire that does not hold stops
;;;; the run (+RSX-BLOCKED+) with GET at its command, which runs again next
;;;; time. A jump to itself (the idle loop libgcm leaves at the end of the
;;;; buffer) stops the run (+RSX-SPIN+). A command that cannot run, and a
;;;; GET where no memory is mapped, stop it for good (+RSX-ERROR+), GET at
;;;; the command.
;;;;
;;;; The PPU may write commands while they are run (core's order.lisp). It has
;;;; its barrier between the commands and PUT, so a PUT not seen before is
;;;; read before any command it lets through. GET says that the commands
;;;; before it may be written over, so it goes to memory after they were read;
;;;; not after each, as a barrier for each would cost more than the command:
;;;; every +RSX-GET-EVERY+ commands, and where the run stops, so who waits for
;;;; GET to reach PUT sees it. What says "done" to the PPU (REF, a semaphore)
;;;; is RSX-TELL's (state.lisp).

(in-package :isa.rsx)

(defun rsx-fail (rsx)
  (declare (type rsx rsx))
  (setf (rsx-status rsx) +rsx-error+)
  nil)

;;; the headers, each at GET with the commands' end at PUT -> the next GET, GET itself where the run stops at the command
(defcommands rsx-fifo :width 32 :state (rsx rsx) :with ((get u32) (put u32)) :answers u32
  :unknown ((rsx-fail rsx) get))
(defun rsx-jump (rsx get target)
  "-> TARGET; a jump to itself stops the run"
  (declare (type rsx rsx) (type u32 get target))
  (when (= target get)
    (setf (rsx-status rsx) +rsx-spin+))
  target)
(definsn rsx-fifo old-jump "001 target:27 00" (rsx-jump rsx get (ash target 2)))
(definsn rsx-fifo jump "000 target:27 01" (rsx-jump rsx get (ash target 2)))
(definsn rsx-fifo call "--- target:27 10" (:doc "one level: 3, no address, says that no call is open")
  (cond ((= (rsx-call-return rsx) 3) (setf (rsx-call-return rsx) (wrap 32 (+ get 4))) (ash target 2))
        (t (rsx-fail rsx) get)))
(definsn rsx-fifo return "0000000000000010 -------------- 00"
  (cond ((= (rsx-call-return rsx) 3) (rsx-fail rsx) get)
        (t (let ((target (rsx-call-return rsx)))
             (setf (rsx-call-return rsx) 3)
             target))))
(definsn rsx-fifo methods "0 ni:1 0 count:11 00 method:14 00"
  (:doc "COUNT arguments to METHOD, the next 4 up unless NI; none is a no-op")
  (cond ((and (>= put get) (> (+ get 4 (* 4 count)) put))
         (setf (rsx-status rsx) +rsx-idle+)       ; the arguments are not all there yet
         get)
        (t (dotimes (i count (wrap 32 (+ get 4 (* 4 count))))
             (rsx-method rsx (ldb (byte 16 0) (* 4 (+ method (if (= ni 1) 0 i))))
                         (mem-read 32 (rsx-fifo-address rsx (+ get 4 (* 4 i)))))
             (unless (= (rsx-status rsx) +rsx-running+)
               (return get))))))
(define-commands rsx-fifo :run rsx-run-header)

(defun rsx-command (rsx get put)
  "run the command at GET (a FIFO offset, PUT the end of the commands) -> the next GET"
  (declare (type rsx rsx) (type u32 get put))
  (let ((at (rsx-fifo-address rsx get)))
    (declare (type u32 at))
    (cond ((= at 0) (rsx-fail rsx) get)
          (t (rsx-run-header rsx get put (mem-read 32 at))))))

(defconstant +rsx-get-every+ 16 "commands between two times that GET goes to memory within a run")

(defun rsx-run (rsx limit)
  "process commands until GET reaches PUT, the FIFO stalls, or LIMIT commands ran -> the count;
   RSX-STATUS tells why it stopped"
  (declare (type rsx rsx) (type u32 limit))
  (let* ((n 0) (control (rsx-control rsx)) (get (mem-read 32 (+ control 4))) (shown get)
         (seen 1))                            ; the PUT whose commands are there to see: none yet (PUT is a multiple of 4)
    (declare (type u32 n control get shown seen))
    (setf (rsx-status rsx) +rsx-running+
          (rsx-runs rsx) (wrap 32 (+ (rsx-runs rsx) 1)))
    (loop
      (let ((put (logand (mem-read 32 control) #xFFFFFFFC)))
        (unless (= put seen)
          (order-accesses :ll :ls)
          (setq seen put))
        (when (= get put)
          (setf (rsx-status rsx) +rsx-idle+)
          (return))
        (when (>= n limit)
          (setf (rsx-status rsx) +rsx-limit+)
          (return))
        (let ((next (rsx-command rsx get put)))
          (unless (= (rsx-status rsx) +rsx-running+)
            (return))
          (setq get next n (+ n 1))
          (when (= (mod n +rsx-get-every+) 0)
            (rsx-tell (+ control 4) get)
            (setq shown get))
          (setf (rsx-commands rsx) (wrap 32 (+ (rsx-commands rsx) 1))))))
    (unless (= get shown) (rsx-tell (+ control 4) get))
    (when (or (= (rsx-status rsx) +rsx-idle+) (= (rsx-status rsx) +rsx-spin+))
      (rsx-stream-flush rsx))
    n))

;;; ---- static-subset run-time pushbuffer emitter (host role) -----------------------------------------
;;;
;;; Writes RSX FIFO command words into IO-mapped memory (through RSX-IO) and returns the next IO offset.
;;; These mirror the guest decoder in RSX-COMMAND so one command stream works in both directions.

(defun rsx-emit-word (rsx io word)
  "write one 32-bit FIFO WORD at FIFO offset IO -> next offset (IO + 4)"
  (declare (type rsx rsx) (type u32 io word))
  (mem-write 32 (rsx-fifo-address rsx io) word)
  (wrap 32 (+ io 4)))

(defun rsx-emit-header (rsx io address count)
  "emit an incrementing method header (COUNT words starting at byte ADDRESS) -> next IO offset"
  (declare (type rsx rsx) (type u32 io) (type u16 address count))
  (rsx-emit-word rsx io (command-word rsx-fifo methods (count count) (method (ash address -2)))))

(defun rsx-emit-ni-header (rsx io address count)
  "emit a non-incrementing method header (COUNT words all written to ADDRESS) -> next IO offset"
  (declare (type rsx rsx) (type u32 io) (type u16 address count))
  (rsx-emit-word rsx io (command-word rsx-fifo methods (ni 1) (count count) (method (ash address -2)))))

(defun rsx-emit-method1 (rsx io address value)
  "emit a single-argument method write (header + VALUE) -> next IO offset (IO + 8)"
  (declare (type rsx rsx) (type u32 io value) (type u16 address))
  (let ((next (rsx-emit-header rsx io address 1)))
    (rsx-emit-word rsx next value)))

(defun rsx-emit-jump (rsx io target)
  "emit a new-form FIFO jump to IO offset TARGET -> next IO offset"
  (declare (type rsx rsx) (type u32 io target))
  (rsx-emit-word rsx io (command-word rsx-fifo jump (target (ash target -2)))))

(defun rsx-emit-call (rsx io target)
  "emit a FIFO call to IO offset TARGET -> next IO offset"
  (declare (type rsx rsx) (type u32 io target))
  (rsx-emit-word rsx io (command-word rsx-fifo call (target (ash target -2)))))

(defun rsx-emit-return (rsx io)
  "emit a FIFO subroutine return -> next IO offset"
  (declare (type rsx rsx) (type u32 io))
  (rsx-emit-word rsx io (command-word rsx-fifo return)))

(defun rsx-emit-nop (rsx io)
  "emit a FIFO NOP (method count 0) -> next IO offset"
  (declare (type rsx rsx) (type u32 io))
  (rsx-emit-word rsx io (command-word rsx-fifo methods)))

;;; ---- an assembler and disassembler for command buffers (compile time) ------------------------------

;; (rsx-assemble origin items) -> a list of words. ORIGIN is the IO offset
;; of the first word. Items:
;;   (NAME arg...)          an incrementing method write, from element 0 of NAME
;;   ((NAME i) arg...)      the same from element I
;;   (:ni NAME-or-(NAME i) arg...)  non-incrementing: every arg to the same method
;;   (:jump target) (:call target) (:return) (:nop)
;;   label                  a symbol: the offset of the next word; targets may name labels
;; Arguments are integers or single-floats (their bits).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rsx-item-address (spec)
    (cond ((integerp spec) spec)
          ((consp spec)
           (let ((m (rsx-find-method (first spec)))) (+ (rmi-base m) (* (second spec) (rmi-stride m)))))
          (t (rmi-base (rsx-find-method spec)))))

  (defun rsx-item-arg (a)
    (if (floatp a) (f32-bits a) (ldb (byte 32 0) a)))

  (defun rsx-item-size (item)
    (cond ((symbolp item) 0)
          ((keywordp (car item)) (if (eq (car item) :ni) (+ 1 (length (cddr item))) 1))
          (t (length item))))

  (defun rsx-header (address count non-increment)
    "the header of COUNT arguments to ADDRESS, at build time and in a program that draws"
    (command-word rsx-fifo methods (ni (if non-increment 1 0)) (count count) (method (ash address -2))))

  (defun rsx-assemble-labels (origin items)
    "the labels of ITEMS assembled at ORIGIN: ((label . offset) ...)"
    (let ((labels nil) (pc origin))
      (dolist (item items (nreverse labels))
        (if (symbolp item)
            (push (cons item pc) labels)
            (incf pc (* 4 (rsx-item-size item)))))))

  (defun rsx-assemble (origin items)
    (let ((labels (rsx-assemble-labels origin items)) (out nil))
      (flet ((target (x) (if (symbolp x)
                             (or (cdr (assoc x labels)) (error "no label ~A" x))
                             x)))
        (dolist (item items (nreverse out))
          (unless (symbolp item)
            (case (car item)
              (:jump (push (isa-encode 'rsx-fifo 'jump :target (ash (target (second item)) -2)) out))
              (:call (push (isa-encode 'rsx-fifo 'call :target (ash (target (second item)) -2)) out))
              (:return (push (isa-encode 'rsx-fifo 'return) out))
              (:nop (push 0 out))
              (:ni (push (rsx-header (rsx-item-address (second item)) (length (cddr item)) t) out)
               (dolist (a (cddr item)) (push (rsx-item-arg a) out)))
              (t (push (rsx-header (rsx-item-address (first item)) (length (cdr item)) nil) out)
               (dolist (a (cdr item)) (push (rsx-item-arg a) out)))))))))

  (defun rsx-decode-command (words pos &optional (origin 0))
    "decode one FIFO command starting at word index POS in vector/list WORDS (at IO offset ORIGIN).
     -> (values plist next-pos), where plist carries :kind (:method :ni :jump :call :return :nop
     :truncated :invalid), :offset, :words, plus :address/:method/:args or :target."
    (let* ((vec (if (vectorp words) words (coerce words 'vector)))
           (len (length vec))
           (off (+ origin (* 4 pos)))
           (cmd (aref vec pos)))
      (multiple-value-bind (command fields) (command-of 'rsx-fifo cmd)
        (flet ((one (kind &rest more) (values (list* :kind kind :offset off :words 1 more) (+ pos 1)))
               (target () (ash (getf fields :target) 2)))
          (case command
            ((jump old-jump) (one :jump :target (target) :old-form (eq command 'old-jump)))
            (call (one :call :target (target)))
            (return (one :return))
            (methods
             (let* ((count (getf fields :count)) (addr (ash (getf fields :method) 2)) (ni (= (getf fields :ni) 1)))
               (cond
                 ((and (= count 0) (= addr 0) (not ni)) (one :nop))
                 ((> (+ pos 1 count) len)
                  (values (list :kind :truncated :offset off :words (- len pos) :address addr
                                :method (rsx-method-name-at addr) :expected count)
                          len))
                 (t
                  (let ((args (loop for i below count collect (aref vec (+ pos 1 i)))))
                    (values (list :kind (if ni :ni :method) :offset off :words (+ 1 count)
                                  :address addr :method (rsx-method-name-at addr) :args args)
                            (+ pos 1 count)))))))
            (t (one :invalid :raw cmd)))))))

  (defun rsx-disassemble-fifo (origin words)
    "decode pushbuffer WORDS (list or vector of u32 at IO offset ORIGIN) into RSX-ASSEMBLE items.
     Valid pushbuffers round-trip identically through (rsx-assemble origin (rsx-disassemble-fifo origin words))."
    (let* ((vec (if (vectorp words) words (coerce words 'vector)))
           (len (length vec))
           (pos 0)
           (items nil))
      (loop while (< pos len) do
        (multiple-value-bind (info next) (rsx-decode-command vec pos origin)
          (ecase (getf info :kind)
            (:jump (push (list :jump (getf info :target)) items))
            (:call (push (list :call (getf info :target)) items))
            (:return (push '(:return) items))
            (:nop (push '(:nop) items))
            (:ni (push (list* :ni (getf info :method) (getf info :args)) items))
            (:method (push (cons (getf info :method) (getf info :args)) items))
            ((:invalid :truncated)
             (error "rsx-disassemble-fifo at #x~X: ~S" (getf info :offset) info)))
          (setq pos next)))
      (nreverse items))))
