;;;; mfc.lisp - the SPU's Memory Flow Controller: DMA and tag groups.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SPU enqueues a command by writing MFC_LSA, MFC_EAH, MFC_EAL,
;;;; MFC_Size and MFC_TagID, then the opcode to MFC_Cmd (chan.lisp). The
;;;; command enters the 16-entry queue and its tag group (0..31) becomes busy;
;;;; when it completes the group is free again, which MFC_RdTagStat reports.
;;;; For now the queue is drained as soon as a command is enqueued (DMA is
;;;; synchronous, in order, barriers and fences trivially hold). Main memory
;;;; is reached only through mem-read / mem-write (src/core/mem.lisp); the
;;;; effective address is EAL (the PS3's 32-bit space; EAH is kept).
;;;;
;;;; A malformed command (bad size or alignment) records itself in mfc-error,
;;;; with its LSA, EA, size and the rule it breaks for the report
;;;; (MFC-ERROR-SAY), and halts the SPU (the hardware raises a DMA error
;;;; interrupt instead).
;;;; TODO: list stall-and-notify only records the stall; asynchronous
;;;; completion; sndsig to another SPU's signal registers; PPU proxy queue.

;; command opcodes (b = barrier +1, f = fence +2, s = start +8 on the base)

(in-package :isa.spu)

(defconstant +mfc-put+ #x20)
(defconstant +mfc-putl+ #x24)
(defconstant +mfc-putr+ #x30)
(defconstant +mfc-putrl+ #x34)
(defconstant +mfc-get+ #x40)
(defconstant +mfc-getl+ #x44)
(defconstant +mfc-sndsig+ #xA0)
(defconstant +mfc-putlluc+ #xB0)
(defconstant +mfc-putllc+ #xB4)
(defconstant +mfc-putqlluc+ #xB8)
(defconstant +mfc-barrier+ #xC0)
(defconstant +mfc-eieio+ #xC8)
(defconstant +mfc-sync+ #xCC)
(defconstant +mfc-getllar+ #xD0)

;; MFC_RdAtomicStat values
(defconstant +mfc-putllc-success+ 0)
(defconstant +mfc-putllc-failure+ 1)
(defconstant +mfc-putlluc-success+ 2)
(defconstant +mfc-getllar-success+ 4)

;; SPU_RdEventStat bits
(defconstant +spu-event-tg+ #x1)     ; tag group status update
(defconstant +spu-event-sn+ #x2)     ; list stall-and-notify
(defconstant +spu-event-mb+ #x10)    ; inbound mailbox written
(defconstant +spu-event-le+ #x80)    ; outbound mailbox available
(defconstant +spu-event-s2+ #x100)   ; signal notification 2
(defconstant +spu-event-s1+ #x200)   ; signal notification 1
(defconstant +spu-event-lr+ #x400)   ; lock-line reservation lost

(defun mfc-size-why (lsa ea size)
  "why a transfer is refused (MFC-REFUSED's codes 1 to 4), 0 when it is not: valid are 1, 2, 4 or 8
   bytes naturally aligned with the same offset in both quadwords, or a multiple of 16 up to 16 KiB,
   both aligned"
  (declare (type (unsigned-byte 32) lsa ea size))
  (cond ((= size 0) 0)
        ((or (= size 1) (= size 2) (= size 4) (= size 8))
         (cond ((/= (logand lsa (1- size)) 0) 2)
               ((/= (logand lsa 15) (logand ea 15)) 3)
               (t 0)))
        ((or (/= (logand size 15) 0) (> size 16384)) 1)
        ((or (/= (logand lsa 15) 0) (/= (logand ea 15) 0)) 4)
        (t 0)))

(defun mfc-size-ok (lsa ea size)
  (declare (type (unsigned-byte 32) lsa ea size))
  (= (mfc-size-why lsa ea size) 0))

(defun mfc-transfer (cpu get lsa ea size)
  "copy SIZE bytes between LS address LSA and main memory at EA"
  (declare (type spu cpu) (type (unsigned-byte 32) lsa ea size))
  (dotimes (i size)
    (if get
        (setf (ls-byte (+ lsa i)) (mem-read 8 (+ ea i)))
        (mem-write 8 (+ ea i) (ls-byte (+ lsa i)))))
  (when get (spu-mem-wrote cpu lsa size))
  nil)

(defun mfc-fail (cpu cmd lsa ea size why)
  "a refused command: its opcode in mfc-error, its LSA, EA, size and WHY (MFC-REFUSED) for the
   report; the SPU halts"
  (declare (type spu cpu) (type (unsigned-byte 8) cmd why) (type (unsigned-byte 32) lsa ea size))
  (setf (spu-mfc-error cpu) (logior #x100 cmd)  ; nonzero even for opcode 0
        (spu-mfc-fail-lsa cpu) lsa (spu-mfc-fail-ea cpu) ea (spu-mfc-fail-size cpu) size
        (spu-mfc-fail-why cpu) why)
  (spu-halt cpu))

(defun mfc-error-say (cpu)
  "the refused command's LSA, EA and size and the rule they break, as text of the line being written"
  (declare (type spu cpu))
  (host-write-string "command ") (host-write-hex (logand (spu-mfc-error cpu) #xFF) 2)
  (host-write-string " refused, LSA ") (host-write-hex (spu-mfc-fail-lsa cpu) 5)
  (host-write-string " EA ") (host-write-hex (spu-mfc-fail-ea cpu) 8)
  (host-write-string " size ") (host-write-hex (spu-mfc-fail-size cpu) 1)
  (host-write-string ": ")
  (case (spu-mfc-fail-why cpu)
    (1 (host-write-string "a size other than 1, 2, 4, 8 or a multiple of 16 up to 16384"))
    (2 (host-write-string "a transfer of 1 to 8 bytes not aligned to its size"))
    (3 (host-write-string "a transfer of 1 to 8 bytes whose LSA and EA differ in their low 4 bits"))
    (4 (host-write-string "a multiple of 16 bytes whose LSA or EA is not aligned to 16"))
    (5 (host-write-string "a list whose size is not a multiple of 8 up to 16384"))
    (otherwise (host-write-string "an opcode the MFC does not have")))
  nil)

(defun mfc-list (cpu get tag lsa list size)
  "a list command: SIZE/8 elements at LS address LIST, each a word with the
   stall-and-notify flag (bit 31) and the transfer size (bits 0..14) and a
   word with the EA; element n goes to LSA (advanced by each size rounded
   up to 16) with the low four bits of its EA"
  (let ((base (logand lsa +spu-qmask+)))
    (dotimes (n (floor size 8))
      (let* ((at (logand (+ list (* 8 n)) +spu-lslr+))
             (w0 (ls-read 32 at))
             (ea (ls-read 32 (+ at 4)))
             (esize (bit-field w0 0 15))
             (elsa (logior base (logand ea 15))))
        (unless (mfc-size-ok elsa ea esize)
          (mfc-fail cpu (if get +mfc-getl+ +mfc-putl+) elsa ea esize (mfc-size-why elsa ea esize))
          (return-from mfc-list nil))
        (mfc-transfer cpu get elsa ea esize)
        (setq base (logand (+ base (logand (+ esize 15) (lognot 15))) +spu-lslr+))
        (when (logbitp 31 w0)
          ;; TODO: suspend the list until MFC_WrListStallAck
          (setf (spu-mfc-stall-stat cpu) (logior (spu-mfc-stall-stat cpu) (ash 1 tag))
                (spu-event-stat cpu) (logior (spu-event-stat cpu) +spu-event-sn+)))))
    nil))

(defun mfc-line-same (cpu ea)
  "the 128-byte line at EA still holds the reservation snapshot"
  (dotimes (i 128 t)
    (unless (= (aref (spu-llr-data cpu) i) (mem-read 8 (+ ea i)))
      (return nil))))

;; (in-line-lock line body...): BODY, in the build with the spu-cas switch
;; (XSPE_THREADS_HOST: guest threads on host threads, src/sched) with the
;; stripe of the 128-byte LINE taken (core's line-locked). The PPU's and the
;; A64's store-exclusives take the same stripe, so a getllar reads, and a
;; putllc compares and copies, with no other reservation store of the line
;; between. The limit: a plain store of another thread takes no stripe, and
;; can still fall between a putllc's compare and its copy (then it is lost).
(defmacro in-line-lock (line &body body)
  (if (build-has :spu-cas) `(line-locked ,line ,@body) `(progn ,@body)))

;; a putllc that succeeded, or a putlluc, has changed LINE: told to whoever
;; sleeps until the line changes (core's line-stored), the stripe let go
(defmacro line-put (line)
  (if (build-has :spu-cas) `(line-stored ,line) nil))

(defun mfc-execute (cpu cmd tag size lsa ea)
  "perform one MFC command"
  (declare (type spu cpu) (type (unsigned-byte 8) cmd) (type (unsigned-byte 5) tag)
           (type (unsigned-byte 32) size lsa ea))
  (let ((base (logand cmd #xF4)))       ; without the b, f and s bits
    (cond
      ((or (= cmd +mfc-barrier+) (= cmd +mfc-eieio+) (= cmd +mfc-sync+)) nil)
      ((= cmd +mfc-getllar+)
       (let ((line (logand ea (lognot 127))) (to (logand lsa #x3FF80)))
         (in-line-lock line
           (dotimes (i 128)
             (let ((b (mem-read 8 (+ line i))))
               (setf (aref (spu-llr-data cpu) i) b
                     (ls-byte (+ to i)) b))))
         (spu-mem-wrote cpu to 128)
         (setf (spu-llr-ea cpu) line (spu-llr-valid cpu) 1
               (spu-mfc-atomic-stat cpu) +mfc-getllar-success+ (spu-mfc-atomic-count cpu) 1)))
      ((= cmd +mfc-putllc+)
       (let ((line (logand ea (lognot 127))))
         (in-line-lock line
           (if (and (= (spu-llr-valid cpu) 1) (= (spu-llr-ea cpu) line) (mfc-line-same cpu line))
               (progn (mfc-transfer cpu nil (logand lsa #x3FF80) line 128)
                      (setf (spu-mfc-atomic-stat cpu) +mfc-putllc-success+))
               (setf (spu-mfc-atomic-stat cpu) +mfc-putllc-failure+)))
         (when (= (spu-mfc-atomic-stat cpu) +mfc-putllc-success+) (line-put line))
         (setf (spu-llr-valid cpu) 0 (spu-mfc-atomic-count cpu) 1)))
      ((or (= cmd +mfc-putlluc+) (= cmd +mfc-putqlluc+))
       (let ((line (logand ea (lognot 127))))
         (in-line-lock line (mfc-transfer cpu nil (logand lsa #x3FF80) line 128))
         (line-put line)
         (when (= (spu-llr-ea cpu) line) (setf (spu-llr-valid cpu) 0))
         (when (= cmd +mfc-putlluc+)
           (setf (spu-mfc-atomic-stat cpu) +mfc-putlluc-success+ (spu-mfc-atomic-count cpu) 1))))
      ((or (= base +mfc-get+) (= base +mfc-put+) (= base +mfc-putr+))
       (if (mfc-size-ok lsa ea size)
           (mfc-transfer cpu (= base +mfc-get+) (logand lsa +spu-lslr+) ea size)
           (mfc-fail cpu cmd lsa ea size (mfc-size-why lsa ea size))))
      ((or (= base +mfc-getl+) (= base +mfc-putl+) (= base +mfc-putrl+))
       (if (and (= (logand size 7) 0) (<= size 16384))
           (mfc-list cpu (= base +mfc-getl+) tag lsa (logand ea #x3FFF8) size)
           (mfc-fail cpu cmd lsa ea size 5)))
      ((= base +mfc-sndsig+)
       ;; TODO: target another SPU's signal register; for now a 4-byte put
       (mfc-transfer cpu nil (logand lsa +spu-lslr+) ea 4))
      (t (mfc-fail cpu cmd lsa ea size 6)))
    nil))

(defun mfc-enqueue (cpu cmd)
  "queue CMD with the current parameters and mark its tag group busy"
  (declare (type spu cpu) (type (unsigned-byte 32) cmd))
  (let ((n (spu-mfc-qcount cpu)) (tag (bit-field (spu-mfc-tag cpu) 0 5)))
    (setf (aref (spu-mfc-qcmd cpu) n) (bit-field cmd 0 8)
          (aref (spu-mfc-qtag cpu) n) tag
          (aref (spu-mfc-qsize cpu) n) (spu-mfc-size cpu)
          (aref (spu-mfc-qlsa cpu) n) (spu-mfc-lsa cpu)
          (aref (spu-mfc-qea cpu) n) (logior (ash (spu-mfc-eah cpu) 32) (spu-mfc-eal cpu))
          (spu-mfc-qcount cpu) (1+ n)
          (spu-mfc-tag-busy cpu) (logior (spu-mfc-tag-busy cpu) (ash 1 tag))))
  nil)

(defun mfc-drain (cpu)
  "perform every queued command in order; their tag groups complete"
  (declare (type spu cpu))
  (dotimes (n (spu-mfc-qcount cpu))
    (mfc-execute cpu (aref (spu-mfc-qcmd cpu) n) (aref (spu-mfc-qtag cpu) n)
                 (aref (spu-mfc-qsize cpu) n) (aref (spu-mfc-qlsa cpu) n)
                 (wrap 32 (aref (spu-mfc-qea cpu) n))))
  (setf (spu-mfc-qcount cpu) 0
        (spu-mfc-tag-busy cpu) 0)
  (when (/= (spu-mfc-tag-mask cpu) 0)
    (setf (spu-event-stat cpu) (logior (spu-event-stat cpu) +spu-event-tg+)))
  nil)
