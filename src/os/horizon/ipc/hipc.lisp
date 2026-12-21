;;;; hipc.lisp - a request's HIPC part, parsed and checked as the kernel does, and the reply written over it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; From ScarletNX's src/nx/hle/kernel/ipc.c ([SCARLETNX] at f9f7619a59:
;;;; parse_hipc, respond, drop_outputs); the wire format is Switchbrew's
;;;; "IPC Marshalling" ([SWITCHBREW]). A message is little-endian words:
;;;;
;;;;   word 0   the type (bits 0-15), the counts of X (16-19), A (20-23),
;;;;            B (24-27) and W (28-31) descriptors
;;;;   word 1   the data words (0-9), the C descriptors' mode (10-13: 0 and
;;;;            1 none, 2 one, else the mode less 2), the receive list's
;;;;            offset in words (20-30), a special header (31)
;;;;   [special header: a pid (bit 0), copy handles (1-4), move handles
;;;;    (5-8); the pid's 8 bytes, the handles]
;;;;   X descriptors, 8 bytes each; A, B, W, 12 bytes each; the data
;;;;   words; the receive list (C), 8 bytes each.
;;;;
;;;; The kernel refuses some requests before a server sees them, in this
;;;; order: a header that describes more than the client's message buffer,
;;;; its receive list included, InvalidCombination; data past the server's
;;;; 0x100 bytes, MessageTooLarge; a move handle, InvalidCombination; a
;;;; buffer outside the address space or on an unmapped page,
;;;; InvalidCurrentMemory; a receive list inside the data,
;;;; InvalidCombination. The message stays as it was.
;;;; The kernel writes the process's id over the pid the client sent.
;;;;
;;;; The reply goes over the request: a type of 0 (TIPC: the request's), the
;;;; handles (the copy handles, then on a plain session a new session's move
;;;; handle for each object out, then the move handles), then for CMIF the
;;;; data words from the next 16-byte boundary (counted with 16 bytes of
;;;; padding, as sf counts them): a domain message's domain header (the
;;;; count of object ids), the CmifOutHeader ("SFCO", 0, the result, the
;;;; token), the data, a domain message's object ids. For TIPC the result
;;;; and the data follow the handles. A failed request answers no data,
;;;; handles or objects: the ones its handler made are closed and dropped.

(in-package :os.horizon.ipc)

(defconstant +msg-size+ #x100)            ; the server's message buffer: the data and every reply fit in it
(defconstant +process-id+ #x51)           ; the process's id, the kernel's answer for a pid ([SCARLETNX] kernel.h)
(defconstant +as-size+ (ash 1 +aspace-bits+))
(defconstant +sfco+ #x4F434653)           ; "SFCO", the CmifOutHeader's magic

;; the descriptor lists: *RQ-BUF-ADDR* and *RQ-BUF-SIZE* (list * 8 + index)
(defconstant buf-a 0)
(defconstant buf-b 1)
(defconstant buf-w 2)
(defconstant buf-x 3)
(defconstant buf-c 4)

;; *RQ-DOMAIN*: a request on a domain session outside a domain message (a
;; control request, answered plainly), and one in a domain message, whose
;; reply is a domain one
(defconstant rq-domain-session 1)
(defconstant rq-domain-message 2)

;;; ---- the request ------------------------------------------------------------------------------

(declaim (type (unsigned-byte 64) *rq-msg* *rq-size* *rq-raw* *rq-pid*)
         (type (unsigned-byte 32) *rq-type* *rq-cmd* *rq-token* *rq-raw-size* *rq-ses* *rq-kernel-rc*
               *rq-header-rc* *rq-domain-rc* *rq-dom-obj* *rq-data* *rq-raw-end* *rq-ndata*)
         (type (unsigned-byte 8) *rq-has-pid* *rq-ncopy* *rq-domain* *rq-nin-obj* *rq-tipc* *rq-close*)
         (type (simple-array (unsigned-byte 32) (8)) *rq-copy* *rq-in-obj*)
         (type (simple-array (unsigned-byte 64) (40)) *rq-buf-addr* *rq-buf-size*)
         (type (simple-array (unsigned-byte 32) (40)) *rq-buf-flags*)
         (type (simple-array (unsigned-byte 8) (5)) *rq-nbuf*))
(defparameter *rq-msg* 0)        ; the message's guest address
(defparameter *rq-size* 0)       ; the client's buffer's size
(defparameter *rq-type* 0)
(defparameter *rq-cmd* 0)
(defparameter *rq-token* 0)
(defparameter *rq-raw* 0)        ; the raw arguments' guest address: after the CmifInHeader, or TIPC's data
(defparameter *rq-raw-size* 0)
(defparameter *rq-ses* 0)        ; the session
(defparameter *rq-has-pid* 0)
(defparameter *rq-pid* 0)
(defparameter *rq-ncopy* 0)
(defparameter *rq-copy* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rq-buf-addr* (make-array 40 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rq-buf-size* (make-array 40 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rq-buf-flags* (make-array 40 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rq-nbuf* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *rq-kernel-rc* 0)  ; the kernel's refusal
(defparameter *rq-header-rc* 0)  ; sf's refusal of the headers, answered at once
(defparameter *rq-domain-rc* 0)  ; sf's refusal of a domain message, answered once its object is found
(defparameter *rq-domain* 0)
(defparameter *rq-dom-obj* 0)    ; a domain message's object id
(defparameter *rq-nin-obj* 0)
(defparameter *rq-in-obj* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rq-tipc* 0)
(defparameter *rq-close* 0)      ; a domain message that closes its object
(defparameter *rq-data* 0)       ; the data words' offset in the message
(defparameter *rq-raw-end* 0)    ; their end
(defparameter *rq-ndata* 0)      ; their count

;;; ---- the reply --------------------------------------------------------------------------------

;; *RP-OBJ*: an object out, its index + 1 (0: none, a handle or id of 0)
(declaim (type (unsigned-byte 32) *rp-rc* *rp-size*)
         (type (unsigned-byte 8) *rp-ncopy* *rp-nmove* *rp-nobj* *rp-nmoves* *rp-nids*)
         (type (simple-array (unsigned-byte 8) (256)) *rp-out*)
         (type (simple-array (unsigned-byte 32) (8)) *rp-copy* *rp-move* *rp-obj* *rp-ids*)
         (type (simple-array (unsigned-byte 32) (24)) *rp-moves*))
(defparameter *rp-rc* 0)
(defparameter *rp-out* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)) ; the raw data
(defparameter *rp-size* 0)
(defparameter *rp-ncopy* 0)
(defparameter *rp-nmove* 0)
(defparameter *rp-nobj* 0)
(defparameter *rp-copy* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-move* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-obj* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-ids* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-moves* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *rp-nmoves* 0)     ; the move handles RESPOND wrote (*RP-MOVES*), for the trace
(defparameter *rp-nids* 0)       ; the object ids it wrote (*RP-IDS*)

(defun rq-clear (msg size ses)
  "a new request at MSG, the client's SIZE bytes, on session SES"
  (declare (type (unsigned-byte 64) msg size) (type (unsigned-byte 32) ses))
  (setq *rq-msg* msg *rq-size* size *rq-ses* ses *rq-type* 0 *rq-cmd* 0 *rq-token* 0 *rq-raw* 0
        *rq-raw-size* 0 *rq-has-pid* 0 *rq-pid* 0 *rq-ncopy* 0 *rq-kernel-rc* 0 *rq-header-rc* 0
        *rq-domain-rc* 0 *rq-domain* 0 *rq-dom-obj* 0 *rq-nin-obj* 0 *rq-tipc* 0 *rq-close* 0
        *rq-data* 0 *rq-raw-end* 0 *rq-ndata* 0
        *rp-rc* 0 *rp-size* 0 *rp-ncopy* 0 *rp-nmove* 0 *rp-nobj* 0 *rp-nmoves* 0 *rp-nids* 0)
  (dotimes (k 5) (setf (aref *rq-nbuf* k) 0))
  (dotimes (i 256) (setf (aref *rp-out* i) 0))
  nil)

;; a word of the message at byte OFF
(defmacro msg32 (off) `(wr32 (+ *rq-msg* ,off)))
(defmacro msg8 (off) `(wr8 (+ *rq-msg* ,off)))

(defun out-of-space (addr size)
  "a buffer the kernel cannot map or copy for the server: outside the address space or on an unmapped page"
  (declare (type (unsigned-byte 64) addr size))
  (let ((as-end (aspace-end)))
    (declare (type (unsigned-byte 64) as-end))
    (and (/= size 0) (or (>= addr as-end) (> size (- as-end addr)) (not (vm-mapped addr size))))))

(defun rq-buf-add (list addr size flags)
  "a descriptor of LIST with FLAGS: the first 8 are kept"
  (declare (type (unsigned-byte 32) list flags) (type (unsigned-byte 64) addr size))
  (let ((n (aref *rq-nbuf* list)))
    (when (< n 8)
      (let ((slot (+ (* list 8) n)))
        (setf (aref *rq-buf-addr* slot) addr (aref *rq-buf-size* slot) size
              (aref *rq-buf-flags* slot) flags (aref *rq-nbuf* list) (+ n 1)))))
  nil)

(defun parse-hipc ()
  "the HIPC headers and descriptors of the request, checked as the kernel
   checks them -> 0, or the kernel's refusal (also in *RQ-KERNEL-RC*)"
  (let* ((w0 (msg32 0)) (w1 (msg32 4)) (off 8) (ncopy 0) (nmove 0)
         (nx (ldb (byte 4 16) w0)) (na (ldb (byte 4 20) w0)) (nb (ldb (byte 4 24) w0)) (nw (ldb (byte 4 28) w0))
         (cmode (ldb (byte 4 10) w1)) (rloff (ldb (byte 11 20) w1)) (nc 0) (rl 0) (bad 0))
    (declare (type (unsigned-byte 32) w0 w1 off ncopy nmove nx na nb nw cmode rloff nc rl bad))
    (setq *rq-type* (ldb (byte 16 0) w0) *rq-ndata* (ldb (byte 10 0) w1))
    (when (logbitp 31 w1)
      (if (< *rq-size* 12)
          (setq bad rc-invalid-combination)
          (let ((sh (msg32 8)))
            (declare (type (unsigned-byte 32) sh))
            (setq *rq-has-pid* (logand sh 1) ncopy (ldb (byte 4 1) sh) nmove (ldb (byte 4 5) sh)
                  off (if (= *rq-has-pid* 1) 20 12))
            (dotimes (i ncopy)
              (when (and (< i 8) (<= (+ off (* 4 i) 4) *rq-size*))
                (setf (aref *rq-copy* *rq-ncopy*) (msg32 (+ off (* 4 i))))
                (setq *rq-ncopy* (+ *rq-ncopy* 1))))
            (setq off (+ off (* 4 (+ ncopy nmove))))
            (when (= *rq-has-pid* 1) (setq *rq-pid* +process-id+)))))
    (setq *rq-data* (+ off (* 8 nx) (* 12 (+ na nb nw)))
          *rq-raw-end* (+ *rq-data* (* 4 *rq-ndata*))
          nc (cond ((= cmode 2) 1) ((> cmode 2) (- cmode 2)) (t 0))
          rl (if (/= rloff 0) (* rloff 4) *rq-raw-end*))
    (cond ((or (/= bad 0) (> *rq-raw-end* *rq-size*) (> (+ rl (* 8 nc)) *rq-size*)) (setq bad rc-invalid-combination))
          ((> *rq-raw-end* +msg-size+) (setq bad rc-message-too-large))
          ((/= nmove 0) (setq bad rc-invalid-combination))
          (t
           ;; X: the pointer buffer's send statics
           (dotimes (i nx)
             (let* ((d0 (msg32 off)) (d1 (msg32 (+ off 4)))
                    (addr (logior d1 (ash (ldb (byte 4 12) d0) 32) (ash (ldb (byte 3 6) d0) 36)))
                    (size (ash d0 -16))
                    (flags (logior (logand d0 63) (ash (ldb (byte 3 9) d0) 6))))
               (declare (type (unsigned-byte 32) d0 d1 flags) (type (unsigned-byte 64) addr size))
               (when (and (= bad 0) (out-of-space addr size)) (setq bad rc-invalid-current-memory))
               (rq-buf-add buf-x addr size flags)
               (setq off (+ off 8))))
           ;; A, B, W: mapped buffers
           (dotimes (i (+ na nb nw))
             (let* ((d0 (msg32 off)) (d1 (msg32 (+ off 4))) (d2 (msg32 (+ off 8)))
                    (addr (logior d1 (ash (ash d2 -28) 32) (ash (ldb (byte 22 2) d2) 36)))
                    (size (logior d0 (ash (ldb (byte 4 24) d2) 32)))
                    (flags (logand d2 3)))
               (declare (type (unsigned-byte 32) d0 d1 d2 flags) (type (unsigned-byte 64) addr size))
               (when (and (= bad 0) (out-of-space addr size)) (setq bad rc-invalid-current-memory))
               (rq-buf-add (cond ((< i na) buf-a) ((< i (+ na nb)) buf-b) (t buf-w)) addr size flags)
               (setq off (+ off 12))))
           ;; C: the receive list
           (dotimes (i nc)
             (let* ((d0 (msg32 (+ rl (* 8 i)))) (d1 (msg32 (+ rl (* 8 i) 4)))
                    (addr (logior d0 (ash (ldb (byte 16 0) d1) 32)))
                    (size (ash d1 -16)))
               (declare (type (unsigned-byte 32) d0 d1) (type (unsigned-byte 64) addr size))
               (when (and (= bad 0) (out-of-space addr size)) (setq bad rc-invalid-current-memory))
               (rq-buf-add buf-c addr size 0)))
           (when (and (= bad 0) (/= nc 0) (/= rloff 0) (< rl *rq-raw-end*))
             (setq bad rc-invalid-combination))))
    (setq *rq-kernel-rc* bad)
    bad))

;;; ---- what a handler gives the reply -----------------------------------------------------------

(defun out-copy-h (h)
  (declare (type (unsigned-byte 32) h))
  (if (< *rp-ncopy* 8)
      (progn (setf (aref *rp-copy* *rp-ncopy*) h) (setq *rp-ncopy* (+ *rp-ncopy* 1)))
      (progn (ipc-say 1 "ipc: more than 8 copy handles in a reply, one dropped")
             (handle-close h)))
  nil)

(defun out-move-h (h)
  (declare (type (unsigned-byte 32) h))
  (if (< *rp-nmove* 8)
      (progn (setf (aref *rp-move* *rp-nmove*) h) (setq *rp-nmove* (+ *rp-nmove* 1)))
      (progn (ipc-say 1 "ipc: more than 8 move handles in a reply, one dropped")
             (handle-close h)))
  nil)

(defun out-obj (o)
  "object O + 1 out (0: none), with its reference"
  (declare (type (unsigned-byte 32) o))
  (if (< *rp-nobj* 8)
      (progn (setf (aref *rp-obj* *rp-nobj*) o) (setq *rp-nobj* (+ *rp-nobj* 1)))
      (progn (ipc-say 1 "ipc: more than 8 objects in a reply, one dropped")
             (when (> o 0) (obj-unref (- o 1)))))
  nil)

(defun out-put (off n v)
  "the N bytes of V at OFF of the reply's data, little-endian"
  (declare (type (unsigned-byte 32) off n) (type (unsigned-byte 64) v))
  (dotimes (i n)
    (when (< (+ off i) 256)
      (setf (aref *rp-out* (+ off i)) (ldb (byte 8 (* 8 i)) v))))
  nil)

(defun out32 (v)
  "V appended to the reply's data"
  (declare (type (unsigned-byte 32) v))
  (if (<= (+ *rp-size* 4) 256)
      (progn (out-put *rp-size* 4 v) (setq *rp-size* (+ *rp-size* 4)))
      (ipc-say 1 "ipc: a reply does not fit its 0x100 bytes, the rest is dropped"))
  nil)

(defun drop-outputs ()
  "a failed request returns no handles, objects or data"
  (dotimes (i *rp-ncopy*) (when (/= (aref *rp-copy* i) 0) (handle-close (aref *rp-copy* i))))
  (dotimes (i *rp-nmove*) (when (/= (aref *rp-move* i) 0) (handle-close (aref *rp-move* i))))
  (dotimes (i *rp-nobj*) (when (/= (aref *rp-obj* i) 0) (obj-unref (- (aref *rp-obj* i) 1))))
  (setq *rp-ncopy* 0 *rp-nmove* 0 *rp-nobj* 0 *rp-size* 0)
  nil)

;;; ---- the reply --------------------------------------------------------------------------------

(defun respond ()
  "write the reply over the request (see the header). An object that the
   handle table has no room for a session of fails the request with
   OutOfHandles, and nothing of it goes out"
  (let ((dom (= *rq-domain* rq-domain-message)) (nmove 0) (nids 0) (off 8) (start 0) (limit 0) (size 0)
        (words 0) (hdrs (if (= *rq-domain* rq-domain-message) 32 16)) (i 0)
        (m *rq-msg*))
    (declare (type (unsigned-byte 32) nmove nids off start limit size words hdrs i)
             (type (unsigned-byte 64) m))
    (when (/= *rp-rc* 0) (drop-outputs))
    (loop while (< i *rp-nobj*)
          do (let ((o (aref *rp-obj* i)))
               (setf (aref *rp-obj* i) 0)              ; the domain or the session has its reference from here
               (if dom
                   (progn (setf (aref *rp-ids* nids) (if (= o 0) 0 (dom-add (- (aref *ses-dom* *rq-ses*) 1) (- o 1))))
                          (setq nids (+ nids 1)))
                   (let ((h (if (= o 0) 0 (session-new (- o 1)))))
                     (setf (aref *rp-moves* nmove) h)
                     (setq nmove (+ nmove 1))
                     (when (and (= h 0) (/= o 0))
                       ;; the sessions of the objects before it go with their handles
                       (loop while (> nmove 0)
                             do (setq nmove (- nmove 1))
                                (when (/= (aref *rp-moves* nmove) 0) (handle-close (aref *rp-moves* nmove))))
                       (setq *rp-rc* rc-out-of-handles)
                       (drop-outputs))))
               (setq i (+ i 1))))
    (dotimes (k *rp-nmove*)
      (setf (aref *rp-moves* nmove) (aref *rp-move* k))
      (setq nmove (+ nmove 1)))
    (loop while (> nmove 15)                           ; the special header counts 15 at most
          do (ipc-say 1 "ipc: more than 15 move handles in a reply, the rest dropped")
             (setq nmove (- nmove 1))
             (when (/= (aref *rp-moves* nmove) 0) (handle-close (aref *rp-moves* nmove))))
    (when (or (> *rp-ncopy* 0) (> nmove 0)) (setq off (+ 12 (* 4 (+ *rp-ncopy* nmove)))))
    (setq start (if (= *rq-tipc* 1) off (logand (+ off 15) (lognot 15)))
          limit (- +msg-size+ start (if (= *rq-tipc* 1) 4 hdrs) (* 4 nids))
          size (min 256 (logand (+ *rp-size* 3) (lognot 3))))
    (when (> size limit)
      (ipc-say 1 "ipc: a reply of 0x" (hex size 3) " bytes is more than its message holds: cut to 0x" (hex limit 3))
      (setq size limit))
    (setq *rp-nmoves* nmove *rp-nids* nids)
    (setq words (if (= *rq-tipc* 1) (ash (+ 4 size) -2) (ash (+ 16 hdrs size (* 4 nids)) -2)))
    (ww32 m (if (= *rq-tipc* 1) *rq-type* 0))
    (ww32 (+ m 4) (logior words (if (> off 8) #x80000000 0)))
    (when (> off 8)
      (ww32 (+ m 8) (logior (ash *rp-ncopy* 1) (ash nmove 5)))
      (dotimes (k *rp-ncopy*) (ww32 (+ m 12 (* 4 k)) (aref *rp-copy* k)))
      (dotimes (k nmove) (ww32 (+ m 12 (* 4 (+ *rp-ncopy* k))) (aref *rp-moves* k))))
    (if (= *rq-tipc* 1)
        (progn (ww32 (+ m start) *rp-rc*)
               (dotimes (k size) (ww8 (+ m start 4 k) (aref *rp-out* k))))
        (progn
          (dotimes (k (- start off)) (ww8 (+ m off k) 0))
          (when dom
            (ww32 (+ m start) nids)
            (ww32 (+ m start 4) 0) (ww32 (+ m start 8) 0) (ww32 (+ m start 12) 0)
            (setq start (+ start 16)))
          (ww32 (+ m start) +sfco+)
          (ww32 (+ m start 4) 0)
          (ww32 (+ m start 8) *rp-rc*)
          (ww32 (+ m start 12) *rq-token*)
          (dotimes (k size) (ww8 (+ m start 16 k) (aref *rp-out* k)))
          (dotimes (k nids) (ww32 (+ m start 16 size (* 4 k)) (aref *rp-ids* k)))))
    nil))
