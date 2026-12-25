;;;; cmif.lisp - a request's CMIF part as sf reads it, domains, the control requests, and the request served.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; From ScarletNX's src/nx/hle/kernel/ipc.c ([SCARLETNX]: parse_cmif,
;;;; control, serve_domain, ipc_handle, stub_ok, ipc_bad_request) and ipc.h
;;;; (ipc_counts); the wire format is Switchbrew's "IPC Marshalling"
;;;; ([SWITCHBREW]).
;;;;
;;;;   * The types: 4 Request and 6 RequestWithContext, a command of the
;;;;     session's object; 5 Control and 7 ControlWithContext, the control
;;;;     requests sf serves itself; 16 and above, TIPC (the command is the
;;;;     type less 16, the raw data right after the headers, no pid slot in
;;;;     it); 2 Close and the others close the session (SessionClosed).
;;;;   * sf measures a CMIF request's data region from the data words
;;;;     aligned to 16, 16 bytes shorter than they are. A domain message's
;;;;     domain header (1 a request, 2 Close; the object count, the payload's
;;;;     size, the object id, the token) comes first, its object ids after
;;;;     the payload. The CmifInHeader is "SFCI", a version (0 or 1), the
;;;;     command and the token.
;;;;   * Refusals: a data region too short for its headers,
;;;;     InvalidCmifHeaderSize; no "SFCI" or a version above 1,
;;;;     InvalidCmifInHeader; a domain message with more than 8 objects,
;;;;     InvalidInObjectCount; to an object the domain does not hold,
;;;;     TargetObjectNotFound. One difference from the console, as in
;;;;     ScarletNX: sf closes the session for these, the kit answers the
;;;;     result and keeps the session.
;;;;   * A command's request must send what its declaration says: the pid
;;;;     flag, as many A, B and X descriptors (X descriptors past them
;;;;     empty), no W, as many copy handles, at least its raw data; else
;;;;     InvalidCmifRequest before the body runs. A domain message with
;;;;     another number of objects: InvalidInObjectCount (NotSupported on a
;;;;     plain session).
;;;;   * The control requests: 0 ConvertCurrentObjectToDomain (the
;;;;     session's object becomes the domain's object 1), 1
;;;;     CopyFromCurrentDomain (a session to one of the domain's objects),
;;;;     2 CloneCurrentObject and 4 CloneCurrentObjectEx (a session to the
;;;;     same object and domain), 3 QueryPointerBufferSize (0x8000).
;;;;
;;;; What the kit cannot answer it says one time for each kind (IPC-SAY-ONCE)
;;;; and counts: *IPC-TODO*, a command declared (DEFIPC-COMMAND) with no body
;;;; here, answered as a stub (success, its outputs 0); *IPC-UNKNOWN*, a
;;;; command not declared, answered as ScarletNX's stub_ok does
;;;; (success, the message zeroed first, so that the outputs the client reads
;;;; are 0).

(in-package :os.horizon.ipc)

;;; ---- one message for each kind -----------------------------------------------------------------

(defconstant said-max 128)
(declaim (type (simple-array (unsigned-byte 32) (128)) *ipc-said*)
         (type (unsigned-byte 32) *ipc-nsaid*))
(defparameter *ipc-said* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-nsaid* 0)

(defun ipc-said-reset ()
  (setq *ipc-nsaid* 0)
  nil)

(defun ipc-say-once (key)
  "T the first time KEY comes (among the first SAID-MAX keys), else NIL"
  (declare (type (unsigned-byte 32) key))
  (let ((seen nil))
    (dotimes (i *ipc-nsaid*)
      (when (= (aref *ipc-said* i) key) (setq seen t)))
    (cond (seen nil)
          ((< *ipc-nsaid* said-max)
           (setf (aref *ipc-said* *ipc-nsaid*) key)
           (setq *ipc-nsaid* (+ *ipc-nsaid* 1))
           t)
          (t nil))))

;; the keys of the messages that are not about one command
(defconstant said-not-session #xFFFF0001)
(defconstant said-kernel #xFFFF0002)
(defconstant said-type #xFFFF0003)
(defconstant said-refused #xFFFF0004)

(defun say-object (o)
  "the name of object O's interface (a stand-in: the service's name word)"
  (declare (type (unsigned-byte 32) o))
  (if (= (aref *obj-iface* o) 0)
      (progn (host-write-string "a stand-in for the service 0x") (host-write-hex (aref *obj-name* o) 16))
      (iface-say-name (aref *obj-iface* o)))
  nil)

;;; ---- the trace (*HORIZON-TRACE*, --log 4) ------------------------------------------------------

;; A line for each request that gets a reply, when the reply is written:
;;
;;   ipc: [trace] thread T, handle 0xH, IFACE [domain object N] [control|tipc] cmd C, in 0xN[: BYTES]
;;     -> 0xRC, out 0xN[: BYTES][, copy 0xH...][, move 0xH (IFACE)...][, objects N (IFACE)...]
;;
;; (on one line). BYTES are the raw data in the guest's order, a space after each 4, when there are 64 or
;; fewer. The raw data in is copied when the request is served, before the handler can write over the
;; message (a stub zeroes it). The trace only reads guest memory and the IPC state.

(defconstant tr-max 64)          ; the raw data written out in full up to this size
(declaim (type (simple-array (unsigned-byte 8) (64)) *tr-in*)
         (type (unsigned-byte 32) *tr-in-size* *tr-obj* *tr-h*)
         (type (unsigned-byte 8) *ipc-in-flight*)
         (type (simple-array (unsigned-byte 8) (256)) *ipc-susp-active*)
         (type (simple-array (unsigned-byte 64) (1024)) *ipc-susp-u64*)
         (type (simple-array (unsigned-byte 32) (4352)) *ipc-susp-u32*)
         (type (simple-array (unsigned-byte 8) (2816)) *ipc-susp-u8*)
         (type (simple-array (unsigned-byte 32) (2048))
               *ipc-susp-rq-copy* *ipc-susp-rq-in-obj* *ipc-susp-rp-copy*
               *ipc-susp-rp-move* *ipc-susp-rp-obj* *ipc-susp-rp-ids*)
         (type (simple-array (unsigned-byte 64) (10240)) *ipc-susp-rq-buf-addr* *ipc-susp-rq-buf-size*)
         (type (simple-array (unsigned-byte 32) (10240)) *ipc-susp-rq-buf-flags*)
         (type (simple-array (unsigned-byte 8) (1280)) *ipc-susp-rq-nbuf*)
         (type (simple-array (unsigned-byte 8) (65536)) *ipc-susp-rp-out*)
         (type (simple-array (unsigned-byte 32) (6144)) *ipc-susp-rp-moves*)
         (type (simple-array (unsigned-byte 8) (16384)) *ipc-susp-tr-in*))
(defparameter *tr-in* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *tr-in-size* 0)
(defparameter *tr-obj* 0)        ; the object the request went to
(defparameter *tr-h* 0)          ; the handle it came on
(defparameter *ipc-in-flight* 0)
(defparameter *ipc-susp-active* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ipc-susp-u64* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ipc-susp-u32* (make-array 4352 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-u8* (make-array 2816 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ipc-susp-rq-copy* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rq-in-obj* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rq-buf-addr* (make-array 10240 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ipc-susp-rq-buf-size* (make-array 10240 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ipc-susp-rq-buf-flags* (make-array 10240 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rq-nbuf* (make-array 1280 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ipc-susp-rp-out* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ipc-susp-rp-copy* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rp-move* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rp-obj* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rp-ids* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-rp-moves* (make-array 6144 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ipc-susp-tr-in* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))

(defun ipc-suspend-reset ()
  "Clear active IPC in-flight flag and per-slot suspend markers."
  (setq *ipc-in-flight* 0)
  (dotimes (i 256) (setf (aref *ipc-susp-active* i) 0))
  nil)

(defun ipc-suspend-save (slot)
  "Under sched_lock: save active HIPC/CMIF request/reply globals for thread SLOT before releasing sched_lock."
  (declare (type (unsigned-byte 32) slot))
  (when (< slot 256)
    (if (= *ipc-in-flight* 0)
        (setf (aref *ipc-susp-active* slot) 0)
        (let ((b4 (* slot 4)) (b5 (* slot 5)) (b8 (* slot 8)) (b11 (* slot 11))
              (b17 (* slot 17)) (b24 (* slot 24)) (b40 (* slot 40))
              (b64 (* slot 64)) (b256 (* slot 256)))
          (declare (type (unsigned-byte 32) b4 b5 b8 b11 b17 b24 b40 b64 b256))
          (setf (aref *ipc-susp-active* slot) 1
                (aref *ipc-susp-u64* (+ b4 0)) *rq-msg*
                (aref *ipc-susp-u64* (+ b4 1)) *rq-size*
                (aref *ipc-susp-u64* (+ b4 2)) *rq-raw*
                (aref *ipc-susp-u64* (+ b4 3)) *rq-pid*
                (aref *ipc-susp-u32* (+ b17 0)) *rq-type*
                (aref *ipc-susp-u32* (+ b17 1)) *rq-cmd*
                (aref *ipc-susp-u32* (+ b17 2)) *rq-token*
                (aref *ipc-susp-u32* (+ b17 3)) *rq-raw-size*
                (aref *ipc-susp-u32* (+ b17 4)) *rq-ses*
                (aref *ipc-susp-u32* (+ b17 5)) *rq-kernel-rc*
                (aref *ipc-susp-u32* (+ b17 6)) *rq-header-rc*
                (aref *ipc-susp-u32* (+ b17 7)) *rq-domain-rc*
                (aref *ipc-susp-u32* (+ b17 8)) *rq-dom-obj*
                (aref *ipc-susp-u32* (+ b17 9)) *rq-data*
                (aref *ipc-susp-u32* (+ b17 10)) *rq-raw-end*
                (aref *ipc-susp-u32* (+ b17 11)) *rq-ndata*
                (aref *ipc-susp-u32* (+ b17 12)) *rp-rc*
                (aref *ipc-susp-u32* (+ b17 13)) *rp-size*
                (aref *ipc-susp-u32* (+ b17 14)) *tr-in-size*
                (aref *ipc-susp-u32* (+ b17 15)) *tr-obj*
                (aref *ipc-susp-u32* (+ b17 16)) *tr-h*
                (aref *ipc-susp-u8* (+ b11 0)) *rq-has-pid*
                (aref *ipc-susp-u8* (+ b11 1)) *rq-ncopy*
                (aref *ipc-susp-u8* (+ b11 2)) *rq-domain*
                (aref *ipc-susp-u8* (+ b11 3)) *rq-nin-obj*
                (aref *ipc-susp-u8* (+ b11 4)) *rq-tipc*
                (aref *ipc-susp-u8* (+ b11 5)) *rq-close*
                (aref *ipc-susp-u8* (+ b11 6)) *rp-ncopy*
                (aref *ipc-susp-u8* (+ b11 7)) *rp-nmove*
                (aref *ipc-susp-u8* (+ b11 8)) *rp-nobj*
                (aref *ipc-susp-u8* (+ b11 9)) *rp-nmoves*
                (aref *ipc-susp-u8* (+ b11 10)) *rp-nids*)
          (dotimes (i 5) (setf (aref *ipc-susp-rq-nbuf* (+ b5 i)) (aref *rq-nbuf* i)))
          (dotimes (i 8)
            (setf (aref *ipc-susp-rq-copy* (+ b8 i)) (aref *rq-copy* i)
                  (aref *ipc-susp-rq-in-obj* (+ b8 i)) (aref *rq-in-obj* i)
                  (aref *ipc-susp-rp-copy* (+ b8 i)) (aref *rp-copy* i)
                  (aref *ipc-susp-rp-move* (+ b8 i)) (aref *rp-move* i)
                  (aref *ipc-susp-rp-obj* (+ b8 i)) (aref *rp-obj* i)
                  (aref *ipc-susp-rp-ids* (+ b8 i)) (aref *rp-ids* i)))
          (dotimes (i 24) (setf (aref *ipc-susp-rp-moves* (+ b24 i)) (aref *rp-moves* i)))
          (dotimes (i 40)
            (setf (aref *ipc-susp-rq-buf-addr* (+ b40 i)) (aref *rq-buf-addr* i)
                  (aref *ipc-susp-rq-buf-size* (+ b40 i)) (aref *rq-buf-size* i)
                  (aref *ipc-susp-rq-buf-flags* (+ b40 i)) (aref *rq-buf-flags* i)))
          (dotimes (i 64) (setf (aref *ipc-susp-tr-in* (+ b64 i)) (aref *tr-in* i)))
          (dotimes (i 256) (setf (aref *ipc-susp-rp-out* (+ b256 i)) (aref *rp-out* i)))
          (setq *ipc-in-flight* 0))))
  nil)

(defun ipc-suspend-restore (slot)
  "Under sched_lock: restore active HIPC/CMIF request/reply globals for thread SLOT after re-acquiring sched_lock."
  (declare (type (unsigned-byte 32) slot))
  (when (and (< slot 256) (/= (aref *ipc-susp-active* slot) 0))
    (let ((b4 (* slot 4)) (b5 (* slot 5)) (b8 (* slot 8)) (b11 (* slot 11))
          (b17 (* slot 17)) (b24 (* slot 24)) (b40 (* slot 40))
          (b64 (* slot 64)) (b256 (* slot 256)))
      (declare (type (unsigned-byte 32) b4 b5 b8 b11 b17 b24 b40 b64 b256))
      (setq *rq-msg* (aref *ipc-susp-u64* (+ b4 0))
            *rq-size* (aref *ipc-susp-u64* (+ b4 1))
            *rq-raw* (aref *ipc-susp-u64* (+ b4 2))
            *rq-pid* (aref *ipc-susp-u64* (+ b4 3))
            *rq-type* (aref *ipc-susp-u32* (+ b17 0))
            *rq-cmd* (aref *ipc-susp-u32* (+ b17 1))
            *rq-token* (aref *ipc-susp-u32* (+ b17 2))
            *rq-raw-size* (aref *ipc-susp-u32* (+ b17 3))
            *rq-ses* (aref *ipc-susp-u32* (+ b17 4))
            *rq-kernel-rc* (aref *ipc-susp-u32* (+ b17 5))
            *rq-header-rc* (aref *ipc-susp-u32* (+ b17 6))
            *rq-domain-rc* (aref *ipc-susp-u32* (+ b17 7))
            *rq-dom-obj* (aref *ipc-susp-u32* (+ b17 8))
            *rq-data* (aref *ipc-susp-u32* (+ b17 9))
            *rq-raw-end* (aref *ipc-susp-u32* (+ b17 10))
            *rq-ndata* (aref *ipc-susp-u32* (+ b17 11))
            *rp-rc* (aref *ipc-susp-u32* (+ b17 12))
            *rp-size* (aref *ipc-susp-u32* (+ b17 13))
            *tr-in-size* (aref *ipc-susp-u32* (+ b17 14))
            *tr-obj* (aref *ipc-susp-u32* (+ b17 15))
            *tr-h* (aref *ipc-susp-u32* (+ b17 16))
            *rq-has-pid* (aref *ipc-susp-u8* (+ b11 0))
            *rq-ncopy* (aref *ipc-susp-u8* (+ b11 1))
            *rq-domain* (aref *ipc-susp-u8* (+ b11 2))
            *rq-nin-obj* (aref *ipc-susp-u8* (+ b11 3))
            *rq-tipc* (aref *ipc-susp-u8* (+ b11 4))
            *rq-close* (aref *ipc-susp-u8* (+ b11 5))
            *rp-ncopy* (aref *ipc-susp-u8* (+ b11 6))
            *rp-nmove* (aref *ipc-susp-u8* (+ b11 7))
            *rp-nobj* (aref *ipc-susp-u8* (+ b11 8))
            *rp-nmoves* (aref *ipc-susp-u8* (+ b11 9))
            *rp-nids* (aref *ipc-susp-u8* (+ b11 10))
            *ipc-in-flight* 1)
      (setf (aref *ipc-susp-active* slot) 0)
      (dotimes (i 5) (setf (aref *rq-nbuf* i) (aref *ipc-susp-rq-nbuf* (+ b5 i))))
      (dotimes (i 8)
        (setf (aref *rq-copy* i) (aref *ipc-susp-rq-copy* (+ b8 i))
              (aref *rq-in-obj* i) (aref *ipc-susp-rq-in-obj* (+ b8 i))
              (aref *rp-copy* i) (aref *ipc-susp-rp-copy* (+ b8 i))
              (aref *rp-move* i) (aref *ipc-susp-rp-move* (+ b8 i))
              (aref *rp-obj* i) (aref *ipc-susp-rp-obj* (+ b8 i))
              (aref *rp-ids* i) (aref *ipc-susp-rp-ids* (+ b8 i))))
      (dotimes (i 24) (setf (aref *rp-moves* i) (aref *ipc-susp-rp-moves* (+ b24 i))))
      (dotimes (i 40)
        (setf (aref *rq-buf-addr* i) (aref *ipc-susp-rq-buf-addr* (+ b40 i))
              (aref *rq-buf-size* i) (aref *ipc-susp-rq-buf-size* (+ b40 i))
              (aref *rq-buf-flags* i) (aref *ipc-susp-rq-buf-flags* (+ b40 i))))
      (dotimes (i 64) (setf (aref *tr-in* i) (aref *ipc-susp-tr-in* (+ b64 i))))
      (dotimes (i 256) (setf (aref *rp-out* i) (aref *ipc-susp-rp-out* (+ b256 i))))))
  nil)

(defun tr-bytes (n in)
  "the N bytes of the request's raw data (IN 1) or the reply's (IN 0), when N is TR-MAX or less"
  (declare (type (unsigned-byte 32) n in))
  (when (and (> n 0) (<= n tr-max))
    (host-write-string ":")
    (dotimes (i n)
      (when (= (logand i 3) 0) (host-write-string " "))
      (host-write-hex (if (= in 1) (aref *tr-in* i) (aref *rp-out* i)) 2)))
  nil)

(defun tr-session-iface (h)
  "( IFACE) when handle H is a session"
  (declare (type (unsigned-byte 32) h))
  (let ((s (handle-object h handle-session)))
    (declare (type (unsigned-byte 32) s))
    (when (/= s handle-none)
      (host-write-string " (") (say-object (aref *ses-obj* s)) (host-write-string ")")))
  nil)

(defun trace-in (o)
  "the request to object O: its raw data kept for the line TRACE-OUT writes"
  (declare (type (unsigned-byte 32) o))
  (when (= *horizon-trace* 1)
    (setq *tr-obj* o *tr-in-size* *rq-raw-size*)
    (dotimes (i (min *rq-raw-size* tr-max))
      (setf (aref *tr-in* i) (wr8 (+ *rq-raw* i)))))
  nil)

(defun trace-out ()
  "the line of the request and the reply RESPOND wrote"
  (when (= *horizon-trace* 1)
    (host-write-string "ipc: [trace] thread ")
    (host-write-udec (aref *k-id* *thr-current*))
    (host-write-string ", handle 0x") (host-write-hex *tr-h* 8)
    (host-write-string ", ")
    (say-object *tr-obj*)
    (when (= *rq-domain* rq-domain-message)
      (host-write-string " domain object ") (host-write-udec *rq-dom-obj*))
    (cond ((or (= *rq-type* 5) (= *rq-type* 7)) (host-write-string " control"))
          ((= *rq-tipc* 1) (host-write-string " tipc")))
    (host-write-string " cmd ") (host-write-udec *rq-cmd*)
    (host-write-string ", in 0x") (host-write-hex *tr-in-size* 2)
    (tr-bytes *tr-in-size* 1)
    (host-write-string " -> 0x") (host-write-hex *rp-rc* 5)
    (host-write-string ", out 0x") (host-write-hex *rp-size* 2)
    (tr-bytes *rp-size* 0)
    (when (> *rp-ncopy* 0)
      (host-write-string ", copy")
      (dotimes (k *rp-ncopy*) (host-write-string " 0x") (host-write-hex (aref *rp-copy* k) 8)))
    (when (> *rp-nmoves* 0)
      (host-write-string ", move")
      (dotimes (k *rp-nmoves*)
        (host-write-string " 0x") (host-write-hex (aref *rp-moves* k) 8)
        (tr-session-iface (aref *rp-moves* k))))
    (when (> *rp-nids* 0)
      (host-write-string ", objects")
      (dotimes (k *rp-nids*)
        (let ((x (dom-get (- (aref *ses-dom* *rq-ses*) 1) (aref *rp-ids* k))))
          (declare (type (unsigned-byte 32) x))
          (host-write-string " ") (host-write-udec (aref *rp-ids* k))
          (when (/= x obj-max) (host-write-string " (") (say-object x) (host-write-string ")")))))
    (host-newline))
  nil)

(defun trace-refused (h r parsed)
  "a request on handle H that gets no reply: the SVC's result R; PARSED 1: its type is known"
  (declare (type (unsigned-byte 32) h r parsed))
  (when (= *horizon-trace* 1)
    (host-write-string "ipc: [trace] thread ")
    (host-write-udec (aref *k-id* *thr-current*))
    (host-write-string ", handle 0x") (host-write-hex h 8)
    (when (= parsed 1) (host-write-string ", type ") (host-write-udec *rq-type*))
    (host-write-string ": no reply -> 0x") (host-write-hex r 5)
    (host-newline))
  nil)

;;; ---- the raw data ----------------------------------------------------------------------------

(defun raw-read (off n)
  "N bytes (at most 8) of the raw data at OFF, little-endian: 0 when they are not all there"
  (declare (type (unsigned-byte 32) off n))
  (if (or (> off *rq-raw-size*) (> n (- *rq-raw-size* off)))
      0
      (let ((v 0))
        (declare (type (unsigned-byte 64) v))
        (dotimes (i n)
          (setq v (logior v (ash (wr8 (+ *rq-raw* off i)) (* 8 i)))))
        v)))

(defun rq-buf (list i)
  "the address of descriptor I of LIST, 0 past its end"
  (declare (type (unsigned-byte 32) list i))
  (if (< i (aref *rq-nbuf* list)) (aref *rq-buf-addr* (+ (* list 8) i)) 0))

(defun rq-buf-size (list i)
  (declare (type (unsigned-byte 32) list i))
  (if (< i (aref *rq-nbuf* list)) (aref *rq-buf-size* (+ (* list 8) i)) 0))

(defun rq-buf-flags (list i)
  "the flags of descriptor I of LIST, 0 past its end"
  (declare (type (unsigned-byte 32) list i))
  (if (< i (aref *rq-nbuf* list)) (aref *rq-buf-flags* (+ (* list 8) i)) 0))

(defun rq-buf-auto (map i ptr j)
  "an AutoSelect buffer's address: mapped descriptor I when non-zero, else pointer J"
  (declare (type (unsigned-byte 32) map i ptr j))
  (let ((a (rq-buf map i)))
    (if (/= a 0) a (rq-buf ptr j))))

(defun rq-buf-auto-size (map i ptr j)
  "an AutoSelect buffer's size"
  (declare (type (unsigned-byte 32) map i ptr j))
  (if (/= (rq-buf map i) 0) (rq-buf-size map i) (rq-buf-size ptr j)))

(defun rq-buf-auto-flags (map i ptr j)
  "an AutoSelect buffer's flags"
  (declare (type (unsigned-byte 32) map i ptr j))
  (if (/= (rq-buf map i) 0) (rq-buf-flags map i) (rq-buf-flags ptr j)))

(defun rq-copy-h (i)
  "copy handle I of the request, 0 when it sent none"
  (declare (type (unsigned-byte 32) i))
  (if (< i *rq-ncopy*) (aref *rq-copy* i) 0))

(defun ipc-in-obj (i)
  "the request's object I + 1, with a reference the caller drops, or 0"
  (declare (type (unsigned-byte 32) i))
  (if (or (/= *rq-domain* rq-domain-message) (>= i *rq-nin-obj*))
      0
      (let ((o (dom-get (- (aref *ses-dom* *rq-ses*) 1) (aref *rq-in-obj* i))))
        (if (= o obj-max) 0 (progn (obj-ref o) (+ o 1))))))

;;; ---- a command's checks and its answers when no body serves it -------------------------------

(defun ipc-counts (pid na nb nx ncopy raw tipc-raw)
  "sf's check of the request against the command's declaration"
  (declare (type (unsigned-byte 32) pid na nb nx ncopy raw tipc-raw))
  (let ((extra 0))
    (declare (type (unsigned-byte 32) extra))
    (loop for k from nx below (aref *rq-nbuf* buf-x)
          do (when (/= (aref *rq-buf-size* (+ (* buf-x 8) k)) 0) (setq extra 1)))
    (and (= *rq-has-pid* pid) (= (aref *rq-nbuf* buf-a) na) (= (aref *rq-nbuf* buf-b) nb)
         (>= (aref *rq-nbuf* buf-x) nx) (= extra 0) (= (aref *rq-nbuf* buf-w) 0) (= *rq-ncopy* ncopy)
         (>= *rq-raw-size* (if (= *rq-tipc* 1) tipc-raw raw)))))

(defun ipc-objects (n)
  "a domain request carries exactly the objects the command declares"
  (declare (type (unsigned-byte 32) n))
  (or (= *rq-domain* 0) (= *rq-nin-obj* n)))

(defun ipc-bad-request (o)
  (declare (type (unsigned-byte 32) o))
  (ipc-say 1 "ipc: [bad request] " (say-object o) " cmd " (udec *rq-cmd*) ": pid " (udec *rq-has-pid*)
       ", A " (udec (aref *rq-nbuf* buf-a)) ", B " (udec (aref *rq-nbuf* buf-b)) ", X "
       (udec (aref *rq-nbuf* buf-x)) ", W " (udec (aref *rq-nbuf* buf-w)) ", copy handles " (udec *rq-ncopy*)
       ", raw 0x" (hex *rq-raw-size* 2))
  rc-hipc-invalid-request)

(defun ipc-bad-objects (o)
  (declare (type (unsigned-byte 32) o))
  (ipc-say 1 "ipc: [bad request] " (say-object o) " cmd " (udec *rq-cmd*) ": " (udec *rq-nin-obj*) " objects")
  (if (/= *rq-domain* 0) rc-sf-invalid-in-objects rc-sf-not-supported))

(defun ipc-todo (o key)
  "a declared command with no body here: answered as a stub, counted, said once"
  (declare (type (unsigned-byte 32) o key))
  (setq *ipc-todo* (+ *ipc-todo* 1))
  (when (ipc-say-once key)
    (ipc-say 1 "ipc: [todo] " (say-object o) " cmd " (udec *rq-cmd*) " has no body here: answered as a stub"))
  rc-ok)

;; the commands declared :unserved (src/os/horizon/service/stubs): no service answers them yet
(defun ipc-check (o in-objs pid na nb nx ncopy raw tipc-raw)
  "sf's checks of the request against the command's declaration, as for a
   command with a body -> 0, or the result that refuses it"
  (declare (type (unsigned-byte 32) o in-objs pid na nb nx ncopy raw tipc-raw))
  (cond ((not (ipc-objects in-objs)) (ipc-bad-objects o))
        ((not (ipc-counts pid na nb nx ncopy raw tipc-raw)) (ipc-bad-request o))
        ((and (> in-objs 0) (= *rq-domain* 0)) (ipc-bad-objects o))
        (t 0)))

(defun ipc-stand-in-obj (iface)
  "an object of interface IFACE that an @unserved command gives: its
   commands are the table's -> its index + 1, or 0 when no object is free"
  (declare (type (unsigned-byte 32) iface))
  (let ((o (obj-new iface 0)))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max)
        (progn (ipc-say 1 "ipc: no object is free for a stand-in, none given") 0)
        (+ o 1))))

(defun ipc-stand-in-handle ()
  "a handle that an @unserved command gives: an event that no one signals
   (a wait on it does not end) -> the handle, or 0 when the table is full"
  (event-give 0))

(defun ipc-nosig (o key)
  "a command whose arguments the table does not know (@nosig): no check of
   the request, success with no data; counted with the commands with no
   body, said once"
  (declare (type (unsigned-byte 32) o key))
  (setq *ipc-todo* (+ *ipc-todo* 1))
  (when (ipc-say-once key)
    (ipc-say 1 "ipc: [no signature] " (say-object o) " cmd " (udec *rq-cmd*)
             ": its arguments are not known, answered with success and no data"))
  (setq *rp-size* 0)
  rc-ok)

(defun ipc-stub-ok (o)
  "a command no interface declares: success, the message zeroed (ScarletNX's stub_ok)"
  (declare (type (unsigned-byte 32) o))
  (setq *ipc-unknown* (+ *ipc-unknown* 1))
  (when (ipc-say-once (logior (ash (+ (aref *obj-iface* o) 1) 16) (logand *rq-cmd* #xFFFF)))
    (ipc-say 1 "ipc: [undeclared] " (say-object o) " cmd " (udec *rq-cmd*) " -> ok"))
  (dotimes (i (min *rq-size* +msg-size+)) (ww8 (+ *rq-msg* i) 0))
  rc-ok)

;;; ---- CMIF ------------------------------------------------------------------------------------

(defun parse-cmif (domain)
  "the CMIF headers of a request of type 4 to 7 (DOMAIN: in a domain
   message). Refusals go in *RQ-HEADER-RC* (answered before anything else)
   and *RQ-DOMAIN-RC* (once the domain's object is found)"
  (let* ((d (+ *rq-msg* (logand (+ *rq-data* 15) (lognot 15))))
         (avail (- (* 4 *rq-ndata*) 16)) (payload avail) (stop nil))
    (declare (type (unsigned-byte 64) d) (type (signed-byte 32) avail payload))
    (when domain
      (setq *rq-domain* rq-domain-message)      ; refused or not, the reply is a domain one
      (if (< avail 16)
          (setq *rq-header-rc* rc-sf-invalid-header-size stop t)
          (let ((nobj (wr8 (+ d 1))) (kind (wr8 d)))
            (declare (type (unsigned-byte 32) nobj kind))
            (setq payload (logior (wr8 (+ d 2)) (ash (wr8 (+ d 3)) 8))
                  *rq-dom-obj* (wr32 (+ d 4)) *rq-token* (wr32 (+ d 12)))
            (cond ((= kind 2) (setq *rq-close* 1 stop t))  ; Close: nothing more
                  ((/= kind 1) (setq *rq-domain-rc* rc-sf-invalid-in-header))
                  ((> (+ 16 payload (* 4 nobj)) avail) (setq *rq-domain-rc* rc-sf-invalid-header-size))
                  ((> nobj 8) (setq *rq-domain-rc* rc-sf-invalid-in-objects))
                  (t (setq *rq-nin-obj* nobj)
                     (dotimes (i nobj)
                       (setf (aref *rq-in-obj* i) (wr32 (+ d 16 payload (* 4 i)))))))
            (setq d (+ d 16))
            (when (/= *rq-domain-rc* 0) (setq stop t)))))
    (unless stop
      (cond ((< payload 16)
             (if domain
                 (setq *rq-domain-rc* rc-sf-invalid-header-size)
                 (setq *rq-header-rc* rc-sf-invalid-header-size)))
            ((or (/= (wr32 d) +sfci+) (> (wr32 (+ d 4)) 1))
             (if domain
                 (setq *rq-domain-rc* rc-sf-invalid-in-header)
                 (setq *rq-header-rc* rc-sf-invalid-in-header)))
            (t (setq *rq-cmd* (wr32 (+ d 8)) *rq-raw* (+ d 16) *rq-raw-size* (- payload 16))
               (unless domain (setq *rq-token* (wr32 (+ d 12)))))))
    nil))

(defun answer (rc)
  "a request sf answers without the service: a refusal, or a control request"
  (declare (type (unsigned-byte 32) rc))
  (setq *rp-rc* rc)
  (trace-in (aref *ses-obj* *rq-ses*))
  (respond)
  (trace-out))

(defun control ()
  "a control request on the session -> its result"
  (let* ((s *rq-ses*) (o (aref *ses-obj* s)) (dom (aref *ses-dom* s)))
    (declare (type (unsigned-byte 32) s o dom))
    (case *rq-cmd*
      (0 (let ((r rc-ok))
           (declare (type (unsigned-byte 32) r))
           (when (= dom 0)
             (let ((n (dom-new o)))
               (if (= n dom-max)
                   (progn (ipc-say 1 "ipc: all " (udec dom-max) " domains are in use: OutOfDomains")
                          (setq r rc-hipc-out-of-domains))
                   (setf (aref *ses-dom* s) (+ n 1)))))
           (when (= r rc-ok) (out32 1))                 ; the session's object is the domain's first
           r))
      (1 (if (= dom 0)
             rc-hipc-target-not-domain
             (let ((x (dom-get (- dom 1) (raw-read 0 4))))
               (if (= x obj-max)
                   rc-hipc-object-not-found
                   (progn (obj-ref x)
                          (let ((h (session-new x)))
                            (if (= h 0) rc-out-of-handles (progn (out-move-h h) rc-ok))))))))
      ((2 4) (obj-ref o)
       (when (> dom 0) (setf (aref *dom-refs* (- dom 1)) (+ (aref *dom-refs* (- dom 1)) 1)))
       (let ((h (session-make o dom)))
         (if (= h 0) rc-out-of-handles (progn (out-move-h h) rc-ok))))
      (3 (out32 (iface-ptrbuf (aref *obj-iface* o))) rc-ok)
      (t (when (ipc-say-once (logior #xFFFE0000 (logand *rq-cmd* #xFFFF)))
           (ipc-say 1 "ipc: control request " (udec *rq-cmd*) ": UnknownMethodId"))
         rc-sf-unknown-method))))

(defun serve (o)
  "the request goes to object O's interface, and its result into the reply; a request the service parked
   (request-park) has no reply now: it comes again"
  (declare (type (unsigned-byte 32) o))
  (trace-in o)
  (setq *rp-rc* (iface-dispatch o))
  (unless (= *k-parked* 1) (respond) (trace-out)))

(defun serve-domain ()
  "a request in a domain message: Close, or the command of its object"
  (let* ((d (- (aref *ses-dom* *rq-ses*) 1)) (o (dom-get d *rq-dom-obj*)))
    (declare (type (unsigned-byte 32) d o))
    (cond ((= o obj-max) (answer rc-sf-target-not-found))
          ((/= *rq-domain-rc* 0) (answer *rq-domain-rc*))
          ((= *rq-close* 1) (obj-unref (dom-take d *rq-dom-obj*)) (answer rc-ok))
          (t (serve o)))))

;;; ---- the request -----------------------------------------------------------------------------

(defun ipc-request (h msg size)
  "SendSyncRequest's request on handle H, in the client's SIZE bytes at MSG,
   served on the calling thread and answered over the message -> the SVC's
   result: the kernel's refusals return theirs with the message as it was;
   a type sf does not serve closes the session"
  (declare (type (unsigned-byte 32) h) (type (unsigned-byte 64) msg size))
  (let ((s (handle-object h handle-session)))
    (declare (type (unsigned-byte 32) s))
    (cond
      ((= s handle-none)
       (when (ipc-say-once said-not-session)
         (ipc-say 1 "ipc: a request on handle 0x" (hex h 8) ", which is not a session: InvalidHandle"))
       (trace-refused h rc-invalid-handle 0)
       rc-invalid-handle)
      ((= (aref *ses-closed* s) 1) (trace-refused h rc-session-closed 0) rc-session-closed)
      (t
       (setq *k-parked* 0 *ipc-in-flight* 1)
       (rq-clear msg size s)
       (setq *tr-h* h)
       (let ((o (aref *ses-obj* s)) (r rc-ok))
         (declare (type (unsigned-byte 32) o r))
         (cond
           ((/= (parse-hipc) 0)
            (when (ipc-say-once said-kernel)
              (ipc-say 1 "ipc: the kernel refuses a request (0x" (hex *rq-kernel-rc* 5) ")"))
            (setq r *rq-kernel-rc*)
            (trace-refused h r 1))
           ((>= *rq-type* 16)                       ; TIPC
            (setq *k-svc-switched* 1 *rq-tipc* 1 *rq-cmd* (- *rq-type* 16) *rq-raw* (+ msg *rq-data*)
                  *rq-raw-size* (* 4 *rq-ndata*))
            (serve o))
           ((or (< *rq-type* 4) (> *rq-type* 7))
            (setq *k-svc-switched* 1)
            (setf (aref *ses-closed* s) 1)
            (when (and (/= *rq-type* 2) (/= *rq-type* 15) (ipc-say-once said-type))
              (ipc-say 1 "ipc: message type " (udec *rq-type*) ", which sf does not serve: the session is closed"))
            (setq r rc-session-closed)
            (trace-refused h r 1))
           (t
            (setq *k-svc-switched* 1)
            (let ((ctl (or (= *rq-type* 5) (= *rq-type* 7))) (dom (aref *ses-dom* s)))
              (parse-cmif (and (> dom 0) (not ctl)))
              (when (and (> dom 0) ctl) (setq *rq-domain* rq-domain-session))
              (cond ((/= *rq-header-rc* 0)
                     (when (ipc-say-once said-refused)
                       (ipc-say 1 "ipc: a request refused (0x" (hex *rq-header-rc* 5) ")"))
                     (answer *rq-header-rc*))
                    (ctl (answer (control)))
                    ((> dom 0) (serve-domain))
                    (t (serve o))))))
         (setq *ipc-in-flight* 0)
         r)))))
