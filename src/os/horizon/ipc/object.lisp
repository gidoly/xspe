;;;; object.lisp - IPC's results, its service objects, domains and sessions, a session on the kernel's handle table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; From ScarletNX's src/nx/hle/kernel/ipc.c and ipc.h ([SCARLETNX]): what
;;;; a session, an object and a domain are, and their lives.
;;;;
;;;;   * A service object is an instance of an interface (its number in
;;;;     the interface table, iface.lisp; 0 is the stand-in for a service
;;;;     the kit does not have), with a count of references: its sessions,
;;;;     the domains that hold it, a request that serves it. Its service
;;;;     keeps a number of its own in it (*OBJ-DATA*: a slot of its own
;;;;     tables, an open file's), and hears when the last reference goes
;;;;     (OBJ-FREED, which the service area defines again).
;;;;   * A session is what a handle of the kernel's kind HANDLE-SESSION
;;;;     names: an object, and from ConvertCurrentObjectToDomain on, a
;;;;     domain, which its clones share. Its handle closed, it goes, and
;;;;     drops its references (HANDLE-CLOSED, called by the kernel's
;;;;     CloseHandle).
;;;;   * A domain holds objects by id, from 1 (index + 1); a closed one
;;;;     leaves a hole that the next object takes, as sf numbers them.
;;;;
;;;; The results: Switchbrew "Error codes", module 10 (sf), 11 (sf's HIPC
;;;; part), description << 9 | module, as
;;;; ScarletNX's result_codes.inc names them.

(in-package :os.horizon.ipc)

;;; ---- results ---------------------------------------------------------------------------------

(defconstant rc-sf-not-supported #x20A)            ; 10-1 NotSupported
(defconstant rc-sf-invalid-header-size #x1940A)    ; 10-202 InvalidCmifHeaderSize
(defconstant rc-sf-invalid-in-header #x1A60A)      ; 10-211 InvalidCmifInHeader
(defconstant rc-sf-unknown-method #x1BA0A)         ; 10-221 UnknownMethodId
(defconstant rc-sf-invalid-in-objects #x1D60A)     ; 10-235 InvalidInObjectCount
(defconstant rc-sf-target-not-found #x20A0A)       ; 10-261 TargetObjectNotFound
(defconstant rc-hipc-out-of-domains #x1900B)       ; 11-200 OutOfDomains
(defconstant rc-hipc-invalid-request #x3480B)      ; 11-420 InvalidCmifRequest
(defconstant rc-hipc-target-not-domain #x3D60B)    ; 11-491 TargetNotDomain
(defconstant rc-hipc-object-not-found #x3D80B)     ; 11-492 DomainObjectNotFound

;;; ---- what the kit says ------------------------------------------------------------------------

;; (ipc-say level item...): as lib's SAY, where an item may also be a form
;; that writes (say-object, sm-say-name)
(defmacro ipc-say (level &rest items)
  `(when (>= *fmt-verbose* ,level)
     ,@(mapcar (lambda (i)
                 (cond ((stringp i) `(host-write-string ,i))
                       ((string= (car i) "HEX") `(host-write-hex ,(second i) ,(third i)))
                       ((string= (car i) "DEC") `(host-write-dec ,(second i)))
                       ((string= (car i) "UDEC") `(host-write-udec ,(second i)))
                       (t i)))
               items)
     (host-newline)))

;;; ---- limits ----------------------------------------------------------------------------------

(defconstant obj-max 128)        ; service objects of the process
(defconstant ses-max 64)         ; sessions: each has a handle, and the table has 128
(defconstant dom-max 64)         ; UNVERIFIED: domains: one per session that converted (ScarletNX DOMAIN_MAX)
(defconstant dom-objects 128)    ; UNVERIFIED: objects of one domain (matching OBJ-MAX; ScarletNX DOMAIN_OBJECTS)
(defconstant +pointer-buffer+ #x8000) ; the server's pointer buffer, QueryPointerBufferSize's answer

;;; ---- service objects -------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 16) (128)) *obj-iface*)
         (type (simple-array (unsigned-byte 32) (128)) *obj-refs* *obj-data*)
         (type (simple-array (unsigned-byte 64) (128)) *obj-name*)
         (type (unsigned-byte 32) *ipc-todo* *ipc-unknown*))
(defparameter *obj-iface* (make-array 128 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *obj-refs* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *obj-name* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *obj-data* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0)) ; the service's
(defparameter *ipc-todo* 0)      ; requests to a declared command with no body here
(defparameter *ipc-unknown* 0)   ; requests to a command no interface declares

(defun obj-new (iface name)
  "an object of interface IFACE (0: the stand-in for the service NAME, a
   name as sm reads it), with one reference -> its index, or OBJ-MAX"
  (declare (type (unsigned-byte 32) iface) (type (unsigned-byte 64) name))
  (dotimes (i obj-max obj-max)
    (when (= (aref *obj-refs* i) 0)
      (setf (aref *obj-refs* i) 1 (aref *obj-iface* i) iface (aref *obj-name* i) name (aref *obj-data* i) 0)
      (return i))))

;; the last reference to object O went: the service area defines it again,
;; to let go of what O's service keeps for it (src/os/horizon/service/hooks.lisp)
(declaim (notinline obj-freed iface-ptrbuf))
(defun obj-freed (o)
  (declare (type (unsigned-byte 32) o) (ignorable o))
  nil)

(defun iface-ptrbuf (iface)
  "the server's pointer buffer size of interface IFACE (QueryPointerBufferSize)"
  (declare (type (unsigned-byte 32) iface) (ignorable iface))
  +pointer-buffer+)

(defun obj-ref (o)
  (declare (type (unsigned-byte 32) o))
  (when (< o obj-max) (setf (aref *obj-refs* o) (+ (aref *obj-refs* o) 1)))
  nil)

(defun obj-unref (o)
  "drop a reference to O: the last frees it"
  (declare (type (unsigned-byte 32) o))
  (when (and (< o obj-max) (> (aref *obj-refs* o) 0))
    (setf (aref *obj-refs* o) (- (aref *obj-refs* o) 1))
    (when (= (aref *obj-refs* o) 0) (obj-freed o)))
  nil)

;;; ---- domains ---------------------------------------------------------------------------------

;; a domain's objects: *DOM-OBJ* (d * DOM-OBJECTS + id - 1) holds the object's index + 1, 0 a hole
(declaim (type (simple-array (unsigned-byte 32) (64)) *dom-refs*)
         (type (simple-array (unsigned-byte 16) (64)) *dom-n*)
         (type (simple-array (unsigned-byte 16) (8192)) *dom-obj*))
(defparameter *dom-refs* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dom-n* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *dom-obj* (make-array 8192 :element-type '(unsigned-byte 16) :initial-element 0))

(defun dom-new (root)
  "a domain whose object 1 is ROOT, which takes a reference to it ->
   the domain, or DOM-MAX when all are in use"
  (declare (type (unsigned-byte 32) root))
  (dotimes (d dom-max dom-max)
    (when (= (aref *dom-refs* d) 0)
      (obj-ref root)
      (dotimes (k dom-objects) (setf (aref *dom-obj* (+ (* d dom-objects) k)) 0))
      (setf (aref *dom-refs* d) 1 (aref *dom-n* d) 1 (aref *dom-obj* (* d dom-objects)) (+ root 1))
      (return d))))

(defun dom-unref (d)
  "drop a reference to domain D: the last drops its objects"
  (declare (type (unsigned-byte 32) d))
  (when (and (< d dom-max) (> (aref *dom-refs* d) 0))
    (setf (aref *dom-refs* d) (- (aref *dom-refs* d) 1))
    (when (= (aref *dom-refs* d) 0)
      (dotimes (k (aref *dom-n* d))
        (let ((e (aref *dom-obj* (+ (* d dom-objects) k))))
          (when (/= e 0) (obj-unref (- e 1)))))
      (setf (aref *dom-n* d) 0)))
  nil)

(defun dom-get (d id)
  "the object with ID in domain D -> its index, or OBJ-MAX"
  (declare (type (unsigned-byte 32) d id))
  (if (and (< d dom-max) (>= id 1) (<= id (aref *dom-n* d)))
      (let ((e (aref *dom-obj* (+ (* d dom-objects) (- id 1)))))
        (if (= e 0) obj-max (- e 1)))
      obj-max))

(defun dom-add (d o)
  "object O joins domain D with its reference -> its id, or 0 when the
   domain is full (the object is dropped)"
  (declare (type (unsigned-byte 32) d o))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (and (< i (aref *dom-n* d)) (/= (aref *dom-obj* (+ (* d dom-objects) i)) 0))
          do (setq i (+ i 1)))
    (if (>= i dom-objects)
        (progn (ipc-say 1 "ipc: more than " (udec dom-objects) " objects in a domain: one dropped")
               (obj-unref o)
               0)
        (progn (when (= i (aref *dom-n* d)) (setf (aref *dom-n* d) (+ i 1)))
               (setf (aref *dom-obj* (+ (* d dom-objects) i)) (+ o 1))
               (+ i 1)))))

(defun dom-take (d id)
  "the object with ID leaves domain D -> its index, whose reference the
   caller drops, or OBJ-MAX"
  (declare (type (unsigned-byte 32) d id))
  (let ((o (dom-get d id)))
    (when (< o obj-max) (setf (aref *dom-obj* (+ (* d dom-objects) (- id 1))) 0))
    o))

;;; ---- sessions --------------------------------------------------------------------------------

;; *SES-DOM*: the domain + 1, 0 while the session is not a domain
(declaim (type (simple-array (unsigned-byte 8) (64)) *ses-used* *ses-dom* *ses-closed*)
         (type (simple-array (unsigned-byte 16) (64)) *ses-obj*))
(defparameter *ses-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ses-dom* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ses-closed* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ses-obj* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))

(defun ses-free (s)
  "session S goes: its object and domain lose its references"
  (declare (type (unsigned-byte 32) s))
  (obj-unref (aref *ses-obj* s))
  (when (> (aref *ses-dom* s) 0) (dom-unref (- (aref *ses-dom* s) 1)))
  (setf (aref *ses-used* s) 0 (aref *ses-dom* s) 0 (aref *ses-closed* s) 0)
  nil)

(defun session-make (o dom)
  "a session to object O and domain DOM + 1 (0: none), whose references it
   takes -> its handle, or 0 when no session or handle is left (the
   references dropped)"
  (declare (type (unsigned-byte 32) o dom))
  (let ((s ses-max))
    (declare (type (unsigned-byte 32) s))
    (dotimes (i ses-max)
      (when (and (= s ses-max) (= (aref *ses-used* i) 0)) (setq s i)))
    (if (= s ses-max)
        (progn (obj-unref o) (when (> dom 0) (dom-unref (- dom 1))) 0)
        (progn
          (setf (aref *ses-used* s) 1 (aref *ses-obj* s) o (aref *ses-dom* s) dom (aref *ses-closed* s) 0)
          (let ((h (handle-new-kind handle-session s)))
            (when (= h 0) (ses-free s))
            h)))))

(defun session-new (o)
  "a session to object O, which takes the caller's reference -> its handle, or 0"
  (declare (type (unsigned-byte 32) o))
  (session-make o 0))

;; the kernel's CloseHandle of a session's last (only) handle
(defun handle-closed (kind index)
  (declare (type (unsigned-byte 32) kind index))
  (when (and (= kind handle-session) (< index ses-max) (= (aref *ses-used* index) 1))
    (ses-free index))
  nil)

;; the services' state at the reset: the service area (src/os/horizon/service) defines it again
(declaim (notinline services-reset services-drain))
(defun services-reset () nil)
(defun services-drain () nil)

;;; ---- the services that sm has no service for -------------------------------------------------

;; SM gives a program a stand-in for a service that the kit does not have
;; (src/os/horizon/service/sm.lisp), and the stand-in answers each command
;; with success: the program runs on as if it had the service, and the fault
;; that comes is far from the ask (a run of a retail program ended at pc 0
;; with the one line about the service far up the log). SM records each name
;; here, once, in the order the program asked for it, and the summary of the
;; run names them again, however the run ended (NOT-SERVED-SAY, through the
;; kernel's HORIZON-SUMMARY in the machine's MACHINE-SUMMARY).
(defconstant not-served-max 8)                   ; names the end of a run lists
(declaim (type (simple-array (unsigned-byte 64) (8)) *ipc-not-served*)
         (type (unsigned-byte 32) *ipc-nns*)
         (type (unsigned-byte 64) *ipc-nns-past*))
(defparameter *ipc-not-served* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ipc-nns* 0)
(defparameter *ipc-nns-past* 0)  ; asks for a name not on the list once it is full: the line counts them

(defun ipc-not-served-record (w)
  "record W, the name of a service that no service here serves, once, among the first NOT-SERVED-MAX; an ask
   for another name once they are kept is counted in *IPC-NNS-PAST*"
  (declare (type (unsigned-byte 64) w))
  (let ((seen nil))
    (dotimes (i *ipc-nns*)
      (when (= (aref *ipc-not-served* i) w) (setq seen t)))
    (unless seen
      (if (< *ipc-nns* not-served-max)
          (progn (setf (aref *ipc-not-served* *ipc-nns*) w)
                 (setq *ipc-nns* (+ *ipc-nns* 1)))
          (setq *ipc-nns-past* (+ *ipc-nns-past* 1))))
    nil))

(defun not-served-say-name (w)
  "W, a name as sm took it (1 to 8 bytes, NUL-padded): its characters when each is printable ASCII and no
   space or comma, which would blur the list; else the word in hexadecimal, as sm's line at the ask has it"
  (declare (type (unsigned-byte 64) w))
  (let ((plain t))
    (dotimes (i 8)
      (let ((c (ldb (byte 8 (* 8 i)) w)))
        (when (and (/= c 0) (or (< c #x21) (> c #x7E) (= c #x2C))) (setq plain nil))))
    (if plain
        (dotimes (i 8)
          (let ((c (ldb (byte 8 (* 8 i)) w)))
            (when (/= c 0) (host-write-char c))))
        (progn (host-write-string "0x") (host-write-hex w 16))))
  nil)

(defun not-served-say ()
  "the end of a run: name the services the program asked for that the kit does not serve, if it asked for one"
  (when (and (> *ipc-nns* 0) (>= *fmt-verbose* 1))
    (host-write-string "nx: the kit does not serve ")
    (cond ((= *ipc-nns* 1) (host-write-string "this service the program asked for: "))
          (t (host-write-udec *ipc-nns*)
             (host-write-string " of the services the program asked for: ")))
    (dotimes (i *ipc-nns*)
      (when (> i 0) (host-write-string ", "))
      (not-served-say-name (aref *ipc-not-served* i)))
    (when (> *ipc-nns-past* 0)
      (host-write-string ", and ")
      (host-write-udec *ipc-nns-past*)
      (if (= *ipc-nns-past* 1) (host-write-string " more ask") (host-write-string " more asks"))
      (host-write-string " for other services, past the ")
      (host-write-udec not-served-max)
      (host-write-string " this line names"))
    (host-newline))
  nil)

;; the services' timed work (hid's samples) at virtual time NOW, microseconds, which the kernel's run
;; calls between its slices: the service area defines it again
(declaim (notinline services-tick))
(defun services-tick (now)
  (declare (type (unsigned-byte 64) now) (ignorable now))
  nil)

;;; ---- the reset -------------------------------------------------------------------------------

(defun ipc-reset ()
  "no objects, domains or sessions (after kernel-reset, which empties the handle table)"
  (dotimes (i obj-max) (setf (aref *obj-refs* i) 0 (aref *obj-iface* i) 0 (aref *obj-name* i) 0 (aref *obj-data* i) 0))
  (dotimes (d dom-max) (setf (aref *dom-refs* d) 0 (aref *dom-n* d) 0))
  (dotimes (i ses-max) (setf (aref *ses-used* i) 0 (aref *ses-dom* i) 0 (aref *ses-closed* i) 0 (aref *ses-obj* i) 0))
  (setq *ipc-todo* 0 *ipc-unknown* 0 *ipc-nns* 0 *ipc-nns-past* 0)
  (ipc-said-reset)
  (ipc-suspend-reset)
  (services-reset))
