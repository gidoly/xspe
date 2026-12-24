;;;; msg.lisp - GNU Mach's messages on a 64-bit machine: the header, a type before each item, and MIG's replies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The layout is [GNUMACH]'s include/mach/message.h under __LP64__, checked against [MIG]'s stubs:
;;;;   0 msgh_bits  4 msgh_size  8 msgh_remote_port  16 msgh_local_port  24 msgh_seqno  28 msgh_id   32 bytes
;;;; then for each item a type of 8 bytes (name:8, size:16, unused:5, inline:1, longform:1, deallocate:1, then the
;;;; number of elements, 32 bits) and its data, to a multiple of 8 bytes; an item that is not inline is the address
;;;; of its data, 8 bytes. A port's name is 32 bits in a field of 64.

(in-package :os.hurd)

(defconstant +msg-header+ 32)
(defconstant +type-inline+ #x20000000)
(defconstant +type-long+ #x40000000)
(defconstant +inline-most+ 2048 "MIG sends at most this much of an array inline")

(defun msg-r32 (ea)
  (declare (type u32 ea))
  (mem-read 32 ea :le))

(defun msg-w32 (ea v)
  (declare (type u32 ea v))
  (mem-write 32 ea v :le))

(defun msg-r64 (ea)
  (declare (type u32 ea))
  (mem-read 64 ea :le))

(defun msg-w64 (ea v)
  (declare (type u32 ea) (type u64 v))
  (mem-write 64 ea v :le))

(defun msg-align (n)
  (declare (type u32 n))
  (logand (wrap 32 (+ n 7)) #xFFFFFFF8))

(defun msg-type-word (name bits flags)
  (declare (type u32 name bits flags))
  (wrap 32 (logior name (ash bits 8) flags)))

(defun msg-put-type (ea name bits number flags)
  (declare (type u32 ea name bits number flags))
  (msg-w32 ea (msg-type-word name bits flags))
  (msg-w32 (wrap 32 (+ ea 4)) number))

;; a reply's header: it arrives on the port LOCAL, by the send-once right (18) that the request made
(defun msg-reply-header (msg size local id complex)
  (declare (type u32 msg size local id complex))
  (msg-w32 msg (wrap 32 (logior (ash 18 8) (if (/= complex 0) #x80000000 0))))
  (msg-w32 (wrap 32 (+ msg 4)) size)
  (msg-w64 (wrap 32 (+ msg 8)) 0)
  (msg-w64 (wrap 32 (+ msg 16)) local)
  (msg-w32 (wrap 32 (+ msg 24)) 0)
  (msg-w32 (wrap 32 (+ msg 28)) id))

;; RetCode, the first item of every reply: an int and its padding
(defun msg-reply-code (msg code)
  (declare (type u32 msg code))
  (msg-put-type (wrap 32 (+ msg +msg-header+)) 2 32 1 +type-inline+)
  (msg-w32 (wrap 32 (+ msg 40)) code)
  (msg-w32 (wrap 32 (+ msg 44)) 0))
