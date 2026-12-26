;;;; object.lisp - the NT objects: the handle table, the kinds, the status codes, the structures' fields.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The system calls (dll/ntdll.lisp, README.md "The Unix boundary") share this file:
;;;;
;;;; - a handle is 4 * (slot + 1) ([MSDOCS-HANDLE]: kernel handles are multiples of 4), the slot one of
;;;;   +OBJ-MAX+; each slot has a kind (+OBJ-...+, 0 free) and a payload, an index the kind's own file
;;;;   gives out (nt/vm.lisp, nt/sync.lisp, nt/file.lisp, nt/reg.lisp, nt/thread.lisp). OBJ-NEW gives a
;;;;   handle, OBJ-KIND and OBJ-PAYLOAD read one, OBJ-CLOSE ends one (OBJ-RELEASE: the kind's file's
;;;;   release of its payload when no other handle names it).
;;;; - the pseudo handles ([WINESRC] include/winternl.h, NtCurrentProcess and its kin): -1 the process,
;;;;   -2 the thread, -4 the process token, -5 the thread token, -6 the effective token.
;;;; - the structures' x64 offsets, [WINESRC] include/winternl.h and include/ntdef.h (facts):
;;;;   UNICODE_STRING (Length 0 u16, MaximumLength 2 u16, Buffer 8), OBJECT_ATTRIBUTES (Length 0,
;;;;   RootDirectory 8, ObjectName 10h, Attributes 18h, SecurityDescriptor 20h), IO_STATUS_BLOCK
;;;;   (Status 0, Information 8), LARGE_INTEGER (8 bytes).
;;;; - guest memory: every address is a guest address below 4 GiB (layout.lisp); multi-byte values are
;;;;   little-endian, MEM-READ and MEM-WRITE with :le.

(in-package :os.win32)

;;; ---- NTSTATUS ([WINESRC] include/ntstatus.h, facts) --------------------------------------------------

(defconstant +status-success+ 0)
(defconstant +status-wait-0+ 0)
(defconstant +status-abandoned-wait-0+ #x80)
(defconstant +status-user-apc+ #xC0)
(defconstant +status-alerted+ #x101)
(defconstant +status-timeout+ #x102)
(defconstant +status-pending+ #x103)
(defconstant +status-object-name-exists+ #x40000000)
(defconstant +status-buffer-overflow+ #x80000005)
(defconstant +status-no-more-files+ #x80000006)
(defconstant +status-no-more-entries+ #x8000001A)
(defconstant +status-unsuccessful+ #xC0000001)
(defconstant +status-invalid-info-class+ #xC0000003)
(defconstant +status-info-length-mismatch+ #xC0000004)
(defconstant +status-access-violation+ #xC0000005)
(defconstant +status-invalid-handle+ #xC0000008)
(defconstant +status-invalid-parameter+ #xC000000D)
(defconstant +status-no-such-file+ #xC000000F)
(defconstant +status-invalid-device-request+ #xC0000010)
(defconstant +status-end-of-file+ #xC0000011)
(defconstant +status-no-memory+ #xC0000017)
(defconstant +status-conflicting-addresses+ #xC0000018)
(defconstant +status-not-mapped-view+ #xC0000019)
(defconstant +status-unable-to-free-vm+ #xC000001A)
(defconstant +status-memory-not-allocated+ #xC00000A0)
(defconstant +status-access-denied+ #xC0000022)
(defconstant +status-buffer-too-small+ #xC0000023)
(defconstant +status-object-type-mismatch+ #xC0000024)
(defconstant +status-object-name-invalid+ #xC0000033)
(defconstant +status-object-name-not-found+ #xC0000034)
(defconstant +status-object-name-collision+ #xC0000035)
(defconstant +status-object-path-invalid+ #xC0000039)
(defconstant +status-object-path-not-found+ #xC000003A)
(defconstant +status-sharing-violation+ #xC0000043)
(defconstant +status-mutant-not-owned+ #xC0000046)
(defconstant +status-semaphore-limit-exceeded+ #xC0000047)
(defconstant +status-invalid-image-format+ #xC000007B)
(defconstant +status-insufficient-resources+ #xC000009A)
(defconstant +status-file-is-a-directory+ #xC00000BA)
(defconstant +status-not-supported+ #xC00000BB)
(defconstant +status-not-a-directory+ #xC0000103)
(defconstant +status-no-token+ #xC000007C)
(defconstant +status-invalid-image-not-mz+ #xC000012F)
(defconstant +status-not-found+ #xC0000225)
;; +status-not-implemented+ (C0000002h) is syscall.lisp's

;;; ---- the handles ---------------------------------------------------------------------------------------

(defconstant +obj-max+ 8192)
(defconstant +obj-event+ 1)
(defconstant +obj-mutant+ 2)
(defconstant +obj-semaphore+ 3)
(defconstant +obj-timer+ 4)
(defconstant +obj-keyed-event+ 5)
(defconstant +obj-iocp+ 6)        ; an I/O completion port
(defconstant +obj-file+ 7)
(defconstant +obj-key+ 8)         ; a registry key
(defconstant +obj-section+ 9)
(defconstant +obj-thread+ 10)
(defconstant +obj-process+ 11)
(defconstant +obj-token+ 12)
(defconstant +obj-directory+ 13)  ; an object directory
(defconstant +obj-symlink+ 14)    ; a symbolic link object
(defconstant +obj-job+ 15)
(defconstant +obj-other+ 16)      ; a kind nothing reads yet: a handle that only closes
(defconstant +obj-pipe+ 17)       ; a named pipe's end (nt/pipe.lisp)

(defconstant +h-process+ #xFFFFFFFFFFFFFFFF)
(defconstant +h-thread+ #xFFFFFFFFFFFFFFFE)
(defconstant +h-process-token+ #xFFFFFFFFFFFFFFFC)
(defconstant +h-thread-token+ #xFFFFFFFFFFFFFFFB)
(defconstant +h-effective-token+ #xFFFFFFFFFFFFFFFA)

(declaim (type (simple-array u8 (#.+obj-max+)) *obj-kind*)
         (type (simple-array u32 (#.+obj-max+)) *obj-payload* *obj-access*)
         (type u32 *obj-hint*))
(defparameter *obj-kind* (make-array +obj-max+ :element-type 'u8 :initial-element 0))
(defparameter *obj-payload* (make-array +obj-max+ :element-type 'u32 :initial-element 0))
(defparameter *obj-access* (make-array +obj-max+ :element-type 'u32 :initial-element 0))
(defparameter *obj-hint* 0)

(defun obj-reset ()
  (dotimes (i +obj-max+) (setf (aref *obj-kind* i) 0 (aref *obj-payload* i) 0 (aref *obj-access* i) 0))
  (setq *obj-hint* 0)
  nil)

(defun obj-slot (h)
  "the slot of handle H, +OBJ-MAX+ when H names none in use"
  (declare (type u64 h))
  (let ((s (- (floor h 4) 1)))
    (if (and (= (logand h 3) 0) (>= h 4) (< s +obj-max+) (/= (aref *obj-kind* s) 0)) (wrap 32 s) +obj-max+)))

(defun obj-new (kind payload access)
  "a new handle to the object (KIND PAYLOAD) with the ACCESS mask -> the handle, 0 when the table is full"
  (declare (type u32 kind payload access))
  (let ((r 0))
    (declare (type u64 r))
    (dotimes (k +obj-max+)
      (let ((s (mod (+ *obj-hint* k) +obj-max+)))
        (when (and (= r 0) (= (aref *obj-kind* s) 0))
          (setf (aref *obj-kind* s) kind (aref *obj-payload* s) payload (aref *obj-access* s) access)
          (setq *obj-hint* (wrap 32 (+ s 1)) r (* 4 (+ s 1))))))
    r))

(defun obj-kind (h)
  "the kind of the object handle H names, 0 when none"
  (declare (type u64 h))
  (let ((s (obj-slot h))) (if (= s +obj-max+) 0 (aref *obj-kind* s))))

(defun obj-payload (h)
  "the payload of the object handle H names (0 when none: check OBJ-KIND first)"
  (declare (type u64 h))
  (let ((s (obj-slot h))) (if (= s +obj-max+) 0 (aref *obj-payload* s))))

(defun obj-refs (kind payload)
  "the count of handles that name (KIND PAYLOAD)"
  (declare (type u32 kind payload))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (s +obj-max+)
      (when (and (= (aref *obj-kind* s) kind) (= (aref *obj-payload* s) payload)) (setq n (+ n 1))))
    n))

(defun obj-close (h)
  "handle H ended; its object released when no other handle names it -> an NTSTATUS"
  (declare (type u64 h))
  (let ((s (obj-slot h)))
    (if (= s +obj-max+)
        +status-invalid-handle+
        (let ((kind (aref *obj-kind* s)) (p (aref *obj-payload* s)))
          (setf (aref *obj-kind* s) 0 (aref *obj-payload* s) 0 (aref *obj-access* s) 0)
          (when (= (obj-refs kind p) 0) (obj-release kind p))
          +status-success+))))

(defun obj-dup (h access)
  "a second handle to the object handle H names -> the handle, 0 when H names none or the table is full"
  (declare (type u64 h) (type u32 access))
  (let ((s (obj-slot h)))
    (if (= s +obj-max+) 0 (obj-new (aref *obj-kind* s) (aref *obj-payload* s) access))))

;; the kinds' files give out their payloads and release them (nt/sync.lisp, nt/file.lisp, nt/reg.lisp,
;; nt/vm.lisp's sections); a kind with nothing to release has none
(defun obj-release (kind payload)
  "the object (KIND PAYLOAD) no handle names any more, released"
  (declare (type u32 kind payload))
  (cond ((or (= kind +obj-event+) (= kind +obj-mutant+) (= kind +obj-semaphore+) (= kind +obj-timer+)
             (= kind +obj-keyed-event+) (= kind +obj-iocp+))
         (sync-release kind payload))
        ((= kind +obj-file+) (file-release payload))
        ((= kind +obj-key+) (key-release payload))
        ((= kind +obj-section+) (section-release payload))
        ((= kind +obj-pipe+) (pipe-release payload))
        (t nil))
  nil)

;;; ---- the structures --------------------------------------------------------------------------------------

(defun ustr-len (us) "a UNICODE_STRING's Length, in bytes" (declare (type u64 us)) (mem-read 16 us :le))
(defun ustr-buf (us) "a UNICODE_STRING's Buffer" (declare (type u64 us)) (mem-read 64 (+ us 8) :le))
(defun oa-root (oa) "OBJECT_ATTRIBUTES' RootDirectory" (declare (type u64 oa)) (mem-read 64 (+ oa 8) :le))
(defun oa-name (oa) "OBJECT_ATTRIBUTES' ObjectName (a UNICODE_STRING's address, 0 none)" (declare (type u64 oa))
  (if (= oa 0) 0 (mem-read 64 (+ oa #x10) :le)))
(defun oa-attributes (oa) (declare (type u64 oa)) (if (= oa 0) 0 (mem-read 32 (+ oa #x18) :le)))

(defun iosb-set (iosb status info)
  "the IO_STATUS_BLOCK at IOSB (none when 0): STATUS and INFORMATION"
  (declare (type u64 iosb info) (type u32 status))
  (when (/= iosb 0)
    (mem-write 64 iosb status :le)
    (mem-write 64 (+ iosb 8) info :le))
  nil)

(defun put-u32 (at v) "a ULONG at AT, when AT is not 0" (declare (type u64 at v)) (when (/= at 0) (mem-write 32 at v :le)) nil)
(defun put-u64 (at v) "a ULONG_PTR, SIZE_T or LARGE_INTEGER at AT, when AT is not 0" (declare (type u64 at v))
  (when (/= at 0) (mem-write 64 at v :le)) nil)

(defun wchar-lower (c)
  "the UTF-16 unit C in lower case (ASCII letters only *(unverified: enough for paths and key names)*)"
  (declare (type u32 c))
  (if (and (>= c 65) (<= c 90)) (+ c 32) c))

(defun wstr-ieq (a alen b blen)
  "ALEN bytes of UTF-16 at A and BLEN at B are the same string, case ignored"
  (declare (type u64 a b) (type u32 alen blen))
  (and (= alen blen)
       (let ((d 0))
         (declare (type u32 d))
         (dotimes (i (floor alen 2))
           (when (/= (wchar-lower (mem-read 16 (+ a (* 2 i)) :le)) (wchar-lower (mem-read 16 (+ b (* 2 i)) :le)))
             (setq d 1)))
         (= d 0))))

(defmacro wstr-literal-ieq (a alen s)
  "ALEN bytes of UTF-16 at A are the ASCII literal S, case ignored"
  (let ((ea (gensym "A")))
    `(let ((,ea ,a))
       (and (= ,alen ,(* 2 (length s)))
            ,@(loop for c across s for k from 0
                    collect `(= (wchar-lower (mem-read 16 (+ ,ea ,(* 2 k)) :le)) ,(char-code (char-downcase c))))))))
