;;;; ldr.lisp - ldr:ro and ro:1: the NRRs a process registers, and the NROs it loads at run time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/ldr.c ([SCARLETNX]; at
;;;; 6954af42: ro_range, ro_register_nrr, ro_unregister_nrr,
;;;; ro_validate_nro, ro_load_nro, ro_unload_nro, ro_session, the six
;;;; commands, ro_destroy) and its results (src/nx/hle/result_codes.inc).
;;;; The order of the checks, the results, the NRR's certification check
;;;; and the maps of the NRR, the NRO and its BSS as code views are
;;;; Horizon's, as Atmosphère's ro has them ([AMS], read for facts only:
;;;; stratosphere/ro/source/impl/ro_service_impl.cpp and ro_nrr_utils.cpp);
;;;; the NRR's layout is [SWITCHBREW] "NRR", the commands "RO services".
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's ldr.swipc first declared it (src/os/horizon/ipc/ifaces.lisp). Each command takes the client's
;;;; process id (IPC's: the process's, +PROCESS-ID+, when the request sends
;;;; one). A session is ldr:ro's (kind 0, User) or ro:1's (kind 1, JitPlugin).
;;;;
;;;;   * RegisterProcessHandle (4), nn::ro's Initialize: a handle that names
;;;;     no process (the pseudo-handle, or GetInfo's), or another process
;;;;     id, InvalidProcess; a session of the process already registered
;;;;     (this one or another), InvalidSession. Then this session is the
;;;;     process's. Each other command needs it: another session, or another
;;;;     process id, InvalidProcess.
;;;;   * RegisterModuleInfo (2), nn::ro's LoadNrr: an address off a page,
;;;;     InvalidAddress; a size of 0, off a page or that wraps, InvalidSize;
;;;;     all RO-NRR-MAX NRRs registered, MaxRegistration (TooManyNrr). The
;;;;     NRR is then mapped as Horizon maps it: a code view (AliasCode, no
;;;;     permission) at a free address, the program's pages Locked with no
;;;;     permission (src/os/horizon/kernel/codemem.lisp, cm-map-code); no
;;;;     free address, or pages that cannot be a view's source,
;;;;     OutOfAddressSpace. Then the header in the view: no "NRR0",
;;;;     InvalidNrrImage; another size than the request's, InvalidSize; a
;;;;     program id that the certification's mask and pattern do not allow
;;;;     ((id & mask) = pattern; on a machine with +NRR-PATTERN-CHECK+ 1),
;;;;     NotAuthorized; another program id than the NPDM's,
;;;;     InvalidNrrImage; another kind than the command's (0 here, the
;;;;     session's for RegisterProcessModuleInfo), InvalidNrrKind; a hash
;;;;     list before the header's end or past the NRR's, InvalidNrrImage (a
;;;;     check of ScarletNX's: the console reads the list in its own view).
;;;;     A refused NRR is unmapped. The signatures, and the key generation
;;;;     that chooses their key, are not checked: xspe has no key of the
;;;;     console's, as ScarletNX and Eden have none.
;;;;   * RegisterProcessModuleInfo (10): RegisterModuleInfo's with the
;;;;     session's kind, after the check of its process handle
;;;;     (InvalidProcess).
;;;;   * UnregisterModuleInfo (3): an address off a page, InvalidAddress; no
;;;;     NRR registered from it, NotRegistered. Its view goes and the
;;;;     program's pages are RW again.
;;;;   * MapManualLoadModuleMemory (0), nn::ro's LoadModule: the NRO's
;;;;     address off a page, InvalidAddress; its size 0, off a page or
;;;;     wrapping, InvalidSize; the BSS's address off a page, InvalidAddress;
;;;;     its size off a page or wrapping (0 is a BSS of none), InvalidSize;
;;;;     the two sizes' sum wrapping, InvalidSize; all RO-NRO-MAX NROs
;;;;     loaded, TooManyNro. Then the NRO and its BSS are code views, one
;;;;     after the other at the lowest free address (cm-find-free: a guard
;;;;     page on either side, as ScarletNX's code_find_nl; the console
;;;;     chooses a random one), or OutOfAddressSpace. Then the image in the
;;;;     view (Switchbrew "NRO"): no "NRO0", a compressed one (the flag at
;;;;     0x1C, bit 1), a segment's or the BSS's size off a page, an image size
;;;;     (0x18) other than the request's, a BSS size (0x38) other than the
;;;;     request's, the segments out of order, the text not at 0, the
;;;;     segments not one after the other, or the data's end not the image's,
;;;;     InvalidNroImage; its SHA-256 in no registered NRR, NotAuthorized; its
;;;;     module id (0x40, 32 bytes) a loaded NRO's, NroAlreadyLoaded. A
;;;;     refused NRO is unmapped. Then the text is RX, the read-only data R,
;;;;     the data and the BSS RW (AliasCodeData), and the reply gives the
;;;;     address. The program's own loader (nn::ro) then relocates it and
;;;;     runs its constructors, as on the console.
;;;;   * UnmapManualLoadModuleMemory (1): an address off a page,
;;;;     InvalidAddress; no NRO loaded there, NotLoaded. The views go, their
;;;;     bytes back to the program's pages, which are RW again.
;;;;
;;;; The code of a loaded NRO runs as a boot module's runs: the interpreter
;;;; reads the wide space, and the recompiler (src/rec/a64x86.lisp)
;;;; translates a block at its first run, by its address. An unload tells
;;;; the kernel that the code went (OS-CODE-GONE): the recompiler drops its
;;;; blocks before the next run, so a later NRO at the same address runs its
;;;; own code. Each loaded NRO is a row of the module table too
;;;; (MODULE-PLACE), named "nro", so that a trace names an address in it
;;;; (SAY-MODULE-AT); with the table full (+MAX-MODULES+) the NRO loads with
;;;; no row, and the log says so once. A session's close (its object's last
;;;; reference) unloads its NROs and NRRs, as ro does at a process's end.
;;;;
;;;; Not done yet: the NROs of the console's compressed form (a later
;;;; firmware's), ro:dmnt, and ldr:ro's own loads that ScarletNX's runtime
;;;; makes (ldr_own_*).

(in-package :os.horizon.service)

;;; ---- the results (module 22, RO; [SCARLETNX] result_codes.inc, [SWITCHBREW] "Error codes") ----

(defconstant rc-ro-out-of-address-space #x416)   ; 22-2 OutOfAddressSpace
(defconstant rc-ro-nro-already-loaded #x616)     ; 22-3 NroAlreadyLoaded
(defconstant rc-ro-invalid-nro-image #x816)      ; 22-4 InvalidNroImage
(defconstant rc-ro-invalid-nrr-image #xC16)      ; 22-6 InvalidNrrImage
(defconstant rc-ro-too-many-nro #xE16)           ; 22-7 TooManyNro
(defconstant rc-ro-max-registration #x1016)      ; 22-8 MaxRegistration (TooManyNrr)
(defconstant rc-ro-not-authorized #x1216)        ; 22-9 NotAuthorized
(defconstant rc-ro-invalid-nrr-kind #x1416)      ; 22-10 InvalidNrrKind
(defconstant rc-ro-invalid-address #x80216)      ; 22-1025 InvalidAddress
(defconstant rc-ro-invalid-size #x80416)         ; 22-1026 InvalidSize
(defconstant rc-ro-not-loaded #x80816)           ; 22-1028 NotLoaded
(defconstant rc-ro-not-registered #x80A16)       ; 22-1029 NotRegistered
(defconstant rc-ro-invalid-session #x80C16)      ; 22-1030 InvalidSession
(defconstant rc-ro-invalid-process #x80E16)      ; 22-1031 InvalidProcess

;;; ---- the state -------------------------------------------------------------------------------------

(defconstant ro-nrr-max 64)      ; the NRRs and the NROs of a process ([AMS]: 0x40 each, as ScarletNX's RO_LIMIT)
(defconstant ro-nro-max 64)
(defconstant ro-name-ro1 #x313A6F72)  ; "ro:1", as sm reads it: a session of kind 1 (JitPlugin)

(declaim (type (simple-array (unsigned-byte 64) (64)) *nrr-src* *nrr-map* *nrr-size*
               *nro-base* *nro-src* *nro-size* *nro-bss* *nro-bss-size*)
         (type (simple-array (unsigned-byte 32) (64)) *nro-row*)
         (type (simple-array (unsigned-byte 32) (8)) *ro-hash*)
         (type (unsigned-byte 32) *ro-owner* *ro-said*)
         (type (unsigned-byte 64) *ro-name* *ro-loaded*))
(defparameter *nrr-src* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))  ; the program's address
(defparameter *nrr-map* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))  ; its view, 0: free
(defparameter *nrr-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nro-base* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)) ; its view, 0: free
(defparameter *nro-src* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nro-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nro-bss* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nro-bss-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nro-row* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0)) ; module row + 1, 0 none
(defparameter *ro-hash* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))  ; the last NRO's SHA-256
(defparameter *ro-owner* 0)      ; the object of the process's session + 1, 0: none registered
(defparameter *ro-said* 0)       ; 1 once the log says that an NRO has no row of the module table
(defparameter *ro-name* 0)       ; "nro", staged: the module table's name of an NRO
(defparameter *ro-loaded* 0)     ; the address of the NRO that ro-nro-load mapped last

(defun ldr-reset ()
  (dotimes (i ro-nrr-max) (setf (aref *nrr-src* i) 0 (aref *nrr-map* i) 0 (aref *nrr-size* i) 0))
  (dotimes (i ro-nro-max)
    (setf (aref *nro-base* i) 0 (aref *nro-src* i) 0 (aref *nro-size* i) 0 (aref *nro-bss* i) 0
          (aref *nro-bss-size* i) 0 (aref *nro-row* i) 0))
  (setq *ro-owner* 0 *ro-said* 0 *ro-name* (stage-alloc 4))
  (mem-write 8 *ro-name* 110) (mem-write 8 (+ *ro-name* 1) 114) (mem-write 8 (+ *ro-name* 2) 111) ; "nro"
  nil)

;;; ---- checks ----------------------------------------------------------------------------------------

(defun ro-range (a size nonzero)
  "the checks of a page range (ro_range): A off a page, InvalidAddress; SIZE 0 (when NONZERO is 1), off a page or
   wrapping, InvalidSize -> the result"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 8) nonzero))
  (cond ((/= (logand a #xFFF) 0) rc-ro-invalid-address)
        ((or (and (= nonzero 1) (= size 0)) (/= (logand size #xFFF) 0) (> size (wrap 64 (lognot a))))
         rc-ro-invalid-size)
        (t rc-ok)))

(defun ro-session (self pid)
  "the commands' check: the process's id, and its registered session -> the result"
  (declare (type (unsigned-byte 32) self) (type (unsigned-byte 64) pid))
  (if (and (= pid +process-id+) (= *ro-owner* (+ self 1))) rc-ok rc-ro-invalid-process))

(defun ro-kind (self)
  "the NRR kind of SELF's session: 1 (JitPlugin) for ro:1, 0 (User) for ldr:ro"
  (declare (type (unsigned-byte 32) self))
  (if (= (aref *obj-name* self) ro-name-ro1) 1 0))

(defun ro-map (dst src size)
  "a code view of [SRC, SRC + SIZE) at DST for ldr:ro: a kernel's refusal is OutOfAddressSpace, as ro's search for
   an address ends -> the result"
  (declare (type (unsigned-byte 64) dst src size))
  (if (= (cm-map-code dst src size) rc-ok) rc-ok rc-ro-out-of-address-space))

;;; ---- NRRs ------------------------------------------------------------------------------------------

(defun ro-nrr-check (v size kind)
  "the NRR's header in its view at V (ValidateNrr, the checks this kit can make) -> the result"
  (declare (type (unsigned-byte 64) v size) (type (unsigned-byte 32) kind))
  (let* ((at +nrr-size-at+) (id (wr64 (- (+ v at) 8))) (off (wr32 (+ v at 8))) (count (wr32 (+ v at 12))))
    (declare (type (unsigned-byte 64) at id off count))
    (cond ((/= (wr32 v) #x3052524E) rc-ro-invalid-nrr-image)                            ; "NRR0"
          ((/= (wr32 (+ v at)) size) rc-ro-invalid-size)
          ((and (= +nrr-pattern-check+ 1) (/= (logand id (wr64 (+ v #x10))) (wr64 (+ v #x18))))
           rc-ro-not-authorized)
          ((/= id *npdm-title*) rc-ro-invalid-nrr-image)
          ((/= (wr8 (+ v at 4)) kind) rc-ro-invalid-nrr-kind)
          ((or (< off +nrr-header-size+) (> off size) (> count (floor (- size off) 32))) rc-ro-invalid-nrr-image)
          (t rc-ok))))

(defun ro-nrr-register (a size kind)
  "RegisterModuleInfo's work after the session's check -> the result"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) kind))
  (let ((r (ro-range a size 1))
        (k (dotimes (i ro-nrr-max ro-nrr-max) (when (= (aref *nrr-map* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) r k))
    (cond ((/= r rc-ok) r)
          ((= k ro-nrr-max) rc-ro-max-registration)
          (t
           (let ((v (cm-find-free size)))
             (declare (type (unsigned-byte 64) v))
             (cond ((= v 0) rc-ro-out-of-address-space)
                   ((/= (ro-map v a size) rc-ok) rc-ro-out-of-address-space)
                   (t
                    (let ((c (ro-nrr-check v size kind)))
                      (declare (type (unsigned-byte 32) c))
                      (if (/= c rc-ok)
                          (progn (cm-unmap-code v a size) c)
                          (progn (setf (aref *nrr-src* k) a (aref *nrr-map* k) v (aref *nrr-size* k) size)
                                 rc-ok))))))))))

(defun ro-nrr-drop (k)
  "NRR K's view goes -> the unmap's result"
  (declare (type (unsigned-byte 32) k))
  (let ((r (cm-unmap-code (aref *nrr-map* k) (aref *nrr-src* k) (aref *nrr-size* k))))
    (declare (type (unsigned-byte 32) r))
    (setf (aref *nrr-src* k) 0 (aref *nrr-map* k) 0 (aref *nrr-size* k) 0)
    r))

(defun ro-nrr-unregister (a)
  (declare (type (unsigned-byte 64) a))
  (if (/= (logand a #xFFF) 0)
      rc-ro-invalid-address
      (let ((k (dotimes (i ro-nrr-max ro-nrr-max)
                 (when (and (/= (aref *nrr-map* i) 0) (= (aref *nrr-src* i) a)) (return i)))))
        (declare (type (unsigned-byte 32) k))
        (if (= k ro-nrr-max) rc-ro-not-registered (ro-nrr-drop k)))))

;;; ---- the SHA-256 of an image in the wide space -----------------------------------------------------

(defun ro-sha256 (a n)
  "the SHA-256 of the N bytes at wide A into *RO-HASH*: each block staged, then lib's compression"
  (declare (type (unsigned-byte 64) a n))
  (let* ((h *ro-hash*) (top *stage-top*) (buf (stage-alloc 128)) (whole (floor n 64)) (left (- n (* 64 whole)))
         (blocks (if (< left 56) 1 2)))
    (declare (type (unsigned-byte 32) top buf) (type (unsigned-byte 64) whole left blocks))
    (sha256-init h)
    (dotimes (b whole)
      (dotimes (i 64) (mem-write 8 (+ buf i) (wr8 (+ a (* 64 b) i))))
      (sha256-block h buf))
    (dotimes (i 128) (mem-write 8 (+ buf i) 0))
    (dotimes (i left) (mem-write 8 (+ buf i) (wr8 (+ a (* 64 whole) i))))
    (mem-write 8 (+ buf left) #x80)
    (dotimes (i 8) (mem-write 8 (- (+ buf (* 64 blocks)) 1 i) (ldb (byte 8 (* 8 i)) (wrap 64 (* 8 n)))))
    (dotimes (b blocks) (sha256-block h (+ buf (* 64 b))))
    (setq *stage-top* top)
    nil))

(defun ro-hash-at-p (e)
  "the 32 bytes at wide E are *RO-HASH*"
  (declare (type (unsigned-byte 64) e))
  (let ((ok 1))
    (declare (type (unsigned-byte 8) ok))
    (dotimes (i 8)
      (dotimes (k 4)
        (when (/= (wr8 (+ e (* 4 i) k)) (ldb (byte 8 (- 24 (* 8 k))) (aref *ro-hash* i))) (setq ok 0))))
    (= ok 1)))

(defun ro-authorized-p ()
  "*RO-HASH* is in the hash list of a registered NRR"
  (let ((found 0))
    (declare (type (unsigned-byte 8) found))
    (dotimes (k ro-nrr-max)
      (let ((v (aref *nrr-map* k)))
        (declare (type (unsigned-byte 64) v))
        (when (and (= found 0) (/= v 0))
          (let ((off (wr32 (+ v +nrr-size-at+ 8))) (count (wr32 (+ v +nrr-size-at+ 12))))
            (declare (type (unsigned-byte 32) off count))
            (dotimes (j count)
              (when (and (= found 0) (ro-hash-at-p (+ v off (* 32 j)))) (setq found 1)))))))
    (= found 1)))

;;; ---- NROs ------------------------------------------------------------------------------------------

(defun ro-loaded-p (v)
  "a loaded NRO has the module id (0x40, 32 bytes) of the image at V"
  (declare (type (unsigned-byte 64) v))
  (let ((found 0))
    (declare (type (unsigned-byte 8) found))
    (dotimes (i ro-nro-max)
      (let ((b (aref *nro-base* i)) (same 1))
        (declare (type (unsigned-byte 64) b) (type (unsigned-byte 8) same))
        (when (/= b 0)
          (dotimes (k 4) (when (/= (wr64 (+ b #x40 (* 8 k))) (wr64 (+ v #x40 (* 8 k)))) (setq same 0)))
          (when (= same 1) (setq found 1)))))
    (= found 1)))

(defun ro-nro-check (v size bss-size)
  "the NRO's image in its view at V (ValidateNro, the uncompressed form) -> the result"
  (declare (type (unsigned-byte 64) v size bss-size))
  (let ((text-off (wr32 (+ v #x20))) (text (wr32 (+ v #x24))) (ro-off (wr32 (+ v #x28))) (ro (wr32 (+ v #x2C)))
        (data-off (wr32 (+ v #x30))) (data (wr32 (+ v #x34))) (bss (wr32 (+ v #x38))))
    (declare (type (unsigned-byte 64) text-off text ro-off ro data-off data bss))
    (cond ((or (/= (wr32 (+ v #x10)) #x304F524E)                                          ; "NRO0"
               (logbitp 1 (wr32 (+ v #x1C)))
               (/= (logand (logior text ro data bss) #xFFF) 0)
               (/= (wr32 (+ v #x18)) size) (/= bss bss-size)
               (> text-off ro-off) (> ro-off data-off) (/= text-off 0)
               (/= (+ text-off text) ro-off) (/= (+ ro-off ro) data-off) (/= (+ data-off data) size))
           rc-ro-invalid-nro-image)
          ((progn (ro-sha256 v size) (not (ro-authorized-p))) rc-ro-not-authorized)
          ((ro-loaded-p v) rc-ro-nro-already-loaded)
          (t rc-ok))))

(defun ro-nro-unmap (base src size bss bss-size)
  "the NRO's views go (the BSS's first) -> the first failure's result, or 0"
  (declare (type (unsigned-byte 64) base src size bss bss-size))
  (let ((r (if (= bss-size 0) rc-ok (cm-unmap-code (+ base size) bss bss-size))))
    (declare (type (unsigned-byte 32) r))
    (let ((r2 (cm-unmap-code base src size)))
      (declare (type (unsigned-byte 32) r2))
      (if (/= r rc-ok) r r2))))

(defun ro-nro-load (self src size bss bss-size)
  "MapManualLoadModuleMemory's work after the session's check -> (the result, the address in *RO-LOADED*)"
  (declare (type (unsigned-byte 32) self) (type (unsigned-byte 64) src size bss bss-size) (ignorable self))
  (let ((r (ro-range src size 1)) (rb (ro-range bss bss-size 0))
        (k (dotimes (i ro-nro-max ro-nro-max) (when (= (aref *nro-base* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) r rb k))
    (cond ((/= r rc-ok) r)
          ((/= rb rc-ok) rb)
          ((> bss-size (wrap 64 (lognot size))) rc-ro-invalid-size)
          ((= k ro-nro-max) rc-ro-too-many-nro)
          (t
           (let ((v (cm-find-free (+ size bss-size))))
             (declare (type (unsigned-byte 64) v))
             (cond ((= v 0) rc-ro-out-of-address-space)
                   ((/= (ro-map v src size) rc-ok) rc-ro-out-of-address-space)
                   ((and (/= bss-size 0) (/= (ro-map (+ v size) bss bss-size) rc-ok))
                    (cm-unmap-code v src size)
                    rc-ro-out-of-address-space)
                   (t (ro-nro-place k v src size bss bss-size))))))))

(defun ro-nro-place (k v src size bss bss-size)
  "the NRO mapped at V: its checks, its segments' permissions, then slot K and a row of the module table -> the
   result"
  (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) v src size bss bss-size))
  (let ((c (ro-nro-check v size bss-size)))
    (declare (type (unsigned-byte 32) c))
    (when (= c rc-ok)
      (let ((text (wr32 (+ v #x24))) (ro (wr32 (+ v #x2C))))
        (declare (type (unsigned-byte 64) text ro))
        (setq c (cm-set-code-perm v text perm-rx))
        (when (and (= c rc-ok) (/= ro 0)) (setq c (cm-set-code-perm (+ v text) ro perm-r)))
        (when (and (= c rc-ok) (> (+ size bss-size) (+ text ro)))
          (setq c (cm-set-code-perm (+ v text ro) (- (+ size bss-size) (+ text ro)) perm-rw)))))
    (if (/= c rc-ok)
        (progn (ro-nro-unmap v src size bss bss-size) c)
        (let ((row (module-place +mod-nro+ *ro-name* 3 v (+ size bss-size))))
          (when (< row 0)
            (when (= *ro-said* 0)
              (setq *ro-said* 1)
              (say 0 "nx: ldr:ro: the module table is full (" (udec +max-modules+)
                   " rows): an NRO loads with no row, and a trace names no address in it")))
          (setf (aref *nro-base* k) v (aref *nro-src* k) src (aref *nro-size* k) size (aref *nro-bss* k) bss
                (aref *nro-bss-size* k) bss-size (aref *nro-row* k) (if (< row 0) 0 (wrap 32 (+ row 1))))
          (setq *ro-loaded* v)
          (say 1 "nx: ldr:ro: an NRO of " (hex size 1) " bytes and a BSS of " (hex bss-size 1) " at " (hex v 10))
          rc-ok))))

(defun ro-nro-drop (k)
  "NRO K's views and row go, and its code (OS-CODE-GONE) -> the unmap's result"
  (declare (type (unsigned-byte 32) k))
  (let* ((base (aref *nro-base* k)) (size (aref *nro-size* k)) (bss-size (aref *nro-bss-size* k))
         (r (ro-nro-unmap base (aref *nro-src* k) size (aref *nro-bss* k) bss-size)))
    (declare (type (unsigned-byte 64) base size bss-size) (type (unsigned-byte 32) r))
    (os-code-gone base (+ size bss-size))
    (when (/= (aref *nro-row* k) 0) (module-clear (- (aref *nro-row* k) 1)))
    (setf (aref *nro-base* k) 0 (aref *nro-src* k) 0 (aref *nro-size* k) 0 (aref *nro-bss* k) 0
          (aref *nro-bss-size* k) 0 (aref *nro-row* k) 0)
    r))

(defun ro-nro-unload (a)
  (declare (type (unsigned-byte 64) a))
  (if (/= (logand a #xFFF) 0)
      rc-ro-invalid-address
      (let ((k (dotimes (i ro-nro-max ro-nro-max) (when (and (/= a 0) (= (aref *nro-base* i) a)) (return i)))))
        (declare (type (unsigned-byte 32) k))
        (if (= k ro-nro-max) rc-ro-not-loaded (ro-nro-drop k)))))

;;; ---- the interface ---------------------------------------------------------------------------------

(defipc-command "nn::ro::detail::IRoInterface" 0 "MapManualLoadModuleMemory"
  :args ((pid pid) (nro-address u64) (nro-size u64) (bss-address u64) (bss-size u64))
  :outs ((address u64))
  (let ((r (ro-session self pid)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (setq r (ro-nro-load self nro-address nro-size bss-address bss-size))
      (when (= r rc-ok) (setq address *ro-loaded*)))
    r))

(defipc-command "nn::ro::detail::IRoInterface" 1 "UnmapManualLoadModuleMemory"
  :args ((pid pid) (nro-address u64))
  (let ((r (ro-session self pid)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (ro-nro-unload nro-address))))

(defipc-command "nn::ro::detail::IRoInterface" 2 "RegisterModuleInfo"
  :args ((pid pid) (nrr-address u64) (nrr-size u64))
  (let ((r (ro-session self pid)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (ro-nrr-register nrr-address nrr-size 0))))

(defipc-command "nn::ro::detail::IRoInterface" 3 "UnregisterModuleInfo"
  :args ((pid pid) (nrr-address u64))
  (let ((r (ro-session self pid)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (ro-nrr-unregister nrr-address))))

(defipc-command "nn::ro::detail::IRoInterface" 4 "RegisterProcessHandle"
  :args ((pid pid))
  :handles ((process copy))
  (cond ((or (not (info-process-handle-p process)) (/= pid +process-id+)) rc-ro-invalid-process)
        ((/= *ro-owner* 0) rc-ro-invalid-session)
        (t (setq *ro-owner* (+ self 1)) rc-ok)))

(defipc-command "nn::ro::detail::IRoInterface" 10 "RegisterProcessModuleInfo"
  :args ((pid pid) (nrr-address u64) (nrr-size u64))
  :handles ((process copy))
  (let ((r (ro-session self pid)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (info-process-handle-p process)) rc-ro-invalid-process)
          (t (ro-nrr-register nrr-address nrr-size (ro-kind self))))))

(defun ldr-obj-freed (o)
  "the process's session goes: its NROs and NRRs go with it"
  (declare (type (unsigned-byte 32) o))
  (when (= *ro-owner* (+ o 1))
    (dotimes (k ro-nro-max) (unless (= (aref *nro-base* k) 0) (ro-nro-drop k)))
    (dotimes (k ro-nrr-max) (unless (= (aref *nrr-map* k) 0) (ro-nrr-drop k)))
    (setq *ro-owner* 0))
  nil)

;;; ---- promoted ldr family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 64) *ldr-arg-size*)
  (type (unsigned-byte 8) *ldrpm-verify*)
  (type (unsigned-byte 32) *ldr-create-proc-ev*)
)

(defparameter *ldr-arg-size* 0)
(defparameter *ldrpm-verify* 1)
(defparameter *ldr-create-proc-ev* event-max)

(defun ldr-extra-reset ()
  "reset ldr batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *ldr-arg-size* 0 *ldrpm-verify* 1 *ldr-create-proc-ev* event-max)
  nil)

(defmacro ldr-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 0 "SetProgramArgument2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *ldr-arg-size* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 1 "FlushArguments2"
  (setq *ldr-arg-size* 0) rc-ok)

(defipc-command "nn::ldr::detail::IDebugMonitorInterface" 2 "GetProcessModuleInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 2 "PinProgram"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 1) rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 3 "UnpinProgram"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 4 "SetEnabledProgramVerification"
  :args ((in-raw (bytes #x1 1)))
  (setq *ldrpm-verify* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::ldr::detail::IShellInterface" 0 "SetProgramArgument"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *ldr-arg-size* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldr::detail::IShellInterface" 1 "FlushArguments"
  (setq *ldr-arg-size* 0) rc-ok)

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 0 "CreateProcess"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ldr-give-event *ldr-create-proc-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 1 "GetProgramInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)
