;;;; vm.lisp - the virtual memory and the sections of the process.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The region table: every reserved or committed range of the process, sorted by base. An entry is a
;;;; run of pages with one state, protection, type and allocation; a range no entry names is free.
;;;; vm-alloc, NtAllocateVirtualMemory and the views of NtMapViewOfSection give out addresses in
;;;; [+VM-LO+ (14B00000h), FFFF0000h), 64 KiB aligned ([WINESRC] dlls/ntdll/unix/virtual.c, the allocator's
;;;; granularity: facts only). The images stay where the loader put them (nt/process.lisp), and the
;;;; fixed areas of layout.lisp are entries too (vm-layout-init), so that a query, a protect and a
;;;; read see them.
;;;;
;;;; Sections (the kind +OBJ-SECTION+, the payload the slot of *SEC-KIND*):
;;;; - an anonymous section and a file section keep a backing region (vm-alloc). A file section reads
;;;;   its file into it (host-file-read). A view is a private copy of the backing bytes: the core's
;;;;   memory has no aliasing, so a write through one view does not reach another view, the backing or
;;;;   the file. This is a gap, said once (vm-say-once 20).
;;;; - an image section names a module: the module of the same file name when one is loaded, else a new
;;;;   one (load-image). Its base and size are the module's. It maps one time (STATUS_IMAGE_ALREADY_LOADED).
;;;; - named sections are refused at creation (a gap, said once); an open by name finds none.
;;;;
;;;; The file names' scratch is +BUF-BASE+ + 20000h to 2FFFFh (layout.lisp).

(in-package :os.win32)

;;; ---- constants -------------------------------------------------------------------------------------
;;; [WINESRC] include/winnt.h, include/winternl.h, include/ntstatus.h (facts)

(defconstant +vm-lo+ (+ +gdi-table-base+ +gdi-area-max+)
  "the lowest address the allocator gives out: above the fixed areas of layout.lisp, packed low as the PS4's
   are (the images, the stacks, the TEBs and PEB, the kernel data, the API-set map). The staging area and
   KUSER_SHARED_DATA are fixed entries of the table, so the gap search steps over them")
(defconstant +vm-top+ (if (mem-wide-p) (ash 1 +mem-wide-bits+) #x100000000)
  "the end of the guest's space: the wide guest memory's 512 GiB in a build with it (the switch mem-wide,
   src/core/mem.lisp; src/sys/win32/machine.cmake turns it on), else the flat 4 GiB")
(defconstant +vm-hi+ (- +vm-top+ #x10000)
  "the end of the allocator's range (not given out): the space but its last 64 KiB, as a Windows process's last
   64 KiB below its top are not given ([WINESRC] dlls/ntdll/unix/virtual.c, user_space_limit, facts). A Windows x64
   process's own top is 7FFFFFFEFFFFh; 512 GiB is what this build's guest memory holds")
(defconstant +vm-flat-hi+ #xFFFF0000 "the allocator's top in the flat 4 GiB (the physical pages sysinfo.lisp reports)")
(defconstant +vm-gran+ #x10000 "the allocation granularity")
(defconstant +vm-page+ #x1000)
(defconstant +vm-max+ 1024 "the region table's entries")
(defconstant +sec-max+ 256 "the sections")
(defconstant +vm-none+ #xFFFFFFFF "no slot, no module")
(defconstant +vm-scratch+ (+ +buf-base+ #x20000) "the file names' scratch, 64 KiB")

;; the states (MEM_COMMIT, MEM_RESERVE, MEM_FREE) and the types (MEM_PRIVATE, MEM_MAPPED, MEM_IMAGE)
(defconstant +vm-committed+ #x1000)
(defconstant +vm-reserved+ #x2000)
(defconstant +vm-free+ #x10000)
(defconstant +vm-private+ #x20000)
(defconstant +vm-mapped+ #x40000)
(defconstant +vm-image+ #x1000000 "MEM_IMAGE, the bit SEC_IMAGE has too")
;; the allocation types (MEM_COMMIT and the rest)
(defconstant +vm-commit-flag+ #x1000)
(defconstant +vm-reserve-flag+ #x2000)
(defconstant +vm-decommit-flag+ #x4000)
(defconstant +vm-release-flag+ #x8000)
(defconstant +vm-reset-flag+ #x80000)
(defconstant +vm-top-down-flag+ #x100000)
(defconstant +vm-write-watch-flag+ #x200000)
;; the section flags
(defconstant +vm-sec-file+ #x800000)
;; a view's source: the file of a file section, or an anonymous section
(defconstant +vm-src-file+ 1)
(defconstant +vm-src-anon+ 2)

;; the statuses object.lisp does not name ([WINESRC] include/ntstatus.h)
(defconstant +status-invalid-page-protection+ #xC0000045)
(defconstant +status-invalid-address+ #xC0000141)
(defconstant +status-partial-copy+ #x8000000D)
(defconstant +status-image-already-loaded+ #xC000010E)
(defconstant +status-mapped-alignment+ #xC0000220)
(defconstant +status-section-not-extended+ #xC0000087)
(defconstant +status-not-same-device+ #xC00000D4)
(defconstant +status-invalid-view-size+ #xC000001F)
(defconstant +status-not-committed+ #xC000002D)
(defconstant +status-free-vm-not-at-base+ #xC000009F)
(defconstant +status-invalid-parameter-3+ #xC00000F1)
(defconstant +status-section-not-image+ #xC0000049)
(defconstant +status-mapped-file-size-zero+ #xC000011E)
(defconstant +status-invalid-file-for-section+ #xC0000020)
(defconstant +vm-not-implemented+ #xC0000002 "STATUS_NOT_IMPLEMENTED (syscall.lisp loads after this file)")

;;; ---- the tables ------------------------------------------------------------------------------------

(declaim (type (simple-array u64 (#.+vm-max+)) *vm-base* *vm-size* *vm-alloc*)
         (type (simple-array u32 (#.+vm-max+)) *vm-state* *vm-prot* *vm-aprot* *vm-type* *vm-src* *vm-sec*)
         (type u32 *vm-n*)
         (type (simple-array u8 (64)) *vm-said*)
         (type (simple-array u8 (#.+sec-max+)) *sec-kind*)
         (type (simple-array u64 (#.+sec-max+)) *sec-base* *sec-size* *sec-fsize*)
         (type (simple-array u32 (#.+sec-max+)) *sec-mod* *sec-flags* *sec-prot* *sec-views*))
(defparameter *vm-base* (make-array +vm-max+ :element-type 'u64 :initial-element 0))     ; the entry's base
(defparameter *vm-size* (make-array +vm-max+ :element-type 'u64 :initial-element 0))     ; its size, pages
(defparameter *vm-alloc* (make-array +vm-max+ :element-type 'u64 :initial-element 0))    ; AllocationBase
(defparameter *vm-state* (make-array +vm-max+ :element-type 'u32 :initial-element 0))    ; MEM_COMMIT, MEM_RESERVE
(defparameter *vm-prot* (make-array +vm-max+ :element-type 'u32 :initial-element 0))     ; Protect (0 reserved)
(defparameter *vm-aprot* (make-array +vm-max+ :element-type 'u32 :initial-element 0))    ; AllocationProtect
(defparameter *vm-type* (make-array +vm-max+ :element-type 'u32 :initial-element 0))     ; the MEM_ type
(defparameter *vm-src* (make-array +vm-max+ :element-type 'u32 :initial-element 0))      ; a view's source
(defparameter *vm-sec* (make-array +vm-max+ :element-type 'u32 :initial-element 0))      ; a view's section
(defparameter *vm-n* 0)
(defparameter *vm-said* (make-array 64 :element-type 'u8 :initial-element 0))            ; the messages said
;; the sections: kind 0 free, 1 anonymous, 2 file, 3 image (its module *sec-mod*). For an image, *sec-views*
;; is 1 once a view of it is mapped; for the others it counts the views.
(defparameter *sec-kind* (make-array +sec-max+ :element-type 'u8 :initial-element 0))
(defparameter *sec-base* (make-array +sec-max+ :element-type 'u64 :initial-element 0))  ; the backing region
(defparameter *sec-size* (make-array +sec-max+ :element-type 'u64 :initial-element 0))  ; the section's size
(defparameter *sec-fsize* (make-array +sec-max+ :element-type 'u64 :initial-element 0)) ; its file's size
(defparameter *sec-mod* (make-array +sec-max+ :element-type 'u32 :initial-element 0))
(defparameter *sec-flags* (make-array +sec-max+ :element-type 'u32 :initial-element 0))
(defparameter *sec-prot* (make-array +sec-max+ :element-type 'u32 :initial-element 0))
(defparameter *sec-views* (make-array +sec-max+ :element-type 'u32 :initial-element 0))

;; the rights of the pages last asked (vmpage.lisp, VM-PAGE-RIGHTS), by the page number's low bits; every change of the
;; table above empties them (VM-PR-FLUSH)
(defconstant +vm-pr-n+ 64 "the pages whose rights are kept")
(declaim (type (simple-array u64 (#.+vm-pr-n+)) *vm-pr-tag*)
         (type (simple-array u8 (#.+vm-pr-n+)) *vm-pr-rights*))
(defparameter *vm-pr-tag* (make-array +vm-pr-n+ :element-type 'u64 :initial-element 0))     ; page number + 1, 0 none
(defparameter *vm-pr-rights* (make-array +vm-pr-n+ :element-type 'u8 :initial-element 0))

(defun vm-pr-flush ()
  "the rights kept emptied: the region table changed"
  (dotimes (i +vm-pr-n+) (setf (aref *vm-pr-tag* i) 0))
  nil)

;; (vm-say-once k item...): the SAY the first time the call site K runs (K below 64, unique per site)
(defmacro vm-say-once (k &rest items)
  `(when (= (aref *vm-said* ,k) 0)
     (setf (aref *vm-said* ,k) 1)
     (say 0 ,@items)))

;; (vm-todo k name): NAME is not implemented, said once; the status STATUS_NOT_IMPLEMENTED
(defmacro vm-todo (k name)
  `(progn (vm-say-once ,k "win32: " ,name " is not implemented")
          +vm-not-implemented+))

;; (vm-in-process h body...): H names the process (its pseudo handle or a process object), else
;; STATUS_INVALID_HANDLE. The run has one process.
(defmacro vm-in-process (h &body body)
  `(if (= (vm-process-ok ,h) 0)
       +status-invalid-handle+
       (progn ,@body)))

(defun vm-process-ok (h)
  "1 when the handle H names the process (-1 or a process object), 0 otherwise"
  (declare (type u64 h))
  (if (or (= h +h-process+) (= (obj-kind h) +obj-process+)) 1 0))

(defun vm-reset ()
  "the region table and the sections empty, the fixed areas of layout.lisp noted (w32-state-reset calls it)"
  (vm-pr-flush)
  (setq *vm-n* 0)
  (dotimes (s +sec-max+) (setf (aref *sec-kind* s) 0))
  (dotimes (k 64) (setf (aref *vm-said* k) 0))
  (vm-layout-init)
  nil)

(defun vm-add-fixed (base size prot)
  "a committed private region at BASE (SIZE bytes) of layout.lisp's areas, Protect PROT"
  (declare (type u64 base size) (type u32 prot))
  (vm-insert base size base +vm-committed+ prot prot +vm-private+ 0 +vm-none+))

(defun vm-layout-init ()
  "the fixed areas of layout.lisp noted: the thunks, the stacks, the TEB and PEB block, the loader's names
   and buffers, KUSER_SHARED_DATA read only (the areas are the machine's own: layout.lisp's facts)"
  (vm-add-fixed #x10000 #x200000 #x40)
  (vm-add-fixed +stack-base+ (- +stack-end+ +stack-base+) 4)
  (vm-add-fixed +teb-base+ (- +pstr-end+ +teb-base+) 4)
  (vm-add-fixed +kdata-base+ #x200000 4)
  (vm-add-fixed stage-base +stage-limit+ 4)
  (vm-add-fixed +apiset-base+ +apiset-max+ 2)
  (vm-add-fixed +gdi-table-base+ +gdi-area-max+ 4)
  (vm-add-fixed +kuser-base+ #x2000 2)
  nil)

;;; ---- the table -------------------------------------------------------------------------------------

(defun vm-up (x a)
  "X rounded up to a multiple of A"
  (declare (type u64 x a))
  (* a (floor (+ x (- a 1)) a)))

(defun vm-down (x a)
  "X rounded down to a multiple of A"
  (declare (type u64 x a))
  (* a (floor x a)))

(defun vm-end (i)
  "the end of table entry I"
  (declare (type u32 i))
  (+ (aref *vm-base* i) (aref *vm-size* i)))

(defun vm-find (a)
  "the index of the entry containing the address A, -1 when none"
  (declare (type u64 a))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (dotimes (i *vm-n*)
      (when (and (< r 0) (<= (aref *vm-base* i) a) (< a (vm-end i)))
        (setq r i)))
    r))

(defun vm-set-entry (i base size alloc state prot aprot type src sec)
  "table entry I: its range, AllocationBase, state, Protect, AllocationProtect, type, source, section"
  (declare (type u32 i state prot aprot type src sec) (type u64 base size alloc))
  (vm-pr-flush)
  (setf (aref *vm-base* i) base (aref *vm-size* i) size (aref *vm-alloc* i) alloc
        (aref *vm-state* i) state (aref *vm-prot* i) prot (aref *vm-aprot* i) aprot
        (aref *vm-type* i) type (aref *vm-src* i) src (aref *vm-sec* i) sec)
  nil)

(defun vm-copy-entry (to from)
  "table entry TO becomes entry FROM"
  (declare (type u32 to from))
  (vm-pr-flush)
  (setf (aref *vm-base* to) (aref *vm-base* from) (aref *vm-size* to) (aref *vm-size* from)
        (aref *vm-alloc* to) (aref *vm-alloc* from) (aref *vm-state* to) (aref *vm-state* from)
        (aref *vm-prot* to) (aref *vm-prot* from) (aref *vm-aprot* to) (aref *vm-aprot* from)
        (aref *vm-type* to) (aref *vm-type* from) (aref *vm-src* to) (aref *vm-src* from)
        (aref *vm-sec* to) (aref *vm-sec* from))
  nil)

(defun vm-open-slot (p)
  "the entries from P up move one up and the count grows (the caller checks the table has room)"
  (declare (type u32 p))
  (vm-pr-flush)
  (let ((k *vm-n*))
    (declare (type u32 k))
    (loop while (> k p) do
      (vm-copy-entry k (- k 1))
      (setq k (- k 1))))
  (setq *vm-n* (+ *vm-n* 1))
  nil)

(defun vm-close-slot (p)
  "the entry P removed: the ones after it move one down"
  (declare (type u32 p))
  (vm-pr-flush)
  (let ((k p))
    (declare (type u32 k))
    (loop while (< (+ k 1) *vm-n*) do
      (vm-copy-entry k (+ k 1))
      (setq k (+ k 1))))
  (setq *vm-n* (- *vm-n* 1))
  nil)

(defun vm-insert (base size alloc state prot aprot type src sec)
  "a new entry for the range (BASE SIZE) in its sorted place -> its index, -1 when the table is full"
  (declare (type u64 base size alloc) (type u32 state prot aprot type src sec))
  (if (>= *vm-n* +vm-max+)
      (progn (vm-say-once 0 "win32: the region table is full") -1)
      (let ((p 0))
        (declare (type u32 p))
        (loop while (and (< p *vm-n*) (< (aref *vm-base* p) base)) do
          (setq p (+ p 1)))
        (vm-open-slot p)
        (vm-set-entry p base size alloc state prot aprot type src sec)
        p)))

(defun vm-split (a)
  "an entry starts at the address A (the entry holding it is cut there) -> 1, 0 when the table is full"
  (declare (type u64 a))
  (vm-pr-flush)
  (let ((i (vm-find a)))
    (declare (type (signed-byte 32) i))
    (cond ((< i 0) 1)
          ((= (aref *vm-base* i) a) 1)
          ((>= *vm-n* +vm-max+) 0)
          (t (let ((end (vm-end i)) (j (+ i 1)))
               (declare (type u64 end) (type u32 j))
               (vm-open-slot j)
               (vm-copy-entry j i)
               (setf (aref *vm-base* j) a (aref *vm-size* j) (- end a)
                     (aref *vm-size* i) (- a (aref *vm-base* i)))
               1)))))

(defun vm-cut (a n)
  "entries start at A and at A + N -> 1, 0 when the table is full"
  (declare (type u64 a n))
  (if (= (vm-split a) 0) 0 (vm-split (+ a n))))

(defun vm-same-p (i j)
  "the entries I and J have the same attributes (their ranges aside)"
  (declare (type u32 i j))
  (and (= (aref *vm-alloc* i) (aref *vm-alloc* j)) (= (aref *vm-state* i) (aref *vm-state* j))
       (= (aref *vm-prot* i) (aref *vm-prot* j)) (= (aref *vm-aprot* i) (aref *vm-aprot* j))
       (= (aref *vm-type* i) (aref *vm-type* j)) (= (aref *vm-src* i) (aref *vm-src* j))
       (= (aref *vm-sec* i) (aref *vm-sec* j))))

(defun vm-coalesce ()
  "adjacent entries with the same attributes made one: a query reports the whole region"
  (vm-pr-flush)
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< (+ i 1) *vm-n*) do
      (if (and (= (vm-end i) (aref *vm-base* (+ i 1))) (vm-same-p i (+ i 1)))
          (progn (setf (aref *vm-size* i) (+ (aref *vm-size* i) (aref *vm-size* (+ i 1))))
                 (vm-close-slot (+ i 1)))
          (setq i (+ i 1))))
    nil))

(defun vm-set-range (a n state prot)
  "the pages of [A, A+N) get STATE (0: kept) and PROT -> 1, 0 when the table is full"
  (declare (type u64 a n) (type u32 state prot))
  (vm-pr-flush)
  (if (= (vm-cut a n) 0)
      0
      (progn
        (dotimes (i *vm-n*)
          (when (and (>= (aref *vm-base* i) a) (< (aref *vm-base* i) (+ a n)))
            (when (/= state 0) (setf (aref *vm-state* i) state))
            (setf (aref *vm-prot* i) prot)))
        (vm-coalesce)
        1)))

(defun vm-overlap-end (a n)
  "the greatest end of the entries that overlap [A, A+N), 0 when none"
  (declare (type u64 a n))
  (let ((r 0))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (< (aref *vm-base* i) (+ a n)) (> (vm-end i) a) (> (vm-end i) r))
        (setq r (vm-end i))))
    r))

(defun vm-overlap-base (a n)
  "the least base of the entries that overlap [A, A+N), +VM-TOP+ when none"
  (declare (type u64 a n))
  (let ((r +vm-top+))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (< (aref *vm-base* i) (+ a n)) (> (vm-end i) a) (< (aref *vm-base* i) r))
        (setq r (aref *vm-base* i))))
    r))

(defun vm-next-base (base)
  "the least entry base above BASE, +VM-TOP+ when none"
  (declare (type u64 base))
  (let ((r +vm-top+))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (> (aref *vm-base* i) base) (< (aref *vm-base* i) r))
        (setq r (aref *vm-base* i))))
    r))

(defun vm-free-range-p (base n)
  "[BASE, BASE+N) lies in [+VM-LO+, F0000000h) and no entry overlaps it"
  (declare (type u64 base n))
  (and (>= base +vm-lo+) (> n 0) (<= (+ base n) +vm-hi+) (= (vm-overlap-end base n) 0)))

(defun vm-covered-p (a n state)
  "every page of [A, A+N) lies in an entry (of STATE when STATE is not 0)"
  (declare (type u64 a n) (type u32 state))
  (let ((p a) (ok 1))
    (declare (type u64 p) (type u32 ok))
    (loop while (and (= ok 1) (< p (+ a n))) do
      (let ((i (vm-find p)))
        (declare (type (signed-byte 32) i))
        (if (or (< i 0) (and (/= state 0) (/= (aref *vm-state* i) state)))
            (setq ok 0)
            (setq p (vm-end i)))))
    (= ok 1)))

(defun vm-committed-p (a n)
  "every page of [A, A+N) is committed (the empty range is)"
  (declare (type u64 a n))
  (or (= n 0) (vm-covered-p a n +vm-committed+)))

(defun vm-all-private-p (a n)
  "every entry that overlaps [A, A+N) is private memory"
  (declare (type u64 a n))
  (let ((ok 1))
    (declare (type u32 ok))
    (dotimes (i *vm-n*)
      (when (and (< (aref *vm-base* i) (+ a n)) (> (vm-end i) a) (/= (aref *vm-type* i) +vm-private+))
        (setq ok 0)))
    (= ok 1)))

(defun vm-prot-ok (prot)
  "PROT is one page protection (PAGE_* of winnt.h, one base value with any of PAGE_GUARD, NOCACHE, WRITECOMBINE)"
  (declare (type u32 prot))
  (let ((b (logand prot #xFF)))
    (declare (type u32 b))
    (and (= (logand prot #xFFFFF800) 0) (/= b 0) (<= b #x80) (= (logand b (- b 1)) 0))))

(defun vm-gap-up (n)
  "the least free range of N bytes in [+VM-LO+, F0000000h), at a 64 KiB boundary -> its base, 0 when none"
  (declare (type u64 n))
  (let ((c +vm-lo+) (r 0) (done 0))
    (declare (type u64 c r) (type u32 done))
    (loop while (and (= done 0) (<= (+ c n) +vm-hi+)) do
      (let ((e (vm-overlap-end c n)))
        (declare (type u64 e))
        (if (= e 0)
            (setq r c done 1)
            (setq c (vm-up e +vm-gran+)))))
    r))

(defun vm-gap-down (n)
  "the greatest free range of N bytes in [+VM-LO+, +VM-HI+), at a 64 KiB boundary -> its base, 0 when none"
  (declare (type u64 n))
  (let ((c 0) (r 0) (done 0))
    (declare (type u64 c r) (type u32 done))
    (when (<= n (- +vm-hi+ +vm-lo+))
      (setq c (vm-down (- +vm-hi+ n) +vm-gran+)))
    (loop while (and (= done 0) (>= c +vm-lo+)) do
      (let ((b (vm-overlap-base c n)))
        (declare (type u64 b))
        (cond ((= b +vm-top+) (setq r c done 1))
              ((<= b n) (setq done 1))
              (t (setq c (vm-down (- b n) +vm-gran+))))))
    r))

(defun vm-claim (base n state prot aprot)
  "a new private region (BASE N) of STATE, Protect PROT, AllocationProtect APROT -> BASE, 0 when the table is full"
  (declare (type u64 base n) (type u32 state prot aprot))
  (if (< (vm-insert base n base state prot aprot +vm-private+ 0 +vm-none+) 0) 0 base))

(defun vm-committed-pages ()
  "the committed pages of the regions (+VM-LO+ to +VM-HI+): what the system information counts as used"
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (i *vm-n*)
      (when (and (= (aref *vm-state* i) +vm-committed+) (>= (aref *vm-base* i) +vm-lo+) (< (aref *vm-base* i) +vm-hi+))
        (setq n (+ n (ash (aref *vm-size* i) -12)))))
    n))

(defun vm-alloc (size)
  "commit SIZE bytes read-write, 64 KiB aligned. Return the base address, 0 when no space is free."
  (declare (type u64 size))
  (let* ((n (vm-up size +vm-page+))
         (base (if (= n 0) 0 (vm-gap-up n))))
    (declare (type u64 n base))
    (if (= base 0)
        0
        (let ((got (vm-claim base n +vm-committed+ 4 4)))
          (declare (type u64 got))
          (when (/= got 0) (guest-zero base n))
          (say 3 "win32: vm-alloc: " (hex base 8) " " (hex n 1) " (a section's store or a view)")
          got))))

(defun vm-free (base)
  "the region of vm-alloc at BASE released: every entry of its allocation"
  (declare (type u64 base))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i *vm-n*) do
      (if (= (aref *vm-alloc* i) base)
          (vm-close-slot i)
          (setq i (+ i 1)))))
  nil)

;; [WINESRC] dlls/ntdll/unix/virtual.c, fill_basic_memory_info (MEM_IMAGE, AllocationBase)
(defun vm-note-image (base size)
  "an image mapped at BASE (SIZE bytes) by the loader: a MEM_IMAGE region with AllocationBase BASE"
  (declare (type u64 base size))
  (let ((i (vm-find base)))
    (declare (type (signed-byte 32) i))
    (cond ((and (>= i 0) (= (aref *vm-base* i) base)) nil)
          ((/= (vm-overlap-end base size) 0)
           (vm-say-once 1 "win32: an image at " (hex base 8) " overlaps a region"))
          (t (vm-insert base size base +vm-committed+ 2 #x80 +vm-image+ 0 +vm-none+)
             (vm-image-protect base size)
             nil)))
  nil)

;; [WINE1123] dlls/ntdll/unix/virtual.c, map_image_into_view: the headers READONLY (SizeOfHeaders rounded to the page),
;; each section from its characteristics (IMAGE_SCN_MEM_READ 40000000h a read, MEM_WRITE 80000000h a write copy,
;; MEM_EXECUTE 20000000h an execute; its VirtualSize, else SizeOfRawData, rounded to the page); VIRTUAL_Win32Flags gives
;; the Protect of those bits (READ 1, EXEC 4, WRITECOPY 8): none NOACCESS, READ READONLY, EXEC EXECUTE, READ|EXEC
;; EXECUTE_READ, a write copy WRITECOPY, with EXEC EXECUTE_WRITECOPY. The PE layout: [PECOFF] (e_lfanew at 3Ch, the file
;; header's NumberOfSections at +6 and SizeOfOptionalHeader at +20, SizeOfHeaders at the optional header's +60, a
;; section header of 40 bytes: VirtualSize +8, VirtualAddress +12, SizeOfRawData +16, Characteristics +36)
(defun vm-image-prot (ch)
  "the Protect of a section of characteristics CH"
  (declare (type u32 ch))
  (let ((r (ldb (byte 1 30) ch)) (w (ldb (byte 1 31) ch)) (x (ldb (byte 1 29) ch)))
    (declare (type u32 r w x))
    (cond ((and (= w 1) (= x 1)) #x80)
          ((= w 1) 8)
          ((and (= r 1) (= x 1)) #x20)
          ((= x 1) #x10)
          ((= r 1) 2)
          (t 1))))

(defun vm-image-protect (base size)
  "the image at BASE (SIZE bytes): its headers and sections get their own Protect"
  (declare (type u64 base size))
  (let* ((nt (+ base (mem-read 32 (+ base #x3C) :le)))
         (nsec (mem-read 16 (+ nt 6) :le))
         (opt (+ nt 24))
         (sec (+ opt (mem-read 16 (+ nt 20) :le)))
         (hdr (vm-up (mem-read 32 (+ opt 60) :le) +vm-page+)))
    (declare (type u64 nt opt sec hdr) (type u32 nsec))
    (when (and (> hdr 0) (<= hdr size)) (vm-set-range base hdr 0 2))
    (dotimes (i nsec)
      (let* ((h (+ sec (* 40 i)))
             (va (wrap 64 (mem-read 32 (+ h 12) :le)))
             (vs (mem-read 32 (+ h 8) :le))
             (n (vm-up (wrap 64 (if (/= vs 0) vs (mem-read 32 (+ h 16) :le))) +vm-page+)))
        (declare (type u64 h va n) (type u32 vs))
        (when (and (> n 0) (<= (+ va n) size))
          (vm-set-range (+ base va) n 0 (vm-image-prot (mem-read 32 (+ h 36) :le))))))
    nil))

(defun vm-alloc-low (alloc)
  "the least base of the entries of the allocation ALLOC"
  (declare (type u64 alloc))
  (let ((r +vm-top+))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (= (aref *vm-alloc* i) alloc) (< (aref *vm-base* i) r))
        (setq r (aref *vm-base* i))))
    r))

(defun vm-alloc-high (alloc)
  "the greatest end of the entries of the allocation ALLOC"
  (declare (type u64 alloc))
  (let ((r 0))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (= (aref *vm-alloc* i) alloc) (> (vm-end i) r))
        (setq r (vm-end i))))
    r))

(defun vm-alloc-committed (alloc)
  "the bytes committed in the allocation ALLOC"
  (declare (type u64 alloc))
  (let ((r 0))
    (declare (type u64 r))
    (dotimes (i *vm-n*)
      (when (and (= (aref *vm-alloc* i) alloc) (= (aref *vm-state* i) +vm-committed+))
        (setq r (+ r (aref *vm-size* i)))))
    r))

(defun vm-module-at (base)
  "the loaded module whose image is at BASE, -1 when none"
  (declare (type u64 base))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (dotimes (m *mod-count*)
      (when (and (< r 0) (= (aref *mod-base* m) base)) (setq r m)))
    r))

(defun vm-region-type (i)
  "the RegionType of entry I ([WINESRC] include/winternl.h: Private 1, MappedDataFile 2, MappedImage 4, MappedPageFile 8)"
  (declare (type u32 i))
  (cond ((= (aref *vm-type* i) +vm-image+) 4)
        ((= (aref *vm-type* i) +vm-mapped+) (if (= (aref *vm-src* i) +vm-src-file+) 2 8))
        (t 1)))

;;; ---- the allocations -------------------------------------------------------------------------------

(defun vm-alloc-done (ret size-ptr b n commit got)
  "an allocation at B (N bytes; GOT 0 when the table had no room): zeroed when COMMIT is 1, its base and size written"
  (declare (type u64 ret size-ptr b n got) (type u32 commit))
  (if (= got 0)
      +status-no-memory+
      (progn
        (when (/= commit 0) (guest-zero b n))
        (if (/= commit 0)
            (say 3 "win32: NtAllocateVirtualMemory: " (hex b 8) " " (hex n 1) " committed")
            (say 3 "win32: NtAllocateVirtualMemory: " (hex b 8) " " (hex n 1) " reserved"))
        (mem-write 64 ret b :le)
        (mem-write 64 size-ptr n :le)
        +status-success+)))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtAllocateVirtualMemory (the size, the type mask, zero_bits)
(defun vm-allocate (ret size-ptr zero-bits type protect)
  "NtAllocateVirtualMemory: the base written at RET, the page-rounded size at SIZE-PTR -> the status"
  (declare (type u64 ret size-ptr zero-bits) (type u32 type protect))
  (if (or (= ret 0) (= size-ptr 0))
      +status-access-violation+
      (let ((size (mem-read 64 size-ptr :le)) (req (mem-read 64 ret :le)))
        (declare (type u64 size req))
        (cond ((= size 0) +status-invalid-parameter+)
              ((and (> zero-bits 21) (< zero-bits 32)) +status-invalid-parameter-3+)
              ((/= (logand type #xFFC7CFFF) 0) +status-invalid-parameter+)
              ((/= (logand type +vm-write-watch-flag+) 0) (vm-todo 2 "MEM_WRITE_WATCH (no write watch is kept)"))
              ((/= (logand type +vm-reset-flag+) 0) (vm-todo 3 "MEM_RESET"))
              ((= (logand type (logior +vm-commit-flag+ +vm-reserve-flag+)) 0) +status-invalid-parameter+)
              ((and (/= (logand type +vm-commit-flag+) 0) (not (vm-prot-ok protect)))
               +status-invalid-page-protection+)
              ((and (/= protect 0) (not (vm-prot-ok protect))) +status-invalid-page-protection+)
              (t (vm-allocate-at ret size-ptr req size type protect))))))

(defun vm-allocate-at (ret size-ptr req size type protect)
  "NtAllocateVirtualMemory once its arguments are checked (REQ the base asked, 0 none)"
  (declare (type u64 ret size-ptr req size) (type u32 type protect))
  (let* ((commit (/= (logand type +vm-commit-flag+) 0))
         (reserve (/= (logand type +vm-reserve-flag+) 0))
         (state (if commit +vm-committed+ +vm-reserved+))
         (prot (if commit protect 0))
         (cflag (if commit 1 0))
         (n 0)
         (b 0))
    (declare (type u64 n b) (type u32 state prot cflag))
    (cond ((= req 0)
           (if (> size (- +vm-hi+ +vm-lo+))
               +status-invalid-parameter+
               (progn
                 (setq n (vm-up size +vm-page+))
                 (setq b (if (/= (logand type +vm-top-down-flag+) 0) (vm-gap-down n) (vm-gap-up n)))
                 (if (= b 0)
                     (progn
                       ;; named: the guest's 1.75 GiB of regions (+VM-LO+ to +VM-HI+) has no gap of N bytes
                       (when (= (aref *vm-said* 20) 0)
                         (setf (aref *vm-said* 20) 1)
                         (say 0 "win32: NtAllocateVirtualMemory of " (hex n 1) " bytes (type " (hex type 1)
                              "): no free range of the regions, STATUS_NO_MEMORY")
                         ;; the regions then, for --log 2: what fills the space
                         (dotimes (i *vm-n*)
                           (when (>= (vm-end i) +vm-lo+)
                             (say 2 "win32:   region " (hex (aref *vm-base* i) 8) "-" (hex (vm-end i) 8) " of "
                                  (hex (aref *vm-alloc* i) 8) " state " (hex (aref *vm-state* i) 1) " type "
                                  (hex (aref *vm-type* i) 1)))))
                       +status-no-memory+)
                     (vm-alloc-done ret size-ptr b n cflag (vm-claim b n state prot protect))))))
          ((or (> req +vm-hi+) (> size (- +vm-hi+ req)))
           +status-invalid-parameter+)
          (reserve
           (setq b (vm-down req +vm-gran+))
           (setq n (- (vm-up (+ req size) +vm-page+) b))
           (if (vm-free-range-p b n)
               (vm-alloc-done ret size-ptr b n cflag (vm-claim b n state prot protect))
               (progn (say 2 "win32: NtAllocateVirtualMemory: the reserve at " (hex b 8) " of " (hex n 1)
                           " bytes is not free: STATUS_CONFLICTING_ADDRESSES")
                      +status-conflicting-addresses+)))
          (t
           (setq b (vm-down req +vm-page+))
           (setq n (- (vm-up (+ req size) +vm-page+) b))
           (cond ((vm-free-range-p b n)
                  (vm-alloc-done ret size-ptr b n cflag (vm-claim b n state prot protect)))
                 ((and (vm-covered-p b n +vm-reserved+) (vm-all-private-p b n))
                  (vm-alloc-done ret size-ptr b n cflag
                                 (if (= (vm-set-range b n +vm-committed+ protect) 0) 0 b)))
                 (t (say 2 "win32: NtAllocateVirtualMemory: the commit at " (hex b 8) " of " (hex n 1)
                         " bytes is not in one reserve: STATUS_CONFLICTING_ADDRESSES")
                    +status-conflicting-addresses+))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtProtectVirtualMemory (the old protection is the first page's)
(defun vm-protect (addr-ptr size-ptr prot old-ptr)
  "NtProtectVirtualMemory: the committed pages of the range get PROT; the old Protect written at OLD-PTR"
  (declare (type u64 addr-ptr size-ptr old-ptr) (type u32 prot))
  (cond ((or (= addr-ptr 0) (= size-ptr 0) (= old-ptr 0)) +status-access-violation+)
        ((not (vm-prot-ok prot)) +status-invalid-page-protection+)
        (t (let* ((req (mem-read 64 addr-ptr :le))
                  (size (mem-read 64 size-ptr :le))
                  (b (vm-down req +vm-page+))
                  (n (- (vm-up (+ req size) +vm-page+) b)))
             (declare (type u64 req size b n))
             (cond ((= size 0) +status-invalid-parameter+)
                   ((not (vm-committed-p b n)) +status-invalid-address+)
                   (t (let ((old (aref *vm-prot* (vm-find b))))
                        (declare (type u32 old))
                        (if (= (vm-set-range b n 0 prot) 0)
                            +status-no-memory+
                            (progn
                              (mem-write 32 old-ptr old :le)
                              (mem-write 64 addr-ptr b :le)
                              (mem-write 64 size-ptr n :le)
                              +status-success+)))))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtFreeVirtualMemory (MEM_RELEASE: the whole allocation; MEM_DECOMMIT)
(defun vm-release (addr-ptr size-ptr type)
  "NtFreeVirtualMemory: MEM_RELEASE the allocation at the base, or MEM_DECOMMIT the range -> the status"
  (declare (type u64 addr-ptr size-ptr) (type u32 type))
  (if (or (= addr-ptr 0) (= size-ptr 0))
      +status-access-violation+
      (let ((rel (if (/= (logand type +vm-release-flag+) 0) 1 0))
            (dec (if (/= (logand type +vm-decommit-flag+) 0) 1 0))
            (req (mem-read 64 addr-ptr :le))
            (size (mem-read 64 size-ptr :le)))
        (declare (type u32 rel dec) (type u64 req size))
        (cond ((= rel dec) +status-invalid-parameter+)
              ((= rel 1) (vm-release-alloc addr-ptr size-ptr req size))
              (t (vm-decommit addr-ptr size-ptr req size))))))

(defun vm-release-alloc (addr-ptr size-ptr req size)
  "MEM_RELEASE: the whole allocation whose base is REQ is released (SIZE 0)"
  (declare (type u64 addr-ptr size-ptr req size))
  (let ((i (vm-find req)))
    (declare (type (signed-byte 32) i))
    (cond ((/= size 0) +status-invalid-parameter+)
          ((< i 0) +status-memory-not-allocated+)
          ((/= (aref *vm-alloc* i) req) +status-free-vm-not-at-base+)
          ((= (aref *vm-type* i) +vm-image+) (vm-todo 8 "releasing an image (the module stays loaded)"))
          ((= (aref *vm-type* i) +vm-mapped+) +status-invalid-parameter+)
          (t (let ((span (- (vm-alloc-high req) (vm-alloc-low req))))
               (declare (type u64 span))
               (vm-free req)
               (mem-write 64 addr-ptr req :le)
               (mem-write 64 size-ptr span :le)
               +status-success+)))))

(defun vm-decommit (addr-ptr size-ptr req size)
  "MEM_DECOMMIT: the pages of [REQ, REQ+SIZE) reserved again (not committed)"
  (declare (type u64 addr-ptr size-ptr req size))
  (let* ((b (vm-down req +vm-page+))
         (n (- (vm-up (+ req size) +vm-page+) b)))
    (declare (type u64 b n))
    (cond ((= size 0) +status-invalid-parameter+)
          ((not (vm-covered-p b n 0)) +status-memory-not-allocated+)
          ((not (vm-all-private-p b n)) (vm-todo 7 "decommitting a mapped range"))
          ((= (vm-set-range b n +vm-reserved+ 0) 0) +status-no-memory+)
          (t (mem-write 64 addr-ptr b :le)
             (mem-write 64 size-ptr n :le)
             +status-success+))))

(defun vm-file-backed-p (a n)
  "an entry that overlaps [A, A+N) is an image or a view of a file"
  (declare (type u64 a n))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i *vm-n*)
      (when (and (< (aref *vm-base* i) (+ a n)) (> (vm-end i) a)
                 (or (= (aref *vm-type* i) +vm-image+)
                     (and (= (aref *vm-type* i) +vm-mapped+) (= (aref *vm-src* i) +vm-src-file+))))
        (setq r 1)))
    (= r 1)))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtFlushVirtualMemory (private memory has nothing to write back)
(defun vm-flush (addr-ptr size-ptr)
  "NtFlushVirtualMemory: a range of committed private memory is flushed (it is not written anywhere)"
  (declare (type u64 addr-ptr size-ptr))
  (if (or (= addr-ptr 0) (= size-ptr 0))
      +status-access-violation+
      (let* ((req (mem-read 64 addr-ptr :le))
             (size (mem-read 64 size-ptr :le))
             (b (vm-down req +vm-page+))
             (n (- (vm-up (+ req size) +vm-page+) b)))
        (declare (type u64 req size b n))
        (cond ((not (vm-committed-p b n)) +status-invalid-address+)
              ((vm-file-backed-p b n) (vm-todo 9 "flushing a file view (its writes do not reach the file)"))
              (t (mem-write 64 addr-ptr b :le)
                 (mem-write 64 size-ptr n :le)
                 +status-success+)))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtLockVirtualMemory, NtUnlockVirtualMemory
(defun vm-lock-range (addr-ptr size-ptr)
  "NtLockVirtualMemory and NtUnlockVirtualMemory: the committed range (memory is never paged out)"
  (declare (type u64 addr-ptr size-ptr))
  (if (or (= addr-ptr 0) (= size-ptr 0))
      +status-access-violation+
      (let* ((req (mem-read 64 addr-ptr :le))
             (size (mem-read 64 size-ptr :le))
             (b (vm-down req +vm-page+))
             (n (- (vm-up (+ req size) +vm-page+) b)))
        (declare (type u64 req size b n))
        (vm-say-once 10 "win32: memory locks keep no count (an unlock is never refused as not locked)")
        (cond ((not (vm-committed-p b n)) +status-invalid-address+)
              (t (mem-write 64 addr-ptr b :le)
                 (mem-write 64 size-ptr n :le)
                 +status-success+)))))

;;; ---- the queries ([WINESRC] dlls/ntdll/unix/virtual.c, NtQueryVirtualMemory) ---------------------------

(defun vm-write-mbi (buf base alloc aprot size state prot type)
  "a MEMORY_BASIC_INFORMATION at BUF ([WINESRC] include/winnt.h, x64 offsets: facts)"
  (declare (type u64 buf base alloc size) (type u32 aprot state prot type))
  (mem-write 64 buf base :le)
  (mem-write 64 (+ buf 8) alloc :le)
  (mem-write 32 (+ buf #x10) aprot :le)
  (mem-write 64 (+ buf #x18) size :le)
  (mem-write 32 (+ buf #x20) state :le)
  (mem-write 32 (+ buf #x24) prot :le)
  (mem-write 32 (+ buf #x28) type :le)
  nil)

;; [WINESRC] dlls/ntdll/unix/virtual.c, fill_basic_memory_info, get_basic_memory_info
(defun vm-query-basic (addr buf len res)
  "MemoryBasicInformation of the region holding ADDR -> the status"
  (declare (type u64 addr buf len res))
  (cond ((< len #x30) +status-info-length-mismatch+)
        ((= buf 0) +status-access-violation+)
        (t (let* ((base (vm-down addr +vm-page+))
                  (i (vm-find base)))
             (declare (type u64 base) (type (signed-byte 32) i))
             (if (< i 0)
                 (vm-write-mbi buf base 0 0 (- (vm-next-base base) base) +vm-free+ 1 0)
                 (vm-write-mbi buf base (aref *vm-alloc* i) (aref *vm-aprot* i) (- (vm-end i) base)
                               (aref *vm-state* i)
                               (if (= (aref *vm-state* i) +vm-committed+) (aref *vm-prot* i) 0)
                               (aref *vm-type* i)))
             (put-u64 res #x30)
             +status-success+))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, get_memory_region_info (MEMORY_REGION_INFORMATION, x64 offsets)
(defun vm-query-region (addr buf len res)
  "MemoryRegionInformation: the allocation holding ADDR -> the status"
  (declare (type u64 addr buf len res))
  (let* ((base (vm-down addr +vm-page+))
         (i (vm-find base)))
    (declare (type u64 base) (type (signed-byte 32) i))
    (cond ((< len #x18) +status-info-length-mismatch+)
          ((< i 0) +status-invalid-address+)
          (t (let* ((alloc (aref *vm-alloc* i))
                    (lo (vm-alloc-low alloc))
                    (hi (vm-alloc-high alloc)))
               (declare (type u64 alloc lo hi))
               (mem-write 64 buf alloc :le)
               (mem-write 32 (+ buf 8) (aref *vm-aprot* i) :le)
               (mem-write 32 (+ buf #xC) (vm-region-type i) :le)
               (mem-write 64 (+ buf #x10) (- hi lo) :le)
               (when (>= len #x20) (mem-write 64 (+ buf #x18) (vm-alloc-committed alloc) :le))
               (when (>= len #x30)
                 (mem-write 64 (+ buf #x20) 0 :le)
                 (mem-write 64 (+ buf #x28) 0 :le))
               (put-u64 res #x30)
               +status-success+)))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, get_memory_section_name (MEMORY_SECTION_NAME: UNICODE_STRING, then the text)
(defun vm-write-name (buf len res m)
  "MemoryMappedFilenameInformation of module M at BUF: its file name in UTF-16 (the module keeps no full path)"
  (declare (type u64 buf len res) (type u32 m))
  (let* ((n (aref *mod-namelen* m))
         (name (aref *mod-name* m))
         (need (+ 16 (* 2 n) 2)))
    (declare (type u32 n) (type u64 name need))
    (vm-say-once 17 "win32: a module's name is its file name, not its full path (no path is kept)")
    (cond ((< len 16) +status-info-length-mismatch+)
          (t (mem-write 16 buf (* 2 n) :le)
             (mem-write 16 (+ buf 2) (+ (* 2 n) 2) :le)
             (mem-write 64 (+ buf 8) (+ buf 16) :le)
             (put-u64 res need)
             (if (< len need)
                 +status-buffer-overflow+
                 (progn
                   (dotimes (k n) (mem-write 16 (+ buf 16 (* 2 k)) (mem-read 8 (+ name k)) :le))
                   (mem-write 16 (+ buf 16 (* 2 n)) 0 :le)
                   +status-success+))))))

(defun vm-query-name (addr buf len res)
  "MemoryMappedFilenameInformation of the image at ADDR -> the status"
  (declare (type u64 addr buf len res))
  (let ((i (vm-find addr)))
    (declare (type (signed-byte 32) i))
    (cond ((< i 0) +status-invalid-address+)
          ((= (aref *vm-type* i) +vm-private+) +status-invalid-address+)
          ((/= (aref *vm-type* i) +vm-image+) (vm-todo 16 "the name of a section view"))
          (t (let ((m (vm-module-at (aref *vm-alloc* i))))
               (declare (type (signed-byte 32) m))
               (if (< m 0) +status-invalid-address+ (vm-write-name buf len res m)))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, get_memory_image_info (ImageSigningLevel 12, as Wine sets it)
(defun vm-query-image (addr buf len res)
  "MemoryImageInformation of the image at ADDR (ImageBase, SizeOfImage, ImageFlags) -> the status"
  (declare (type u64 addr buf len res))
  (let ((i (vm-find addr)))
    (declare (type (signed-byte 32) i))
    (cond ((< len #x18) +status-info-length-mismatch+)
          ((< i 0) +status-invalid-address+)
          ((/= (aref *vm-type* i) +vm-image+) +status-not-mapped-view+)
          (t (mem-write 64 buf (aref *vm-alloc* i) :le)
             (mem-write 64 (+ buf 8) (aref *vm-size* i) :le)
             (mem-write 32 (+ buf #x10) (* 12 4) :le)
             (put-u64 res #x18)
             +status-success+))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtQueryVirtualMemory (the classes handled, the rest refused)
(defun vm-query (process addr class buf len res)
  "NtQueryVirtualMemory of the process PROCESS at ADDR -> the status"
  (declare (type u64 process addr class buf len res))
  (let ((c (wrap 32 class)))
    (declare (type u32 c))
    (vm-in-process process
      (cond ((>= addr +vm-top+) +status-invalid-parameter+)
            ((= c 0) (vm-query-basic addr buf len res))
            ((= c 2) (vm-query-name addr buf len res))
            ((= c 3) (vm-query-region addr buf len res))
            ((= c 6) (vm-query-image addr buf len res))
            ((= c 1) (vm-todo 11 "MemoryWorkingSetInformation"))
            ((= c 4) (vm-todo 12 "MemoryWorkingSetExInformation"))
            ((= c 5) (vm-todo 13 "MemorySharedCommitInformation"))
            ((and (>= c 7) (<= c 13)) (vm-todo 14 "a MEMORY_INFORMATION_CLASS of 7 to 13"))
            ((= c 1000) (unixlib-load addr buf len res))
            ((>= c 1000) (vm-todo 15 "a Wine Unix library class other than MemoryWineLoadUnixLib"))
            (t +status-invalid-info-class+)))))

;;; ---- the copies ([WINESRC] dlls/ntdll/unix/virtual.c, NtReadVirtualMemory, NtWriteVirtualMemory) --------

(defun vm-read (src dst n res)
  "NtReadVirtualMemory: N bytes from SRC to DST; RES the count copied"
  (declare (type u64 src dst n res))
  (cond ((= n 0) (put-u64 res 0) +status-success+)
        ((not (vm-committed-p dst n)) +status-access-violation+)
        ((not (vm-committed-p src n)) (put-u64 res 0) +status-partial-copy+)
        (t (guest-move dst src n)
           (put-u64 res n)
           +status-success+)))

(defun vm-write (dst src n res)
  "NtWriteVirtualMemory: N bytes from SRC to DST; RES the count copied"
  (declare (type u64 dst src n res))
  (cond ((= n 0) (put-u64 res 0) +status-success+)
        ((not (vm-committed-p src n)) +status-access-violation+)
        ((not (vm-committed-p dst n)) (put-u64 res 0) +status-partial-copy+)
        (t (guest-move dst src n)
           (put-u64 res n)
           +status-success+)))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtAreMappedFilesTheSame
(defun vm-file-view-p (i)
  "entry I is an image or a view of a file"
  (declare (type (signed-byte 32) i))
  (or (= (aref *vm-type* i) +vm-image+)
      (and (= (aref *vm-type* i) +vm-mapped+) (= (aref *vm-src* i) +vm-src-file+))))

(defun vm-same-file (a1 a2)
  "NtAreMappedFilesTheSame: the two addresses are views of one file -> the status"
  (declare (type u64 a1 a2))
  (let ((i (vm-find a1)) (j (vm-find a2)))
    (declare (type (signed-byte 32) i j))
    (cond ((or (< i 0) (< j 0)) +status-invalid-address+)
          ((not (vm-file-view-p i)) +status-invalid-address+)
          ((not (vm-file-view-p j)) +status-invalid-address+)
          ((= (aref *vm-alloc* i) (aref *vm-alloc* j)) +status-success+)
          ((and (/= (aref *vm-sec* i) +vm-none+) (= (aref *vm-sec* i) (aref *vm-sec* j))) +status-success+)
          (t +status-not-same-device+))))

;;; ---- the sections ----------------------------------------------------------------------------------

(defun vm-kind-status (h kind)
  "0 when the handle H names an object of KIND, else the status it gets"
  (declare (type u64 h) (type u32 kind))
  (let ((k (obj-kind h)))
    (cond ((= k 0) +status-invalid-handle+)
          ((/= k kind) +status-object-type-mismatch+)
          (t 0))))

(defun vm-named-p (attr)
  "the OBJECT_ATTRIBUTES at ATTR (0 none) names an object"
  (declare (type u64 attr))
  (let ((us (oa-name attr)))
    (declare (type u64 us))
    (and (/= us 0) (> (ustr-len us) 0))))

(defun vm-basename (path n)
  "the offset of the file name in the N bytes at PATH (after its last slash, as pe-name takes it)"
  (declare (type u32 path n))
  (let ((s 0))
    (declare (type u32 s))
    (dotimes (i n)
      (when (= (mem-read 8 (+ path i)) 47) (setq s (+ i 1))))
    s))

(defun vm-host-size (path n)
  "the size of the host file named by the N bytes at PATH, -1 when it cannot be opened"
  (declare (type u32 path n))
  (let ((h (host-file-open path n)))
    (declare (type (signed-byte 32) h))
    (if (< h 0)
        -1
        (let ((s (host-file-size h)))
          (host-file-close h)
          s))))

(defun sec-new (kind base size fsize modu flags prot)
  "a section slot for KIND, the backing BASE (SIZE bytes, its file FSIZE) -> the slot, -1 when none is free"
  (declare (type u32 kind modu flags prot) (type u64 base size fsize))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (dotimes (s +sec-max+)
      (when (and (< r 0) (= (aref *sec-kind* s) 0))
        (setf (aref *sec-kind* s) kind (aref *sec-base* s) base (aref *sec-size* s) size
              (aref *sec-fsize* s) fsize (aref *sec-mod* s) modu (aref *sec-flags* s) flags
              (aref *sec-prot* s) prot (aref *sec-views* s) 0)
        (setq r s)))
    r))

;; the last handle of a section closed (object.lisp, OBJ-RELEASE): its backing released; an image's module stays
(defun section-release (payload)
  "section PAYLOAD (its slot) released"
  (declare (type u32 payload))
  (when (< payload +sec-max+)
    (when (and (/= (aref *sec-kind* payload) 0) (/= (aref *sec-kind* payload) 3)
               (/= (aref *sec-base* payload) 0))
      (vm-free (aref *sec-base* payload)))
    (setf (aref *sec-kind* payload) 0))
  nil)

(defun vm-section-publish (out access kind base size fsize modu flags protect)
  "a section of KIND gets its slot and a handle written at OUT -> the status"
  (declare (type u64 out access base size fsize) (type u32 kind modu flags protect))
  (let ((slot (sec-new kind base size fsize modu flags protect)))
    (declare (type (signed-byte 32) slot))
    (cond ((< slot 0)
           (when (and (< kind 3) (/= base 0)) (vm-free base))
           +status-insufficient-resources+)
          (t (let ((h (obj-new +obj-section+ (wrap 32 slot) (wrap 32 access))))
               (declare (type u64 h))
               (cond ((= h 0)
                      (section-release (wrap 32 slot))
                      +status-insufficient-resources+)
                     (t (mem-write 64 out h :le)
                        +status-success+)))))))

(defun vm-section-anon (out access size flags protect)
  "an anonymous section of SIZE bytes: its backing zero memory"
  (declare (type u64 out access size) (type u32 flags protect))
  (cond ((= size 0) +status-invalid-parameter+)
        ((/= (logand flags +vm-image+) 0) +status-invalid-file-for-section+)
        (t (let* ((n (vm-up size +vm-page+))
                  (base (vm-alloc n)))
             (declare (type u64 n base))
             (if (= base 0)
                 +status-no-memory+
                 (vm-section-publish out access 1 base size size +vm-none+ flags protect))))))

(defun vm-data-section (out access size path n flags protect)
  "a file section: the file's bytes read into a backing region of SIZE bytes (the file's size when 0)"
  (declare (type u64 out access size) (type u32 path n flags protect))
  (let ((h (host-file-open path n)))
    (declare (type (signed-byte 32) h))
    (if (< h 0)
        +status-no-such-file+
        (let* ((fsize (host-file-size h))
               (want (if (= size 0) fsize size)))
          (cond ((<= want 0) (host-file-close h) +status-mapped-file-size-zero+)
                (t (let* ((cnt (min fsize want))
                          (base (vm-alloc (vm-up want +vm-page+))))
                     (declare (type u64 base))
                     (if (= base 0)
                         (progn (host-file-close h) +status-no-memory+)
                         (let ((got (file-read-guest h 0 base cnt)))
                           (host-file-close h)
                           (if (/= got cnt)
                               (progn (vm-free base) +status-unsuccessful+)
                               (vm-section-publish out access 2 base want fsize +vm-none+ flags protect)))))))))))

(defun vm-image-section (out access path n flags protect)
  "an image section of the file at PATH: the module of its file name, or a virtual DLL's image (vdll.lisp), or
   a new one loaded"
  (declare (type u64 out access) (type u32 path n flags protect))
  (let* ((s (vm-basename path n))
         (m (module-of-key (dll-hash (+ path s) (- n s)))))
    (declare (type u32 s) (type (signed-byte 32) m))
    (cond ((>= m 0)
           (vm-section-publish out access 3 (aref *mod-base* m) (aref *mod-size* m) (vm-host-size path n)
                               m flags protect))
          ;; a virtual DLL no --dll-override selects: its own image (vdll.lisp), not the file's
          ((and (hle-dll-p (dll-hash (+ path s) (- n s))) (not (override-p (+ path s) (- n s))))
           (let ((r (vdll-image path n s)))
             (declare (type (signed-byte 32) r))
             (if (< r 0)
                 +status-invalid-image-format+
                 (vm-section-publish out access 3 (aref *mod-base* r) (aref *mod-size* r) (aref *mod-size* r)
                                     r flags protect))))
          ((not (host-file-exists-p path n)) +status-no-such-file+)
          (t (let ((r (load-image path n)))
               (declare (type (signed-byte 32) r))
               (cond ((< r 0)
                      (vm-say-once 21 "win32: an image section's load failed, code " (hex (wrap 32 r) 8))
                      +status-invalid-image-format+)
                     (t (vm-section-publish out access 3 (aref *mod-base* r) (aref *mod-size* r)
                                            (vm-host-size path n) r flags protect))))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtCreateSection (the file or anonymous section, the image of a file)
(defun vm-section-create (out access attr size-ptr protect flags file)
  "NtCreateSection: the section's handle written at OUT -> the status"
  (declare (type u64 out access attr size-ptr file) (type u32 protect flags))
  (let ((size (if (= size-ptr 0) 0 (mem-read 64 size-ptr :le))))
    (declare (type u64 size))
    (cond ((= out 0) +status-invalid-parameter+)
          ((vm-named-p attr) (vm-todo 5 "a section with a name"))
          ((not (vm-prot-ok protect)) +status-invalid-page-protection+)
          ((= file 0) (vm-section-anon out access size flags protect))
          (t (let ((st (vm-kind-status file +obj-file+)))
               (declare (type u64 st))
               (if (/= st 0)
                   st
                   (let ((n (file-host-path (obj-payload file) +vm-scratch+)))
                     (declare (type u32 n))
                     (cond ((= n 0) (vm-todo 4 "a file with no host path"))
                           ((/= (logand flags +vm-image+) 0)
                            (vm-image-section out access +vm-scratch+ n flags protect))
                           (t (vm-data-section out access size +vm-scratch+ n flags protect))))))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtOpenSection (no section has a name: a named one is refused at creation)
(defun vm-section-open (attr)
  "NtOpenSection: a named section is not found (none exists); no name is an invalid name"
  (declare (type u64 attr))
  (if (vm-named-p attr) +status-object-name-not-found+ +status-object-name-invalid+))

(defun vm-set-view (base sec p)
  "the entry at BASE becomes a view of section SEC, Protect P"
  (declare (type u64 base) (type u32 sec p))
  (vm-pr-flush)
  (let ((i (vm-find base)))
    (declare (type (signed-byte 32) i))
    (setf (aref *vm-type* i) +vm-mapped+
          (aref *vm-src* i) (if (= (aref *sec-kind* sec) 2) +vm-src-file+ +vm-src-anon+)
          (aref *vm-sec* i) sec
          (aref *vm-prot* i) p
          (aref *vm-aprot* i) (aref *sec-prot* sec))
    nil))

(defun vm-image-mapped-p (m)
  "1 when a view of module M's image is mapped by an image section"
  (declare (type u32 m))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (s +sec-max+)
      (when (and (= (aref *sec-kind* s) 3) (= (aref *sec-mod* s) m) (/= (aref *sec-views* s) 0))
        (setq r 1)))
    r))

;; [WINESRC] dlls/ntdll/unix/virtual.c, map_view (an image section's view is the module's image)
(defun vm-map-image (sec addr-ptr size-ptr)
  "NtMapViewOfSection of the image section SEC: the module's base, once"
  (declare (type u32 sec) (type u64 addr-ptr size-ptr))
  (let* ((m (aref *sec-mod* sec))
         (base (aref *mod-base* m))
         (req (mem-read 64 addr-ptr :le)))
    (declare (type u32 m) (type u64 base req))
    (cond ((= (vm-image-mapped-p m) 1) +status-image-already-loaded+)
          ((and (/= req 0) (/= req base)) +status-conflicting-addresses+)
          (t (mem-write 64 addr-ptr base :le)
             (put-u64 size-ptr (aref *mod-size* m))
             (setf (aref *sec-views* sec) 1)
             (image-mapped m)
             +status-success+))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, map_view (the view of a file or an anonymous section: a copy)
(defun vm-map-data (sec addr-ptr offset-ptr size-ptr alloc-type protect)
  "NtMapViewOfSection of the file or anonymous section SEC: a private copy of the bytes at the view"
  (declare (type u32 sec alloc-type protect) (type u64 addr-ptr offset-ptr size-ptr))
  (let* ((ssize (aref *sec-size* sec))
         (offset (if (= offset-ptr 0) 0 (mem-read 64 offset-ptr :le)))
         (req (mem-read 64 addr-ptr :le))
         (p (if (= protect 0) (aref *sec-prot* sec) protect))
         (avail (if (> offset ssize) 0 (- ssize offset)))
         (want (if (= size-ptr 0) 0 (mem-read 64 size-ptr :le))))
    (declare (type u64 ssize offset req avail want) (type u32 p))
    (when (= want 0) (setq want avail))
    (let ((n (vm-up want +vm-page+)))
      (declare (type u64 n))
      (cond ((/= (logand alloc-type +vm-reserve-flag+) 0) (vm-todo 6 "a view made with MEM_RESERVE"))
            ((/= (logand offset #xFFF) 0) +status-mapped-alignment+)
            ((or (= want 0) (> want avail)) +status-invalid-view-size+)
            ((not (vm-prot-ok p)) +status-invalid-page-protection+)
            ((and (/= req 0) (/= (logand req #xFFFF) 0)) +status-mapped-alignment+)
            ((and (/= req 0) (not (vm-free-range-p req n))) +status-conflicting-addresses+)
            (t (let ((base (if (= req 0)
                               (vm-alloc n)
                               (vm-claim req n +vm-committed+ p (aref *sec-prot* sec)))))
                 (declare (type u64 base))
                 (if (= base 0)
                     +status-no-memory+
                     (progn
                       (guest-zero base n)
                       (guest-move base (+ (aref *sec-base* sec) offset) want)
                       (vm-set-view base sec p)
                       (when (/= (aref *sec-views* sec) 0)
                         (vm-say-once 20 "win32: a second view of a section is a copy: the views do not share their bytes"))
                       (setf (aref *sec-views* sec) (+ (aref *sec-views* sec) 1))
                       (mem-write 64 addr-ptr base :le)
                       (put-u64 size-ptr n)
                       +status-success+))))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtMapViewOfSection (the section kind picks the view's way)
(defun vm-section-map (h addr-ptr offset-ptr size-ptr alloc-type protect)
  "NtMapViewOfSection of the section handle H -> the status"
  (declare (type u64 h addr-ptr offset-ptr size-ptr) (type u32 alloc-type protect))
  (let ((st (vm-kind-status h +obj-section+)))
    (declare (type u64 st))
    (cond ((/= st 0) st)
          ((= addr-ptr 0) +status-access-violation+)
          (t (let ((sec (obj-payload h)))
               (declare (type u32 sec))
               (if (= (aref *sec-kind* sec) 3)
                   (vm-map-image sec addr-ptr size-ptr)
                   (vm-map-data sec addr-ptr offset-ptr size-ptr alloc-type protect)))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, unmap_view_of_section
(defun vm-unmap (addr)
  "NtUnmapViewOfSection: the view at ADDR removed -> the status"
  (declare (type u64 addr))
  (let ((i (vm-find addr)))
    (declare (type (signed-byte 32) i))
    (cond ((< i 0) +status-not-mapped-view+)
          ((/= (aref *vm-base* i) addr) +status-not-mapped-view+)
          ((= (aref *vm-type* i) +vm-private+) +status-not-mapped-view+)
          ((= (aref *vm-type* i) +vm-image+) (vm-todo 18 "unmapping an image (the module stays loaded)"))
          (t (let ((sec (aref *vm-sec* i)))
               (declare (type u32 sec))
               (when (and (< sec +sec-max+) (/= (aref *sec-views* sec) 0))
                 (setf (aref *sec-views* sec) (- (aref *sec-views* sec) 1)))
               (vm-free addr)
               +status-success+)))))

(defun vm-image-info (buf s res)
  "SECTION_IMAGE_INFORMATION of the image section S written at BUF ([WINESRC] dlls/ntdll/unix/virtual.c,
   virtual_fill_image_information and the server's get_image_params: the PE header's fields)"
  (declare (type u64 buf res) (type u32 s))
  (let* ((m (aref *sec-mod* s))
         (base (aref *mod-base* m))
         (opt (aref *mod-opt* m))
         (coff (- opt (guest-sizeof coff-header)))
         (sa (guest-ref pe64-opt section-align opt))
         (entry (guest-ref pe64-opt entry opt))
         (chars (guest-ref coff-header flags coff))
         (dllc (guest-ref pe64-opt dll-flags opt))
         (osv (guest-ref pe64-opt os-version opt))
         (sv (guest-ref pe64-opt subsys-version opt))
         (clr (if (and (/= (dir-rva m 14) 0) (/= (dir-size m 14) 0)) 1 0))
         (relocs (if (and (= (logand chars 1) 0) (/= (dir-rva m +dir-reloc+) 0) (/= (dir-size m +dir-reloc+) 0)) 1 0))
         (code (if (or (/= (guest-ref pe64-opt code-size opt) 0) (/= entry 0) (/= (logand sa #xFFF) 0)) 1 0))
         (imgflags (cond ((/= (logand sa #xFFF) 0) 8)
                          ((and (/= (logand dllc #x40) 0) (or (= relocs 1) (= code 1)) (= clr 0)) 4)
                          (t 0))))
    (declare (type u32 m clr relocs code imgflags) (type u64 base opt coff sa entry chars dllc osv sv))
    (mem-write 64 buf (+ base entry) :le)
    (mem-write 32 (+ buf 8) 0 :le)
    (mem-write 64 (+ buf #x10) (guest-ref pe64-opt stack-reserve opt) :le)
    (mem-write 64 (+ buf #x18) (guest-ref pe64-opt stack-commit opt) :le)
    (mem-write 32 (+ buf #x20) (guest-ref pe64-opt subsystem opt) :le)
    (mem-write 16 (+ buf #x24) (ash sv -16) :le)
    (mem-write 16 (+ buf #x26) (logand sv #xFFFF) :le)
    (mem-write 16 (+ buf #x28) (logand osv #xFFFF) :le)
    (mem-write 16 (+ buf #x2A) (ash osv -16) :le)
    (mem-write 16 (+ buf #x2C) chars :le)
    (mem-write 16 (+ buf #x2E) dllc :le)
    (mem-write 16 (+ buf #x30) (guest-ref coff-header machine coff) :le)
    (mem-write 8 (+ buf #x32) code :le)
    (mem-write 8 (+ buf #x33) imgflags :le)
    (mem-write 32 (+ buf #x34) clr :le)
    (mem-write 32 (+ buf #x38) (aref *sec-fsize* s) :le)
    (mem-write 32 (+ buf #x3C) (guest-ref pe64-opt checksum opt) :le)
    (put-u64 res #x40)
    +status-success+))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtQuerySection (SectionBasicInformation, SectionImageInformation)
(defun vm-section-query (h class buf len res)
  "NtQuerySection of the section handle H -> the status"
  (declare (type u64 h class buf len res))
  (let ((c (wrap 32 class)))
    (declare (type u32 c))
    (cond ((and (/= c 0) (/= c 1)) (vm-todo 19 "NtQuerySection of this class"))
          ((< len (if (= c 0) #x18 #x40)) +status-info-length-mismatch+)
          ((= buf 0) +status-access-violation+)
          (t (let ((st (vm-kind-status h +obj-section+)))
               (declare (type u64 st))
               (cond ((/= st 0) st)
                     ((= c 0)
                      (let ((s (obj-payload h)))
                        (declare (type u32 s))
                        (mem-write 64 buf 0 :le)
                        (mem-write 32 (+ buf 8) (aref *sec-flags* s) :le)
                        (mem-write 64 (+ buf #x10) (aref *sec-size* s) :le)
                        (put-u64 res #x18)
                        +status-success+))
                     ((/= (aref *sec-kind* (obj-payload h)) 3) +status-section-not-image+)
                     (t (vm-image-info buf (obj-payload h) res))))))))

;; [WINESRC] dlls/ntdll/unix/virtual.c, NtExtendSection (a section that is not an image grows)
(defun vm-extend (h size-ptr)
  "NtExtendSection: the section grows to the size at SIZE-PTR (its contents copied) -> the status"
  (declare (type u64 h size-ptr))
  (let ((st (vm-kind-status h +obj-section+)))
    (declare (type u64 st))
    (cond ((/= st 0) st)
          ((= size-ptr 0) +status-access-violation+)
          (t (let* ((s (obj-payload h))
                    (new (mem-read 64 size-ptr :le)))
               (declare (type u32 s) (type u64 new))
               (cond ((or (= (aref *sec-kind* s) 3) (<= new (aref *sec-size* s)))
                      +status-section-not-extended+)
                     (t (let* ((old (aref *sec-base* s))
                               (oldn (vm-up (aref *sec-size* s) +vm-page+))
                               (base (vm-alloc (vm-up new +vm-page+))))
                          (declare (type u64 old oldn base))
                          (if (= base 0)
                              +status-no-memory+
                              (progn
                                (guest-move base old oldn)
                                (vm-free old)
                                (setf (aref *sec-base* s) base (aref *sec-size* s) new)
                                +status-success+))))))))))
