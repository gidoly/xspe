;;;; mem.lisp - the guest's main memory, as host interfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Main memory (the PS3's 32-bit effective address space as the PPU and the
;;;; MFC see it) is provided by the platform: a resolute maps it so that loads
;;;; and stores are plain host memory accesses. The reference implementation
;;;; below is a sparse byte store, enough for ECL to run tests.
;;;; The n-bit host accesses assemble bytes in *MEM-LAYOUT*'s order
;;;; (big-endian); an access says its own order (MEM-READ's ORDER, DEFMEM).
;;;;
;;;; A second memory, the wide space, is for guests whose addresses do not
;;;; fit in 32 bits (A64 on the Switch: a 39-bit space). It is sparse: a
;;;; resolute reserves 2^bits bytes of address space (HOST-WMEM-RESERVE) and
;;;; the host system gives a page its memory when it is first touched; the
;;;; reference is a table of 4 KiB pages. Its accesses assemble bytes
;;;; little-endian, *WMEM-LAYOUT*. An ISA's memory is the wide space when
;;;; its DEFMEM says :space BITS; the flat 4 GiB stays every other ISA's, as
;;;; it was: nothing of the wide space is in their expansions.

(in-package :core)

(defvar *guest-memory* (make-hash-table)
  "Reference implementation only: page number -> 4 KiB byte vector")

(defun guest-page (ea)
  (let ((pn (ash ea -12)))
    (or (gethash pn *guest-memory*)
        (setf (gethash pn *guest-memory*)
              (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)))))

;; The reference sparse store uses 4 KiB pages. Native runtimes query the OS.
(defhost host-page-size () (unsigned-byte 64) 4096)

(defun gpu-page-shift (bytes)
  "Log2 of a host protection page. Reject non-power-of-two masks before using them."
  (declare (type (unsigned-byte 64) bytes))
  (unless (and (>= bytes 4096) (<= bytes #x80000000) (= (logand bytes (- bytes 1)) 0))
    (host-write-string "gpu: invalid host page size, using 4096 bytes")
    (host-newline)
    (return-from gpu-page-shift 12))
  (let ((shift 0))
    (declare (type (unsigned-byte 8) shift))
    (loop while (> bytes 1) do (setq bytes (ash bytes -1) shift (+ shift 1)))
    shift))

(defhost host-mem-read8 ((ea (unsigned-byte 32))) (unsigned-byte 8)
  (aref (guest-page ea) (logand ea 4095)))

(defhost host-mem-write8 ((ea (unsigned-byte 32)) (value (unsigned-byte 8))) nil
  (setf (aref (guest-page ea) (logand ea 4095)) value)
  nil)

(defhost host-mem-read16 ((ea (unsigned-byte 32))) (unsigned-byte 16)
  (logior (ash (host-mem-read8 ea) 8) (host-mem-read8 (ldb (byte 32 0) (+ ea 1)))))
(defhost host-mem-read32 ((ea (unsigned-byte 32))) (unsigned-byte 32)
  (logior (ash (host-mem-read16 ea) 16) (host-mem-read16 (ldb (byte 32 0) (+ ea 2)))))
(defhost host-mem-read64 ((ea (unsigned-byte 32))) (unsigned-byte 64)
  (logior (ash (host-mem-read32 ea) 32) (host-mem-read32 (ldb (byte 32 0) (+ ea 4)))))
(defhost host-mem-read128 ((ea (unsigned-byte 32))) (unsigned-byte 128)
  (logior (ash (host-mem-read64 ea) 64) (host-mem-read64 (ldb (byte 32 0) (+ ea 8)))))

(defhost host-mem-write16 ((ea (unsigned-byte 32)) (value (unsigned-byte 16))) nil
  (host-mem-write8 ea (ldb (byte 8 8) value))
  (host-mem-write8 (ldb (byte 32 0) (+ ea 1)) (ldb (byte 8 0) value)))
(defhost host-mem-write32 ((ea (unsigned-byte 32)) (value (unsigned-byte 32))) nil
  (host-mem-write16 ea (ldb (byte 16 16) value))
  (host-mem-write16 (ldb (byte 32 0) (+ ea 2)) (ldb (byte 16 0) value)))
(defhost host-mem-write64 ((ea (unsigned-byte 32)) (value (unsigned-byte 64))) nil
  (host-mem-write32 ea (ldb (byte 32 32) value))
  (host-mem-write32 (ldb (byte 32 0) (+ ea 4)) (ldb (byte 32 0) value)))
(defhost host-mem-write128 ((ea (unsigned-byte 32)) (value (unsigned-byte 128))) nil
  (host-mem-write64 ea (ldb (byte 64 64) value))
  (host-mem-write64 (ldb (byte 32 0) (+ ea 8)) (ldb (byte 64 0) value)))

;;; ---- the wide space ----------------------------------------------------------------
;;; Addresses of 64 bits, which the ISA's DEFMEM masks to its :space bits
;;; before the access (WMEM-READ's EA is in the space).

(defvar *guest-wide-memory* (make-hash-table)
  "Reference implementation only: page number -> 4 KiB byte vector, of the wide space")

(defvar *ref-wmem-mask* #xFFFFFFFFFFFFFFFF
  "Reference implementation only: wide-space address mask set by host-wmem-reserve")

(defun guest-wide-page (ea)
  (let* ((a (logand ea *ref-wmem-mask*))
         (pn (ash a -12)))
    (or (gethash pn *guest-wide-memory*)
        (setf (gethash pn *guest-wide-memory*)
              (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)))))

;; reserve the wide space, 2^BITS bytes: once, before its first access. The
;; reference records the space's address mask
(defhost host-wmem-reserve ((bits (unsigned-byte 8))) nil
  (setq *ref-wmem-mask* (if (< bits 64) (- (ash 1 bits) 1) #xFFFFFFFFFFFFFFFF))
  nil)

(defhost host-wmem-is-identity () (unsigned-byte 8) 0)
(defhost host-mem-is-identity () (unsigned-byte 8) 0)

(defhost host-wmem-read8 ((ea (unsigned-byte 64))) (unsigned-byte 8)
  (aref (guest-wide-page ea) (logand ea 4095)))
(defhost host-wmem-write8 ((ea (unsigned-byte 64)) (value (unsigned-byte 8))) nil
  (setf (aref (guest-wide-page ea) (logand ea 4095)) value)
  nil)
(defhost host-wmem-read16 ((ea (unsigned-byte 64))) (unsigned-byte 16)
  (logior (host-wmem-read8 ea) (ash (host-wmem-read8 (ldb (byte 64 0) (+ ea 1))) 8)))
(defhost host-wmem-read32 ((ea (unsigned-byte 64))) (unsigned-byte 32)
  (logior (host-wmem-read16 ea) (ash (host-wmem-read16 (ldb (byte 64 0) (+ ea 2))) 16)))
(defhost host-wmem-read64 ((ea (unsigned-byte 64))) (unsigned-byte 64)
  (logior (host-wmem-read32 ea) (ash (host-wmem-read32 (ldb (byte 64 0) (+ ea 4))) 32)))
(defhost host-wmem-read128 ((ea (unsigned-byte 64))) (unsigned-byte 128)
  (logior (host-wmem-read64 ea) (ash (host-wmem-read64 (ldb (byte 64 0) (+ ea 8))) 64)))
(defhost host-wmem-write16 ((ea (unsigned-byte 64)) (value (unsigned-byte 16))) nil
  (host-wmem-write8 ea (ldb (byte 8 0) value))
  (host-wmem-write8 (ldb (byte 64 0) (+ ea 1)) (ldb (byte 8 8) value)))
(defhost host-wmem-write32 ((ea (unsigned-byte 64)) (value (unsigned-byte 32))) nil
  (host-wmem-write16 ea (ldb (byte 16 0) value))
  (host-wmem-write16 (ldb (byte 64 0) (+ ea 2)) (ldb (byte 16 16) value)))
(defhost host-wmem-write64 ((ea (unsigned-byte 64)) (value (unsigned-byte 64))) nil
  (host-wmem-write32 ea (ldb (byte 32 0) value))
  (host-wmem-write32 (ldb (byte 64 0) (+ ea 4)) (ldb (byte 32 32) value)))
(defhost host-wmem-write128 ((ea (unsigned-byte 64)) (value (unsigned-byte 128))) nil
  (host-wmem-write64 ea (ldb (byte 64 0) value))
  (host-wmem-write64 (ldb (byte 64 0) (+ ea 8)) (ldb (byte 64 64) value)))

;;; ---- two views of the same pages: aliases -------------------------------------------
;;;
;;; A machine whose kernel maps one physical page at two virtual addresses
;;; (the 3DS's FCRAM: each page at its linear heap address and at the
;;; address of its mapping; Horizon's shared memory on the Switch) describes
;;; it with an alias. Each argument is on a 4 KiB page, the two ranges do not
;;; overlap, and a size of 0 does nothing.
;;;
;;; The wide space:
;;;
;;;   * (host-wmem-alias to from size): the SIZE bytes at TO are the pages
;;;     at FROM from now on: a write at either shows at both. What was at
;;;     TO goes. FROM may have several aliases (code memory's owner and
;;;     slave), and at most 32 ranges are FROM of an alias in a run (the
;;;     unix resolute's table, CTIL_WMEM_ALIASES: one more stops the run,
;;;     with a message). The Switch's are its kernel's backing blocks of
;;;     shared memory and of code memory (src/os/horizon/kernel/shmem.lisp
;;;     and codemem.lisp, the shm-alias and codemem-alias switches).
;;;   * (host-wmem-unalias to size): the SIZE bytes at TO are pages of their
;;;     own again, zeroed. FROM keeps its bytes.
;;;   * (host-wmem-zero to size): the SIZE bytes at TO become zero, as a
;;;     program's freed memory does (the Switch's heap that SetHeapSize
;;;     shrinks, src/os/horizon/kernel/vmem.lisp). The host gives the
;;;     whole pages back, and they come again as zeros when they are next
;;;     touched; it writes zeros in the parts of pages at the ends. No page
;;;     of the range is an alias's TO (HOST-WMEM-UNALIAS ends one first).
;;;
;;; The flat memory (the names say FMEM, flat: HOST-MEM-ALIAS is the {4:28}
;;; host map's report, below):
;;;
;;;   * (host-fmem-share from size): the SIZE bytes at FROM become one memory
;;;     that later aliases show in part. Their bytes stay. A machine shares
;;;     its physical memory once, before its first alias; a range that a
;;;     shared one holds is shared already.
;;;   * (host-fmem-alias to from size): the SIZE bytes at TO are the pages at
;;;     FROM from now on: a write at either shows at both. What was at TO
;;;     goes. FROM in a shared range is a part of it; else FROM becomes a
;;;     shared range of its own, as HOST-FMEM-SHARE makes one. At most 16
;;;     ranges are shared in a run (the unix resolute's table,
;;;     CTIL_FMEM_ALIASES: one more stops the run, with a message).
;;;   * (host-fmem-unalias to size): the SIZE bytes at TO are pages of their
;;;     own again, zeroed. FROM keeps its bytes.
;;;   * (host-fmem-display from size): the SIZE bytes at FROM are the
;;;     machine's display memory: the display buffers that it scans out are
;;;     in it (the PS3's RSX local memory). Where the build shows a display
;;;     buffer in place (a window that takes a dma-buf of guest memory, the
;;;     window host's `guest' choice), the host makes the range one shared
;;;     memory now, as HOST-FMEM-SHARE does, so that the window can show its
;;;     pages with no copy; elsewhere it does nothing. Their bytes stay. A
;;;     machine says it at its boot and again after a state load.
;;;
;;; A state load gives guest memory with no alias: the machine makes its
;;; aliases again from its own tables (MACHINE-LOADED).
;;;
;;; The reference shares the page vectors of *GUEST-WIDE-MEMORY* and of
;;; *GUEST-MEMORY*. On 4 KiB hosts the unix resolute maps one memory with no
;;; file behind it at both places; on hosts whose page is larger than 4 KiB
;;; it keeps a 4 KiB software page table of aliased pages. The dos resolute
;;; shows the frames twice in the loader's page tables (X_ALIAS,
;;; tools/dosload/README.md) for the flat memory; its wide space has none
;;; (a second view there stops the run, with a message).

(defhost host-wmem-alias ((to (unsigned-byte 64)) (from (unsigned-byte 64)) (size (unsigned-byte 64))) nil
  (dotimes (i (ash size -12))
    (setf (gethash (+ (ash to -12) i) *guest-wide-memory*) (guest-wide-page (+ from (* i 4096)))))
  nil)

(defhost host-wmem-unalias ((to (unsigned-byte 64)) (size (unsigned-byte 64))) nil
  (dotimes (i (ash size -12))
    (remhash (+ (ash to -12) i) *guest-wide-memory*))
  nil)

(defhost host-wmem-zero ((to (unsigned-byte 64)) (size (unsigned-byte 64))) nil
  (let ((i 0))
    (loop while (< i size)
          do (let ((a (+ to i)))
               (if (and (= (logand a 4095) 0) (<= (+ i 4096) size))
                   (progn (remhash (ash a -12) *guest-wide-memory*) (setq i (+ i 4096)))
                   (progn (host-wmem-write8 a 0) (setq i (+ i 1))))))
    nil))

(defhost host-wmem-copy-from-flat ((dst (unsigned-byte 64)) (src (unsigned-byte 32)) (n (unsigned-byte 32)))
    (unsigned-byte 32)
  (dotimes (i n)
    (host-wmem-write8 (ldb (byte 64 0) (+ dst i))
                      (host-mem-read8 (ldb (byte 32 0) (+ src i)))))
  n)

(defhost host-wmem-copy-to-flat ((dst (unsigned-byte 32)) (src (unsigned-byte 64)) (n (unsigned-byte 32)))
    (unsigned-byte 32)
  (dotimes (i n)
    (host-mem-write8 (ldb (byte 32 0) (+ dst i))
                     (host-wmem-read8 (ldb (byte 64 0) (+ src i)))))
  n)

(defhost host-fmem-share ((from (unsigned-byte 32)) (size (unsigned-byte 32))) nil nil)

(defhost host-fmem-display ((from (unsigned-byte 32)) (size (unsigned-byte 32))) nil nil)

(defhost host-fmem-alias ((to (unsigned-byte 32)) (from (unsigned-byte 32)) (size (unsigned-byte 32))) nil
  (dotimes (i (ash size -12))
    (setf (gethash (+ (ash to -12) i) *guest-memory*) (guest-page (+ from (* i 4096)))))
  nil)

(defhost host-fmem-unalias ((to (unsigned-byte 32)) (size (unsigned-byte 32))) nil
  (dotimes (i (ash size -12))
    (remhash (+ (ash to -12) i) *guest-memory*))
  nil)

;;; ---- guest memory with nothing behind it ------------------------------------------
;;;
;;; (host-mem-guard ea size on): with ON 1 the guest's threads can neither
;;; read nor write the SIZE bytes of the flat memory at EA, whole host pages
;;; (64 KiB always are); with ON 0 they can again, and the bytes are those of
;;; before. 0, or -1 where the host cannot: nothing changed then. No access
;;; pays for it: the pages' rights are the host's, and an access there is a
;;; host fault. Its handler calls the program's entry "mem_fault" with the
;;; address, on the host thread that made the access and in the middle of it:
;;;
;;;   * 1: the access is made again, so the entry first gives the page back,
;;;     or waits until somebody did;
;;;   * 0: the fault is the host's to report, as without a guard.
;;;
;;; A run on one host thread has nobody else to give the page back: only a
;;; run on host threads (src/core/sched/host.lisp) guards memory. The unix
;;; resolute does it with mprotect and a handler of SIGSEGV and SIGBUS;
;;; MS-DOS's and Win32's answer -1, and so does the reference.

(defhost host-mem-guard ((ea (unsigned-byte 32)) (size (unsigned-byte 32)) (on (unsigned-byte 8))) (signed-byte 32)
  -1)

;;; 64-bit wide guest memory (HOST-WMEM-RESERVE) page guard: same contract as
;;; HOST-MEM-GUARD, dispatching faults in wide memory to the program's entry
;;; "wmem_fault" with (ea (unsigned-byte 64)) -> (unsigned-byte 32) (1 = retry,
;;; 0 = host fault).  Unix uses mprotect + SIGSEGV/SIGBUS; Win32 uses
;;; VirtualProtect + VEH; MS-DOS and the reference answer -1.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'host-wmem-guard))

(defhost host-wmem-guard ((ea (unsigned-byte 64)) (size (unsigned-byte 64)) (on (unsigned-byte 8))) (signed-byte 32)
  -1)

;;; ---- byte order (docs/norm.md, topic 8) ----------------------------------------
;;;
;;; The order in which an n-bit HOST-MEM-READ assembles bytes is the core
;;; memory's layout, *MEM-LAYOUT*: the host's concern, a build constant
;;; (:be today). Every access says its own byte order, and the expansion
;;; swaps exactly when that order differs from the layout.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mem-layout* :be "the byte order of the core memory's n-bit accesses: :be or :le")

  (defun mem-order-key (order env)
    "ORDER (:be, :le, :big, :little, or a form that expands to one in ENV) as :be or :le"
    (let ((o (if (keywordp order) order (static-value order env))))
      (ecase o ((:be :big) :be) ((:le :little :word :barrier) :le))))

  (defun mem-swap-p (n order env)
    (and (> n 8) (not (eq (mem-order-key order env) *mem-layout*))))

  (defvar *wmem-layout* :le "the byte order of the wide space's n-bit accesses")

  (defun wmem-swap-p (n order env)
    (and (> n 8) (not (eq (mem-order-key order env) *wmem-layout*)))))

;; the build's wide guest memory (XSPE_MEM_WIDE, cmake/switch.cmake): with the switch :mem-wide the flat 4 GiB is the
;; first 4 GiB of a wide space of +MEM-WIDE-BITS+ bits (the resolute maps them as one: CTIL_MEM_IN_WMEM), and MEM-READ,
;; MEM-WRITE and MEM-CAS take EA modulo 2^39 there, so that an address the guest gives past 4 GiB is that address.
;; Read when a use expands (the build model loads after this file); no build model: the flat 4 GiB
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +mem-wide-bits+ 39 "the wide guest memory's bits under :mem-wide (CTIL_MEM_IN_WMEM in cmake/kit.cmake)")
  (defun mem-wide-p ()
    "the build's guest memory is the wide one (the switch :mem-wide): a constant of the build"
    (and (fboundp 'build-features) (member :mem-wide (funcall 'build-features)) t)))

;; (mem-read n ea [order]) / (mem-write n ea value [order]): an n-bit access
;; in byte order ORDER (:be or :le; a model form; default :be, the
;; pre-norm spelling), n one of 8 16 32 64 128; ea is taken modulo 2^32
;; (modulo 2^39 under :mem-wide: the wide space's access, the same bytes below 4 GiB)
(defmacro mem-read (n ea &optional (order :be) &environment env)
  (if (mem-wide-p)
      (let ((read `(,(ecase n (8 'host-wmem-read8) (16 'host-wmem-read16) (32 'host-wmem-read32)
                             (64 'host-wmem-read64) (128 'host-wmem-read128))
                    (ldb (byte ,+mem-wide-bits+ 0) ,ea))))
        (if (wmem-swap-p n order env) `(bswap ,n ,read) read))
      (let ((read `(,(ecase n (8 'host-mem-read8) (16 'host-mem-read16) (32 'host-mem-read32)
                             (64 'host-mem-read64) (128 'host-mem-read128))
                    (ldb (byte 32 0) ,ea))))
        (if (mem-swap-p n order env) `(bswap ,n ,read) read))))

(defmacro mem-write (n ea value &optional (order :be) &environment env)
  (if (mem-wide-p)
      `(,(ecase n (8 'host-wmem-write8) (16 'host-wmem-write16) (32 'host-wmem-write32)
                  (64 'host-wmem-write64) (128 'host-wmem-write128))
        (ldb (byte ,+mem-wide-bits+ 0) ,ea)
        ,(if (wmem-swap-p n order env) `(bswap ,n (ldb (byte ,n 0) ,value)) `(ldb (byte ,n 0) ,value)))
      `(,(ecase n (8 'host-mem-write8) (16 'host-mem-write16) (32 'host-mem-write32)
                  (64 'host-mem-write64) (128 'host-mem-write128))
        (ldb (byte 32 0) ,ea)
        ,(if (mem-swap-p n order env) `(bswap ,n (ldb (byte ,n 0) ,value)) `(ldb (byte ,n 0) ,value)))))

;; (wmem-read n ea [order]) / (wmem-write n ea value [order]): an n-bit
;; access of the wide space at EA (64 bits, already in the space), in byte
;; order ORDER (default :le, the space's own)
(defmacro wmem-read (n ea &optional (order :le) &environment env)
  (let ((read `(,(ecase n (8 'host-wmem-read8) (16 'host-wmem-read16) (32 'host-wmem-read32)
                         (64 'host-wmem-read64) (128 'host-wmem-read128))
                ,ea)))
    (if (wmem-swap-p n order env) `(bswap ,n ,read) read)))

(defmacro wmem-write (n ea value &optional (order :le) hook &environment env)
  (let ((a (gensym "A"))
        (fn (ecase n (8 'host-wmem-write8) (16 'host-wmem-write16) (32 'host-wmem-write32)
                     (64 'host-wmem-write64) (128 'host-wmem-write128)))
        (val (if (wmem-swap-p n order env) `(bswap ,n (ldb (byte ,n 0) ,value)) `(ldb (byte ,n 0) ,value))))
    (if hook
        `(let ((,a ,ea))
           (,fn ,a ,val)
           (,hook ,a ,(floor n 8))
           nil)
        `(,fn ,ea ,val))))

;; (smem-read slot bits n ea [order]) / (smem-write slot bits n ea value [order] [hook]):
;; an n-bit access of a per-state byte-array secondary space (SLOT cpu) of
;; size 2^BITS (e.g. the SPU's 256 KiB local store), wrapping modulo 2^BITS
(defmacro smem-read (slot bits n ea &optional (order :le) &environment env)
  (when (eq order :word)
    (return-from smem-read
      `(aref ,slot (mod (ash (wrap 32 ,ea) -2) ,(if (eq slot 'core:*shade-shared*) 'core:*shade-shared-words* `(length ,slot))))))
  (let ((mask (1- (ash 1 bits)))
        (k (floor n 8))
        (be (eq (mem-order-key order env) :be))
        (a (gensym "A")))
    (if (= k 1)
        `(aref (,slot cpu) (logand ,ea ,mask))
        `(let ((,a ,ea))
           (the (unsigned-byte ,n)
                (logior ,@(loop for i below k
                                for shift = (* 8 (if be (- k 1 i) i))
                                collect `(ash (the (unsigned-byte ,n)
                                                   (aref (,slot cpu) (logand (+ ,a ,i) ,mask)))
                                              ,shift))))))))

(defmacro smem-write (slot bits n ea value &optional (order :le) hook wanted &environment env)
  (when (eq order :barrier)
    (return-from smem-write (if hook `(,hook cpu ,ea ,value) nil)))
  (when (eq order :word)
    (return-from smem-write
      `(progn (setf (aref ,slot (mod (ash (wrap 32 ,ea) -2) ,(if (eq slot 'core:*shade-shared*) 'core:*shade-shared-words* `(length ,slot)))) (wrap 32 ,value)) nil)))
  (let ((mask (1- (ash 1 bits)))
        (k (floor n 8))
        (be (eq (mem-order-key order env) :be))
        (a (gensym "A"))
        (v (gensym "V")))
    (if (= k 1)
        `(let ((,a ,ea))
           (setf (aref (,slot cpu) (logand ,a ,mask)) (ldb (byte 8 0) ,value))
           ,@(when hook (if wanted `((unless (= (reg ,wanted) 0) (,hook cpu ,a 1))) `((,hook cpu ,a 1))))
           nil)
        `(let ((,a ,ea) (,v (ldb (byte ,n 0) ,value)))
           (declare (type (unsigned-byte ,n) ,v))
           ,@(loop for i below k
                   for shift = (* 8 (if be (- k 1 i) i))
                   collect `(setf (aref (,slot cpu) (logand (+ ,a ,i) ,mask)) (ldb (byte 8 ,shift) ,v)))
           ,@(when hook (if wanted `((unless (= (reg ,wanted) 0) (,hook cpu ,a ,k))) `((,hook cpu ,a ,k))))
           nil))))

;;; ---- the ISA's memory ---------------------------------------------------------------
;;;
;;;   (defmem mips :order :le :addr-width 32 [:bus mips-bus] [:space bits] [:slot acc]
;;;                [:instances n] [:write-hook fn]
;;;                [:write-filter (:pages file :written file :wanted file :page-shift s [:aligned t])])
;;;   (mem n a) (set-mem n a v)   an access in the ISA's order at (ea a)
;;;   (ea x)                      (wrap addr-width x): the effective address
;;;   (mem-order)                 the ISA's order, :be or :le
;;; With :bus PREFIX (a symbol, or a model form giving one or nil), (mem 32
;;; a) is (PREFIX-read32 (wrap 32 a)) and (set-mem 32 a v)
;;; (PREFIX-write32 (wrap 32 a) (wrap 32 v)), the address wrapped to
;;; :addr-width when it is wider than 32 (A64's 64): a machine's bus, whose
;;; functions read and write values in the ISA's order. With :space BITS,
;;; the accesses are in a declared secondary space of 2^BITS bytes: the
;;; global wide space (WMEM-READ / WMEM-WRITE) when :slot is absent, or a
;;; per-state wrapping byte array (SMEM-READ / SMEM-WRITE on (SLOT cpu))
;;; when :slot is given. A declared secondary space also defines a no-op
;;; write hook (<state>-mem-wrote cpu addr nbytes) that a recompiler may
;;; redefine to invalidate code pages, and optional :instances N declares
;;; per-instance local code memory (N instances of 2^BITS bytes).
;;; :write-filter, on a space held in the state, says which writes the hook
;;; hears of, in three of the state's one-register files (DEFREGS): each
;;; store first marks the pages (2^S bytes each) it writes in :written and
;;; sets :wanted to the pages of those that :pages holds (the recompiler's
;;; code pages, which it keeps there), and the hook is called only when
;;; :wanted is not 0 (:aligned: no store crosses a page, so its first byte's
;;; page is all it writes). The marks are written as the store's own state writes,
;;; so a recompiler plans them as it plans the instruction, and calls the
;;; hook after the instruction only when :wanted says so (space.lisp).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mems* (make-hash-table :test 'eq) "state type -> its memory plist")

  (defun find-mem (key &optional (errorp t))
    (or (gethash (isa-key key) *mems*)
        (and errorp (error "no memory is declared for ~S (DEFMEM)" key))))

  (defun env-mem (env form) (find-mem (isa-in-scope env form)))

  (defun bus-fn (prefix dir n)
    (intern (format nil "~A-~A~D" (symbol-name prefix) dir n) (symbol-package prefix)))

  (defun mem-bus (m env)
    "the bus prefix of the memory plist M in ENV: its :bus, a symbol or a
     model form that expands to one (or to nil, no bus)"
    (let ((b (getf m :bus)))
      (if (consp b) (static-value b env) b)))

  (defun mem-addr-width (m env)
    "the address width of the memory plist M in ENV: its :addr-width, an
     integer or a model form that expands to one"
    (let ((w (getf m :addr-width)))
      (if (consp w) (static-value w env) w)))

  (defun bus-order-form (order n)
    "the ORDER argument of an N-bit flat access: none for a byte"
    (if (= n 8) nil (list order)))

  (defun bus-flat-form (flat n a order &optional (v nil write-p))
    "the flat memory's N-bit read (or, with V, write) at A in ORDER, as FLAT, a DEFBUS's flat path
     (the memory's :busflat), says: the wide space at A's low :space bits, or the flat memory at A,
     or at (logand A :addr-mask)"
    (let ((space (getf flat :space)) (mask (getf flat :addr-mask)))
      (cond ((and space write-p) `(wmem-write ,n (ldb (byte ,space 0) ,a) ,v ,order nil))
            (space `(wmem-read ,n (ldb (byte ,space 0) ,a) ,order))
            (t (let ((addr (if mask `(logand ,a ,mask) a)))
                 (if write-p
                     `(mem-write ,n ,addr ,v ,@(bus-order-form order n))
                     `(mem-read ,n ,addr ,@(bus-order-form order n))))))))

  ;; the inline window (src/core/bus.lisp, "The window inline"): an access through a bus whose
  ;; machine declared its map (DEFBUSMAP) compares the map's window in place, RAM's path the flat
  ;; access with no call; BUS-DECODE-STRATEGY (bus.lisp) prices :window against :inline under
  ;; the host CPU cost model
  (defun bus-ram-p (d) (getf (cdddr d) :ram))

  (defun bus-window (devices)
    "the window of DEVICES' own ((name base size ...) ...), the map's RAM aside: (values lo span),
     every device in [lo, lo+span)"
    (let* ((devs (remove-if #'bus-ram-p devices))
           (lo (reduce #'min devs :key #'second))
           (hi (reduce #'max devs :key (lambda (d) (+ (second d) (third d))))))
      (values lo (- hi lo))))

  (defun bus-in-range-form (a base size)
    "A (a 32-bit variable) in [BASE, BASE+SIZE): one subtract and an unsigned compare, or the compare
     alone from 0"
    (if (= base 0) `(< ,a ,size) `(< (wrap 32 (- ,a ,base)) ,size)))

  (defun bus-window-form (devices a)
    "A (a 32-bit variable) in the window of DEVICES and in no RAM of the map inside it (:ram, the flat
     memory: the VTCM between the DSPs' devices): one compare, and one a RAM inside"
    (multiple-value-bind (lo span) (bus-window devices)
      (let ((rams (remove-if-not (lambda (d) (and (bus-ram-p d) (< (second d) (+ lo span))
                                                   (> (+ (second d) (third d)) lo)))
                                 devices)))
        (if rams
            `(and ,(bus-in-range-form a lo span)
                  ,@(loop for r in rams collect `(not ,(bus-in-range-form a (second r) (third r)))))
            (bus-in-range-form a lo span)))))

  (defun bus-full-window-p (devices &optional addr-mask)
    "true when DEVICES' window covers every address in [0, limit), where limit is 1+ADDR-MASK or 2^32"
    (multiple-value-bind (lo span) (bus-window devices)
      (let ((limit (if addr-mask (1+ addr-mask) #x100000000)))
        (and (= lo 0) (>= span limit)))))

  (defun bus-default-form (default a n write-p &optional v)
    "the :default access form at A (a 32-bit masked variable) for width N"
    (if write-p
        `(,(getf default :write) ,a ,(floor n 8) (wrap 64 ,v))
        `(wrap ,n (,(getf default :read) ,a ,(floor n 8)))))

  (defun bus-in-rams-form (rams a)
    (if (rest rams)
        `(or ,@(loop for r in rams collect (bus-in-range-form a (second r) (third r))))
        (bus-in-range-form a (second (first rams)) (third (first rams)))))

  (defun bus-window-dispatch (devices a hit flat-miss &key addr-mask (outside-miss flat-miss outside-p))
    "branch on A (a 32-bit variable, already masked by ADDR-MASK if given) in the device window of
     DEVICES and outside any :ram hole: HIT on a device-window hit, FLAT-MISS on :ram, OUTSIDE-MISS
     (default FLAT-MISS) outside the window and outside any :ram. Nested IFs keep the outer window
     compare a short-circuit branch before any in-window RAM hole check so C compilers do not
     speculate the RAM hole compare on accesses outside the window."
    (multiple-value-bind (lo span) (bus-window devices)
      (let* ((hi (+ lo span))
             (in-rams (remove-if-not (lambda (d) (and (bus-ram-p d) (< (second d) hi)
                                                      (> (+ (second d) (third d)) lo)))
                                     devices))
             (out-rams (when outside-p
                         (remove-if-not (lambda (d) (and (bus-ram-p d)
                                                         (or (< (second d) lo) (> (+ (second d) (third d)) hi))))
                                        devices)))
             (inside (if in-rams `(if ,(bus-in-rams-form in-rams a) ,flat-miss ,hit) hit))
             (outside (if out-rams `(if ,(bus-in-rams-form out-rams a) ,flat-miss ,outside-miss) outside-miss)))
        (if (bus-full-window-p devices addr-mask)
            inside
            `(if ,(bus-in-range-form a lo span) ,inside ,outside)))))

  (defun bus-dispatch-form (devices a n otherwise write-p &optional v default addr-mask)
    "the decode of DEVICES for the N-bit access at A (a 32-bit variable, already masked by ADDR-MASK
     if given): the window's compare, then each device's, its RFN (offset bytes) -> the value or
     (WRITE-P) WFN (offset bytes V); OTHERWISE in the map's :ram, and DEFAULT (when given, else
     OTHERWISE) outside all devices and :ram"
    (let* ((devs (remove-if #'bus-ram-p devices))
           (gap (if default (bus-default-form default a n write-p v) otherwise)))
      (flet ((access (base props)
               (let ((off (if (= base 0) a `(wrap 32 (- ,a ,base)))))
                 (if write-p
                     `(,(getf props :write) ,off ,(floor n 8) (wrap 64 ,v))
                     `(wrap ,n (,(getf props :read) ,off ,(floor n 8)))))))
        (let ((body (if (rest devs)
                        `(cond ,@(loop for (nil base size . props) in devs
                                       collect `(,(bus-in-range-form a base size) ,(access base props)))
                               (t ,gap))
                        ;; one device: its range is the window
                        (access (second (first devs)) (cdddr (first devs))))))
          (if default
              (bus-window-dispatch devices a body otherwise :addr-mask addr-mask :outside-miss gap)
              (bus-window-dispatch devices a body otherwise :addr-mask addr-mask))))))

  (defun bus-access-form (m env prefix n a &optional (v nil write-p))
    "MEM's or (with V) SET-MEM's N-bit access at A through the bus PREFIX of memory M: the call of
     PREFIX-readN or PREFIX-writeN, or, when the machine declared PREFIX's map (DEFBUSMAP, known
     when the access expands), the map's window compared in place: the flat memory (or :default)
     outside it with no call, and inside it either the full device decode or the bus function's
     call as priced by BUS-DECODE-STRATEGY (src/core/bus.lisp) under the build's CPU cost model;
     the map's RAM (:ram) is the flat memory"
    (let* ((aw (max 32 (mem-addr-width m env)))
           (map (getf m :busmap))
           (devices (and map (eq (getf map :prefix) prefix) (getf map :devices))))
      (if (not devices)
          (if write-p
              `(,(bus-fn prefix "WRITE" n) (wrap ,aw ,a) (wrap ,n ,v))
              `(,(bus-fn prefix "READ" n) (wrap ,aw ,a)))
          (let* ((g (gensym "A")) (gv (gensym "V"))
                 (order (mem-order-key (getf m :order) env))
                 (busflat (getf m :busflat))
                 (mask (or (getf map :addr-mask) (getf busflat :addr-mask)))
                 (default (getf map :default))
                 (addr-expr (if mask `(logand (wrap 32 ,a) ,mask) `(wrap 32 ,a)))
                 ;; g is already masked when mask covers busflat's :addr-mask
                 (flat-spec (if (and mask (eql mask (getf busflat :addr-mask)))
                                (let ((copy (copy-list busflat))) (remf copy :addr-mask) copy)
                                busflat))
                 (flat (if write-p
                           `(progn ,(bus-flat-form flat-spec n g order gv) nil)
                           (bus-flat-form flat-spec n g order)))
                 (call (if write-p `(,(bus-fn prefix "WRITE" n) ,g ,gv) `(,(bus-fn prefix "READ" n) ,g))))
            (unless (= aw 32)
              (error "the bus ~S: a map (DEFBUSMAP) over a ~D-bit address" prefix aw))
            (when (and write-p (member n (getf busflat :lanes)))
              (error "the bus ~S: a map (DEFBUSMAP) under the ~D-bit writes' data lanes" prefix n))
            `(let ((,g ,addr-expr) ,@(when write-p `((,gv (wrap ,n ,v)))))
               ,(if (and (fboundp 'bus-decode-strategy)
                         (eq (funcall 'bus-decode-strategy devices :addr-mask mask) :inline))
                    (bus-dispatch-form devices g n flat write-p gv default mask)
                    (if default
                        (bus-window-dispatch devices g call flat
                                             :addr-mask mask
                                             :outside-miss (bus-default-form default g n write-p gv))
                        (bus-window-dispatch devices g call flat :addr-mask mask)))))))))

(defmacro defmem (state &key (order :be) (addr-width 32) bus space slot instances write-hook write-filter host-map fastmem stack-subspace)
  "declare the memory of the ISA of state type STATE: its byte ORDER (a
   keyword or a model form), ADDR-WIDTH, and optionally a machine's BUS,
   or a secondary SPACE of 2^BITS bytes (global wide space, or per-state
   byte array SLOT, with optional per-instance count INSTANCES and
   WRITE-HOOK called on writes), and a machine's HOST-MAP (a macro: guest
   address -> 32-bit host offset) for a build whose host map is not :flat.
   FASTMEM: omit per-access software address masking on a global wide space,
   relying on host fault recovery (VEH/SIGSEGV) for out-of-range accesses.
   STACK-SUBSPACE: optional (NEG-LO-SLOT NEG-SIZE-SLOT) state slots for
   generalized per-thread :stack subspace bounds checks (src/rec/stack.lisp)."
  (let* ((hook (when space
                 (or write-hook
                     (intern (format nil "~A-MEM-WROTE" (symbol-name state)) (symbol-package state)))))
         (atype (if (or (consp addr-width) (> addr-width 32)) 'u64 'u32)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ',state *mems*)
               (list :order ',order :addr-width ',addr-width :bus ',bus :space ,space :slot ',slot
                     :instances ,instances :write-hook ',hook :write-hook-explicit ,(and write-hook t)
                     :write-filter ',write-filter :fastmem ,fastmem :stack-subspace ',stack-subspace
                     ;; a machine's DEFMEM-HOST-MAP may come first
                     :host-map (or ',host-map (getf (gethash ',state *mems*) :host-map))
                     ;; and a machine's DEFBUSMAP (src/core/bus.lisp)
                     :busmap (getf (gethash ',state *mems*) :busmap)
                     :busflat (getf (gethash ',state *mems*) :busflat))))
       ,@(when hook
           (if slot
               `((defun ,hook (cpu addr nbytes)
                   "the write hook of a space held in the state: NBYTES were written at ADDR -> true when
                    code was written over (recompiled code then leaves its block). Empty here; a
                    recompiler whose guest keeps code in the space redefines it"
                   (declare (type ,state cpu) (type ,atype addr) (type u32 nbytes) (ignore cpu addr nbytes))
                   (the boolean nil)))
               `((defun ,hook (addr nbytes)
                   "the write hook of the wide space, as the one of a space held in a state"
                   (declare (type ,atype addr) (type u32 nbytes) (ignore addr nbytes))
                   (the boolean nil)))))
       ',state)))

(defmacro ea (x &environment env)
  `(wrap ,(mem-addr-width (env-mem env `(ea ,x)) env) ,x))

;;; ---- the host map: a guest address to an offset in the flat 4 GiB -------------------
;;;
;;; The flat memory's accesses (MEM-READ, MEM-WRITE, MEM-CAS) take a 32-bit
;;; offset. How a guest address becomes that offset is chosen at build time
;;; (the build model's :host-map, XSPE_HOST_MAP, cmake/switch.cmake) and is
;;; semantics: (host-ea a) expands in MEM, SET-MEM and CAS-MEM, so every
;;; tile that reads or writes memory computes it and every proof of a tile
;;; covers it (docs/design.md, "Guest addresses on a 32-bit host"):
;;;
;;;   :flat     the low 32 bits (every build before the i386 host; the PS3's
;;;             PPU, whose effective addresses are 32 bits, and every 32-bit
;;;             guest)
;;;   :r4o28    the generic map for a 64-bit guest with no translation of
;;;             its own on a 32-bit host, the user's {4:28}:
;;;               host = (guest >> 60) << 28 | (guest & #x0FFFFFFF)
;;;             16 regions of 256 MiB. Bits 59:28 are dropped: two addresses
;;;             that differ only there alias. A build with the switch
;;;             mem-alias-check (on in a Debug build) calls host-mem-alias for
;;;             such an address; a release build has no check and no cost.
;;;   (:xor K)  host = (guest XOR K) mod 2^32: relocation by one XOR, its own
;;;             inverse, no table; K a build-time constant
;;;
;;; A machine whose memory map is not the generic one gives its own: DEFMEM's
;;; :host-map NAME, a macro (NAME a) -> the 32-bit offset in core's
;;; vocabulary. It is used only in a build whose map is not :flat, so the
;;; machine's x86-64 builds are unchanged.

;; (defmem-host-map state name): the machine's own map for the memory of state type STATE (src/sys/<m>),
;; a macro NAME: (NAME a) -> the 32-bit offset; used in a build whose map is not :flat
(defmacro defmem-host-map (state name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (getf (gethash ',state *mems*) :host-map) ',name)
     ',state))

(defhost host-mem-alias ((ea (unsigned-byte 64))) nil
  (error "guest address ~X: its bits 59:28 are dropped by the {4:28} host map (they alias)" ea))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun host-map-kind ()
    "the build's host map: :flat, :r4o28 or (:xor k)"
    (let ((v (getf (find-model 'build nil) :host-map :flat)))
      (cond ((member v '(:flat :r4o28)) v)
            ((and (consp v) (eq (car v) :xor) (integerp (second v))) v)
            (t (error "the build's :host-map ~S: :flat, :r4o28 or (:xor k)" v))))))

(defmacro host-ea-r4o28 (a)
  "the generic {4:28} map of a 64-bit guest address"
  `(logior (ash (ldb (byte 4 60) ,a) 28) (ldb (byte 28 0) ,a)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun host-ea-form (a env)
    "the offset form of MEM, SET-MEM and CAS-MEM: (ea A) as before in a :flat build, else (host-ea A)"
    (declare (ignore env))
    (if (eq (host-map-kind) :flat) `(ea ,a) `(host-ea ,a))))

(defmacro host-ea (a &environment env)
  "guest address A (wrapped to the ISA's address width) -> the 32-bit offset in the flat memory"
  (let* ((m (env-mem env '(host-ea))) (map (host-map-kind)) (aw (mem-addr-width m env)))
    (cond ((eq map :flat) `(ea ,a))
          ((getf m :host-map) `(,(getf m :host-map) (wrap ,aw ,a)))
          ((consp map) `(ldb (byte 32 0) (logxor (wrap ,aw ,a) ,(second map))))
          ((<= aw 32) `(wrap 32 ,a))
          ((member :mem-alias-check (build-features))
           (let ((g (gensym "EA")))
             `(let ((,g (wrap ,aw ,a)))
                (unless (= (ldb (byte 32 28) ,g) 0) (host-mem-alias ,g))
                (host-ea-r4o28 ,g))))
          (t `(host-ea-r4o28 (wrap ,aw ,a))))))

(defmacro mem-order (&environment env)
  (mem-order-key (getf (env-mem env '(mem-order)) :order) env))

(defmacro mem (n a &environment env)
  (let* ((m (env-mem env `(mem ,n))) (bus (mem-bus m env)))
    (cond (bus (bus-access-form m env bus n a))
          ((and (getf m :space) (getf m :slot))
           `(smem-read ,(getf m :slot) ,(getf m :space) ,n (ldb (byte ,(getf m :space) 0) ,a)
                       ,(mem-order-key (getf m :order) env)))
          ((getf m :space)
           `(wmem-read ,n ,(if (getf m :fastmem) `(wrap 64 ,a) `(ldb (byte ,(getf m :space) 0) ,a))
                       ,(mem-order-key (getf m :order) env)))
          (t `(mem-read ,n ,(host-ea-form a env) ,(mem-order-key (getf m :order) env))))))

(defmacro set-mem (n a v &environment env)
  (let* ((m (env-mem env `(set-mem ,n))) (bus (mem-bus m env)))
    (cond (bus (bus-access-form m env bus n a v))
          ((and (getf m :space) (getf m :slot) (getf m :write-filter))
           (let* ((f (getf m :write-filter)) (bits (getf m :space)) (sh (getf f :page-shift))
                  (k (floor n 8)) (ad (gensym "A")) (pg (gensym "PAGES")))
             (unless (and (integerp sh) (< 0 sh bits) (<= (- bits sh) 6)
                          (getf f :pages) (getf f :written) (getf f :wanted))
               (error "DEFMEM ~S: :write-filter ~S needs :pages, :written, :wanted and a :page-shift that ~
                       makes at most 64 pages of the space's ~D bits" (isa-in-scope env '(set-mem)) f bits))
             ;; a page's bit as a 64-bit shift by a count masked to 6 bits, as the host's shift is
             `(let* ((,ad (ldb (byte ,bits 0) ,a))
                     (,pg ,(if (getf f :aligned)
                               `(wrap 64 (ash 1 (logand (ash ,ad ,(- sh)) 63)))
                               `(logior (wrap 64 (ash 1 (logand (ash ,ad ,(- sh)) 63)))
                                        (wrap 64 (ash 1 (logand (ash (ldb (byte ,bits 0) (+ ,ad ,(- k 1))) ,(- sh)) 63)))))))
                (set-reg ,(getf f :written) (logior (reg ,(getf f :written)) ,pg))
                (set-reg ,(getf f :wanted) (logand (reg ,(getf f :pages)) ,pg))
                (smem-write ,(getf m :slot) ,bits ,n ,ad ,v ,(mem-order-key (getf m :order) env)
                            ,(getf m :write-hook) ,(getf f :wanted)))))
          ((and (getf m :space) (getf m :slot))
           `(smem-write ,(getf m :slot) ,(getf m :space) ,n (ldb (byte ,(getf m :space) 0) ,a) ,v
                        ,(mem-order-key (getf m :order) env) ,(getf m :write-hook)))
          ((getf m :space)
           `(wmem-write ,n ,(if (getf m :fastmem) `(wrap 64 ,a) `(ldb (byte ,(getf m :space) 0) ,a)) ,v
                        ,(mem-order-key (getf m :order) env) ,(getf m :write-hook)))
          (t `(mem-write ,n ,(host-ea-form a env) ,v ,(mem-order-key (getf m :order) env))))))

;;; ---- compare-and-swap ------------------------------------------------------------
;;;
;;; (mem-cas n ea old new [order]), (wmem-cas n ea old new [order]): the
;;; n-bit word at EA (n one of 8 16 32 64), in byte order ORDER, is OLD:
;;; it becomes NEW -> 1; it is not -> 0, nothing written. One step that no
;;; other compare-and-swap or store of another host thread splits: the
;;; guest's exclusives and reservations in a build whose guest threads are
;;; host threads (XSPE_THREADS_HOST, src/core/sched/host.lisp, each ISA's CAS
;;; switch). (wmem-cas128 ea oldlo oldhi newlo newhi): the 16 bytes at EA,
;;; 16-aligned, the low doubleword first (A64's pair of doublewords).
;;; (cas-mem n a old new) and (cas-mem128 a oldlo oldhi newlo newhi) are
;;; the ISA's memory's, as MEM is (the 128-bit one the wide space's only).

(defhost host-mem-cas32 ((ea (unsigned-byte 32)) (old (unsigned-byte 32)) (new (unsigned-byte 32)))
    (unsigned-byte 8)
  (if (= (host-mem-read32 ea) old) (progn (host-mem-write32 ea new) 1) 0))
(defhost host-mem-cas64 ((ea (unsigned-byte 32)) (old (unsigned-byte 64)) (new (unsigned-byte 64)))
    (unsigned-byte 8)
  (if (= (host-mem-read64 ea) old) (progn (host-mem-write64 ea new) 1) 0))

(defhost host-wmem-cas8 ((ea (unsigned-byte 64)) (old (unsigned-byte 8)) (new (unsigned-byte 8)))
    (unsigned-byte 8)
  (if (= (host-wmem-read8 ea) old) (progn (host-wmem-write8 ea new) 1) 0))
(defhost host-wmem-cas16 ((ea (unsigned-byte 64)) (old (unsigned-byte 16)) (new (unsigned-byte 16)))
    (unsigned-byte 8)
  (if (= (host-wmem-read16 ea) old) (progn (host-wmem-write16 ea new) 1) 0))
(defhost host-wmem-cas32 ((ea (unsigned-byte 64)) (old (unsigned-byte 32)) (new (unsigned-byte 32)))
    (unsigned-byte 8)
  (if (= (host-wmem-read32 ea) old) (progn (host-wmem-write32 ea new) 1) 0))
(defhost host-wmem-load32 ((ea (unsigned-byte 64))) (unsigned-byte 32)
  (host-wmem-read32 ea))
(defhost host-wmem-cas64 ((ea (unsigned-byte 64)) (old (unsigned-byte 64)) (new (unsigned-byte 64)))
    (unsigned-byte 8)
  (if (= (host-wmem-read64 ea) old) (progn (host-wmem-write64 ea new) 1) 0))
(defhost host-wmem-cas128 ((ea (unsigned-byte 64)) (oldlo (unsigned-byte 64)) (oldhi (unsigned-byte 64))
                           (newlo (unsigned-byte 64)) (newhi (unsigned-byte 64)))
    (unsigned-byte 8)
  (if (and (= (host-wmem-read64 ea) oldlo) (= (host-wmem-read64 (ldb (byte 64 0) (+ ea 8))) oldhi))
      (progn (host-wmem-write64 ea newlo) (host-wmem-write64 (ldb (byte 64 0) (+ ea 8)) newhi) 1)
      0))

(defmacro mem-cas (n ea old new &optional (order :be) &environment env)
  (if (mem-wide-p)
      `(wmem-cas ,n (ldb (byte ,+mem-wide-bits+ 0) ,ea) ,old ,new ,order)
      (let ((swap (mem-swap-p n order env)))
        `(,(ecase n (32 'host-mem-cas32) (64 'host-mem-cas64))
          (ldb (byte 32 0) ,ea)
          ,(if swap `(bswap ,n (ldb (byte ,n 0) ,old)) `(ldb (byte ,n 0) ,old))
          ,(if swap `(bswap ,n (ldb (byte ,n 0) ,new)) `(ldb (byte ,n 0) ,new))))))

(defmacro wmem-cas (n ea old new &optional (order :le) &environment env)
  (let ((swap (wmem-swap-p n order env)))
    `(,(ecase n (8 'host-wmem-cas8) (16 'host-wmem-cas16) (32 'host-wmem-cas32) (64 'host-wmem-cas64))
      ,ea
      ,(if swap `(bswap ,n (ldb (byte ,n 0) ,old)) `(ldb (byte ,n 0) ,old))
      ,(if swap `(bswap ,n (ldb (byte ,n 0) ,new)) `(ldb (byte ,n 0) ,new)))))

(defmacro wmem-cas128 (ea oldlo oldhi newlo newhi)
  `(host-wmem-cas128 ,ea ,oldlo ,oldhi ,newlo ,newhi))

(defmacro cas-mem (n a old new &environment env)
  (let ((m (env-mem env `(cas-mem ,n))))
    (cond ((mem-bus m env) (error "CAS-MEM: no compare-and-swap through a machine's bus"))
          ((getf m :space)
           `(wmem-cas ,n (ldb (byte ,(getf m :space) 0) ,a) ,old ,new ,(mem-order-key (getf m :order) env)))
          (t `(mem-cas ,n ,(host-ea-form a env) ,old ,new ,(mem-order-key (getf m :order) env))))))

(defmacro cas-mem128 (a oldlo oldhi newlo newhi &environment env)
  (let ((m (env-mem env '(cas-mem128))))
    (unless (and (getf m :space) (eq (mem-order-key (getf m :order) env) *wmem-layout*))
      (error "CAS-MEM128: only in the wide space, in its order"))
    `(wmem-cas128 (ldb (byte ,(getf m :space) 0) ,a) ,oldlo ,oldhi ,newlo ,newhi)))

;;; ---- atomic read-modify-write ------------------------------------------------------
;;;
;;; (rmw-mem n a op v [:cmp c] [:atomic t]): the n-bit word at A (n one of
;;; 8 16 32 64, and 128 for :cas) becomes (rmw-op op n old v c), -> OLD, the
;;; word it held. OP, a constant: :add (the sum, wrapped), :and, :or, :xor,
;;; :smax, :smin (the words as n-bit signed), :umax, :umin, :swap (V), :cas
;;; (V when OLD is C, else nothing is written). With :atomic t (the
;;; default) it is one step that no compare-and-swap or atomic of another
;;; host thread splits: the ISA's atomics in a build whose guest threads are
;;; host threads (A64's LSE, LDADD .. LDUMIN, SWP, CAS, CASP: its a64-cas
;;; switch). With :atomic nil it is the plain read and write, which one
;;; guest thread at a time needs. One primitive, the operation an argument
;;; (docs/a64-from-sail.md); the atomic form only in the wide space, in its
;;; order, as CAS-MEM128 (a host atomic of a byte-swapped word adds wrong).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rmw-ops* '(:add :and :or :xor :smax :smin :umax :umin :swap :cas)
    "RMW-MEM's operations; an operation's code for the host is its position")
  (defun rmw-code (op)
    (or (position op *rmw-ops*) (error "RMW-MEM: no operation ~S (~{~S~^ ~})" op *rmw-ops*))))

;; the word an operation stores, from the OLD word, the operand V and (:cas) the compare value C
(defmacro rmw-op (op n old v &optional (c 0))
  (ecase op
    (:add `(wrap ,n (+ ,old ,v)))
    (:and `(logand ,old ,v))
    (:or `(logior ,old ,v))
    (:xor `(logxor ,old ,v))
    (:smax `(if (> (sext ,n ,old) (sext ,n ,v)) ,old ,v))
    (:smin `(if (< (sext ,n ,old) (sext ,n ,v)) ,old ,v))
    (:umax `(if (> ,old ,v) ,old ,v))
    (:umin `(if (< ,old ,v) ,old ,v))
    (:swap v)
    (:cas `(if (= ,old ,c) ,v ,old))))

;; the same, OP a code of *RMW-OPS* at run time: the host functions' references
(defmacro rmw-op-code (code n old v c)
  `(case ,code
     ,@(loop for op in *rmw-ops* for i from 0 collect `(,i (rmw-op ,op ,n ,old ,v ,c)))
     (t ,old)))

(defhost host-wmem-rmw8 ((ea (unsigned-byte 64)) (op (unsigned-byte 8)) (v (unsigned-byte 8))
                         (c (unsigned-byte 8)))
    (unsigned-byte 8)
  (let ((old (host-wmem-read8 ea)))
    (host-wmem-write8 ea (rmw-op-code op 8 old v c))
    old))
(defhost host-wmem-rmw16 ((ea (unsigned-byte 64)) (op (unsigned-byte 8)) (v (unsigned-byte 16))
                          (c (unsigned-byte 16)))
    (unsigned-byte 16)
  (let ((old (host-wmem-read16 ea)))
    (host-wmem-write16 ea (rmw-op-code op 16 old v c))
    old))
(defhost host-wmem-rmw32 ((ea (unsigned-byte 64)) (op (unsigned-byte 8)) (v (unsigned-byte 32))
                          (c (unsigned-byte 32)))
    (unsigned-byte 32)
  (let ((old (host-wmem-read32 ea)))
    (host-wmem-write32 ea (rmw-op-code op 32 old v c))
    old))
(defhost host-wmem-rmw64 ((ea (unsigned-byte 64)) (op (unsigned-byte 8)) (v (unsigned-byte 64))
                          (c (unsigned-byte 64)))
    (unsigned-byte 64)
  (let ((old (host-wmem-read64 ea)))
    (host-wmem-write64 ea (rmw-op-code op 64 old v c))
    old))
;; the 16 bytes at EA, 16-aligned, the low doubleword first: a compare-and-swap only (A64's pair of doublewords)
(defhost host-wmem-cmpxchg128 ((ea (unsigned-byte 64)) (v (unsigned-byte 128)) (c (unsigned-byte 128)))
    (unsigned-byte 128)
  (let ((old (host-wmem-read128 ea)))
    (when (= old c) (host-wmem-write128 ea v))
    old))

(defmacro rmw-mem (n a op v &key (cmp 0) (atomic t) &environment env)
  (let ((m (env-mem env `(rmw-mem ,n))))
    (unless (or (eq op :cas) (/= n 128))
      (error "RMW-MEM: a 128-bit word has only :cas, not ~S" op))
    (rmw-code op)
    (cond ((not atomic)
           (let ((ad (gensym "A")) (old (gensym "OLD")) (val (gensym "V")))
             `(let* ((,ad ,a) (,val (ldb (byte ,n 0) ,v)) (,old (mem ,n ,ad)))
                ,(if (eq op :cas)
                     `(when (= ,old (ldb (byte ,n 0) ,cmp)) (set-mem ,n ,ad ,val))
                     `(set-mem ,n ,ad (rmw-op ,op ,n ,old ,val)))
                ,old)))
          ((or (mem-bus m env) (not (getf m :space)) (getf m :slot)
               (not (eq (mem-order-key (getf m :order) env) *wmem-layout*)))
           (error "RMW-MEM: an atomic only in the wide space, in its order, with no slot"))
          (t
           ;; the space's write hook after the atomic, as WMEM-WRITE calls it after a store
           (let* ((ad (gensym "A")) (old (gensym "OLD")) (hook (getf m :write-hook))
                  (call (if (= n 128)
                            `(host-wmem-cmpxchg128 ,ad (ldb (byte 128 0) ,v) (ldb (byte 128 0) ,cmp))
                            `(,(ecase n (8 'host-wmem-rmw8) (16 'host-wmem-rmw16) (32 'host-wmem-rmw32)
                                        (64 'host-wmem-rmw64))
                              ,ad ,(rmw-code op) (ldb (byte ,n 0) ,v) (ldb (byte ,n 0) ,cmp)))))
             (if hook
                 `(let* ((,ad (ldb (byte ,(getf m :space) 0) ,a)) (,old ,call))
                    (,hook ,ad ,(floor n 8))
                    ,old)
                 `(let ((,ad (ldb (byte ,(getf m :space) 0) ,a))) ,call)))))))

;;; ---- the lock of a 128-byte line ---------------------------------------------------
;;;
;;; (line-locked ea body...): BODY with the stripe of the 128-byte line that
;;; holds EA (either space) taken, -> BODY's value. In a build whose guest
;;; threads are host threads, each reservation store takes its line's
;;; stripe: the SPU's putllc (compare and copy of the 128 bytes, more than a
;;; host compare-and-swap does), its getllar and putlluc, and the PPU's and
;;; A64's store-exclusives (their compare-and-swap inside). So they are
;;; atomic with each other. A plain store of another thread takes no stripe:
;;; it can still fall between a putllc's compare and its copy, and is lost
;;; when the putllc changes the same byte (it copies only the bytes its SPU
;;; changed; the limit of this lock, which a value-based monitor has too).
;;; One thread has no other to wait for: the references take nothing.

(defhost host-line-lock ((ea (unsigned-byte 64))) nil
  nil)
(defhost host-line-unlock ((ea (unsigned-byte 64))) nil
  nil)

(defmacro line-locked (ea &body body)
  (let ((a (gensym "EA")) (r (gensym "R")))
    `(let ((,a ,ea))
       (host-line-lock ,a)
       (let ((,r (progn ,@body)))
         (host-line-unlock ,a)
         ,r))))

;; A successful reservation store calls this hook inside the stripe.
;; The machine can record the loss before another load takes the line.
;; It must not take the scheduler lock here. LINE-STORED wakes sleepers
;; only after the stripe is free.
(declaim (notinline line-committed))
(defun line-committed (ea)
  (declare (type (unsigned-byte 64) ea) (ignorable ea))
  nil)

(defmacro line-cas (ea form)
  (let ((a (gensym "EA")) (ok (gensym "OK")))
    `(let ((,a ,ea))
       (line-locked ,a
         (let ((,ok ,form))
           (when (= ,ok 1) (line-committed ,a))
           ,ok)))))

;; (line-stored ea): a reservation store has changed the 128-byte line that
;; holds EA, and its stripe is let go. The stores that take a stripe call it
;; in a build whose guest threads are host threads; a system where something
;; sleeps until a line changes (the PS3's SPUs waiting for a lost
;; reservation, src/sys/ps3/lv2/spu.lisp) defines it again to wake the
;; sleeper at the store. A plain store of a program calls nothing; one that
;; a DMA engine makes tells its bytes to BYTES-STORED.
(declaim (notinline line-stored bytes-stored))
(defun line-stored (ea)
  (declare (type (unsigned-byte 64) ea) (ignorable ea))
  nil)
(defun bytes-stored (ea bytes)
  "a transfer with no reservation has written BYTES (at least one) from EA, and took no stripe"
  (declare (type (unsigned-byte 64) ea bytes) (ignorable ea bytes))
  nil)

;; a 64-bit hash of BYTES of guest memory at EA: what a cache of data
;; derived from guest memory (textures) compares to see a change
(defhost host-mem-hash ((ea (unsigned-byte 32)) (bytes (unsigned-byte 32))) (unsigned-byte 64)
  ;; eight bytes a step, so a native one reads a word where it can: each group of eight (the first
  ;; byte lowest) is mixed in by a multiply and a fold; the bytes past the last group, FNV-1a
  ;; The FNV-1a basis and prime are written here, not taken from +gfx-fnv-offset+ and
  ;; +gfx-fnv-prime+ (src/core/gfx/gfx.lisp): this file loads before gfx.lisp (files.cmake).
  (let ((h #xCBF29CE484222325) (i 0))
    (loop while (<= (+ i 8) bytes)
          do (let ((w 0))
               (dotimes (k 8)
                 (setq w (logior w (ash (host-mem-read8 (ldb (byte 32 0) (+ ea i k))) (* 8 k)))))
               (setq h (ldb (byte 64 0) (* (logxor h w) #x9E3779B97F4A7C15)))
               (setq h (logxor h (ash h -32)) i (+ i 8))))
    (loop while (< i bytes)
          do (setq h (ldb (byte 64 0) (* (logxor h (host-mem-read8 (ldb (byte 32 0) (+ ea i)))) #x100000001B3))
                   i (+ i 1)))
    h))
;; BYTES of guest memory at EA become zero: what a machine's power on (or a
;; clear) gives. The host chooses how: a write of zeros, or pages that it
;; gives back and that come again as zeros when they are next touched (the
;; DOS loader). The reference zeroes a whole page's vector in place, so a
;; page that an alias shows (HOST-FMEM-ALIAS) stays shared.
(defhost host-mem-zero ((ea (unsigned-byte 32)) (bytes (unsigned-byte 32))) nil
  (let ((i 0))
    (loop while (< i bytes)
          do (let ((a (ldb (byte 32 0) (+ ea i))))
               (if (and (= (logand a 4095) 0) (<= (+ i 4096) bytes))
                   (let ((p (gethash (ash a -12) *guest-memory*)))
                     (when p (dotimes (k 4096) (setf (aref p k) 0)))
                     (setq i (+ i 4096)))
                   (progn (host-mem-write8 a 0) (setq i (+ i 1))))))
    nil))

;; BYTES of guest memory move from SRC to DST, handling overlapping ranges safely.
;; Like HOST-MEM-ZERO, the reference writes in place so aliased pages stay shared.
(defhost host-mem-move ((dst (unsigned-byte 32)) (src (unsigned-byte 32)) (bytes (unsigned-byte 32))) nil
  (when (and (> bytes 0) (/= dst src))
    (if (and (> dst src) (< (- dst src) bytes))
        (let ((i bytes))
          (loop while (> i 0) do
            (setq i (- i 1))
            (host-mem-write8 (ldb (byte 32 0) (+ dst i))
                             (host-mem-read8 (ldb (byte 32 0) (+ src i))))))
        (dotimes (i bytes)
          (host-mem-write8 (ldb (byte 32 0) (+ dst i))
                           (host-mem-read8 (ldb (byte 32 0) (+ src i)))))))
  nil)

;; the reads of memory store nothing (a loop that only reads can have a paged function's scope, DEFINE-PAGED)
(storeless-hosts host-mem-read8 host-mem-read16 host-mem-read32 host-mem-read64 host-mem-read128
                 host-wmem-read8 host-wmem-read16 host-wmem-read32 host-wmem-read64 host-wmem-read128)

;;; ---- the code a recompiler read: lines of a memory, and the writes into them -----------------------------------
;;; A machine whose programs write code as data (docs/relaxations.md, "Code is read and execute only": not relaxed
;;; there) declares the memory its recompiled blocks read code from, once, in its own package:
;;;
;;;   (define-code-watch :base 0 :bytes #x200000 :views (0 #x80000000 #xA0000000))
;;;
;;; BASE and BYTES (BYTES a number or a constant): the memory's physical range; LINE-SHIFT: its lines (256 bytes by
;;; default); QUEUE: how many written lines are kept before every block is dropped; VIEWS: the virtual windows through
;;; which the CPU fetches
;;; that memory one to one (an address of a view is the view OR the physical address), which the platform's memory
;;; map gives. It makes, in that package:
;;;
;;;   *code-lines*        1 for each line a block holds code of
;;;   *code-dirty* *code-ndirty* *code-overflow*
;;;                       the marked lines written since the recompiler looked; 1 when more than QUEUE were
;;;   (code-mark p)       the line of physical P holds a block's code (the recompiler's fetch)
;;;   (code-line-check p) physical P was written: a marked line there unmarked and queued
;;;   (code-range-check p n)
;;;                       the N bytes from physical P were written
;;;
;;; and records the declaration (*code-watches*), from which src/rec's DEFINE-REC-CODE-CHECK makes the drop of the
;;; blocks that may hold a written line under every view.
;;;
;;; A memory whose lines no base and size give (several memories, at any mirror) has :LINES instead of :BASE and :BYTES:
;;; how many lines the machine has (a number or a constant), its own (CODE-LINE a), the line of the code fetched at A, and
;;; (CODE-LINE-ADDRESS ln), where a block reads line LN's first byte. CODE-LINE-CHECK then takes a line (a line of
;;; :LINES or more is none), (CODE-ALL-CHANGED) says that the map of code changed, and there is no CODE-RANGE-CHECK.
;;; :STORED T: a running block is to stop at a write that reached code: *CODE-STORED* is 1 from that write until the
;;; recompiler drops the blocks.
;;;
;;; The variables are the run's (DEFINE-RUN-VARIABLES): no save
;;; state holds them, and a machine drops its blocks when one was loaded. A build whose CPU runs in its interpreter
;;; only calls none of it (the machine's CODE-WRITE is a BUILD-CASE).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *code-watches* nil "((package-name . (:base :bytes :line-shift :queue :views)) ...): DEFINE-CODE-WATCH's"))

(defmacro define-code-watch (&key (base 0) bytes lines (line-shift 8) (queue 64) views stored)
  "the memory a recompiler reads code from, in this package (above)"
  (when (and bytes (symbolp bytes)) (setq bytes (symbol-value bytes)))
  (unless (and views
               (if lines
                   (null bytes)
                   (and (integerp base) (integerp bytes) (> bytes 0) (= 0 (mod base (ash 1 line-shift)))
                        (= 0 (mod bytes (ash 1 line-shift))))))
    (error "define-code-watch: :base ~S and :bytes ~S must be whole lines of ~D bytes (or :lines ~S, no :bytes), with :views ~S"
           base bytes (ash 1 line-shift) lines views))
  (flet ((s (n) (intern n *package*)))
    (let* ((n-lines (if lines (if (symbolp lines) (symbol-value lines) lines) (ash bytes (- line-shift))))
           (end (and bytes (+ base bytes)))
           (lines* (s "*CODE-LINES*")) (dirty (s "*CODE-DIRTY*")) (ndirty (s "*CODE-NDIRTY*"))
           (over (s "*CODE-OVERFLOW*")) (check (s "CODE-LINE-CHECK")) (stored* (and stored (s "*CODE-STORED*")))
           ;; the line LN written
           (queued (lambda (ln)
                     `(when (/= (aref ,lines* ,ln) 0)
                        (setf (aref ,lines* ,ln) 0)
                        (if (< ,ndirty ,queue)
                            (progn (setf (aref ,dirty ,ndirty) ,ln)
                                   (setq ,ndirty (+ ,ndirty 1)))
                            (setq ,over 1))
                        ,@(when stored `((setq ,stored* 1)))))))
      (setq *code-watches* (acons (package-name *package*)
                                  (list :base base :bytes bytes :lines n-lines :line-shift line-shift :queue queue
                                        :views views :stored stored :by-line (and lines t))
                                  *code-watches*))
      `(progn
         (declaim (type (simple-array (unsigned-byte 8) (,n-lines)) ,lines*)
                  (type (simple-array (unsigned-byte 32) (,queue)) ,dirty)
                  (type (unsigned-byte 8) ,ndirty ,over ,@(when stored `(,stored*))))
         (defparameter ,lines* (make-array ,n-lines :element-type '(unsigned-byte 8) :initial-element 0)
           "1 for each line of the code memory a recompiled block holds code of")
         (defparameter ,dirty (make-array ,queue :element-type '(unsigned-byte 32) :initial-element 0)
           "the marked lines written since the recompiler last looked")
         (defparameter ,ndirty 0)
         (defparameter ,over 0 "1: more lines were written than the queue holds")
         ,@(when stored
             `((defparameter ,stored* 0 "1: a write reached a line of code, and its blocks are not dropped yet")))
         (define-run-variables ,lines* ,dirty ,ndirty ,over ,@(when stored `(,stored*))) ; in no save state
         ,@(if lines
               `((defun ,(s "CODE-MARK") (a)
                   "the line of the code the CPU fetches at A holds a block's code"
                   (declare (type (unsigned-byte 32) a))
                   (let ((ln (,(s "CODE-LINE") a)))
                     (when (< ln ,n-lines) (setf (aref ,lines* ln) 1)))
                   nil)
                 (defun ,check (ln)
                   "line LN was written: unmarked and queued where it is marked (a line past the last one is none of code)"
                   (declare (type (unsigned-byte 32) ln))
                   (when (< ln ,n-lines) ,(funcall queued 'ln))
                   nil)
                 (defun ,(s "CODE-ALL-CHANGED") ()
                   "the machine's map of code changed: every block dropped before the next one runs"
                   (setq ,over 1 ,@(when stored `(,stored* 1)))
                   nil))
               `((defun ,(s "CODE-MARK") (p)
                   "the line of physical P (in the code memory) holds a block's code"
                   (declare (type (unsigned-byte 64) p))
                   (setf (aref ,lines* (ash (- p ,base) ,(- line-shift))) 1)
                   nil)
                 (defun ,check (p)
                   "physical P was written: a marked line of the code memory there is unmarked and queued"
                   (declare (type (unsigned-byte 64) p))
                   (when (and ,@(unless (= base 0) `((>= p ,base))) (< p ,end))
                     (let ((ln (ash (- p ,base) ,(- line-shift))))
                       ,(funcall queued 'ln)))
                   nil)
                 (defun ,(s "CODE-RANGE-CHECK") (p n)
                   "the N bytes from physical P were written (CODE-LINE-CHECK for each line they touch)"
                   (declare (type (unsigned-byte 64) p n))
                   (when (and (> n 0) (< p ,end) (> (+ p n) ,base))
                     (let ((last (min (+ p n -1) ,(- end 1))))
                       (loop for a of-type (unsigned-byte 64) from (logandc2 (max p ,base) ,(1- (ash 1 line-shift))) to last
                             by ,(ash 1 line-shift)
                             do (,check a))))
                   nil)))))))

;;; ---- declared guest address maps (used by declarative isel and recompiler glue) -----------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *guest-address-maps* nil
    "((isa function address-arg size-arg ranges when) ...): DEFINE-GUEST-ADDRESS-MAP's declarations")

  (defun declare-guest-address-map (map)
    "MAP is the one of its ISA's function"
    (setq *guest-address-maps*
          (cons map (remove-if (lambda (m) (and (eq (first m) (first map)) (eq (second m) (second map))))
                               *guest-address-maps*)))
    (second map))

  (defmacro define-guest-address-map (isa function &key (address 1) size ranges (when t))
    "declare that a call (FUNCTION cpu ...) of ISA's, its argument ADDRESS (0 the CPU) a virtual address
     VA and its argument SIZE the access's bytes (a constant at each call), is in each of RANGES ((low
     high physical) ...: LOW <= VA <= HIGH) the expression PHYSICAL of VA (the symbol VA), with no effect,
     where VA is a multiple of the size and WHEN holds: a test of the state in the description's terms"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (declare-guest-address-map '(,isa ,function ,address ,size ,ranges ,when))))

  (defun guest-address-maps (isa)
    "ISA's declared address maps"
    (remove-if-not (lambda (m) (eq (first m) isa)) *guest-address-maps*))

  (defun guest-address-map-expr (va bytes ranges when guard &optional (v 'va))
    "guarded physical address expression for VA and access size BYTES over RANGES under WHEN"
    (labels ((put-va (expr)
               (cond ((and (symbolp expr) (string= (symbol-name expr) "VA")) v)
                     ((consp expr) (cons (put-va (car expr)) (put-va (cdr expr))))
                     (t expr))))
      (let* ((in (cons 'or (loop for (lo hi) in ranges collect `(and (<= ,lo ,v) (<= ,v ,hi)))))
             (phys (if (every (lambda (r) (equal (third r) (third (first ranges)))) (cdr ranges))
                       (put-va (third (first ranges)))
                       (let ((x 0))
                         (dolist (r (reverse ranges) x)
                           (setq x (if (eq x 0)
                                       (put-va (third r))
                                       `(if (and (<= ,(first r) ,v) (<= ,v ,(second r))) ,(put-va (third r)) ,x))))))))
        (if guard
            `(let ((,v ,va))
               (if (not (and ,@(and (not (eq when t)) (list when)) ,in
                             ,@(and bytes (> bytes 1) (list `(= (logand ,v ,(1- bytes)) 0)))))
                   (core::raise :address-map)
                   ,phys))
            `(let ((,v ,va)) ,phys)))))

  ;; A guest with an MMU has no such range: which page is where is the run's. Its interpreter keeps the pages it
  ;; walked in a table, and a build declares that table (DEFINE-GUEST-PAGE-MAP): of two 64-bit words an entry in the
  ;; wide space, the page's virtual address (all ones in an empty entry) and what makes a virtual address of that page
  ;; its physical one when added. An access that finds its page there is one of the wide space at that address, with no
  ;; other effect; each other one (another page, an address that is not a multiple of the size) is left as above. The
  ;; alignment is part of the look-up's one comparison: the low bits of the address that must be 0 are kept in what
  ;; the page's word is compared with. Who fills the table answers for what an entry says
  (defmacro define-guest-page-map (isa function &key (address 1) (size 2) value at (entries 64) (page-bits 12)
                                                  (order :le) unaligned)
    "declare that a call (FUNCTION cpu ...) of ISA's is an access of SIZE bytes at the virtual address ADDRESS (the
     arguments' positions, 0 the CPU; SIZE (:bytes N): N in every call), a store of the argument VALUE or, without it,
     a load, whose page of 2^PAGE-BITS bytes is looked up in the table of ENTRIES (a power of 2) at AT, an expression
     of the state. SIZE nil: no access, the call's value is the physical address. UNALIGNED t: the machine takes an
     address that is no multiple of the size, and so does the access, inside the one page"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (declare-guest-address-map
        '(,isa ,function ,address ,size
          (:pages :value ,value :at ,at :entries ,entries :page-bits ,page-bits :order ,order
                  :unaligned ,unaligned)))))

  (defmacro define-guest-left-call (isa function)
    "declare that an instruction of ISA's that calls FUNCTION is the interpreter's: what leads to the call is a guard"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (declare-guest-address-map '(,isa ,function 0 nil (:value nil nil nil)))))

  (defmacro define-guest-call-value (isa (function &rest params) value &key (when t))
    "declare that a call (FUNCTION PARAMS) of ISA's is the form VALUE of its arguments where WHEN, a test of them, holds;
     elsewhere it is the interpreter's"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (declare-guest-address-map '(,isa ,function 0 nil (:value ,params ,value ,when)))))

  (defun guest-call-value-expr (map args guard)
    "a call with ARGS as MAP (:value params value when) declares it"
    (destructuring-bind (params value when) (cdr map)
      (flet ((of (form) (sublis (mapcar #'cons params args) form)))
        (cond ((null when) (and guard '(core::raise :address-map)))
              ((and guard (not (eq when t))) `(if (not ,(of when)) (core::raise :address-map) ,(of value)))
              (t (of value))))))

  (defun guest-page-map-expr (map va bytes args guard)
    "the access of BYTES at VA by a call with ARGS through the table that MAP (:pages ...) is"
    (destructuring-bind (&key value at entries page-bits order unaligned) (cdr map)
      (let* ((v 'va) (e 'entry) (n (* 8 (or bytes 0))) (value (and value (nth value args))) (row (* 16 (1- entries)))
             (pa `(wrap 64 (+ ,v (wmem-read 64 (wrap 64 (+ ,e 8)) :le))))
             (access (cond ((null bytes) pa) (value `(wmem-write ,n ,pa (wrap ,n ,value) ,order)) (t `(wmem-read ,n ,pa ,order))))
             (page (- (ash 1 64) (ash 1 page-bits))) (past (1- (or bytes 1)))
             ;; the last byte's page: in the next page it is another entry's, which this one is not
             (tag (if (and unaligned (> past 0))
                      `(logand (wrap 64 (+ ,v ,past)) ,page)
                      `(logand ,v ,(logior page past)))))
        `(let* ((,v ,va) (,e (wrap 64 (+ ,at (logand (ash ,v ,(- 4 page-bits)) ,row)))))
           ,(if guard
                `(if (not (= (wmem-read 64 ,e :le) ,tag)) (core::raise :address-map) ,access)
                access)))))

  (defun guest-address-map-sample (maps)
    "an address that an access through one of MAPS may have: in its first range, or any where it is a table's"
    (let ((ranges (fifth (or (find-if #'fourth maps) (first maps)))))
      (+ (if (consp (car ranges)) (first (first ranges)) 0) #x1000)))

  (defun guest-address-map-start (isa body)
    "BODY, an instruction's with such a call in it: it starts with no exception pending"
    (let ((exc (find-exceptions isa nil)))
      (if exc (cons `(setf ,(core::exct-place exc) 0) body) body)))

  (defun guest-address-map-writes (isa w)
    "W (symexec's writes) without the exceptions' place's write of 0, the front's prefix"
    (let* ((exc (find-exceptions isa nil))
           (place (and exc (list :place (core::exct-place exc)))))
      (if place
          (remove-if (lambda (p) (and (equal (car p) place) (eql (cdr p) 0))) w)
          w))))

;;; ---- fixed-layout guest/wire structures (DEFMEM-STRUCT) -----------------------------------------
;;;
;;; DEFSTRUCT stays abstract (the compiler/solver is free to reorder fields, choose SoA/AoS layout,
;;; or pad for host efficiency). DEFMEM-STRUCT declares an exact, immovable guest/wire memory layout:
;;; explicit endianness (:order :le / :be), exact field order, explicit padding ((:pad bytes) or
;;; (:pad-bits bits)), and exact :type bitfields ((unsigned-byte N) / (signed-byte N)).
;;;
;;;   (defmem-struct name (&key (order :le) (conc-name ...) (mem :mem) (bit-order :lsb))
;;;     (field :type (unsigned-byte N) [:order :le|:be])
;;;     (field :type (signed-byte N)   [:order :le|:be])
;;;     (:pad bytes)
;;;     (:pad-bits bits)
;;;     (:bits (width [:order :le|:be] [:bit-order :lsb|:msb])
;;;       (field :type ...)
;;;       (:pad-bits bits) ...))
;;;
;;; Expands purely at compile time into inline typed reader functions, setf expanders over
;;; mem-read/mem-write (or wmem-read/wmem-write) + ldb/dpb, a byte-size constant +<name>-size+,
;;; a zeroing helper (<conc>zero ea), a coalescing bulk writer (write-<name> ea :field val ...),
;;; and compile-time layout queries (mem-struct-size, mem-struct-offset, mem-struct-bit-offset).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mem-structs* (make-hash-table :test 'eq)
    "struct symbol -> layout plist recorded by DEFMEM-STRUCT")

  (defun mem-struct-unquote (x)
    (if (and (consp x) (eq (car x) 'quote) (consp (cdr x)) (null (cddr x)))
        (second x)
        x))

  (defun find-mem-struct (name &optional (errorp t))
    (or (gethash name *mem-structs*)
        (and errorp (error "DEFMEM-STRUCT: unknown memory struct ~S" name))))

  (defun mem-struct-find-field (info field &optional (errorp t))
    (let* ((key (if (symbolp field) (symbol-name field) (string-upcase (string field))))
           (f (find key (getf info :fields)
                    :key (lambda (e) (symbol-name (getf e :name)))
                    :test #'string=)))
      (when (and (null f) errorp)
        (error "DEFMEM-STRUCT ~S: unknown field ~S (fields: ~{~A~^ ~})"
               (getf info :name) field
               (mapcar (lambda (e) (symbol-name (getf e :name))) (getf info :fields))))
      f))

  (defun mem-struct-parse-order (order)
    (ecase order
      ((:le :little) :le)
      ((:be :big) :be)))

  (defun mem-struct-parse-bit-order (bit-order)
    (ecase bit-order
      (:lsb :lsb)
      (:msb :msb)))

  (defun mem-struct-parse-mem (mem)
    (ecase mem
      (:mem :mem)
      (:wmem :wmem)))

  (defun mem-struct-ea-type (mem-kind)
    (if (or (eq mem-kind :wmem) (mem-wide-p))
        '(unsigned-byte 64)
        '(unsigned-byte 32)))

  (defun mem-struct-parse-type (type)
    "parse a DEFMEM-STRUCT field :type -> (values width signed-p), with 1 <= width <= 64"
    (cond
      ((and (consp type) (= (length type) 2) (integerp (second type)) (<= 1 (second type) 64)
            (symbolp (first type)) (string= (symbol-name (first type)) "UNSIGNED-BYTE"))
       (values (second type) nil))
      ((and (consp type) (= (length type) 2) (integerp (second type)) (<= 1 (second type) 64)
            (symbolp (first type)) (string= (symbol-name (first type)) "SIGNED-BYTE"))
       (values (second type) t))
      ((and (symbolp type) (not (keywordp type)) (>= (length (symbol-name type)) 2)
            (member (char (symbol-name type) 0) '(#\U #\S))
            (every #'digit-char-p (subseq (symbol-name type) 1)))
       (let ((n (parse-integer (subseq (symbol-name type) 1))))
         (unless (<= 1 n 64)
           (error "DEFMEM-STRUCT: field type ~S width ~D out of range 1..64" type n))
         (values n (char= (char (symbol-name type) 0) #\S))))
      (t (error "DEFMEM-STRUCT: unsupported field type ~S (expected (unsigned-byte N), (signed-byte N), uN, or sN for 1..64)"
                type))))

  (defun mem-struct-addr-form (ea off mem-kind)
    (cond ((zerop off) ea)
          ((eq mem-kind :wmem) `(ldb (byte 64 0) (+ ,ea ,off)))
          (t `(+ ,ea ,off))))

  (defun mem-struct-unit-read-form (mem-kind ubits ea off order)
    "read an unsigned UBITS-bit backing unit (multiple of 8, 8..64) at EA+OFF in ORDER"
    (let ((read-fn (if (eq mem-kind :wmem) 'wmem-read 'mem-read)))
      (cond
        ((= ubits 8)
         `(,read-fn 8 ,(mem-struct-addr-form ea off mem-kind)))
        ((member ubits '(16 32 64))
         `(,read-fn ,ubits ,(mem-struct-addr-form ea off mem-kind) ,order))
        (t
         (let ((k (floor ubits 8))
               (wtype (if (<= ubits 32) '(unsigned-byte 32) '(unsigned-byte 64))))
           `(the (unsigned-byte ,ubits)
                 (logior
                   ,@(loop for i below k
                           for shift = (* 8 (if (eq order :be) (- k 1 i) i))
                           for byte-expr = `(,read-fn 8 ,(mem-struct-addr-form ea (+ off i) mem-kind))
                           collect (if (zerop shift)
                                       `(the ,wtype ,byte-expr)
                                       `(ash (the ,wtype ,byte-expr) ,shift))))))))))

  (defun mem-struct-unit-write-form (mem-kind ubits ea off order val)
    "write an unsigned UBITS-bit backing unit (multiple of 8, 8..64) at EA+OFF in ORDER"
    (let ((write-fn (if (eq mem-kind :wmem) 'wmem-write 'mem-write)))
      (cond
        ((= ubits 8)
         `(,write-fn 8 ,(mem-struct-addr-form ea off mem-kind) ,val))
        ((member ubits '(16 32 64))
         `(,write-fn ,ubits ,(mem-struct-addr-form ea off mem-kind) ,val ,order))
        (t
         (let ((k (floor ubits 8))
               (tmp (gensym "U"))
               (wtype (if (<= ubits 32) '(unsigned-byte 32) '(unsigned-byte 64))))
           `(let ((,tmp (ldb (byte ,ubits 0) ,val)))
              (declare (type ,wtype ,tmp))
              ,@(loop for i below k
                      for shift = (* 8 (if (eq order :be) (- k 1 i) i))
                      collect `(,write-fn 8 ,(mem-struct-addr-form ea (+ off i) mem-kind)
                                          (ldb (byte 8 ,shift) ,tmp)))
              nil))))))

  (defun mem-struct-field-read-form (mem-kind f ea)
    (let* ((w (getf f :width))
           (signed (getf f :signed))
           (uoff (getf f :byte-offset))
           (ubits (getf f :unit-bits))
           (bit-off (getf f :bit-offset))
           (uord (getf f :order))
           (raw (mem-struct-unit-read-form mem-kind ubits ea uoff uord))
           (bits (if (and (= w ubits) (zerop bit-off))
                     raw
                     `(ldb (byte ,w ,bit-off) ,raw))))
      (if signed
          `(the (signed-byte ,w) (sext ,w ,bits))
          `(the (unsigned-byte ,w) ,bits))))

  (defun mem-struct-setf-expansion (struct-name field-name ea-form)
    (let* ((info (find-mem-struct struct-name))
           (mem-kind (getf info :mem))
           (f (mem-struct-find-field info field-name))
           (acc (getf f :accessor))
           (w (getf f :width))
           (uoff (getf f :byte-offset))
           (ubits (getf f :unit-bits))
           (bit-off (getf f :bit-offset))
           (uord (getf f :order))
           (a (gensym "EA"))
           (v (gensym "V")))
      (values (list a) (list ea-form) (list v)
              (if (and (= w ubits) (zerop bit-off))
                  `(progn ,(mem-struct-unit-write-form mem-kind ubits a uoff uord v) ,v)
                  (let ((old (gensym "OLD")))
                    `(let ((,old ,(mem-struct-unit-read-form mem-kind ubits a uoff uord)))
                       ,(mem-struct-unit-write-form mem-kind ubits a uoff uord
                                                    `(dpb ,v (byte ,w ,bit-off) ,old))
                       ,v)))
              `(,acc ,a))))

  (defun mem-struct-zero-forms (ea total mem-kind)
    "zero TOTAL bytes at EA using native-order 64/32/16/8-bit writes"
    (let ((write-fn (if (eq mem-kind :wmem) 'wmem-write 'mem-write))
          (n64 (floor total 8))
          (rem (mod total 8))
          (forms nil)
          (off 0))
      (when (> n64 0)
        (if (<= n64 4)
            (dotimes (i n64)
              (push `(,write-fn 64 ,(mem-struct-addr-form ea (* i 8) mem-kind) 0) forms))
            (let ((idx (gensym "W")))
              (push `(dotimes (,idx ,n64)
                       (,write-fn 64
                                  ,(if (eq mem-kind :wmem)
                                       `(ldb (byte 64 0) (+ ,ea (ash (the (unsigned-byte 64) ,idx) 3)))
                                       `(+ ,ea (ash ,idx 3)))
                                  0))
                    forms)))
        (setq off (* n64 8)))
      (when (>= rem 4)
        (push `(,write-fn 32 ,(mem-struct-addr-form ea off mem-kind) 0) forms)
        (incf off 4)
        (decf rem 4))
      (when (>= rem 2)
        (push `(,write-fn 16 ,(mem-struct-addr-form ea off mem-kind) 0) forms)
        (incf off 2)
        (decf rem 2))
      (when (>= rem 1)
        (push `(,write-fn 8 ,(mem-struct-addr-form ea off mem-kind) 0) forms))
      (nreverse forms)))

  (defun mem-struct-expand-write (struct-name ea-form kvs)
    "expand (write-<name> ea :field val ...), coalescing bitfields that share a backing unit"
    (unless (evenp (length kvs))
      (error "WRITE-~A: odd number of keyword/value arguments: ~S" (symbol-name struct-name) kvs))
    (let* ((info (find-mem-struct struct-name))
           (mem-kind (getf info :mem))
           (ea-type (mem-struct-ea-type mem-kind))
           (a (gensym "EA"))
           (bindings (list (list a ea-form)))
           (seen nil)
           (unit-order nil)
           (unit-groups (make-hash-table :test 'equal)))
      (loop for tail on kvs by #'cddr
            do (let* ((key (first tail))
                      (val-form (second tail))
                      (f (mem-struct-find-field info key))
                      (fname (symbol-name (getf f :name)))
                      (vg (gensym "V"))
                      (ukey (list (getf f :byte-offset) (getf f :unit-bits) (getf f :order))))
                 (when (member fname seen :test #'string=)
                   (error "WRITE-~A: duplicate field ~S" (symbol-name struct-name) key))
                 (push fname seen)
                 (push (list vg val-form) bindings)
                 (unless (gethash ukey unit-groups)
                   (push ukey unit-order))
                 (push (cons f vg) (gethash ukey unit-groups))))
      (let ((writes nil))
        (dolist (ukey (nreverse unit-order))
          (destructuring-bind (uoff ubits uord) ukey
            (let* ((entries (nreverse (gethash ukey unit-groups)))
                   (first-f (caar entries)))
              (if (and (null (cdr entries))
                       (= (getf first-f :width) ubits)
                       (zerop (getf first-f :bit-offset)))
                  (push (mem-struct-unit-write-form mem-kind ubits a uoff uord (cdar entries)) writes)
                  (let ((covered (reduce #'+ entries :key (lambda (e) (getf (car e) :width)))))
                    (if (= covered ubits)
                        ;; every bit of the backing unit is written: zero reads, one write
                        (let ((expr 0))
                          (dolist (e entries)
                            (setq expr `(dpb ,(cdr e) (byte ,(getf (car e) :width) ,(getf (car e) :bit-offset)) ,expr)))
                          (push (mem-struct-unit-write-form mem-kind ubits a uoff uord expr) writes))
                        ;; partial backing unit: one read, coalesced dpb chain, one write
                        (let* ((old (gensym "OLD"))
                               (expr old))
                          (dolist (e entries)
                            (setq expr `(dpb ,(cdr e) (byte ,(getf (car e) :width) ,(getf (car e) :bit-offset)) ,expr)))
                          (push `(let ((,old ,(mem-struct-unit-read-form mem-kind ubits a uoff uord)))
                                   ,(mem-struct-unit-write-form mem-kind ubits a uoff uord expr))
                                writes))))))))
        `(let* ,(nreverse bindings)
           (declare (type ,ea-type ,a) (ignorable ,a))
           ,@(nreverse writes)
           nil))))

  (defun mem-struct-layout (name fields default-order default-bit-order conc-prefix pkg)
    "compute exact byte/bit offsets of FIELDS -> (values total-bytes field-plists)"
    (let ((off 0) (open-run nil) (run-bits 0) (run-order nil) (seen nil) (out nil))
      (labels ((make-acc (fname)
                 (intern (format nil "~A~A" conc-prefix (symbol-name fname)) pkg))
               (record-name (fname)
                 (let ((sn (symbol-name fname)))
                   (when (member sn seen :test #'string=)
                     (error "DEFMEM-STRUCT ~S: duplicate field ~S" name fname))
                   (push sn seen)))
               (close-run (ubits uord ubit-order)
                 (unless (and (> ubits 0) (<= ubits 64) (zerop (mod ubits 8)))
                   (error "DEFMEM-STRUCT ~S: invalid bitfield backing unit width ~D" name ubits))
                 (dolist (entry (nreverse open-run))
                   (destructuring-bind (fname w signed cur) entry
                     (let ((bit-off (if (eq ubit-order :msb) (- ubits cur w) cur)))
                       (push (list :name fname :accessor (make-acc fname) :width w :signed signed
                                   :byte-offset off :unit-bits ubits :bit-offset bit-off :order uord)
                             out))))
                 (incf off (floor ubits 8))
                 (setq open-run nil run-bits 0 run-order nil)))
        (dolist (spec fields)
          (cond
            ((and (consp spec) (eq (car spec) :pad))
             (unless (and (= (length spec) 2) (integerp (second spec)) (> (second spec) 0))
               (error "DEFMEM-STRUCT ~S: invalid padding ~S (expected (:pad positive-bytes))" name spec))
             (unless (zerop run-bits)
               (error "DEFMEM-STRUCT ~S: (:pad ~D) after ~D unaligned bitfield bits (add (:pad-bits ~D))"
                      name (second spec) run-bits (- 8 (mod run-bits 8))))
             (incf off (second spec)))
            ((and (consp spec) (eq (car spec) :pad-bits))
             (unless (and (= (length spec) 2) (integerp (second spec)) (> (second spec) 0))
               (error "DEFMEM-STRUCT ~S: invalid bit padding ~S (expected (:pad-bits positive-bits))" name spec))
             (incf run-bits (second spec))
             (when (> run-bits 64)
               (error "DEFMEM-STRUCT ~S: bitfield run exceeds 64 bits (~D bits)" name run-bits))
             (when (zerop (mod run-bits 8))
               (close-run run-bits (or run-order default-order) default-bit-order)))
            ((and (consp spec) (eq (car spec) :bits))
             (unless (zerop run-bits)
               (error "DEFMEM-STRUCT ~S: (:bits ...) after ~D unaligned bitfield bits (add (:pad-bits ~D))"
                      name run-bits (- 8 (mod run-bits 8))))
             (unless (>= (length spec) 3)
               (error "DEFMEM-STRUCT ~S: invalid :bits container ~S" name spec))
             (let* ((hdr (second spec))
                    (width (if (consp hdr) (first hdr) hdr))
                    (opts (if (consp hdr) (rest hdr) nil)))
               (unless (member width '(8 16 24 32 40 48 56 64))
                 (error "DEFMEM-STRUCT ~S: :bits width ~S must be 8, 16, 24, 32, 40, 48, 56, or 64" name width))
               (destructuring-bind (&key order bit-order) opts
                 (let ((uord (if order (mem-struct-parse-order order) default-order))
                       (ubord (if bit-order (mem-struct-parse-bit-order bit-order) default-bit-order))
                       (bcur 0)
                       (bentries nil))
                   (dolist (bspec (cddr spec))
                     (cond
                       ((and (consp bspec) (eq (car bspec) :pad-bits))
                        (unless (and (= (length bspec) 2) (integerp (second bspec)) (> (second bspec) 0))
                          (error "DEFMEM-STRUCT ~S: invalid :pad-bits ~S inside :bits" name bspec))
                        (incf bcur (second bspec)))
                       ((and (consp bspec) (symbolp (car bspec)) (not (keywordp (car bspec))))
                        (destructuring-bind (fname &key (type nil type-p)) bspec
                          (unless type-p
                            (error "DEFMEM-STRUCT ~S: bitfield ~S missing :type" name fname))
                          (record-name fname)
                          (multiple-value-bind (w signed) (mem-struct-parse-type type)
                            (push (list fname w signed bcur) bentries)
                            (incf bcur w))))
                       (t (error "DEFMEM-STRUCT ~S: invalid :bits entry ~S" name bspec))))
                   (unless (= bcur width)
                     (error "DEFMEM-STRUCT ~S: :bits (~D) fields sum to ~D bits, expected ~D" name width bcur width))
                   (dolist (entry (nreverse bentries))
                     (destructuring-bind (fname w signed cur) entry
                       (let ((bit-off (if (eq ubord :msb) (- width cur w) cur)))
                         (push (list :name fname :accessor (make-acc fname) :width w :signed signed
                                     :byte-offset off :unit-bits width :bit-offset bit-off :order uord)
                               out))))
                   (incf off (floor width 8))))))
            ((and (consp spec) (symbolp (car spec)) (not (keywordp (car spec))))
             (destructuring-bind (fname &key (type nil type-p) order) spec
               (unless type-p
                 (error "DEFMEM-STRUCT ~S: field ~S missing :type" name fname))
               (record-name fname)
               (let ((ford (when order (mem-struct-parse-order order))))
                 (multiple-value-bind (w signed) (mem-struct-parse-type type)
                   (if (and (zerop run-bits) (member w '(8 16 32 64)))
                       (progn
                         (push (list :name fname :accessor (make-acc fname) :width w :signed signed
                                     :byte-offset off :unit-bits w :bit-offset 0 :order (or ford default-order))
                               out)
                         (incf off (floor w 8)))
                       (progn
                         (when (and ford run-order (not (eq ford run-order)))
                           (error "DEFMEM-STRUCT ~S: field ~S :order ~S conflicts with packed bitfield run :order ~S"
                                  name fname ford run-order))
                         (when ford (setq run-order ford))
                         (push (list fname w signed run-bits) open-run)
                         (incf run-bits w)
                         (when (> run-bits 64)
                           (error "DEFMEM-STRUCT ~S: bitfield run exceeds 64 bits (~D bits) at field ~S"
                                  name run-bits fname))
                         (when (zerop (mod run-bits 8))
                           (close-run run-bits (or run-order default-order) default-bit-order))))))))
            (t (error "DEFMEM-STRUCT ~S: invalid field specification ~S" name spec))))
        (unless (zerop run-bits)
          (error "DEFMEM-STRUCT ~S: bitfields do not end on a byte boundary (~D bits; add (:pad-bits ~D))"
                 name run-bits (- 8 (mod run-bits 8))))
        (values off (nreverse out))))))

(defmacro defmem-struct (name (&key (order :le) (conc-name nil conc-name-p) (mem :mem) (bit-order :lsb)) &body fields)
  "declare an exact, immovable guest/wire memory structure NAME with explicit endianness, padding, and bitfields"
  (unless (and (symbolp name) (not (keywordp name)))
    (error "DEFMEM-STRUCT: struct name must be a non-keyword symbol, got ~S" name))
  (let* ((ord (mem-struct-parse-order order))
         (bord (mem-struct-parse-bit-order bit-order))
         (mem-kind (mem-struct-parse-mem mem))
         (pkg (symbol-package name))
         (prefix (cond ((not conc-name-p) (format nil "~A-" (symbol-name name)))
                       ((or (null conc-name) (and (stringp conc-name) (zerop (length conc-name)))) "")
                       (t (string conc-name))))
         (size-const (intern (format nil "+~A-SIZE+" (symbol-name name)) pkg))
         (zero-fn (intern (if (zerop (length prefix))
                              (format nil "~A-ZERO" (symbol-name name))
                              (format nil "~AZERO" prefix))
                          pkg))
         (write-macro (intern (format nil "WRITE-~A" (symbol-name name)) pkg))
         (ea-type (mem-struct-ea-type mem-kind)))
    (multiple-value-bind (total-bytes field-plists)
        (mem-struct-layout name fields ord bord prefix pkg)
      (let ((info (list :name name :order ord :bit-order bord :mem mem-kind
                        :size total-bytes :size-const size-const
                        :zero-fn zero-fn :write-macro write-macro
                        :fields field-plists))
            (accessors (mapcar (lambda (f) (getf f :accessor)) field-plists)))
        `(progn
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (setf (gethash ',name *mem-structs*) ',info))
           (defconstant ,size-const ,total-bytes)
           (declaim (inline ,zero-fn ,@accessors))
           ,@(loop for f in field-plists
                   for acc = (getf f :accessor)
                   for fname = (getf f :name)
                   collect `(defun ,acc (ea)
                              (declare (type ,ea-type ea))
                              ,(mem-struct-field-read-form mem-kind f 'ea))
                   collect `(define-setf-expander ,acc (ea)
                              (mem-struct-setf-expansion ',name ',fname ea)))
           (defun ,zero-fn (ea)
             (declare (type ,ea-type ea) (ignorable ea))
             ,@(mem-struct-zero-forms 'ea total-bytes mem-kind)
             nil)
           (defmacro ,write-macro (ea &rest kvs)
             (mem-struct-expand-write ',name ea kvs))
           ',name)))))

(defmacro mem-struct-size (name)
  "total byte size of DEFMEM-STRUCT NAME (compile-time integer constant)"
  (getf (find-mem-struct (mem-struct-unquote name)) :size))

(defmacro mem-struct-offset (name field)
  "byte offset of FIELD's backing unit in DEFMEM-STRUCT NAME (compile-time integer constant)"
  (let* ((info (find-mem-struct (mem-struct-unquote name)))
         (f (mem-struct-find-field info (mem-struct-unquote field))))
    (getf f :byte-offset)))

(defmacro mem-struct-bit-offset (name field)
  "LSB-0 bit offset of FIELD inside its backing unit in DEFMEM-STRUCT NAME (compile-time integer constant)"
  (let* ((info (find-mem-struct (mem-struct-unquote name)))
         (f (mem-struct-find-field info (mem-struct-unquote field))))
    (getf f :bit-offset)))

(defmacro with-mem-struct ((var name ea) &body body)
  "bind VAR to EA (evaluated once) with struct NAME's address type, and bind local macro
   (VAR :field) for typed reads, (VAR :field val ...) for coalesced bulk writes, and
   (VAR :zero) for zeroing (when NAME has no field named ZERO)"
  (let* ((sname (mem-struct-unquote name))
         (info (find-mem-struct sname))
         (ea-type (mem-struct-ea-type (getf info :mem)))
         (zero-fn (getf info :zero-fn))
         (write-macro (getf info :write-macro)))
    `(let ((,var ,ea))
       (declare (type ,ea-type ,var) (ignorable ,var))
       (macrolet ((,var (&rest args)
                    (cond
                      ((and (consp args) (null (cdr args)))
                       (let* ((info (find-mem-struct ',sname))
                              (f (mem-struct-find-field info (car args) nil)))
                         (cond (f (list (getf f :accessor) ',var))
                               ((eq (car args) :zero) (list ',zero-fn ',var))
                               (t (mem-struct-find-field info (car args) t)))))
                      ((and (consp args) (evenp (length args)))
                       (list* ',write-macro ',var args))
                      (t (error "WITH-MEM-STRUCT ~S: expected (:field), (:zero), or (:field val ...), got ~S"
                                ',sname args)))))
         ,@body))))
