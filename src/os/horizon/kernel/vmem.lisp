;;;; vmem.lisp - the process's memory map, and the SVCs of the heap, permissions, attributes and QueryMemory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/svc/svc_mem.c (check_range,
;;;; range_ok, svc_set_heap_size, svc_set_mem_perm, svc_set_mem_attr,
;;;; svc_query, used_memory), src/nx/memory/mem.c (mem_query, mem_heap_set) and
;;;; src/nx/runtime/loader.c (protect) ([SCARLETNX]). svc_mem.c ports
;;;; Eden's svc_memory.cpp, svc_query_memory.cpp, k_page_table_base.cpp and
;;;; k_memory_block.h ([EDEN]):
;;;;   SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;;   SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project
;;;;   SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;;
;;;; The map. The 39-bit space is a list of blocks, sorted by address, with
;;;; no gap: each has a state (Switchbrew "SVC", MemoryState: the type in
;;;; the low byte, the kernel's flags above it, as k_memory_block.h has
;;;; them), a permission (MemoryPermission) and an attribute
;;;; (MemoryAttribute). A block ends where the next starts, the last at the
;;;; end of the space; from there up QueryMemory says one block that is
;;;; inaccessible, as the console does. Equal neighbours merge. The blocks
;;;; a process may have are the console's ([AMS] at 3e891501,
;;;; kern_kernel.hpp and kern_k_system_resource.cpp): with no system
;;;; resource in its NPDM, those of the application's block slab, 20000
;;;; (ApplicationMemoryBlockSlabHeapSize, Eden's too); with one, the
;;;; console takes them from the resource's own pages, a count not
;;;; modelled here, and the table's VM-MAX (65536) blocks, a limit of
;;;; xspe, are the bound (VM-LIMIT). A change that would need more
;;;; answers OutOfResource, as the console does when its blocks run out,
;;;; and the log says the limit and the change (the first time in a run).
;;;;
;;;; The map is the kernel's record only. The wide space has no
;;;; permissions: every byte reads and writes, whatever its block says.
;;;; A fault on a page that the program may not touch is not modelled.
;;;;
;;;; At the boot (vm-boot), as ScarletNX's loader and kernel map them:
;;;;   * each module: its text Code RX, its read-only data Code R, its data
;;;;     and BSS CodeData RW (protect: a page that two segments share takes
;;;;     the text's permission, or the data's);
;;;;   * the main thread's stack: the NPDM's size below the stack pointer,
;;;;     Stack RW;
;;;;   * the threads' TLS blocks at +TLS-BASE+: ThreadLocal RW.
;;;;
;;;; The account (GetInfo 7 and 22, info.lisp; SetHeapSize's limit): the
;;;; modules, the main thread's stack, the heap and the NPDM's system
;;;; resource, each once (used_memory).
;;;;
;;;; The SVCs (Switchbrew "SVC"; the checks and their order ScarletNX's):
;;;;
;;;;   * SetHeapSize (0x01): a size off the 2 MiB step, or of +HEAP-SIZE-MAX+
;;;;     or more, InvalidSize; more than the heap region leaves beside the
;;;;     modules and the main stack, OutOfMemory; more than the account
;;;;     leaves of the total memory, LimitReached. A heap that grows needs
;;;;     its new pages free, and maps them Normal RW. A heap that shrinks
;;;;     needs each page that goes Normal RW with no attribute, and frees
;;;;     it; the pages read as zero after it (HOST-WMEM-ZERO). Then the
;;;;     heap region's base.
;;;;   * SetMemoryPermission (0x02): the range's checks (check_range), a
;;;;     permission other than none, R or RW, InvalidNewMemoryPermission;
;;;;     a range out of the space, or a block in it whose state may not be
;;;;     reprotected or has an attribute, InvalidCurrentMemory.
;;;;   * SetMemoryAttribute (0x03): the range's checks; a MASK that does
;;;;     not hold ATTR, or names more than Uncached and PermissionLocked,
;;;;     InvalidCombination; a range out of the space, or a block in it whose
;;;;     state may not change its attribute or that has an attribute other
;;;;     than those two (and GpuSharable), InvalidCurrentMemory. The
;;;;     attributes of MASK then become ATTR's. A block that is
;;;;     PermissionLocked refuses SetMemoryPermission.
;;;;   * QueryMemory (0x06): the block at the address as the console's
;;;;     MemoryInfo (base, size, the state's type, the attribute, the
;;;;     permission, the IPC and device references, 0x28 bytes) at
;;;;     OUT-MEMORY-INFO, which must be mapped and writable
;;;;     (InvalidPointer). The page info is 0.
;;;;
;;;;   * MapMemory (0x04): a view of SRC at DST. Addresses off a page,
;;;;     InvalidAddress; a size of 0 or not of whole pages, InvalidSize; a
;;;;     range that wraps or SRC out of the space, InvalidCurrentMemory; DST
;;;;     in neither the stack region (the view is Stack) nor the alias region
;;;;     (the view is Normal), InvalidMemoryRegion; DST not free, or SRC
;;;;     not of a state that can alias, RW, with no attribute,
;;;;     InvalidCurrentMemory. Then SRC has no permission and is Locked.
;;;;     The view is a copy of SRC's bytes, in hle and in mle, as ScarletNX
;;;;     makes it without its alias pool: the program cannot touch SRC
;;;;     meanwhile.
;;;;   * UnmapMemory (0x05): the same checks; SRC not Locked with no
;;;;     permission, or DST not a view of that state, InvalidCurrentMemory.
;;;;     The view's bytes go back to SRC, DST is free and reads as zero, and
;;;;     SRC is RW with no attribute again.
;;;;   * CreateTransferMemory (0x15): the range's checks; a permission other
;;;;     than none, R or RW, InvalidNewMemoryPermission; a range out of the
;;;;     space, or a block in it not of a state that can transfer, RW, with
;;;;     no attribute, InvalidCurrentMemory; no free slot (TMEM-MAX),
;;;;     OutOfResource; no free handle, OutOfHandles. The range takes the
;;;;     permission and is Locked while the object lives, and its last
;;;;     handle's close makes it RW with no attribute again (tmem_destroy).
;;;;
;;;;   * MapPhysicalMemory (0x2C) and UnmapPhysicalMemory (0x2D), as
;;;;     svc_mem.c's check_physical and mem.c's mem_map_physical and
;;;;     mem_unmap_physical: an address off a page, InvalidAddress; a size
;;;;     of 0 or not of whole pages, InvalidSize; a range that wraps,
;;;;     InvalidMemoryRegion; an NPDM with no system resource, InvalidState;
;;;;     a range not in the alias region, InvalidMemoryRegion. The map: a
;;;;     block of the range that is neither free nor Normal,
;;;;     InvalidCurrentMemory; more free pages than the account leaves
;;;;     beside the heap and the pages mapped before, LimitReached; then
;;;;     the free pages are Normal RW, and the account has them. The unmap:
;;;;     a block that is neither free nor Normal with no attribute,
;;;;     InvalidCurrentMemory; then the range is free and reads as zero, and
;;;;     the account has its pages no more.
;;;;   * SetGpuMemoryAttribute (0x80, svc_set_gpu_mem_attr): the range's
;;;;     checks; a MASK that does not hold ATTR, or names more than
;;;;     GpuSharable and GpuShared, InvalidCombination; a range out of the
;;;;     space, or a block in it whose state may not change its attribute or
;;;;     that has another attribute than those and SetMemoryAttribute's,
;;;;     InvalidCurrentMemory. The attributes of MASK then become ATTR's.
;;;;
;;;; A shared memory that the program maps is Shared memory with its
;;;; permission until the unmap (shmem.lisp). Code memory and the views of
;;;; the process's memory are codemem.lisp's.
;;;;
;;;; Not done yet: MapTransferMemory, the IPC and device references, the
;;;; region checks of shared memory, and xspe's own blocks in the space (the
;;;; nn hooks' trampolines, the shared memories' backing), which the map says
;;;; are free. The pages of the nn hooks' allocator are Normal RW
;;;; (vm-alloc-map), as ScarletNX maps its allocator's window.

(in-package :os.horizon.kernel)

;;; ---- states, permissions and attributes ----------------------------------------------------

(defconstant ms-free 0)
(defconstant ms-io #x00002001)
(defconstant ms-code #x04DC7E03)
(defconstant ms-code-data #x07FEBD04)
(defconstant ms-normal #x077EBD05)
(defconstant ms-shared #x04402006)
(defconstant ms-stack #x045C3C0B)
(defconstant ms-tls #x0400000C)
(defconstant ms-transferred #x0440200E)
(defconstant ms-inaccessible #x10)
(defconstant msf-can-reprotect #x100)          ; the state's flags (k_memory_block.h)
(defconstant msf-can-alias #x8000)
(defconstant msf-can-transfer #x20000)
(defconstant msf-can-change-attr #x1000000)
(defconstant memory-info-size #x28)              ; MemoryInfo: the block's base, size and state's type
(defconstant memory-info-base-at 0)
(defconstant memory-info-size-at 8)
(defconstant memory-info-state-at 16)

(defconstant perm-none 0)
(defconstant perm-r 1)
(defconstant perm-w 2)
(defconstant perm-rw 3)
(defconstant perm-rx 5)
(defconstant perm-any #xFF)                    ; vm-range-ok: any permission
(defconstant ma-locked 1)
(defconstant ma-set-mask #x18)                ; Uncached and PermissionLocked: what SetMemoryAttribute sets
(defconstant ma-gpu-sharable #x20)
(defconstant ma-gpu-shared #x40)
(defconstant ma-all #xFF)

(defconstant rc-out-of-memory #xD001)          ; 104
(defconstant rc-invalid-memory-region #xDC01)  ; 110
(defconstant rc-limit-reached #x10801)         ; 132

(defconstant +as-end+ (ash 1 +aspace-bits+))
(defconstant +page-mask+ #xFFF)

;;; ---- the map -----------------------------------------------------------------------------------

(defconstant vm-max 65536)          ; the table's blocks: xspe's bound
(defconstant vm-app-blocks 20000)   ; the application's block slab ([AMS] ApplicationMemoryBlockSlabHeapSize)
;; what vm-change changes: the state, the permission, the attributes of a mask
(defconstant vm-set-state 1)
(defconstant vm-set-perm 2)
(defconstant vm-set-attr 4)

(defmacro def-vm-table ()
  `(progn
     (declaim (type (simple-array (unsigned-byte 64) (,vm-max)) *vm-addr*)
              (type (simple-array (unsigned-byte 32) (,vm-max)) *vm-state*)
              (type (simple-array (unsigned-byte 8) (,vm-max)) *vm-perm* *vm-attr*)
              (type (unsigned-byte 32) *vm-count* *vm-said-full*)
              (type (unsigned-byte 64) *vm-code* *vm-stack* *vm-heap* *vm-phys* *vm-unmap-gen* *vm-change-gen*
                    *vm-heap-end-cache* *vm-heap-end-gen*))
     (defparameter *vm-addr* (make-array ,vm-max :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *vm-state* (make-array ,vm-max :element-type '(unsigned-byte 32) :initial-element 0))
     (defparameter *vm-perm* (make-array ,vm-max :element-type '(unsigned-byte 8) :initial-element 0))
     (defparameter *vm-attr* (make-array ,vm-max :element-type '(unsigned-byte 8) :initial-element 0))))
(def-vm-table)
(defparameter *vm-count* 1)
(defparameter *vm-said-full* 0)  ; 1 once the log says that the table is full
(defparameter *vm-code* 0)       ; the account: the modules' bytes
(defparameter *vm-stack* 0)      ; the main thread's stack
(defparameter *vm-heap* 0)       ; the heap's size (SetHeapSize)
(defparameter *vm-phys* 0)       ; the pages MapPhysicalMemory mapped (mem.c's g_phys_mapped)
(defparameter *vm-unmap-gen* 0)  ; bumped whenever any VM block becomes free or inaccessible
(defparameter *vm-change-gen* 0) ; bumped on every VM change or reset (for weak QueryMemory cache coherency)
(defparameter *vm-heap-end-cache* 0)
(defparameter *vm-heap-end-gen* #xFFFFFFFFFFFFFFFF)
(define-run-variables *vm-unmap-gen* *vm-change-gen* *vm-heap-end-cache* *vm-heap-end-gen*)

(defmacro with-vm-unmap-quiesce (&body body)
  "Under sched_lock: quiesce unlocked host threads (including weak SVCs) across VM unmap/zeroing."
  (let ((held (gensym "HELD"))
        (res (gensym "RES")))
    `(let* ((,held (sched-quiesce-unlocked))
            (,res (progn ,@body)))
       (declare (type (unsigned-byte 32) ,held))
       (sched-unquiesce-unlocked ,held)
       ,res)))

(defun vm-unmap-gen ()
  "generation counter incremented whenever a VM range becomes free or inaccessible"
  *vm-unmap-gen*)

(defun vm-change-gen ()
  "generation counter incremented on every VM change or reset"
  *vm-change-gen*)

(defun vm-heap-end ()
  "upper bound of the first contiguous ms-normal + perm-rw block starting at the heap base, else 0"
  (if (= *vm-heap-end-gen* *vm-change-gen*)
      *vm-heap-end-cache*
      (let ((res (if (= *vm-heap* 0)
                     0
                     (let* ((hbase (aspace-heap-base))
                            (limit (+ hbase *vm-heap*))
                            (i (vm-index hbase))
                            (end hbase))
                       (declare (type (unsigned-byte 64) hbase limit end) (type (unsigned-byte 32) i))
                       (loop while (and (< i *vm-count*)
                                        (< (aref *vm-addr* i) limit)
                                        (= (aref *vm-state* i) ms-normal)
                                        (= (aref *vm-perm* i) perm-rw))
                             do (let ((be (vm-end i)))
                                  (declare (type (unsigned-byte 64) be))
                                  (setq end (if (< be limit) be limit))
                                  (setq i (+ i 1))))
                       (if (> end hbase) end 0)))))
        (declare (type (unsigned-byte 64) res))
        (setq *vm-heap-end-cache* res
              *vm-heap-end-gen* *vm-change-gen*)
        res)))

(defun vm-record-mapped (slot a)
  "cache the mapped writable VM block containing A in SLOT's 4-slot lock-free weak SVC ring"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) a))
  (let ((hbase (aspace-heap-base))
        (hend (vm-heap-end)))
    (declare (type (unsigned-byte 64) hbase hend))
    (when (and (> hend hbase) (>= a hbase) (< a hend))
      (return-from vm-record-mapped nil)))
  (let ((i (vm-index a)))
    (declare (type (unsigned-byte 32) i))
    (when (and (< i *vm-count*)
               (/= (aref *vm-state* i) ms-free)
               (/= (aref *vm-state* i) ms-inaccessible)
               (= (logand (aref *vm-perm* i) perm-rw) perm-rw))
      (let ((lo (aref *vm-addr* i))
            (hi (vm-end i))
            (vbase (* slot +k-weak-vm-slots+)))
        (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 32) vbase))
        (when (/= (aref *k-weak-vm-gen* slot) *vm-unmap-gen*)
          (dotimes (k +k-weak-vm-slots+)
            (setf (aref *k-weak-vm-lo* (+ vbase k)) 0
                  (aref *k-weak-vm-hi* (+ vbase k)) 0))
          (setf (aref *k-weak-vm-next* slot) 0
                (aref *k-weak-vm-gen* slot) *vm-unmap-gen*))
        (dotimes (k +k-weak-vm-slots+)
          (when (and (= (aref *k-weak-vm-lo* (+ vbase k)) lo)
                     (= (aref *k-weak-vm-hi* (+ vbase k)) hi))
            (return-from vm-record-mapped nil)))
        (let ((next (aref *k-weak-vm-next* slot)))
          (declare (type (unsigned-byte 8) next))
          (setf (aref *k-weak-vm-lo* (+ vbase next)) lo
                (aref *k-weak-vm-hi* (+ vbase next)) hi
                (aref *k-weak-vm-next* slot) (logand (+ next 1) 3))))))
  nil)

(defun vm-record-qm (slot lo hi state attr perm)
  "cache a QueryMemory result [LO, HI) in SLOT's 4-entry lock-free weak qm ring"
  (declare (type (unsigned-byte 32) slot state) (type (unsigned-byte 64) lo hi)
           (type (unsigned-byte 8) attr perm))
  (when (> hi lo)
    (let ((qbase (* slot +k-weak-qm-slots+)))
      (declare (type (unsigned-byte 32) qbase))
      (when (/= (aref *k-weak-qm-gen* slot) *vm-change-gen*)
        (dotimes (k +k-weak-qm-slots+)
          (setf (aref *k-weak-qm-lo* (+ qbase k)) 0
                (aref *k-weak-qm-hi* (+ qbase k)) 0))
        (setf (aref *k-weak-qm-next* slot) 0
              (aref *k-weak-qm-gen* slot) *vm-change-gen*))
      (dotimes (k +k-weak-qm-slots+)
        (let ((qi (+ qbase k)))
          (declare (type (unsigned-byte 32) qi))
          (when (and (= (aref *k-weak-qm-lo* qi) lo)
                     (= (aref *k-weak-qm-hi* qi) hi))
            (setf (aref *k-weak-qm-state* qi) state
                  (aref *k-weak-qm-attr* qi) attr
                  (aref *k-weak-qm-perm* qi) perm)
            (return-from vm-record-qm nil))))
      (let* ((next (aref *k-weak-qm-next* slot))
             (qi (+ qbase next)))
        (declare (type (unsigned-byte 8) next) (type (unsigned-byte 32) qi))
        (setf (aref *k-weak-qm-lo* qi) lo
              (aref *k-weak-qm-hi* qi) hi
              (aref *k-weak-qm-state* qi) state
              (aref *k-weak-qm-attr* qi) attr
              (aref *k-weak-qm-perm* qi) perm
              (aref *k-weak-qm-next* slot) (logand (+ next 1) 3)))))
  nil)

(defun vm-record-stack (slot stack-top)
  "record the mapped writable VM block containing STACK-TOP - 1 for SLOT's generalized :stack subspace"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) stack-top))
  (let ((lo 0) (sz 0))
    (declare (type (unsigned-byte 64) lo sz))
    (when (and (> stack-top 0) (<= stack-top (aspace-end)))
      (let ((i (vm-index (- stack-top 1))))
        (declare (type (unsigned-byte 32) i))
        (when (and (< i *vm-count*)
                   (/= (aref *vm-state* i) ms-free)
                   (/= (aref *vm-state* i) ms-inaccessible)
                   (= (logand (aref *vm-perm* i) perm-rw) perm-rw))
          (let* ((a (aref *vm-addr* i))
                 (end (vm-end i))
                 (len (if (and (> end a) (< (- stack-top 1) end)) (- end a) 0)))
            (declare (type (unsigned-byte 64) a end len))
            (when (and (> len 0) (<= len #xFFFFFFFF))
              (setq lo a sz len))))))
    (setf (aref *k-stack-lo* slot) lo
          (aref *k-stack-size* slot) sz
          (aref *k-stack-vm-gen* slot) *vm-unmap-gen*))
  nil)

(defun vm-reset ()
  "the whole space one free block, the account empty"
  (setf (aref *vm-addr* 0) 0 (aref *vm-state* 0) ms-free (aref *vm-perm* 0) perm-none (aref *vm-attr* 0) 0)
  (setq *vm-count* 1 *vm-code* 0 *vm-stack* 0 *vm-heap* 0 *vm-phys* 0 *vm-said-full* 0
        *vm-unmap-gen* (wrap 64 (+ *vm-unmap-gen* 1))
        *vm-change-gen* (wrap 64 (+ *vm-change-gen* 1))
        *vm-heap-end-cache* 0
        *vm-heap-end-gen* #xFFFFFFFFFFFFFFFF)
  (host-sched-epoch-set *vm-change-gen*)
  nil)

(defun vm-state-loaded ()
  "Invalidate weak VM/QueryMemory caches and resync C-side sched_epoch after loading a saved state."
  (setq *vm-unmap-gen* (wrap 64 (+ *vm-unmap-gen* 1))
        *vm-change-gen* (wrap 64 (+ *vm-change-gen* 1))
        *vm-heap-end-cache* 0
        *vm-heap-end-gen* #xFFFFFFFFFFFFFFFF)
  (host-sched-epoch-set *vm-change-gen*)
  nil)

(defun vm-limit ()
  "the blocks the process may have: the application slab's with no system resource, else the table's"
  (if (= *npdm-sysres* 0) vm-app-blocks vm-max))

(defun vm-end (i)
  "where block I ends"
  (declare (type (unsigned-byte 32) i))
  (if (< (+ i 1) *vm-count*) (aref *vm-addr* (+ i 1)) (aspace-end)))

(defun vm-index (a)
  "the block that holds A, an address of the space"
  (declare (type (unsigned-byte 64) a))
  (let ((lo 0) (hi *vm-count*))
    (declare (type (unsigned-byte 32) lo hi))
    (loop while (< (+ lo 1) hi) do
      (let ((mid (ash (+ lo hi) -1)))
        (declare (type (unsigned-byte 32) mid))
        (if (<= (aref *vm-addr* mid) a)
            (setq lo mid)
            (setq hi mid))))
    lo))

(defun vm-in-space (a size)
  (declare (type (unsigned-byte 64) a size))
  (let ((end (aspace-end)))
    (declare (type (unsigned-byte 64) end))
    (and (< a end) (<= size (- end a)))))

(defun vm-split (a)
  "a block starts at A, an address of the space; the table has room for one more"
  (declare (type (unsigned-byte 64) a))
  (let ((i (vm-index a)))
    (declare (type (unsigned-byte 32) i))
    (when (/= (aref *vm-addr* i) a)
      (loop for j from *vm-count* downto (+ i 2) do
        (setf (aref *vm-addr* j) (aref *vm-addr* (- j 1)) (aref *vm-state* j) (aref *vm-state* (- j 1))
              (aref *vm-perm* j) (aref *vm-perm* (- j 1)) (aref *vm-attr* j) (aref *vm-attr* (- j 1))))
      (setf (aref *vm-addr* (+ i 1)) a (aref *vm-state* (+ i 1)) (aref *vm-state* i)
            (aref *vm-perm* (+ i 1)) (aref *vm-perm* i) (aref *vm-attr* (+ i 1)) (aref *vm-attr* i))
      (setq *vm-count* (+ *vm-count* 1)))
    nil))

(defun vm-merge-range (from to)
  "each block in [FROM, TO) that equals the one before it joins it"
  (declare (type (unsigned-byte 32) from to))
  (when (< (+ from 1) to)
    (let ((k from))
      (declare (type (unsigned-byte 32) k))
      (loop for i from (+ from 1) below to do
        (unless (and (= (aref *vm-state* i) (aref *vm-state* k))
                     (= (aref *vm-perm* i) (aref *vm-perm* k))
                     (= (aref *vm-attr* i) (aref *vm-attr* k)))
          (setq k (+ k 1))
          (when (/= k i)
            (setf (aref *vm-addr* k) (aref *vm-addr* i) (aref *vm-state* k) (aref *vm-state* i)
                  (aref *vm-perm* k) (aref *vm-perm* i) (aref *vm-attr* k) (aref *vm-attr* i)))))
      (let ((shift (- (- to 1) k)))
        (declare (type (unsigned-byte 32) shift))
        (when (> shift 0)
          (loop for j from to below *vm-count* do
            (let ((dst (- j shift)))
              (declare (type (unsigned-byte 32) dst))
              (setf (aref *vm-addr* dst) (aref *vm-addr* j) (aref *vm-state* dst) (aref *vm-state* j)
                    (aref *vm-perm* dst) (aref *vm-perm* j) (aref *vm-attr* dst) (aref *vm-attr* j))))
          (setq *vm-count* (- *vm-count* shift))))))
  nil)

(defun vm-merge ()
  "each block that equals the one before it joins it"
  (vm-merge-range 0 *vm-count*))

(defun vm-change (a size what state perm mask attr)
  "the blocks of [A, A + SIZE), a range of the space: their state STATE, their permission PERM, their
   attributes of MASK those of ATTR, as WHAT says (vm-set-) -> 1, or 0 when the table has no room"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) what state perm mask attr))
  (let* ((end (+ a size))
         (as-end (aspace-end))
         (need (+ (if (= (aref *vm-addr* (vm-index a)) a) 0 1)
                  (if (or (>= end as-end) (= (aref *vm-addr* (vm-index end)) end)) 0 1))))
    (declare (type (unsigned-byte 64) end as-end) (type (unsigned-byte 32) need))
    (if (> (+ *vm-count* need) (vm-limit))
      (progn
        (when (= *vm-said-full* 0)
          (setq *vm-said-full* 1)
          (if (= *npdm-sysres* 0)
              (say 0 "nx: the memory map has " (udec *vm-count*) " blocks of its " (udec (vm-limit))
                   " (the application's block slab, as on the console): a change of " (hex size 1) " bytes at "
                   (hex a 10) " needs " (udec need) " more, OutOfResource")
              (say 0 "nx: the memory map has " (udec *vm-count*) " blocks of its " (udec (vm-limit))
                   " (a limit of xspe, not of the console): a change of " (hex size 1) " bytes at " (hex a 10)
                   " needs " (udec need) " more, OutOfResource")))
        0)
      (let ((unmap-p (or (and (logbitp 0 what) (or (= state ms-free) (= state ms-inaccessible)))
                         (and (logbitp 1 what) (/= (logand perm perm-rw) perm-rw))))
            (held 0))
        (declare (type (unsigned-byte 32) held))
        (when unmap-p (setq held (sched-quiesce-unlocked)))
        (vm-split a)
        (when (< end as-end) (vm-split end))
        (let* ((i0 (vm-index a)) (i i0))
          (declare (type (unsigned-byte 32) i0 i))
          (loop while (and (< i *vm-count*) (< (aref *vm-addr* i) end)) do
            (when (logbitp 0 what) (setf (aref *vm-state* i) state))
            (when (logbitp 1 what) (setf (aref *vm-perm* i) perm))
            (when (logbitp 2 what)
              (setf (aref *vm-attr* i) (logior (logand (aref *vm-attr* i) (logand (lognot mask) ma-all))
                                               (logand attr mask))))
            (setq i (+ i 1)))
          (vm-merge-range (if (> i0 0) (- i0 1) 0) (if (< i *vm-count*) (+ i 1) *vm-count*))
          (when unmap-p
            (setq *vm-unmap-gen* (wrap 64 (+ *vm-unmap-gen* 1))))
          (setq *vm-change-gen* (wrap 64 (+ *vm-change-gen* 1)))
          (host-sched-epoch-set *vm-change-gen*))
        (when unmap-p (sched-unquiesce-unlocked held))
        1))))

(defun vm-range-ok (a size state flag perm mask attr)
  "every block of [A, A + SIZE), a range of the space, has the state flag FLAG (STATE itself when FLAG is 0),
   the permission PERM (PERM-ANY: any) and, of the attributes in MASK, exactly ATTR"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) state flag perm mask attr))
  (let ((i (vm-index a)) (end (+ a size)) (ok 1))
    (declare (type (unsigned-byte 32) i ok) (type (unsigned-byte 64) end))
    (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
      (let ((s (aref *vm-state* i)))
        (declare (type (unsigned-byte 32) s))
        (when (or (if (= flag 0) (/= s state) (= (logand s flag) 0))
                  (and (/= perm perm-any) (/= (aref *vm-perm* i) perm))
                  (/= (logand (aref *vm-attr* i) mask) attr))
          (setq ok 0)))
      (setq i (+ i 1)))
    (= ok 1)))

(defun vm-writable (a size)
  "[A, A + SIZE) is in the space, mapped and writable: memory the kernel writes for the program"
  (declare (type (unsigned-byte 64) a size))
  (let ((hbase (aspace-heap-base))
        (hend (vm-heap-end)))
    (declare (type (unsigned-byte 64) hbase hend))
    (when (and (> hend hbase) (>= a hbase) (< a hend) (<= size (- hend a)))
      (return-from vm-writable t)))
  (and (vm-in-space a size)
       (let ((i (vm-index a)) (end (+ a size)) (ok 1))
         (declare (type (unsigned-byte 32) i ok) (type (unsigned-byte 64) end))
         (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
           (when (or (= (aref *vm-state* i) ms-free) (= (logand (aref *vm-perm* i) perm-w) 0)) (setq ok 0))
           (setq i (+ i 1)))
         (= ok 1))))

;; the bytes of [A, A + N) that the program can read, from A on: mapped, with R
(defun vm-mapped (a size)
  "[A, A + SIZE) is in the space and mapped, whatever its permission (mem.c's mem_user_mapped)"
  (declare (type (unsigned-byte 64) a size))
  (let ((hbase (aspace-heap-base))
        (hend (vm-heap-end)))
    (declare (type (unsigned-byte 64) hbase hend))
    (when (and (> hend hbase) (>= a hbase) (< a hend) (<= size (- hend a)))
      (return-from vm-mapped t)))
  (and (vm-in-space a size)
       (let ((i (vm-index a)) (end (+ a size)) (ok 1))
         (declare (type (unsigned-byte 32) i ok) (type (unsigned-byte 64) end))
         (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
           (when (or (= (aref *vm-state* i) ms-free) (= (aref *vm-state* i) ms-inaccessible)) (setq ok 0))
           (setq i (+ i 1)))
         (= ok 1))))

(defun vm-gpu-sharable-p (a size)
  "[A, A + SIZE) is in the space, mapped, and every block has MA-GPU-SHARABLE"
  (declare (type (unsigned-byte 64) a size))
  (and (vm-in-space a size)
       (let ((i (vm-index a)) (end (+ a size)) (ok 1))
         (declare (type (unsigned-byte 32) i ok) (type (unsigned-byte 64) end))
         (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
           (when (or (= (aref *vm-state* i) ms-free)
                     (= (logand (aref *vm-attr* i) ma-gpu-sharable) 0))
             (setq ok 0))
           (setq i (+ i 1)))
         (= ok 1))))

(defun vm-readable-len (a n)
  (declare (type (unsigned-byte 64) a n))
  (let ((as-end (aspace-end)))
    (declare (type (unsigned-byte 64) as-end))
    (if (or (>= a as-end) (= n 0))
        0
        (let ((i (vm-index a)) (end (+ a (min n (- as-end a)))) (at a))
          (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) end at))
          (loop while (and (< at end) (< i *vm-count*) (/= (aref *vm-state* i) ms-free)
                           (/= (aref *vm-state* i) ms-inaccessible) (/= (logand (aref *vm-perm* i) perm-r) 0)) do
            (setq at (min end (vm-end i)) i (+ i 1)))
          (- at a)))))

(defun vm-mapped-run (a n)
  "the bytes of [A, A + N) that are mapped, up to the first free or inaccessible page (mem.c's mem_mapped_run)"
  (declare (type (unsigned-byte 64) a n))
  (let ((as-end (aspace-end)))
    (declare (type (unsigned-byte 64) as-end))
    (if (or (>= a as-end) (= n 0))
        0
        (let ((i (vm-index a)) (end (+ a (min n (- as-end a)))) (at a))
          (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) end at))
          (loop while (and (< at end) (< i *vm-count*) (/= (aref *vm-state* i) ms-free)
                           (/= (aref *vm-state* i) ms-inaccessible)) do
            (setq at (min end (vm-end i)) i (+ i 1)))
          (- at a)))))

(defun vm-page-up (x)
  (declare (type (unsigned-byte 64) x))
  (logand (+ x +page-mask+) (lognot +page-mask+)))

;;; ---- the boot and the account --------------------------------------------------------------

(defun vm-module (m)
  "module M's segments in the map (ScarletNX's loader.c, protect), its bytes in the account"
  (declare (type (unsigned-byte 32) m))
  (let* ((base (aref *mod-base* m)) (size (aref *mod-size* m))
         (text (logand (aref *mod-text* m) (lognot +page-mask+)))
         (text-end (vm-page-up (+ (aref *mod-text* m) (aref *mod-text-size* m))))
         (data (max text-end (logand (aref *mod-data* m) (lognot +page-mask+)))))
    (declare (type (unsigned-byte 64) base size text text-end data))
    (when (> text-end text) (vm-change (+ base text) (- text-end text) 7 ms-code perm-rx ma-all 0))
    (when (> data text-end) (vm-change (+ base text-end) (- data text-end) 7 ms-code perm-r ma-all 0))
    (when (> size data) (vm-change (+ base data) (- size data) 7 ms-code-data perm-rw ma-all 0))
    (setq *vm-code* (+ *vm-code* size))
    nil))

(defun vm-boot (stack)
  "the map at the boot: the modules, the main thread's stack below STACK, the TLS blocks"
  (declare (type (unsigned-byte 64) stack))
  (vm-reset)
  (dotimes (m *mod-count*) (vm-module m))
  (let ((n (vm-page-up *npdm-stack*)))
    (declare (type (unsigned-byte 64) n))
    (vm-change (- stack n) n 7 ms-stack perm-rw ma-all 0)
    (setq *vm-stack* n))
  (vm-change +tls-base+ (vm-page-up (* thread-max +tls-size+)) 7 ms-tls perm-rw ma-all 0)
  nil)

(defun vm-used ()
  "the memory the process uses: its modules, its main stack, its heap, its physical memory, its system resource"
  (+ *vm-code* *vm-stack* *vm-heap* *vm-phys* *npdm-sysres*))

(defun vm-pool-reach ()
  "the application pool, at most the heap region (svc_mem.c's reach(mem_total()))"
  (min +application-pool+ (aspace-heap-size)))

(defun vm-total ()
  "the total memory: the pool reach, never below what the process already holds (info.lisp's GetInfo 6)"
  (let ((reach (vm-pool-reach)) (used (vm-used)))
    (declare (type (unsigned-byte 64) reach used))
    (if (> reach used) reach used)))

;;; ---- the heap ----------------------------------------------------------------------------------

(defun vm-budget ()
  "what the heap and the physical memory may use between them (svc_mem.c's heap_budget)"
  (let ((fixed (+ *vm-code* *vm-stack* *npdm-sysres*)) (total (vm-pool-reach)))
    (declare (type (unsigned-byte 64) fixed total))
    (if (< fixed total) (- total fixed) 0)))

(defun vm-heap-set (size)
  "the heap SIZE bytes from the heap region's base (mem_heap_set) -> the result"
  (declare (type (unsigned-byte 64) size))
  (let ((cur *vm-heap*) (budget (vm-budget)) (hbase (aspace-heap-base)))
    (declare (type (unsigned-byte 64) cur budget hbase))
    (cond ((= size cur) rc-ok)
          ((> size cur)
           (let ((a (+ hbase cur)) (grow (- size cur)))
             (declare (type (unsigned-byte 64) a grow))
             (cond ((or (> size budget) (> *vm-phys* (- budget size))) rc-limit-reached)
                   ((not (vm-range-ok a grow ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
                   ((= (vm-change a grow 7 ms-normal perm-rw ma-all 0) 0) rc-out-of-resource)
                   (t (setq *vm-heap* size *vm-heap-end-gen* #xFFFFFFFFFFFFFFFF) rc-ok))))
          (t
           (let ((a (+ hbase size)) (n (- cur size)))
             (declare (type (unsigned-byte 64) a n))
             (cond ((not (vm-range-ok a n ms-normal 0 perm-rw ma-all 0)) rc-invalid-current-memory)
                   (t (with-vm-unmap-quiesce
                        (if (= (vm-change a n 7 ms-free perm-none ma-all 0) 0)
                            rc-out-of-resource
                            (progn (host-wmem-zero a n)
                                   (setq *vm-heap* size *vm-heap-end-gen* #xFFFFFFFFFFFFFFFF)
                                   rc-ok))))))))))

;; The end of a run: the heap the program set, and what lies beside it. An
;; SDK program sets its heap to nearly all that GetInfo tells it (VM-TOTAL,
;; less its images and the main stack), once as it starts: a heap at that
;; total is how each such program starts, and it does not mean memory that
;; ran out. So the line gives the heap and the total apart, and the room the
;; total leaves for the physical memory, and not one sum of what is "used"
;; (USED-MEMORY counts the whole heap as used the moment it is set). The
;; kernel's HORIZON-SUMMARY says it in the machine's summary, however the run
;; ended.
(defun vm-say-size (n)
  "N bytes, exact: the whole MiB, then the KiB and the bytes past them when there are any. An SDK program sets its
   heap in steps of 2 MiB, so what it leaves is under 2 MiB, which whole MiB alone would write as 0 or 1"
  (declare (type (unsigned-byte 64) n))
  (let ((kib (ldb (byte 10 10) n)) (b (ldb (byte 10 0) n)))
    (declare (type (unsigned-byte 32) kib b))
    (format t "~D MiB" (ash n -20))
    (when (/= kib 0) (format t " ~D KiB" kib))
    (when (/= b 0) (format t " ~D bytes" b)))
  nil)

(defun vm-say-heap ()
  "the end of a run: the heap the program set, of the total it was told, then what is left for its physical memory, when it set one"
  (when (and (> *vm-heap* 0) (>= *fmt-verbose* 1))
    (host-write-string "nx: the heap the program set: ")
    (vm-say-size *vm-heap*)
    (host-write-string " of the ")
    (vm-say-size (vm-total))
    (host-write-string " it was told; ")
    (vm-say-size (max 0 (- (vm-budget) *vm-heap* *vm-phys*)))
    (format t " of that total left for its physical memory~%"))
  nil)

;; svcSetHeapSize: a heap of whole units
(defconstant +heap-unit+ #x200000)

(defsvc set-heap-size
  (let ((fixed (+ *vm-code* *vm-stack*))
        (hsize (aspace-heap-size))
        (hmax (if (= *npdm-is64* 0) (aspace-heap-size) +heap-size-max+)))
    (declare (type (unsigned-byte 64) fixed hsize hmax))
    (cond ((or (/= (logand size (1- +heap-unit+)) 0) (>= size hmax)) rc-invalid-size)
          ((or (> fixed hsize) (> size (- hsize fixed))) rc-out-of-memory)
          (t (let ((r (vm-heap-set size)))
               (declare (type (unsigned-byte 32) r))
               (when (= r rc-ok) (setq out-address (aspace-heap-base)))
               r)))))

;;; ---- permissions -------------------------------------------------------------------------------

;; svcSetMemoryPermission
(defsvc set-memory-permission
  (let ((r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((and (/= perm perm-none) (/= perm perm-r) (/= perm perm-rw)) rc-invalid-new-memory-permission)
          ((or (not (vm-in-space address size))
               (not (vm-range-ok address size 0 msf-can-reprotect perm-any ma-all 0)))
           rc-invalid-current-memory)
          ((= (vm-change address size vm-set-perm 0 perm 0 0) 0) rc-out-of-resource)
          (t rc-ok))))

;; svcSetMemoryAttribute
(defsvc set-memory-attribute
  (let ((r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (/= (logior mask attr) mask) (/= (logior mask attr ma-set-mask) ma-set-mask)) rc-invalid-combination)
          ((or (not (vm-in-space address size))
               (not (vm-range-ok address size 0 msf-can-change-attr perm-any
                                 (logand (lognot (logior ma-set-mask ma-gpu-sharable)) ma-all) 0)))
           rc-invalid-current-memory)
          ((= (vm-change address size vm-set-attr 0 0 mask attr) 0) rc-out-of-resource)
          (t rc-ok))))

;;; ---- the nn allocator's pages ----------------------------------------------------------------

;; the pages [A, A + SIZE) of the nn hooks' allocator (src/os/horizon/nn/alloc.lisp): Normal RW, as ScarletNX's
;; extent_alloc (src/nx/nn/alloc.c) maps its window's extents (mem_map). A game hands such blocks to the kernel
;; (CreateTransferMemory, SetMemoryAttribute) -> 1, or 0 when the table has no room
(defun vm-alloc-map (a size)
  (declare (type (unsigned-byte 64) a size))
  (vm-change a size 7 ms-normal perm-rw ma-all 0))

;;; ---- QueryMemory -------------------------------------------------------------------------------

;; svcQueryMemory
(defsvc query-memory
  (if (not (vm-writable out-memory-info memory-info-size))
      rc-invalid-pointer
      (let ((p out-memory-info) (as-end (aspace-end)))
        (declare (type (unsigned-byte 64) p as-end))
        (if (>= address as-end)
            (progn (ww64 (+ p memory-info-base-at) as-end) (ww64 (+ p memory-info-size-at) (wrap 64 (- 0 as-end)))
                   (ww32 (+ p memory-info-state-at) ms-inaccessible) (ww32 (+ p 20) 0) (ww32 (+ p 24) 0))
            (let* ((i (vm-index address))
                   (lo (aref *vm-addr* i))
                   (hi (vm-end i))
                   (st (logand (aref *vm-state* i) #xFF))
                   (at (aref *vm-attr* i))
                   (pm (aref *vm-perm* i)))
              (declare (type (unsigned-byte 32) i st) (type (unsigned-byte 64) lo hi)
                       (type (unsigned-byte 8) at pm))
              (ww64 (+ p memory-info-base-at) lo)
              (ww64 (+ p memory-info-size-at) (- hi lo))
              (ww32 (+ p memory-info-state-at) st)
              (ww32 (+ p 20) at)
              (ww32 (+ p 24) pm)
              (vm-record-mapped *thr-current* p)
              (vm-record-qm *thr-current* lo hi st at pm)))
        (ww32 (+ p 28) 0) (ww32 (+ p 32) 0) (ww32 (+ p 36) 0)   ; the IPC and device references, padding
        (setq out-page-info 0)
        rc-ok)))

;;; ---- MapMemory and UnmapMemory --------------------------------------------------------------

(defun vm-in-region (a size base rsize)
  (declare (type (unsigned-byte 64) a size base rsize))
  (and (>= a base) (<= size rsize) (<= (- a base) (- rsize size))))

(defun vm-overlaps (a size base rsize)
  (declare (type (unsigned-byte 64) a size base rsize))
  (and (/= rsize 0) (< a (+ base rsize)) (< base (+ a size))))

(defun vm-map-state (dst size)
  "the state of a view at [DST, DST + SIZE): Stack in the stack region, Normal in the alias region,
   or Stack in the 32-bit ASLR region outside heap and alias when no dedicated stack region exists, else Free"
  (declare (type (unsigned-byte 64) dst size))
  (cond ((and (/= (aspace-stack-size) 0) (vm-in-region dst size (aspace-stack-base) (aspace-stack-size))) ms-stack)
        ((and (/= (aspace-alias-size) 0) (vm-in-region dst size (aspace-alias-base) (aspace-alias-size))) ms-normal)
        ((and (= *npdm-is64* 0)
              (vm-in-region dst size (aspace-aslr-base) (aspace-aslr-size))
              (not (vm-overlaps dst size (aspace-heap-base) (aspace-heap-size)))
              (not (vm-overlaps dst size (aspace-alias-base) (aspace-alias-size))))
         ms-stack)
        (t ms-free)))

(defun vm-map-check (dst src size)
  "MapMemory's and UnmapMemory's checks of the ranges (check_map_memory) -> the result"
  (declare (type (unsigned-byte 64) dst src size))
  (cond ((/= (logand (logior dst src) +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((or (<= (wrap 64 (+ dst size)) dst) (<= (wrap 64 (+ src size)) src) (not (vm-in-space src size)))
         rc-invalid-current-memory)
        ((= (vm-map-state dst size) ms-free) rc-invalid-memory-region)
        (t rc-ok)))

(defun vm-copy-span (from to n)
  (declare (type (unsigned-byte 64) from to n))
  (let ((sp (if (or (= n 0) (> n #xFFFFFFFF))
                0
                (let ((ea (ldb (byte +aspace-bits+ 0) from)))
                  (declare (type (unsigned-byte 64) ea))
                  (if (> n (- (ash 1 +aspace-bits+) ea)) 0 (host-wmem-span ea (wrap 32 n))))))
        (dp (if (or (= n 0) (> n #xFFFFFFFF))
                0
                (let ((ea (ldb (byte +aspace-bits+ 0) to)))
                  (declare (type (unsigned-byte 64) ea))
                  (if (> n (- (ash 1 +aspace-bits+) ea)) 0 (host-wmem-span ea (wrap 32 n)))))))
    (declare (type (unsigned-byte 64) sp dp))
    (if (and (/= sp 0) (/= dp 0))
        (let ((rem n))
          (declare (type (unsigned-byte 64) rem))
          (loop while (>= rem 32) do
            (let ((v0 (span-read 64 sp))
                  (v1 (span-read 64 (+ sp 8)))
                  (v2 (span-read 64 (+ sp 16)))
                  (v3 (span-read 64 (+ sp 24))))
              (declare (type (unsigned-byte 64) v0 v1 v2 v3))
              (span-write 64 dp v0)
              (span-write 64 (+ dp 8) v1)
              (span-write 64 (+ dp 16) v2)
              (span-write 64 (+ dp 24) v3))
            (setq sp (+ sp 32) dp (+ dp 32) rem (- rem 32)))
          (loop while (>= rem 8) do
            (span-write 64 dp (span-read 64 sp))
            (setq sp (+ sp 8) dp (+ dp 8) rem (- rem 8)))
          1)
        0)))

(defun vm-copy (from to n)
  "N bytes, whole pages, from FROM to TO in the wide space"
  (declare (type (unsigned-byte 64) from to n))
  (when (= n 0) (return-from vm-copy nil))
  (when (= (vm-copy-span from to n) 1) (return-from vm-copy nil))
  ;; fallback: page-by-page span (handles soft-aliased pages without falling back to per-qword lookup),
  ;; then 32-byte/8-byte wide-memory loop
  (let ((s from) (d to) (rem n))
    (declare (type (unsigned-byte 64) s d rem))
    (loop while (>= rem 4096) do
      (when (= (vm-copy-span s d 4096) 0)
        (let ((ps s) (pd d) (prem 4096))
          (declare (type (unsigned-byte 64) ps pd prem))
          (loop while (>= prem 32) do
            (let ((v0 (wr64 ps)) (v1 (wr64 (+ ps 8))) (v2 (wr64 (+ ps 16))) (v3 (wr64 (+ ps 24))))
              (declare (type (unsigned-byte 64) v0 v1 v2 v3))
              (ww64 pd v0) (ww64 (+ pd 8) v1) (ww64 (+ pd 16) v2) (ww64 (+ pd 24) v3))
            (setq ps (+ ps 32) pd (+ pd 32) prem (- prem 32)))))
      (setq s (+ s 4096) d (+ d 4096) rem (- rem 4096)))
    (loop while (>= rem 8) do
      (ww64 d (wr64 s))
      (setq s (+ s 8) d (+ d 8) rem (- rem 8))))
  nil)

;; svcMapMemory
(defsvc map-memory
  (let ((r (vm-map-check dst-address src-address size)) (state (vm-map-state dst-address size)))
    (declare (type (unsigned-byte 32) r state))
    (cond ((/= r rc-ok) r)
          ((or (not (vm-range-ok dst-address size ms-free 0 perm-any 0 0))
               (not (vm-range-ok src-address size 0 msf-can-alias perm-rw ma-all 0)))
           rc-invalid-current-memory)
          ((= (vm-change dst-address size 7 state perm-rw ma-all 0) 0) rc-out-of-resource)
          ((= (vm-change src-address size 6 0 perm-none ma-locked ma-locked) 0)
           (vm-change dst-address size 7 ms-free perm-none ma-all 0)
           rc-out-of-resource)
          (t (vm-copy src-address dst-address size) rc-ok))))

;; svcUnmapMemory
(defsvc unmap-memory
  (let ((r (vm-map-check dst-address src-address size)) (state (vm-map-state dst-address size)))
    (declare (type (unsigned-byte 32) r state))
    (cond ((/= r rc-ok) r)
          ((or (not (vm-range-ok src-address size 0 msf-can-alias perm-none ma-all ma-locked))
               (not (vm-range-ok dst-address size state 0 perm-any ma-locked 0)))
           rc-invalid-current-memory)
          ((= (vm-change src-address size 6 0 perm-rw ma-locked 0) 0) rc-out-of-resource)
          (t (with-vm-unmap-quiesce
               (if (= (vm-change dst-address size 7 ms-free perm-none ma-all 0) 0)
                   (progn (vm-change src-address size 6 0 perm-none ma-locked ma-locked)
                          rc-out-of-resource)
                   (progn (vm-copy dst-address src-address size) (host-wmem-zero dst-address size) rc-ok)))))))

;; a view of [SRC, SRC + SIZE) at DST, which must be free: the state STATE and the permission PERM, its bytes a copy
;; of SRC's, as ScarletNX's mem.c (mem_alias_map) makes it without its alias pool -> the result
(defun vm-view (dst src size state perm)
  (declare (type (unsigned-byte 64) dst src size) (type (unsigned-byte 32) state perm))
  (cond ((not (vm-range-ok dst size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
        ((= (vm-change dst size 7 state perm ma-all 0) 0) rc-out-of-resource)
        (t (vm-copy src dst size) rc-ok)))

;; as VM-VIEW, but DST is the same pages as SRC from now on (HOST-WMEM-ALIAS): a write at either shows at both
(defun vm-alias (dst src size state perm)
  (declare (type (unsigned-byte 64) dst src size) (type (unsigned-byte 32) state perm))
  (cond ((not (vm-range-ok dst size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
        ((= (vm-change dst size 7 state perm ma-all 0) 0) rc-out-of-resource)
        (t (host-wmem-alias dst src size) rc-ok)))

;; VM-ALIAS's view goes: DST is free and reads as zero, SRC keeps its bytes -> the result
(defun vm-unalias (dst size)
  (declare (type (unsigned-byte 64) dst size))
  (with-vm-unmap-quiesce
    (if (= (vm-change dst size 7 ms-free perm-none ma-all 0) 0)
        rc-out-of-resource
        (progn (host-wmem-unalias dst size) rc-ok))))

;; the view at [DST, DST + SIZE) goes: its bytes to BACK first (0: nowhere), then DST is free and reads as zero
;; (mem.c's mem_alias_unmap) -> the result
(defun vm-unview (dst size back)
  (declare (type (unsigned-byte 64) dst size back))
  (with-vm-unmap-quiesce
    (if (= (vm-change dst size 7 ms-free perm-none ma-all 0) 0)
        rc-out-of-resource
        (progn (when (/= back 0) (vm-copy dst back size))
               (host-wmem-zero dst size)
               rc-ok))))

;;; ---- physical memory ---------------------------------------------------------------------------

(defun vm-physical-check (a size)
  "MapPhysicalMemory's and UnmapPhysicalMemory's checks (svc_mem.c's check_physical) -> the result"
  (declare (type (unsigned-byte 64) a size))
  (cond ((/= (logand a +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((<= (wrap 64 (+ a size)) a) rc-invalid-memory-region)
        ((= *npdm-sysres* 0) rc-invalid-state)
        ((not (vm-in-region a size (aspace-alias-base) (aspace-alias-size))) rc-invalid-memory-region)
        (t rc-ok)))

(defun vm-physical-fill (a end)
  "each free block of [A, END) Normal RW, its pages in the account -> the result: OutOfResource when the table
   is full (the blocks before it stay mapped, and counted)"
  (declare (type (unsigned-byte 64) a end))
  (let ((at a) (r rc-ok))
    (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) r))
    (loop while (and (< at end) (= r rc-ok)) do
      (let* ((i (vm-index at)) (hi (min end (vm-end i))))
        (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) hi))
        (when (= (aref *vm-state* i) ms-free)
          (if (= (vm-change at (- hi at) 7 ms-normal perm-rw ma-all 0) 0)
              (setq r rc-out-of-resource)
              (setq *vm-phys* (+ *vm-phys* (- hi at)))))
        (setq at hi)))
    r))

;; svcMapPhysicalMemory (mem.c's mem_map_physical): the free pages of the range become Normal RW, charged once; a
;; page already Normal stays as it is
(defsvc map-physical-memory
  (let ((r (vm-physical-check address size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (let ((i (vm-index address)) (end (+ address size)) (add 0) (budget (vm-budget)))
          (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) end add budget))
          (loop while (and (= r rc-ok) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
            (let ((lo (max address (aref *vm-addr* i))) (hi (min end (vm-end i))))
              (declare (type (unsigned-byte 64) lo hi))
              (cond ((= (aref *vm-state* i) ms-free) (setq add (+ add (- hi lo))))
                    ((/= (aref *vm-state* i) ms-normal) (setq r rc-invalid-current-memory))))
            (setq i (+ i 1)))
          (cond ((/= r rc-ok) r)
                ((= add 0) rc-ok)
                ((or (> add budget) (> *vm-heap* (- budget add)) (> *vm-phys* (- budget add *vm-heap*)))
                 rc-limit-reached)
                (t (vm-physical-fill address end)))))))

;; svcUnmapPhysicalMemory (mem.c's mem_unmap_physical): each mapped page of the range Normal with no attribute (its
;; permission may have changed), free pages allowed; nothing changes when one is not
(defsvc unmap-physical-memory
  (let ((r (vm-physical-check address size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok)
        r
        (let ((i (vm-index address)) (end (+ address size)) (freed 0))
          (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) end freed))
          (loop while (and (= r rc-ok) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
            (let ((lo (max address (aref *vm-addr* i))) (hi (min end (vm-end i))))
              (declare (type (unsigned-byte 64) lo hi))
              (unless (= (aref *vm-state* i) ms-free)
                (if (or (/= (aref *vm-state* i) ms-normal) (/= (aref *vm-attr* i) 0))
                    (setq r rc-invalid-current-memory)
                    (setq freed (+ freed (- hi lo))))))
            (setq i (+ i 1)))
          (cond ((/= r rc-ok) r)
                (t
                 (with-vm-unmap-quiesce
                   ;; the mapped pages read as zero once they go; the free ones do already
                   (let ((at address))
                     (declare (type (unsigned-byte 64) at))
                     (loop while (< at end) do
                       (let* ((k (vm-index at)) (hi (min end (vm-end k))))
                         (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) hi))
                         (unless (= (aref *vm-state* k) ms-free) (host-wmem-zero at (- hi at)))
                         (setq at hi))))
                   (if (= (vm-change address size 7 ms-free perm-none ma-all 0) 0)
                       rc-out-of-resource
                       (progn (setq *vm-phys* (if (< freed *vm-phys*) (- *vm-phys* freed) 0))
                              rc-ok)))))))))

;;; ---- the GPU's attributes ----------------------------------------------------------------------

;; svcSetGpuMemoryAttribute (svc_mem.c's svc_set_gpu_mem_attr): GpuSharable and GpuShared on memory that is mapped,
;; apart from SetMemoryAttribute's two
(defsvc set-gpu-memory-attribute
  (let ((r (shm-check-range address size)) (gpu (logior ma-gpu-sharable ma-gpu-shared)))
    (declare (type (unsigned-byte 32) r gpu))
    (cond ((/= r rc-ok) r)
          ((or (/= (logior mask attr) mask) (/= (logior mask gpu) gpu)) rc-invalid-combination)
          ((or (not (vm-in-space address size))
               (not (vm-range-ok address size 0 msf-can-change-attr perm-any
                                 (logand (lognot (logior ma-set-mask gpu)) ma-all) 0)))
           rc-invalid-current-memory)
          ((= (vm-change address size vm-set-attr 0 0 mask attr) 0) rc-out-of-resource)
          (t rc-ok))))

;;; ---- IPC's user buffers ------------------------------------------------------------------------

(defconstant msf-can-ipc-user-buffer #x200000)

(defun vm-ipc-user-buffer (a size)
  "SendSyncRequestWithUserBuffer's buffer, as ScarletNX's ipc.c (ipc_user_buffer) checks it -> the result: an
   address off a page, InvalidAddress; a size of 0 or not of whole pages, InvalidSize; a range out of the space,
   or blocks that are not all of the first one's state and permission, with no attribute, of a state that allows
   IPC user buffers, RW, InvalidCurrentMemory"
  (declare (type (unsigned-byte 64) a size))
  (cond ((/= (logand a +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((not (vm-in-space a size)) rc-invalid-current-memory)
        (t (let* ((i (vm-index a)) (state (aref *vm-state* i)) (perm (aref *vm-perm* i)) (end (+ a size)) (ok 1))
             (declare (type (unsigned-byte 32) i state perm ok) (type (unsigned-byte 64) end))
             (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
               (when (or (/= (aref *vm-state* i) state) (/= (aref *vm-perm* i) perm) (/= (aref *vm-attr* i) 0)
                         (= (logand state msf-can-ipc-user-buffer) 0) (/= perm perm-rw))
                 (setq ok 0))
               (setq i (+ i 1)))
             (if (= ok 1) rc-ok rc-invalid-current-memory)))))

;;; ---- transfer memory ---------------------------------------------------------------------------

(defconstant tmem-max 256)
(defconstant handle-tmem 5)      ; the handle kind: transfer memory INDEX
(declaim (type (simple-array (unsigned-byte 64) (256)) *tmem-addr* *tmem-size* *tmem-mapped-addr*)
         (type (simple-array (unsigned-byte 32) (256)) *tmem-refs*))
(defparameter *tmem-addr* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *tmem-size* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *tmem-mapped-addr* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *tmem-refs* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *tmem-said* 0)     ; 1 once the log says that UnmapTransferMemory is not implemented

(defun tmem-reset ()
  (dotimes (i tmem-max)
    (setf (aref *tmem-addr* i) 0 (aref *tmem-size* i) 0
          (aref *tmem-mapped-addr* i) 0 (aref *tmem-refs* i) 0))
  (setq *tmem-said* 0)
  (io-reset)
  nil)

(defun tmem-at (m)
  (declare (type (unsigned-byte 32) m))
  (aref *tmem-addr* m))

(defun tmem-size (m)
  (declare (type (unsigned-byte 32) m))
  (aref *tmem-size* m))

(defun tmem-ref (m)
  (declare (type (unsigned-byte 32) m))
  (when (< m tmem-max) (setf (aref *tmem-refs* m) (+ (aref *tmem-refs* m) 1)))
  nil)

(defun tmem-unref (m)
  "one reference to transfer memory M goes: with the last, its range is RW with no attribute again"
  (declare (type (unsigned-byte 32) m))
  (when (and (< m tmem-max) (> (aref *tmem-refs* m) 0))
    (setf (aref *tmem-refs* m) (- (aref *tmem-refs* m) 1))
    (when (= (aref *tmem-refs* m) 0)
      (when (/= (aref *tmem-mapped-addr* m) 0)
        (let ((dst (aref *tmem-mapped-addr* m)) (sz (aref *tmem-size* m)))
          (with-vm-unmap-quiesce
            (vm-copy dst (aref *tmem-addr* m) sz)
            (vm-change dst sz 7 ms-free perm-none ma-all 0)
            (host-wmem-zero dst sz)
            (setf (aref *tmem-mapped-addr* m) 0))))
      (vm-change (aref *tmem-addr* m) (aref *tmem-size* m) 6 0 perm-rw ma-locked 0)))
  nil)

;; svcCreateTransferMemory
(defsvc create-transfer-memory
  (let ((r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((and (/= map-perm perm-none) (/= map-perm perm-r) (/= map-perm perm-rw)) rc-invalid-new-memory-permission)
          ((or (not (vm-in-space address size))
               (not (vm-range-ok address size 0 msf-can-transfer perm-rw ma-all 0)))
           rc-invalid-current-memory)
          (t
           (let ((m (dotimes (i tmem-max tmem-max) (when (= (aref *tmem-refs* i) 0) (return i)))))
             (declare (type (unsigned-byte 32) m))
             (if (= m tmem-max)
                 rc-out-of-resource
                 (let ((h (handle-new-kind handle-tmem m)))
                   (declare (type (unsigned-byte 32) h))
                   (cond ((= h 0) rc-out-of-handles)
                         ((= (vm-change address size 6 0 map-perm ma-locked ma-locked) 0)
                          (handle-close h)
                          rc-out-of-resource)
                         (t (setf (aref *tmem-addr* m) address (aref *tmem-size* m) size
                                  (aref *tmem-mapped-addr* m) 0 (aref *tmem-refs* m) 1)
                            (setq out-handle h)
                            rc-ok)))))))))

(defun vm-tmem-region-ok (a size)
  "target region check for MapTransferMemory (ASLR region outside heap/alias)"
  (declare (type (unsigned-byte 64) a size))
  (and (vm-in-region a size (aspace-aslr-base) (aspace-aslr-size))
       (not (vm-overlaps a size (aspace-heap-base) (aspace-heap-size)))
       (not (vm-overlaps a size (aspace-alias-base) (aspace-alias-size)))))

;; svcMapTransferMemory (0x51, UNVERIFIED on real hardware)
(defsvc map-transfer-memory
  (let ((r (shm-check-range address size))
        (m (handle-object trmem-handle handle-tmem)))
    (declare (type (unsigned-byte 32) r m))
    (cond ((/= r rc-ok) r)
          ((and (/= owner-perm perm-none) (/= owner-perm perm-r) (/= owner-perm perm-rw))
           rc-invalid-new-memory-permission)
          ((= m handle-none) rc-invalid-handle)
          ((/= size (aref *tmem-size* m)) rc-invalid-size)
          ((/= (aref *tmem-mapped-addr* m) 0) rc-invalid-state)
          ((not (vm-tmem-region-ok address size)) rc-invalid-memory-region)
          ((not (vm-range-ok address size ms-free 0 perm-any ma-all 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-transferred owner-perm ma-all 0) 0) rc-out-of-resource)
          (t (vm-copy (aref *tmem-addr* m) address size)
             (setf (aref *tmem-mapped-addr* m) address)
             (tmem-ref m)
             rc-ok))))

;; svcUnmapTransferMemory (0x52): unmaps an active MapTransferMemory view, or returns NotImplemented (33 = #x4201)
;; when called on an unmapped/stub handle (preserving ScarletNX compatibility in horizon_vmem)
(defconstant rc-not-implemented #x4201)
(defsvc unmap-transfer-memory
  (let ((m (handle-object trmem-handle handle-tmem)))
    (declare (type (unsigned-byte 32) m))
    (cond ((and (/= m handle-none) (/= (aref *tmem-mapped-addr* m) 0))
           (let ((r (shm-check-range address size)))
             (declare (type (unsigned-byte 32) r))
             (cond ((/= r rc-ok) r)
                   ((or (/= address (aref *tmem-mapped-addr* m)) (/= size (aref *tmem-size* m)))
                    rc-invalid-current-memory)
                   (t (with-vm-unmap-quiesce
                        (cond ((= (vm-change address size 7 ms-free perm-none ma-all 0) 0)
                               rc-out-of-resource)
                              (t (vm-copy address (aref *tmem-addr* m) size)
                                 (host-wmem-zero address size)
                                 (setf (aref *tmem-mapped-addr* m) 0)
                                 (tmem-unref m)
                                 rc-ok)))))))
          (t
           (when (= *tmem-said* 0)
             (setq *tmem-said* 1)
             (say 1 "kernel: UnmapTransferMemory is not implemented (as in ScarletNX): NotImplemented"))
           rc-not-implemented))))

;; svcOutputDebugString: the program's text, to the log. The console gives it to a debugger, and with none it
;; returns. As [SCARLETNX] src/nx/hle/svc/svc.c (output_debug_string): 4096 bytes at most, those the program can
;; read, up to a NUL (ScarletNX's "%.*s" stops there), with no newline at the end; always Success
(defconstant debug-string-max 4096)
(defsvc output-debug-string
  (let ((n (vm-readable-len debug-str (min len debug-string-max))))
    (declare (type (unsigned-byte 64) n))
    (dotimes (i n) (when (and (= (wr8 (+ debug-str i)) 0) (> n i)) (setq n i)))
    (loop while (and (> n 0) (or (= (wr8 (+ debug-str n -1)) 10) (= (wr8 (+ debug-str n -1)) 13)))
          do (setq n (- n 1)))
    (let* ((top *stage-top*) (buf (stage-alloc (wrap 32 n))))
      (declare (type (unsigned-byte 64) top buf))
      (when (/= buf 0)
        (dotimes (i n) (mem-write 8 (+ buf i) (wr8 (+ debug-str i))))   ; as romfs.lisp stages
        (say 0 "nx: [program] " (text buf (wrap 32 n))))
      (setq *stage-top* top))
    rc-ok))

;; the kernel's region: 1 GiB right after the stack region, as LAYOUT39 has it and as the larger heap and alias
;; regions move it (mem.c)
(defconstant +kern-region-base+ (+ +stack-region-base+ +stack-region-size+))
(defconstant +kern-region-size+ (ash 1 30))

(defun vm-find-free (size guard)
  "the lowest free address from the ASLR region's start of SIZE bytes with GUARD free bytes on either side,
   outside the heap, alias and kernel regions -> it, or 0 when there is none"
  (declare (type (unsigned-byte 64) size guard))
  (let ((c (+ (aspace-aslr-base) guard)) (found 0)
        (as-end (aspace-end))
        (hbase (aspace-heap-base)) (hsize (aspace-heap-size))
        (abase (aspace-alias-base)) (asize (aspace-alias-size))
        (kbase (aspace-kern-base)) (ksize (aspace-kern-size)))
    (declare (type (unsigned-byte 64) c found as-end hbase hsize abase asize kbase ksize))
    (when (> size 0)
      (loop while (and (= found 0) (< c as-end) (<= (+ size guard) (- as-end c))) do
        (cond ((vm-overlaps c size hbase hsize)
               (setq c (+ hbase hsize guard)))
              ((vm-overlaps c size abase asize)
               (setq c (+ abase asize guard)))
              ((vm-overlaps c size kbase ksize)
               (setq c (+ kbase ksize guard)))
              (t
               (let* ((hi (+ c size guard)) (i (vm-index (- c guard))) (next 0))
                 (declare (type (unsigned-byte 64) hi next) (type (unsigned-byte 32) i))
                 (loop while (and (= next 0) (< i *vm-count*) (< (aref *vm-addr* i) hi)) do
                   (when (/= (aref *vm-state* i) ms-free) (setq next (+ (vm-end i) guard)))
                   (setq i (+ i 1)))
                 (if (= next 0) (setq found c) (setq c next)))))))
    found))

;;; ---- IO Pool/Region (UNVERIFIED) ---------------------------------------------------------------

(defconstant handle-iopool 16)
(defconstant handle-ioregion 17)
(defconstant iopool-max 8)
(defconstant ioregion-max 32)

(declaim (type (simple-array (unsigned-byte 8) (32)) *ior-used* *ior-mapped*)
         (type (simple-array (unsigned-byte 64) (32)) *ior-pa* *ior-size* *ior-va*)
         (type (simple-array (unsigned-byte 8) (8)) *iop-used*))
(defparameter *iop-used* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ior-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ior-mapped* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ior-pa* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ior-size* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ior-va* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))

(defun io-reset ()
  (dotimes (i iopool-max) (setf (aref *iop-used* i) 0))
  (dotimes (i ioregion-max)
    (setf (aref *ior-used* i) 0 (aref *ior-mapped* i) 0
          (aref *ior-pa* i) 0 (aref *ior-size* i) 0 (aref *ior-va* i) 0))
  nil)

;; svcCreateIoPool (0x39, UNVERIFIED)
(defsvc create-io-pool
  (if (> which 1)
      rc-invalid-enum-value
      (let ((slot (dotimes (i iopool-max iopool-max) (when (= (aref *iop-used* i) 0) (return i)))))
        (declare (type (unsigned-byte 32) slot))
        (if (= slot iopool-max)
            rc-out-of-resource
            (let ((h (handle-new-kind handle-iopool slot)))
              (declare (type (unsigned-byte 32) h))
              (if (= h 0)
                  rc-out-of-handles
                  (progn (setf (aref *iop-used* slot) 1 out-handle h) rc-ok)))))))

;; svcCreateIoRegion (0x3A, UNVERIFIED)
(defsvc create-io-region
  (let ((pool (handle-object io-pool handle-iopool)))
    (declare (type (unsigned-byte 32) pool))
    (cond ((= pool handle-none) rc-invalid-handle)
          ((/= (logand physical-address +page-mask+) 0) rc-invalid-address)
          ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
          ((<= (wrap 64 (+ physical-address size)) physical-address) rc-invalid-memory-region)
          ((> mapping 1) rc-invalid-enum-value)
          ((and (/= perm perm-none) (/= perm perm-r) (/= perm perm-rw)) rc-invalid-new-memory-permission)
          (t (let ((slot (dotimes (i ioregion-max ioregion-max) (when (= (aref *ior-used* i) 0) (return i)))))
               (declare (type (unsigned-byte 32) slot))
               (if (= slot ioregion-max)
                   rc-out-of-resource
                   (let ((h (handle-new-kind handle-ioregion slot)))
                     (declare (type (unsigned-byte 32) h))
                     (if (= h 0)
                         rc-out-of-handles
                         (progn (setf (aref *ior-used* slot) 1
                                      (aref *ior-mapped* slot) 0
                                      (aref *ior-pa* slot) physical-address
                                      (aref *ior-size* slot) size
                                      (aref *ior-va* slot) 0
                                      out-handle h)
                                rc-ok)))))))))

;; svcMapIoRegion (0x46, UNVERIFIED)
(defsvc map-io-region
  (let ((slot (handle-object io-region handle-ioregion))
        (r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) slot r))
    (cond ((/= r rc-ok) r)
          ((= slot handle-none) rc-invalid-handle)
          ((and (/= perm perm-none) (/= perm perm-r) (/= perm perm-rw)) rc-invalid-new-memory-permission)
          ((/= size (aref *ior-size* slot)) rc-invalid-size)
          ((/= (aref *ior-mapped* slot) 0) rc-invalid-state)
          ((not (vm-tmem-region-ok address size)) rc-invalid-memory-region)
          ((not (vm-range-ok address size ms-free 0 perm-any ma-all 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-io perm ma-all 0) 0) rc-out-of-resource)
          (t (setf (aref *ior-mapped* slot) 1 (aref *ior-va* slot) address)
             rc-ok))))

;; svcUnmapIoRegion (0x47, UNVERIFIED)
(defsvc unmap-io-region
  (let ((slot (handle-object io-region handle-ioregion))
        (r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) slot r))
    (cond ((/= r rc-ok) r)
          ((= slot handle-none) rc-invalid-handle)
          ((or (= (aref *ior-mapped* slot) 0)
               (/= address (aref *ior-va* slot))
               (/= size (aref *ior-size* slot)))
           rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-free perm-none ma-all 0) 0) rc-out-of-resource)
          (t (setf (aref *ior-mapped* slot) 0 (aref *ior-va* slot) 0)
             rc-ok))))
