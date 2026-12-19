;;;; codemem.lisp - code memory, and the views of the process's own memory that a JIT and a mod make.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/svc/svc_mem.c (can_contain,
;;;; check_process_memory, svc_map_process_memory, svc_unmap_process_memory,
;;;; code_perm, code_state, set_code_perm, can_contain_code,
;;;; check_code_range, svc_set_process_mem_perm,
;;;; svc_map_process_code_memory, svc_unmap_process_code_memory,
;;;; code_view_ok, code_pages_owned, map_view_cut_slots, map_view_cut,
;;;; svc_codemem_new_impl, svc_codemem_control, kcodemem_destroy), svc.c
;;;; (svc_CreateCodeMemory, svc_ControlCodeMemory) and src/nx/memory/mem.c
;;;; (LAYOUT39, mem_layout_large_heap, mem_layout_ounce_alias)
;;;; ([SCARLETNX]). svc_mem.c ports Eden's svc_memory.cpp,
;;;; svc_code_memory.cpp, k_page_table_base.cpp and k_memory_block.h
;;;; ([EDEN]):
;;;;   SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;;   SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project
;;;;   SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;;
;;;; A view here is a copy, as ScarletNX makes it without its alias pool
;;;; and as vmem.lisp's MapMemory does: the bytes of the source at the map,
;;;; written back where the console's same pages would show them at the
;;;; unmap. The interpreter keeps no code of its own to drop when a view
;;;; changes. The process handle is the calling process's: its pseudo-handle
;;;; or a handle that GetInfo 0xF0000001 gave (info.lisp).
;;;;
;;;; The views of the process's memory (Switchbrew "SVC"; the checks and
;;;; their order ScarletNX's):
;;;;
;;;;   * MapProcessMemory (0x74) and UnmapProcessMemory (0x75), the view a
;;;;     mod for Atmosphere writes its patches through: addresses off a
;;;;     page, InvalidAddress; a size of 0 or not of whole pages,
;;;;     InvalidSize; a range that wraps, InvalidCurrentMemory; another
;;;;     handle than the process's, InvalidHandle; DST where SharedCode may
;;;;     not go (out of the space from the code region's start, or in the
;;;;     heap or alias region), InvalidMemoryRegion; SRC out of the space,
;;;;     InvalidCurrentMemory. The map: SRC not of a state that the process
;;;;     may map, with no attribute, or DST not free, InvalidCurrentMemory;
;;;;     then DST is SharedCode RW, a copy of SRC, which stays as it is. The
;;;;     unmap: DST not SharedCode RW with no attribute, or SRC not of a
;;;;     state that the process may map, InvalidCurrentMemory; then DST's
;;;;     bytes go back to SRC, and DST is free.
;;;;   * SetProcessMemoryPermission (0x73): the range's checks; a permission
;;;;     other than none, R, RW and RX, InvalidNewMemoryPermission; another
;;;;     handle than the process's, InvalidHandle; a range out of the space,
;;;;     or a block in it with no FlagCode or with an attribute,
;;;;     InvalidCurrentMemory. Each block takes the permission; with W, Code
;;;;     becomes CodeData and AliasCode AliasCodeData.
;;;;   * MapProcessCodeMemory (0x77): the checks of the addresses and the
;;;;     size; another handle than the process's, InvalidHandle; SRC out of
;;;;     the space, DST where AliasCode may not go (also the kernel's
;;;;     region), SRC not Normal RW with no attribute, or DST not free,
;;;;     InvalidCurrentMemory; no free entry in the table of code views,
;;;;     OutOfResource. Then DST is AliasCode with no permission, a copy of
;;;;     SRC, and SRC has no permission and is Locked.
;;;;   * UnmapProcessCodeMemory (0x78): the same first checks; SRC not
;;;;     Normal, Locked, with no permission, or DST not all AliasCode or
;;;;     AliasCodeData with no attribute but PermissionLocked,
;;;;     InvalidCurrentMemory; a page of DST that the table does not show as
;;;;     SRC's page at the same offset, InvalidMemoryRegion; a cut in the
;;;;     middle of an entry with no free entry for its upper part,
;;;;     OutOfResource. Then DST's bytes go back to SRC, DST is free, SRC
;;;;     is RW with no attribute, and the table keeps what is left of each
;;;;     entry. A range may be a part of a view, or span the parts that an
;;;;     unmap before left.
;;;;
;;;; Code memory (kind handle-codemem):
;;;;
;;;;   * CreateCodeMemory (0x4B): the range's checks; a range out of the
;;;;     space, or a block in it not of a state that allows code memory, RW,
;;;;     with no attribute, InvalidCurrentMemory; no free slot (CODEMEM-MAX),
;;;;     OutOfResource; no free handle, OutOfHandles. The range has no
;;;;     permission and is Locked while the object lives; its last handle's
;;;;     close unmaps the owner (its bytes back to the range) and the slave,
;;;;     and makes the range RW with no attribute again.
;;;;   * ControlCodeMemory (0x4C): a handle of no code memory, InvalidHandle;
;;;;     the range's checks; an operation past 3, InvalidEnumValue; MapOwner
;;;;     (0) with another permission than RW, or MapSlave (1) with another
;;;;     than R or RX, InvalidNewMemoryPermission; a range where the view's
;;;;     state (GeneratedCode for the owner, CodeOut for the slave) may not
;;;;     go, InvalidMemoryRegion; another size than the object's,
;;;;     InvalidSize. A map of one that is mapped, InvalidState; then the
;;;;     view, a copy of the range (the slave of the owner when the owner is
;;;;     mapped), at an address that must be free (InvalidCurrentMemory). An
;;;;     unmap (UnmapOwner 2, UnmapSlave 3) at another address than the
;;;;     map's, InvalidCurrentMemory; then the view goes, the owner's bytes
;;;;     back to the range. With copies, code written through the owner
;;;;     after the slave is mapped does not reach the slave, as in ScarletNX
;;;;     without its pool.
;;;;
;;;; The tables (CV-MAX code views, CODEMEM-MAX code memories) are limits of
;;;; xspe: past one the call answers OutOfResource, and the log says so
;;;; (the first time in a run).

(in-package :os.horizon.kernel)

;;; ---- states, flags and regions -----------------------------------------------------------------

(defconstant ms-alias-code #x04DD7E08)
(defconstant ms-alias-code-data #x07FFBD09)
(defconstant ms-shared-code #x0440380F)
(defconstant ms-gen-code #x04402214)
(defconstant ms-code-out #x04402015)
(defconstant msf-code #x4000)                  ; the state's flags (k_memory_block.h)
(defconstant msf-can-map-process #x800000)
(defconstant msf-can-code-memory #x2000000)
(defconstant ma-permission-locked #x10)

(defun cm-can-contain (a size)
  "a range where a state other than Normal and Stack may go (can_contain): in the space from the code region's
   start, outside the heap and alias regions"
  (declare (type (unsigned-byte 64) a size))
  (and (vm-in-region a size (aspace-aslr-base) (aspace-aslr-size))
       (not (vm-overlaps a size (aspace-heap-base) (aspace-heap-size)))
       (not (vm-overlaps a size (aspace-alias-base) (aspace-alias-size)))))

(defun cm-can-contain-code (a size)
  "a range where a code view may go (can_contain_code): as cm-can-contain, and outside the kernel's region"
  (declare (type (unsigned-byte 64) a size))
  (and (cm-can-contain a size) (not (vm-overlaps a size (aspace-kern-base) (aspace-kern-size)))))

(defun cm-ranges-check (dst src size)
  "the checks of two page ranges (check_code_range) -> the result"
  (declare (type (unsigned-byte 64) dst src size))
  (cond ((/= (logand (logior dst src) +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((or (<= (wrap 64 (+ dst size)) dst) (<= (wrap 64 (+ src size)) src)) rc-invalid-current-memory)
        (t rc-ok)))

;;; ---- the tables --------------------------------------------------------------------------------

(defconstant cv-max 64)          ; the code views (MapProcessCodeMemory) at once
(defconstant codemem-max 16)     ; the code memories at once
(defconstant handle-codemem 8)   ; the handle kind: code memory INDEX
(declaim (type (simple-array (unsigned-byte 64) (64)) *cv-dst* *cv-src* *cv-size*)
         (type (simple-array (unsigned-byte 64) (16)) *cm-addr* *cm-size* *cm-owner* *cm-slave*)
         (type (simple-array (unsigned-byte 32) (16)) *cm-refs*)
         (type (unsigned-byte 32) *cv-cut-a* *cv-cut-b*)
         (type (unsigned-byte 8) *cv-said* *cm-said*))
(defparameter *cv-dst* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cv-src* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cv-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: a free entry
(defparameter *cv-cut-a* 0)      ; the entries for the upper parts of a cut (cv-cut-slots)
(defparameter *cv-cut-b* 0)
(defparameter *cm-addr* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cm-size* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cm-owner* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: not mapped
(defparameter *cm-slave* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cm-refs* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cv-said* 0)       ; 1 once the log says that the table of code views is full
(defparameter *cm-said* 0)       ; 1 once the log says that the table of code memories is full

(defconstant pmv-max 32)
(declaim (type (simple-array (unsigned-byte 64) (32)) *pmv-dst* *pmv-src* *pmv-size*))
(defparameter *pmv-dst* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pmv-src* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pmv-size* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))

(defun codemem-reset ()
  (dotimes (i cv-max) (setf (aref *cv-dst* i) 0 (aref *cv-src* i) 0 (aref *cv-size* i) 0))
  (dotimes (i pmv-max) (setf (aref *pmv-dst* i) 0 (aref *pmv-src* i) 0 (aref *pmv-size* i) 0))
  (dotimes (i codemem-max)
    (setf (aref *cm-addr* i) 0 (aref *cm-size* i) 0 (aref *cm-owner* i) 0 (aref *cm-slave* i) 0 (aref *cm-refs* i) 0))
  (setq *cv-cut-a* 0 *cv-cut-b* 0 *cv-said* 0 *cm-said* 0)
  nil)

(defun pm-view-add (dst src size)
  (declare (type (unsigned-byte 64) dst src size))
  (dotimes (i pmv-max)
    (when (= (aref *pmv-size* i) 0)
      (setf (aref *pmv-dst* i) dst (aref *pmv-src* i) src (aref *pmv-size* i) size)
      (return)))
  nil)

(defun pm-view-del (dst size)
  (declare (type (unsigned-byte 64) dst size))
  (dotimes (i pmv-max)
    (when (and (= (aref *pmv-dst* i) dst) (= (aref *pmv-size* i) size))
      (setf (aref *pmv-dst* i) 0 (aref *pmv-src* i) 0 (aref *pmv-size* i) 0)
      (return)))
  nil)

(defun pm-copy-bytes (from to n)
  (declare (type (unsigned-byte 64) from to n))
  (dotimes (i n) (ww8 (+ to i) (wr8 (+ from i))))
  nil)

(defun pm-view-sync (addr size)
  "Sync bytes from active MapProcessMemory RW alias views back to their source code ranges."
  (declare (type (unsigned-byte 64) addr size))
  (dotimes (i pmv-max)
    (let ((vsz (aref *pmv-size* i)))
      (declare (type (unsigned-byte 64) vsz))
      (when (> vsz 0)
        (let ((vdst (aref *pmv-dst* i)) (vsrc (aref *pmv-src* i)))
          (declare (type (unsigned-byte 64) vdst vsrc))
          (cond
            ((= size 0)
             (vm-copy vdst vsrc vsz))
            (t
             (let ((aend (+ addr size)))
               (declare (type (unsigned-byte 64) aend))
               (when (and (< addr (+ vsrc vsz)) (> aend vsrc))
                 (let* ((lo (max addr vsrc)) (hi (min aend (+ vsrc vsz))))
                   (declare (type (unsigned-byte 64) lo hi))
                   (pm-copy-bytes (+ vdst (- lo vsrc)) lo (- hi lo))))
               (when (and (< addr (+ vdst vsz)) (> aend vdst))
                 (let* ((lo (max addr vdst)) (hi (min aend (+ vdst vsz))))
                   (declare (type (unsigned-byte 64) lo hi))
                   (pm-copy-bytes lo (+ vsrc (- lo vdst)) (- hi lo)))))))))))
  nil)

;;; ---- the views of the process's memory ---------------------------------------------------------

(defun pm-check (dst process src size)
  "MapProcessMemory's and UnmapProcessMemory's first checks (check_process_memory) -> the result"
  (declare (type (unsigned-byte 64) dst src size) (type (unsigned-byte 32) process))
  (let ((r (cm-ranges-check dst src size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (info-process-handle-p process)) rc-invalid-handle)
          ((not (cm-can-contain dst size)) rc-invalid-memory-region)
          ((not (vm-in-space src size)) rc-invalid-current-memory)
          (t rc-ok))))

;; svcMapProcessMemory
(defsvc map-process-memory
  (let ((r (pm-check dst-address process-handle src-address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (not (vm-range-ok src-address size 0 msf-can-map-process perm-any ma-all 0))
               (not (vm-range-ok dst-address size ms-free 0 perm-any ma-all 0)))
           rc-invalid-current-memory)
          (t (let ((vr (vm-view dst-address src-address size ms-shared-code perm-rw)))
               (declare (type (unsigned-byte 32) vr))
               (when (= vr rc-ok) (pm-view-add dst-address src-address size))
               vr)))))

;; svcUnmapProcessMemory
(defsvc unmap-process-memory
  (let ((r (pm-check dst-address process-handle src-address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (not (vm-range-ok dst-address size ms-shared-code 0 perm-rw ma-all 0))
               (not (vm-range-ok src-address size 0 msf-can-map-process perm-any ma-all 0)))
           rc-invalid-current-memory)
          (t (let ((vr (vm-unview dst-address size src-address)))
               (declare (type (unsigned-byte 32) vr))
               (when (= vr rc-ok) (pm-view-del dst-address size))
               vr)))))

;;; ---- the process's code ------------------------------------------------------------------------

(defun cm-set-code-perm (a size perm)
  "each code block of [A, A + SIZE) the permission PERM, and with W its data state (set_code_perm) -> the result"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) perm))
  (let ((at a) (end (+ a size)) (r rc-ok))
    (declare (type (unsigned-byte 64) at end) (type (unsigned-byte 32) r))
    (loop while (and (< at end) (= r rc-ok)) do
      (let* ((i (vm-index at)) (hi (min end (vm-end i))) (s (aref *vm-state* i))
             (state (cond ((= (logand perm perm-w) 0) s) ((= s ms-code) ms-code-data) (t ms-alias-code-data))))
        (declare (type (unsigned-byte 32) i s state) (type (unsigned-byte 64) hi))
        (when (= (vm-change at (- hi at) (logior vm-set-state vm-set-perm) state perm 0 0) 0)
          (setq r rc-out-of-resource))
        (setq at hi)))
    r))

;; svcSetProcessMemoryPermission
(defsvc set-process-memory-permission
  (let ((r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (or (= perm perm-none) (= perm perm-r) (= perm perm-rw) (= perm perm-rx)))
           rc-invalid-new-memory-permission)
          ((not (info-process-handle-p process-handle)) rc-invalid-handle)
          ((or (not (vm-in-space address size)) (not (vm-range-ok address size 0 msf-code perm-any ma-all 0)))
           rc-invalid-current-memory)
          (t
           (when (= perm perm-rx) (hook-restore address size))
           (cm-set-code-perm address size perm)))))

(defun cv-view-ok (a size mask)
  "every block of [A, A + SIZE) AliasCode or AliasCodeData, with no attribute out of MASK (code_view_ok)"
  (declare (type (unsigned-byte 64) a size) (type (unsigned-byte 32) mask))
  (let ((i (vm-index a)) (end (+ a size)) (ok 1))
    (declare (type (unsigned-byte 32) i ok) (type (unsigned-byte 64) end))
    (loop while (and (= ok 1) (< i *vm-count*) (< (aref *vm-addr* i) end)) do
      (when (or (and (/= (aref *vm-state* i) ms-alias-code) (/= (aref *vm-state* i) ms-alias-code-data))
                (/= (logand (aref *vm-attr* i) (logand (lognot mask) ma-all)) 0))
        (setq ok 0))
      (setq i (+ i 1)))
    (= ok 1)))

(defun cv-views-prune ()
  "forget code views whose destination is no longer a code view (views_prune)"
  (dotimes (i cv-max)
    (when (and (/= (aref *cv-size* i) 0)
               (not (cv-view-ok (aref *cv-dst* i) (aref *cv-size* i) ma-all)))
      (setf (aref *cv-dst* i) 0 (aref *cv-src* i) 0 (aref *cv-size* i) 0)))
  nil)

(defun cv-slot (nth)
  "the NTH free entry of the table of code views (0 the first), pruning stale ones first, or CV-MAX"
  (declare (type (unsigned-byte 32) nth))
  (let ((k 0) (found cv-max))
    (declare (type (unsigned-byte 32) k found))
    (dotimes (i cv-max)
      (when (and (= found cv-max) (= (aref *cv-size* i) 0))
        (if (= k nth) (setq found i) (setq k (+ k 1)))))
    (when (= found cv-max)
      (cv-views-prune)
      (setq k 0)
      (dotimes (i cv-max)
        (when (and (= found cv-max) (= (aref *cv-size* i) 0))
          (if (= k nth) (setq found i) (setq k (+ k 1))))))
    found))

(defun cv-owned (dst src size)
  "each page of [DST, DST + SIZE) is, by the entry that holds it, SRC's page at the same offset (code_pages_owned)"
  (declare (type (unsigned-byte 64) dst src size))
  (let ((ok 1) (at dst) (end (+ dst size)))
    (declare (type (unsigned-byte 32) ok) (type (unsigned-byte 64) at end))
    (loop while (and (= ok 1) (< at end)) do
      (let ((found 0))
        (declare (type (unsigned-byte 32) found))
        (dotimes (i cv-max)
          (when (and (= found 0) (/= (aref *cv-size* i) 0) (>= at (aref *cv-dst* i))
                     (< (- at (aref *cv-dst* i)) (aref *cv-size* i))
                     (= (+ (aref *cv-src* i) (- at (aref *cv-dst* i))) (+ src (- at dst))))
            (setq found 1)))
        (when (= found 0) (setq ok 0)))
      (setq at (+ at #x1000)))
    (= ok 1)))

(defun cv-cut-slots (dst size)
  "the free entries for the upper parts of the entries that [DST, DST + SIZE) cuts in the middle, in *CV-CUT-A*
   and *CV-CUT-B* (map_view_cut_slots) -> 1, or 0 when the table has no room"
  (declare (type (unsigned-byte 64) dst size))
  (let ((end (+ dst size)) (n 0) (ok 1))
    (declare (type (unsigned-byte 64) end) (type (unsigned-byte 32) n ok))
    (dotimes (i cv-max)
      (let ((vd (aref *cv-dst* i)) (vs (aref *cv-size* i)))
        (declare (type (unsigned-byte 64) vd vs))
        (when (and (= ok 1) (/= vs 0) (< vd end) (< dst (+ vd vs)) (< vd dst) (< end (+ vd vs)))
          (let ((k (if (< n 2) (cv-slot n) cv-max)))
            (declare (type (unsigned-byte 32) k))
            (cond ((= k cv-max) (setq ok 0))
                  ((= n 0) (setq *cv-cut-a* k n 1))
                  (t (setq *cv-cut-b* k n 2)))))))
    ok))

(defun cv-cut (dst size)
  "the entries' parts in [DST, DST + SIZE) go, the rest of each stays (map_view_cut); an entry cut in the middle
   keeps its lower part, its upper part goes to the entries cv-cut-slots found"
  (declare (type (unsigned-byte 64) dst size))
  (let ((end (+ dst size)) (k 0))
    (declare (type (unsigned-byte 64) end) (type (unsigned-byte 32) k))
    (dotimes (i cv-max)
      (let* ((vd (aref *cv-dst* i)) (vs (aref *cv-size* i)) (vend (+ vd vs)))
        (declare (type (unsigned-byte 64) vd vs vend))
        (when (and (/= vs 0) (< dst vend) (< vd end))
          (cond ((and (< vd dst) (< end vend))
                 (let ((u (if (= k 0) *cv-cut-a* *cv-cut-b*)))
                   (declare (type (unsigned-byte 32) u))
                   (setf (aref *cv-dst* u) end (aref *cv-src* u) (+ (aref *cv-src* i) (- end vd))
                         (aref *cv-size* u) (- vend end) (aref *cv-size* i) (- dst vd))
                   (setq k (+ k 1))))
                ((< vd dst) (setf (aref *cv-size* i) (- dst vd)))
                ((< end vend) (setf (aref *cv-src* i) (+ (aref *cv-src* i) (- end vd)) (aref *cv-size* i) (- vend end)
                                    (aref *cv-dst* i) end))
                (t (setf (aref *cv-dst* i) 0 (aref *cv-src* i) 0 (aref *cv-size* i) 0))))))
    nil))

(defun cm-code-first-checks (process dst src size)
  "MapProcessCodeMemory's and UnmapProcessCodeMemory's first checks, up to DST's region -> the result"
  (declare (type (unsigned-byte 32) process) (type (unsigned-byte 64) dst src size))
  (let ((r (cm-ranges-check dst src size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (info-process-handle-p process)) rc-invalid-handle)
          ;; the SVC's own check of DST's region, InvalidCurrentMemory, before the page table's
          ((or (not (vm-in-space src size)) (not (cm-can-contain-code dst size))) rc-invalid-current-memory)
          (t rc-ok))))

;; the map of MapProcessCodeMemory, after its first checks, and of ldr:ro's NRO, BSS and NRR
;; (src/os/horizon/service/ldr.lisp): DST becomes AliasCode with no permission, a copy of SRC, and SRC has no
;; permission and is Locked -> the result
(defun cm-map-code (dst src size)
  (declare (type (unsigned-byte 64) dst src size))
  (cond ((or (not (vm-range-ok src size ms-normal 0 perm-rw ma-all 0))
             (not (vm-range-ok dst size ms-free 0 perm-any ma-all 0)))
         rc-invalid-current-memory)
        (t
         (let ((k (cv-slot 0)))
           (declare (type (unsigned-byte 32) k))
           (if (= k cv-max)
               (progn
                 (when (= *cv-said* 0)
                   (setq *cv-said* 1)
                   (say 0 "nx: MapProcessCodeMemory: all " (udec cv-max)
                        " code views are in use (a limit of xspe, not of the console): OutOfResource"))
                 rc-out-of-resource)
               (let ((v (vm-view dst src size ms-alias-code perm-none)))
                 (declare (type (unsigned-byte 32) v))
                 (cond ((/= v rc-ok) v)
                       ((= (vm-change src size (logior vm-set-perm vm-set-attr) 0 perm-none ma-locked ma-locked) 0)
                        (vm-unview dst size 0)
                        rc-out-of-resource)
                       (t (setf (aref *cv-dst* k) dst (aref *cv-src* k) src (aref *cv-size* k) size)
                          rc-ok))))))))

;; svcMapProcessCodeMemory
(defsvc map-process-code-memory
  (let ((r (cm-code-first-checks process-handle dst-address src-address size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (cm-map-code dst-address src-address size))))

;; the unmap of UnmapProcessCodeMemory, after its first checks, and of ldr:ro: DST's bytes go back to SRC, DST is
;; free, SRC is RW with no attribute, and the table keeps what is left of each entry -> the result
(defun cm-unmap-code (dst src size)
  (declare (type (unsigned-byte 64) dst src size))
  (cond ((or (not (vm-range-ok src size ms-normal 0 perm-none ma-all ma-locked))
             (not (cv-view-ok dst size ma-permission-locked)))
         rc-invalid-current-memory)
        ((not (cv-owned dst src size)) rc-invalid-memory-region)
        ((= (cv-cut-slots dst size) 0)
         (when (= *cv-said* 0)
           (setq *cv-said* 1)
           (say 0 "nx: UnmapProcessCodeMemory: all " (udec cv-max)
                " code views are in use (a limit of xspe, not of the console): OutOfResource"))
         rc-out-of-resource)
        (t
         (let ((v (vm-unview dst size src)))
           (declare (type (unsigned-byte 32) v))
           (cond ((/= v rc-ok) v)
                 ((= (vm-change src size (logior vm-set-perm vm-set-attr) 0 perm-rw ma-locked 0) 0)
                  rc-out-of-resource)
                 (t (cv-cut dst size) rc-ok))))))

;; svcUnmapProcessCodeMemory
(defsvc unmap-process-code-memory
  (let ((r (cm-code-first-checks process-handle dst-address src-address size)))
    (declare (type (unsigned-byte 32) r))
    (if (/= r rc-ok) r (cm-unmap-code dst-address src-address size))))

(defun cm-find-free (size)
  "the lowest address from the code region's start where code views of SIZE bytes may go: free, with a free guard
   page on either side, outside the heap and alias regions and the kernel's region (ScarletNX's mem.c,
   code_find_nl) -> it, or 0 when there is none"
  (declare (type (unsigned-byte 64) size))
  (vm-find-free size #x1000))

;;; ---- code memory -------------------------------------------------------------------------------

(defun codemem-unref (m)
  "one reference to code memory M goes: with the last, its owner and slave go (the owner's bytes back to its
   range), and its range is RW with no attribute again (kcodemem_destroy)"
  (declare (type (unsigned-byte 32) m))
  (when (and (< m codemem-max) (> (aref *cm-refs* m) 0))
    (setf (aref *cm-refs* m) (- (aref *cm-refs* m) 1))
    (when (= (aref *cm-refs* m) 0)
      (let ((a (aref *cm-addr* m)) (n (aref *cm-size* m)))
        (declare (type (unsigned-byte 64) a n))
        (unless (= (aref *cm-owner* m) 0) (vm-unview (aref *cm-owner* m) n a))
        (unless (= (aref *cm-slave* m) 0) (vm-unview (aref *cm-slave* m) n 0))
        (setf (aref *cm-owner* m) 0 (aref *cm-slave* m) 0)
        (vm-change a n (logior vm-set-perm vm-set-attr) 0 perm-rw ma-locked 0))))
  nil)

;; svcCreateCodeMemory
(defsvc create-code-memory
  (let ((r (shm-check-range address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (not (vm-in-space address size))
               (not (vm-range-ok address size 0 msf-can-code-memory perm-rw ma-all 0)))
           rc-invalid-current-memory)
          (t
           (let ((m (dotimes (i codemem-max codemem-max) (when (= (aref *cm-refs* i) 0) (return i)))))
             (declare (type (unsigned-byte 32) m))
             (if (= m codemem-max)
                 (progn
                   (when (= *cm-said* 0)
                     (setq *cm-said* 1)
                     (say 0 "nx: CreateCodeMemory: all " (udec codemem-max)
                          " code memories are in use (a limit of xspe, not of the console): OutOfResource"))
                   rc-out-of-resource)
                 (let ((h (handle-new-kind handle-codemem m)))
                   (declare (type (unsigned-byte 32) h))
                   (cond ((= h 0) rc-out-of-handles)
                         ((= (vm-change address size (logior vm-set-perm vm-set-attr) 0 perm-none ma-locked
                                        ma-locked)
                             0)
                          (handle-close h)
                          rc-out-of-resource)
                         (t (setf (aref *cm-addr* m) address (aref *cm-size* m) size (aref *cm-owner* m) 0
                                  (aref *cm-slave* m) 0 (aref *cm-refs* m) 1)
                            (setq out-handle h)
                            rc-ok)))))))))

;; svcControlCodeMemory: 0 MapOwner (RW), 1 MapSlave (R or RX), 2 UnmapOwner, 3 UnmapSlave
(defsvc control-code-memory
  (let ((m (handle-object code-memory-handle handle-codemem)))
    (declare (type (unsigned-byte 32) m))
    (if (= m handle-none)
        rc-invalid-handle
        (let* ((r (shm-check-range address size)) (slave (logand operation 1))
               (at (if (= slave 1) (aref *cm-slave* m) (aref *cm-owner* m))))
          (declare (type (unsigned-byte 32) r slave) (type (unsigned-byte 64) at))
          (cond ((/= r rc-ok) r)
                ((> operation 3) rc-invalid-enum-value)
                ((and (= operation 0) (/= perm perm-rw)) rc-invalid-new-memory-permission)
                ((and (= operation 1) (/= perm perm-r) (/= perm perm-rx)) rc-invalid-new-memory-permission)
                ((and (>= operation 2) (/= perm perm-none)) rc-invalid-new-memory-permission)
                ((not (cm-can-contain address size)) rc-invalid-memory-region)
                ((/= size (aref *cm-size* m)) rc-invalid-size)
                ((< operation 2)
                 (if (/= at 0)
                     rc-invalid-state
                     (let* ((src (if (and (= slave 1) (/= (aref *cm-owner* m) 0)) (aref *cm-owner* m) (aref *cm-addr* m)))
                            (v (vm-view address src size (if (= slave 1) ms-code-out ms-gen-code) perm)))
                       (declare (type (unsigned-byte 64) src) (type (unsigned-byte 32) v))
                       (when (= v rc-ok)
                         (if (= slave 1) (setf (aref *cm-slave* m) address) (setf (aref *cm-owner* m) address)))
                       v)))
                ((/= at address) rc-invalid-current-memory)
                (t
                 (let ((v (vm-unview address size (if (= operation 2) (aref *cm-addr* m) 0))))
                   (declare (type (unsigned-byte 32) v))
                   (when (= v rc-ok)
                     (if (= slave 1) (setf (aref *cm-slave* m) 0) (setf (aref *cm-owner* m) 0)))
                   v)))))))
