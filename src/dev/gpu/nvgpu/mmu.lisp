;;;; mmu.lisp - the GPU's address space: the GM20B GMMU's page tables, on the page table primitives of core.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; The calls and what they do are ScarletNX's gmmu_* (src/nx/hle/services/
;;;; nvdrv.c, [SCARLETNX], GPL-3.0-or-later).
;;;;
;;;; The GPU reads and writes guest memory through its own address space:
;;;; 40 bits (the characteristics' gpu_va_bit_count, 0x28), pages of 4 KiB
;;;; and big pages of 64 KiB or 128 KiB. The GM20B's tables have two levels:
;;;; a page directory whose entry is dual (a table of small pages and one of
;;;; big pages for the same range), and the page tables. The entries' bits
;;;; are nvgpu's hw_gmmu_gm20b.h ([NVGPU], gen/gmmu.lisp, tools/isagen/mx.lisp
;;;; --gmmu); nouveau's GM200 and GM20B code ([NOUVEAU-VMM], vmmgf100.c,
;;;; vmmgm200.c, vmmgm20b.c) writes the same bits, and gives the index bits
;;;; of each level for each big page size (its desc tables: a directory of
;;;; 2^13 entries over 2^15 small or 2^10 big pages with 128 KiB pages,
;;;; 2^14 over 2^14 or 2^10 with 64 KiB pages). A program picks the big
;;;; page size at ALLOC_AS_EX: both layouts are in the build, and the table
;;;; takes one (PT-SET-LAYOUT) while it is empty (the maintainer's answer
;;;; to question 3 of C3). The walk reads the big page's entry first:
;;;; nouveau writes an invalid big entry with PRIV set to tell the MMU to
;;;; ignore the small entries under it (vmmgk104.c, gk104_vmm_lpt_invalid),
;;;; so the MMU reads the big entry before the small ones. The kit never
;;;; writes that entry, and keeps one size mapped at a page.
;;;;
;;;; The build chooses the form (src/core/pt.lisp): the fine form keeps the
;;;; GM20B's words and checks the permissions, with the fault hook; the
;;;; sparse form (hle) is an index with no permission and no fault, with the
;;;; miss hook. A GMMU fault of the GM20B is not recoverable (in lle it
;;;; stops the system), so the format's faults are not :recoverable.
;;;;
;;;; On the GA10F (the Switch 2's Ampere, model ga10f), the fine form is
;;;; refused by name at transpile time and only the sparse form is in effect:
;;;; the Ampere GMMU is a 5-level v2 table with 16-byte dual PDE0 entries
;;;; (OE4T/linux-nvgpu's l4t/l4t-r36.5 branch has hw_gmmu_ga10b.h for the
;;;; T234, not a tagged release, and src/core/pt.lisp describes two levels
;;;; of 4- or 8-byte entries so far).
;;;;
;;;;   * (gmmu-map gva cpu size kind): the pages of [gva, gva + size) show
;;;;     guest memory from CPU on (both page aligned) in small pages -> 1, or
;;;;     0 when the tables are full (counted, said once)
;;;;   * (gmmu-unmap gva size own cpu): the pages of [gva, gva + size) show
;;;;     nothing; with OWN 1, only the pages that still show the guest pages
;;;;     a mapping of CPU at GVA put there (an unmap of one buffer leaves what
;;;;     was mapped over it since)
;;;;   * (gmmu-set-kind gva size kind): the mapped pages of the range take
;;;;     KIND, their memory unchanged
;;;;   * (gmmu-translate gva) -> its guest address, 0 when its page is not
;;;;     mapped; (gmmu-kind gva) -> its page's kind, pitch when not mapped
;;;;   * (gmmu-set-big-page bits): ALLOC_AS_EX's big page size, 16 or 17 ->
;;;;     1, or 0 (refused, said once) while pages are mapped
;;;;
;;;; The callers (src/os/horizon/service/nvdrv.lisp) check that a range is
;;;; inside the 40 bits and that the guest memory is inside the guest's
;;;; space. Not done: ScarletNX's check that the guest memory behind a page
;;;; is still mapped (the kit has no memory map yet).

(in-package :dev.gpu.nvgpu)

(defconstant +gmmu-va-bits+ 40)
(defconstant +gmmu-va-limit+ (ash 1 +gmmu-va-bits+))
(defconstant +gmmu-page+ #x1000)
(defconstant +gmmu-kind-pitch+ 0)

(defun mx-valid-va-p (addr)
  "1 when ADDR is a non-zero 40-bit Maxwell GMMU virtual address, else 0."
  (declare (type (unsigned-byte 64) addr))
  (if (and (/= addr 0) (< addr +gmmu-va-limit+)) 1 0))

;; The classes of the generated fields. The tables and the pages are in
;; system memory, not coherent, as nvgpu maps them on a Tegra *(unverified)*.
(defptfmt gm20b-gmmu-64k
  :va-bits 40 :entry-bytes 8 :order :le
  :page-sizes ((:small 12) (:big 16))
  :walk-order (:big :small)
  :levels ((:pd :entry gm20b-pde :index (39 26))
           (:pt :entry gm20b-pte :index ((:small 25 12) (:big 25 16))))
  :classes ((gm20b-pde (aperture-big :present :page :big :set :sys-mem-ncoh)
                       (address-big-sys :next :page :big :shift 12)
                       (vol-big :attr :page :big)
                       (aperture-small :present :page :small :set :sys-mem-ncoh)
                       (address-small-sys :next :page :small :shift 12)
                       (vol-small :attr :page :small))
            (gm20b-pte (valid :present)
                       (privilege :perm :denies (:user))
                       (read-only :perm :denies (:write))
                       (write-disable :perm :denies (:write))
                       (read-disable :perm :denies (:read))
                       (address-sys :target :shift 12)
                       (aperture :attr :default :sys-mem-ncoh)
                       (kind :attr)))
  :sparse-attrs (kind))

(defptfmt gm20b-gmmu-128k
  :like gm20b-gmmu-64k
  :page-sizes ((:small 12) (:big 17))
  :levels ((:pd :entry gm20b-pde :index (39 27))
           (:pt :entry gm20b-pte :index ((:small 26 12) (:big 26 17)))))

(defun gmmu-full ()
  (say 0 "maxwell: the GPU's page tables are full (they map " (udec (ash +gmmu-cover+ -30))
       " GiB at one time, params.lisp): a mapping is refused")
  nil)

;; the GA10F has no fine GMMU description yet (Ampere's 5-level v2 table with 16-byte dual PDE0): refuse :fine
;; when XSPE_PT_FORMS asks for gmmu=fine (or pt-sparse is off without gmmu=sparse; ounce defaults gmmu=sparse),
;; naming the form given and the one in effect
(mx-model-case
  (:ga10f
   (eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((fm (pt-build-form gmmu)))
       (when (eq fm :fine)
         (error "DEFPT GMMU: the ~S form is refused on model ~(~A~): only :SPARSE is in effect (the GA10F's Ampere GMMU entries are not described; give -DXSPE_PT_FORMS=gmmu=sparse or -DXSPE_PT_SPARSE=ON)"
                fm (mx-model)))))))

;; the layouts by index: 0 the 64 KiB big page, 1 the 128 KiB one
(defpt gmmu :format (gm20b-gmmu-64k gm20b-gmmu-128k) :storage (:arena) :bounds (:cover +gmmu-cover+)
  :fault mx-gmmu-fault :miss mx-gmmu-miss :full gmmu-full :target (:wide 39))

(declaim (type u8 *gmmu-said*)
         (notinline mx-invalidate-shader-cache mx-tex-pa-bloom-invalidate mx-tex-units-forget mx-texture-barrier))
(defparameter *gmmu-said* 0)

(defconstant +gmmu-tlb-size+ 4096)
(defconstant +gmmu-tlb-mask+ (- +gmmu-tlb-size+ 1))
(defconstant +gmmu-run-size+ 4)
(defconstant +gmmu-run-max-bytes+ (* 256 4096))

(declaim (type (simple-array (unsigned-byte 64) (4096)) *gmmu-tlb-vpn* *gmmu-tlb-pfn*)
         (type (simple-array (unsigned-byte 32) (4096)) *gmmu-tlb-gen*)
         (type (unsigned-byte 32) *gmmu-tlb-cur-gen*)
         (type (simple-array (unsigned-byte 64) (4)) *gmmu-run-gva* *gmmu-run-pa* *gmmu-run-len*)
         (type (simple-array (unsigned-byte 32) (4)) *gmmu-run-gen*)
         (type (simple-array (unsigned-byte 8) (4)) *gmmu-run-exact*)
         (type (unsigned-byte 32) *gmmu-run-next*))
(defparameter *gmmu-tlb-vpn* (make-array +gmmu-tlb-size+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gmmu-tlb-pfn* (make-array +gmmu-tlb-size+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gmmu-tlb-gen* (make-array +gmmu-tlb-size+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gmmu-tlb-cur-gen* 1)
(defparameter *gmmu-run-gva* (make-array +gmmu-run-size+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gmmu-run-pa* (make-array +gmmu-run-size+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gmmu-run-len* (make-array +gmmu-run-size+ :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *gmmu-run-gen* (make-array +gmmu-run-size+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gmmu-run-exact* (make-array +gmmu-run-size+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gmmu-run-next* 0)

(declaim (type (unsigned-byte 64) *gmmu-gen*))
(defparameter *gmmu-gen* 1)

(defun gmmu-tlb-invalidate ()
  "Invalidate all cached 4 KiB GMMU page translations and physical runs in O(1), clearing on 32-bit wrap."
  (let ((g (wrap 64 (+ *gmmu-gen* 1))))
    (declare (type (unsigned-byte 64) g))
    (setq *gmmu-gen* (if (= g 0) 1 g)))
  (let ((next (wrap 32 (+ *gmmu-tlb-cur-gen* 1))))
    (declare (type (unsigned-byte 32) next))
    (when (= next 0)
      (dotimes (i +gmmu-tlb-size+)
        (setf (aref *gmmu-tlb-gen* i) 0))
      (dotimes (i +gmmu-run-size+)
        (setf (aref *gmmu-run-gen* i) 0))
      (setq next 1))
    (setq *gmmu-tlb-cur-gen* next)
    nil))

(defun mx-invalidate-shader-cache ()
  "Shader instruction cache invalidation or GMMU remap. Defined again by the presenter."
  nil)

(defun mx-tex-pa-bloom-invalidate ()
  "Mark the texture physical-address bloom dirty on GMMU remap/unmap. Defined again by puller.lisp."
  nil)

(defun mx-tex-units-forget (remapped)
  "What a handle stood for may be another texture now: the headers or samplers of a pool changed, or another pool was set, or a
   render target came to lie where a texture is. REMAPPED 1: other memory may lie behind any address. A presenter that remembers
   what it resolved defines it again."
  (declare (type (unsigned-byte 8) remapped) (ignore remapped))
  nil)

(defun mx-texture-barrier ()
  "Hook called on Maxwell 3D texture data / tiled-cache barriers to advance feedback snapshot epochs."
  nil)

(declaim (type (unsigned-byte 32) *mx-zpass-n*)
         (notinline mx-gpuown-on-gmmu-reset mx-gpuown-on-gmmu-change
                    mx-zpass-flush mx-zpass-pending-overlaps-p mx-query-zpass-marks-reset))

(defparameter *mx-zpass-n* 0)

(defun mx-zpass-flush ()
  "Resolve all pending batched ZPASS_PIXEL_CNT reports. Defined again by report.lisp."
  nil)

(defun mx-zpass-pending-overlaps-p (gva bytes)
  "1 when any pending batched ZPASS report overlaps [GVA, GVA + BYTES), else 0. Defined again by report.lisp."
  (declare (type (unsigned-byte 64) gva bytes) (ignore gva bytes))
  0)

(defun mx-query-zpass-marks-reset ()
  "Release all batched ZPASS_PIXEL_CNT marks on the presenter. Defined again by report.lisp / presenter."
  nil)

(defun mx-gpuown-on-gmmu-reset ()
  "Release GPU-resident ownership on GMMU reset. Defined again by gpuwb.lisp."
  nil)

(defun mx-gpuown-on-gmmu-change (gva size own cpu)
  "Release GPU-resident ownership overlapping [GVA, GVA + SIZE) before GMMU unmap/remap. Defined again by gpuwb.lisp."
  (declare (type (unsigned-byte 64) gva size cpu) (type (unsigned-byte 8) own) (ignore gva size own cpu))
  nil)

(defun gmmu-reset ()
  (setq *mx-zpass-n* 0)
  (mx-query-zpass-marks-reset)
  (mx-gpuown-on-gmmu-reset)
  (pt-reset gmmu)
  (pt-set-layout gmmu 0)
  (gmmu-tlb-invalidate)
  (setq *gmmu-said* 0)
  (mx-bump-all-gens)
  (mx-invalidate-shader-cache)
  nil)

(defun gmmu-set-big-page (bits)
  (declare (type u8 bits))
  (let ((ok (pt-set-layout gmmu (if (= bits 17) 1 0))))
    (declare (type u8 ok))
    (gmmu-tlb-invalidate)
    (when (and (= ok 0) (= *gmmu-said* 0))
      (setq *gmmu-said* 1)
      (say 0 "maxwell: a big page size set while the GPU's pages are mapped is refused"))
    ok))

(defun gmmu-map (gva cpu size kind)
  (declare (type (unsigned-byte 64) gva cpu size) (type (unsigned-byte 32) kind))
  (mx-gpuown-on-gmmu-change gva size 0 0)
  (let ((r (pt-map gmmu gva cpu size :attrs ((kind (logand kind #xFF))))))
    (gmmu-tlb-invalidate)
    (mx-bump-prog-gen)
    (mx-bump-cb-mem-gen)
    (mx-bump-tex-pool-gen)
    (mx-bump-rt-gen)
    (mx-invalidate-shader-cache)
    (mx-tex-pa-bloom-invalidate)
    (mx-tex-units-forget 1)
    r))

(defun gmmu-unmap (gva size own cpu)
  (declare (type (unsigned-byte 64) gva size cpu) (type (unsigned-byte 8) own))
  (mx-gpuown-on-gmmu-change gva size own cpu)
  (mx-bump-prog-gen)
  (mx-bump-cb-mem-gen)
  (mx-bump-tex-pool-gen)
  (mx-bump-rt-gen)
  (mx-invalidate-shader-cache)
  (if (= own 0) (pt-unmap gmmu gva size) (pt-unmap gmmu gva size :only-target cpu))
  (gmmu-tlb-invalidate)
  (mx-tex-pa-bloom-invalidate)
  (mx-tex-units-forget 1)
  nil)

(defun gmmu-set-kind (gva size kind)
  (declare (type (unsigned-byte 64) gva size) (type (unsigned-byte 32) kind))
  (pt-protect gmmu gva size :attrs ((kind (logand kind #xFF))))
  (gmmu-tlb-invalidate)
  (mx-bump-tex-pool-gen)
  nil)

(declaim (inline gmmu-translate))
(defun gmmu-translate (gva)
  (declare (type (unsigned-byte 64) gva))
  (let* ((vpn (ash gva -12))
         (idx (logand vpn +gmmu-tlb-mask+))
         (cur *gmmu-tlb-cur-gen*))
    (declare (type (unsigned-byte 64) vpn idx)
             (type (unsigned-byte 32) cur))
    (if (and (= (aref *gmmu-tlb-gen* idx) cur)
             (= (aref *gmmu-tlb-vpn* idx) vpn))
        (logior (aref *gmmu-tlb-pfn* idx) (logand gva #xFFF))
        (let* ((span (pt-span gmmu gva 1 +pt-read+))
               (len (ldb (byte 64 64) span))
               (pa (ldb (byte 64 0) span)))
          (declare (type (unsigned-byte 128) span)
                   (type (unsigned-byte 64) len pa))
          (when (/= len 0)
            (setf (aref *gmmu-tlb-vpn* idx) vpn
                  (aref *gmmu-tlb-pfn* idx) (logand pa (lognot #xFFF))
                  (aref *gmmu-tlb-gen* idx) cur))
          pa))))

(defun gmmu-translate-run (gva max-bytes)
  "Translate contiguous physical run starting at GVA (up to MAX-BYTES), backed by a 4-entry run cache.
   Returns packed u128 (ash run-len 64) | pa, or 0 when GVA's page is unmapped or MAX-BYTES = 0."
  (declare (type (unsigned-byte 64) gva max-bytes))
  (when (or (= max-bytes 0) (>= gva +gmmu-va-limit+))
    (return-from gmmu-translate-run (the (unsigned-byte 128) 0)))
  (let ((cur *gmmu-tlb-cur-gen*))
    (declare (type (unsigned-byte 32) cur))
    (dotimes (i +gmmu-run-size+)
      (when (= (aref *gmmu-run-gen* i) cur)
        (let ((base (aref *gmmu-run-gva* i))
              (rlen (aref *gmmu-run-len* i)))
          (declare (type (unsigned-byte 64) base rlen))
          (when (and (>= gva base) (< (- gva base) rlen))
            (let* ((off (- gva base))
                   (avail (- rlen off)))
              (declare (type (unsigned-byte 64) off avail))
              (when (or (>= avail max-bytes) (/= (aref *gmmu-run-exact* i) 0))
                (let ((n (if (< max-bytes avail) max-bytes avail))
                      (pa (wrap 64 (+ (aref *gmmu-run-pa* i) off))))
                  (declare (type (unsigned-byte 64) n pa))
                  (return-from gmmu-translate-run
                    (the (unsigned-byte 128) (logior (ash (the (unsigned-byte 128) n) 64) pa))))))))))
    (let* ((gva0 (logand gva #xFFFFFFFFFFFFF000))
           (pg-off (logand gva #xFFF))
           (first-pa (gmmu-translate gva0)))
      (declare (type (unsigned-byte 64) gva0 pg-off first-pa))
      (when (= first-pa 0)
        (return-from gmmu-translate-run (the (unsigned-byte 128) 0)))
      (let* ((pa0 (logand first-pa #xFFFFFFFFFFFFF000))
             (va-rem (- +gmmu-va-limit+ gva0))
             (cap (if (> max-bytes +gmmu-run-max-bytes+) +gmmu-run-max-bytes+ max-bytes))
             (need (logand (+ pg-off cap #xFFF) #xFFFFFFFFFFFFF000))
             (limit (if (> need +gmmu-run-max-bytes+) +gmmu-run-max-bytes+ need))
             (rlen #x1000)
             (exact 0))
        (declare (type (unsigned-byte 64) pa0 va-rem cap need limit rlen)
                 (type (unsigned-byte 8) exact))
        (loop while (and (< rlen limit)
                         (< rlen va-rem)
                         (<= rlen (- #xFFFFFFFFFFFFF000 pa0)))
              do (let ((next-pa (gmmu-translate (+ gva0 rlen))))
                   (declare (type (unsigned-byte 64) next-pa))
                   (if (and (/= next-pa 0)
                            (= (logand next-pa #xFFFFFFFFFFFFF000) (+ pa0 rlen)))
                       (setq rlen (+ rlen #x1000))
                       (progn
                         (setq exact 1)
                         (return)))))
        (when (or (= rlen +gmmu-run-max-bytes+)
                  (>= rlen va-rem)
                  (> rlen (- #xFFFFFFFFFFFFF000 pa0)))
          (setq exact 1))
        (let ((slot +gmmu-run-size+))
          (declare (type (unsigned-byte 32) slot))
          (dotimes (i +gmmu-run-size+)
            (when (and (= (aref *gmmu-run-gen* i) cur)
                       (= (aref *gmmu-run-gva* i) gva0))
              (setq slot i)
              (return)))
          (when (= slot +gmmu-run-size+)
            (setq slot *gmmu-run-next*
                  *gmmu-run-next* (logand (+ slot 1) 3)))
          (when (or (/= (aref *gmmu-run-gen* slot) cur)
                    (/= (aref *gmmu-run-gva* slot) gva0)
                    (> rlen (aref *gmmu-run-len* slot))
                    (and (= rlen (aref *gmmu-run-len* slot))
                         (/= exact 0)))
            (setf (aref *gmmu-run-gva* slot) gva0
                  (aref *gmmu-run-pa* slot) pa0
                  (aref *gmmu-run-len* slot) rlen
                  (aref *gmmu-run-exact* slot) exact
                  (aref *gmmu-run-gen* slot) cur)))
        (let* ((avail (- rlen pg-off))
               (n (if (< max-bytes avail) max-bytes avail))
               (pa (wrap 64 (+ pa0 pg-off))))
          (declare (type (unsigned-byte 64) avail n pa))
          (the (unsigned-byte 128) (logior (ash (the (unsigned-byte 128) n) 64) pa)))))))

(defun gmmu-kind (gva)
  (declare (type (unsigned-byte 64) gva))
  (pt-field gmmu (pt-entry gmmu gva) 'kind))
