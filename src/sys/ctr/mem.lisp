;;;; mem.lisp - the application's virtual map: page states, FCRAM's pages, and physical addresses as it sees them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Guest memory is the core's flat space: a virtual address is where the
;;;; bytes are. What the kernel knows of each page is kept here, for the
;;;; SVCs that ask (QueryMemory, ControlMemory) and for the GPU, which works
;;;; on physical addresses:
;;;;
;;;;   * the page table: for each 4 KiB page below #x40000000, its state
;;;;     (QueryMemory's MemoryState: free, IO, static, code, private, shared,
;;;;     continuous, locked; Azahar's numbers, as [SCARLETNX
;;;;     src/3ds/kernel/kernel.c] reports them) and its permissions (read 1,
;;;;     write 2, execute 4). The flat space enforces neither: the guest's
;;;;     accesses are not checked against them.
;;;;   * FCRAM's pages: who has each (free, the linear heap, another
;;;;     mapping). The application's pages are the first *APP-SIZE* bytes of
;;;;     FCRAM; the services' blocks (HID's, GSP's) take pages after them.
;;;;
;;;; The linear heap maps FCRAM in order: physical #x20000000 + n is the
;;;; linear base + n. On the console every FCRAM page has that address too,
;;;; a heap page's as well. The machine describes it: FCRAM, at the linear
;;;; base, is one memory that each mapping of its pages shows
;;;; (HOST-FMEM-SHARE, MEM-SET-LINEAR), and a mapping's pages are an alias
;;;; of their linear addresses (HOST-FMEM-ALIAS, FC-SHOW). The page table
;;;; keeps the FCRAM page behind each page below #x20000000 (*PG-FC*), from
;;;; which a state load makes the aliases again (MEM-REALIAS).
;;;;
;;;; So every FCRAM page is at its linear address, whatever maps it, and a
;;;; physical address leads there (CTR-PADDR->VADDR). The linear heap's
;;;; pages are given from the bottom of the application's region and the
;;;; other mappings' (code, stack, heap) from its top down: an order, which
;;;; nothing depends on. The console's kernel takes the heap's pages from
;;;; wherever they are free [SCARLETNX kernel.c, snx_ctr_kernel_memory].
;;;;
;;;; ControlMemory MAP and UNMAP (CTR-ALIAS-MAP, CTR-ALIAS-UNMAP) and a memory
;;;; block's mappings at a second address (CTR-MIRROR, CTR-UNMIRROR,
;;;; VIEW-ADD) are aliases of the same pages [SCARLETNX
;;;; src/3ds/kernel/kernel.c, alias, mirror and map_own_block, after
;;;; Azahar's Process::Map and SharedMemory::Map]. The tables' bounds are
;;;; ScarletNX's (src/3ds/runtime/internal.h): 16 MAP pairs and 8 mappings
;;;; at a second address at a time.

(in-package :sys.ctr)

;; little-endian guest accesses
(defmacro rd8 (a) `(mem-read 8 ,a :le))
(defmacro rd16 (a) `(mem-read 16 ,a :le))
(defmacro rd32 (a) `(mem-read 32 ,a :le))
(defmacro rd64 (a) `(mem-read 64 ,a :le))
(defmacro wr8 (a v) `(mem-write 8 ,a ,v :le))
(defmacro wr16 (a v) `(mem-write 16 ,a ,v :le))
(defmacro wr32 (a v) `(mem-write 32 ,a ,v :le))
(defmacro wr64 (a v) `(mem-write 64 ,a ,v :le))

;; QueryMemory's MemoryState
(defconstant +ms-free+ 0)
(defconstant +ms-io+ 2)
(defconstant +ms-static+ 3)
(defconstant +ms-code+ 4)
(defconstant +ms-private+ 5)
(defconstant +ms-shared+ 6)
(defconstant +ms-continuous+ 7)
(defconstant +ms-aliased+ 8)                  ; a ControlMemory MAP's source
(defconstant +ms-alias+ 9)                    ; its target
(defconstant +ms-locked+ 11)
(defconstant +perm-r+ 1)
(defconstant +perm-w+ 2)
(defconstant +perm-x+ 4)

(defconstant +va-pages+ #x40000)              ; the pages below #x40000000
(defconstant +fc-pages+ #x8000)               ; FCRAM's pages
(defconstant +map-pages+ #x20000)             ; the pages below #x20000000: code, heap, stack, blocks, aliases
(defconstant +pairs+ 16)                      ; ControlMemory MAP pairs at once
(defconstant +views+ 8)                       ; memory blocks' mappings at a second address at once

(declaim (type (simple-array u8 (#x40000)) *pg-state* *pg-perm*)
         (type (simple-array u16 (#x20000)) *pg-fc*)
         (type (simple-array u32 (16)) *pair-to* *pair-from* *pair-size*)
         (type (simple-array u32 (8)) *view-va* *view-size* *view-key*)
         (type (simple-array u8 (#x8000)) *fc-owner*)
         (type u32 *linear-base* *app-size* *sys-size* *base-size* *fc-sys-next*))
(defparameter *pg-state* (make-array #x40000 :element-type 'u8 :initial-element 0))
(defparameter *pg-perm* (make-array #x40000 :element-type 'u8 :initial-element 0))
;; a page below #x20000000: 1 + the FCRAM page behind it, 0 for none
(defparameter *pg-fc* (make-array #x20000 :element-type 'u16 :initial-element 0))
;; ControlMemory MAP's pairs: the target, the source and the size (0: a free entry)
(defparameter *pair-to* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *pair-from* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *pair-size* (make-array 16 :element-type 'u32 :initial-element 0))
;; a memory block's mappings at a second address: the address, the size (0: a free entry) and the block's key
(defparameter *view-va* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *view-size* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *view-key* (make-array 8 :element-type 'u32 :initial-element 0))
;; FCRAM page: 0 free, 1 the linear heap's, 2 another mapping's
(defparameter *fc-owner* (make-array #x8000 :element-type 'u8 :initial-element 0))
(defparameter *linear-base* +linear-old+)
;; the APPLICATION, SYSTEM and BASE regions' sizes (the system mode's)
(defparameter *app-size* #x4000000)
(defparameter *sys-size* #x2C00000)
(defparameter *base-size* #x1400000)
(defparameter *fc-sys-next* 0)                ; the next FCRAM page for a service's block

(defconstant +fc-linear+ 1)
(defconstant +fc-other+ 2)

(defun mem-reset ()
  (dotimes (i +va-pages+) (setf (aref *pg-state* i) 0 (aref *pg-perm* i) 0))
  (dotimes (i +map-pages+) (setf (aref *pg-fc* i) 0))
  (dotimes (i +pairs+) (setf (aref *pair-size* i) 0))
  (dotimes (i +views+) (setf (aref *view-size* i) 0))
  (dotimes (i +fc-pages+) (setf (aref *fc-owner* i) 0))
  (setq *fc-sys-next* (floor *app-size* +page+))
  nil)

(defun mem-set-mode (mode)
  "the Old 3DS's system MODE (the ExHeader's, the configuration page's APPMEMTYPE): the regions' sizes,
   and every page free again [3DBREW \"Memory layout\"]: 0 64 MiB for the application, 2 96, 3 80, 4 72,
   5 32 (another value: 0's)"
  (declare (type u32 mode))
  (setq *app-size* (case mode (2 #x6000000) (3 #x5000000) (4 #x4800000) (5 #x2000000) (t #x4000000))
        *base-size* #x1400000
        *sys-size* (- +fcram-size+ *app-size* #x1400000))
  (mem-reset))

;;; ---- the page table ------------------------------------------------------------------------------

(defun ctr-map (va size state perm)
  "the pages of [VA, VA + SIZE) mapped with STATE and PERM"
  (declare (type u32 va size state perm))
  (let ((p (ash va -12)) (n (ash (+ size #xFFF) -12)))
    (dotimes (i n)
      (when (< (+ p i) +va-pages+)
        (setf (aref *pg-state* (+ p i)) state (aref *pg-perm* (+ p i)) perm))))
  nil)

(defun ctr-unmap (va size)
  (declare (type u32 va size))
  (ctr-map va size +ms-free+ 0))

(defun ctr-protect (va size perm)
  (declare (type u32 va size perm))
  (let ((p (ash va -12)) (n (ash (+ size #xFFF) -12)))
    (dotimes (i n)
      (when (< (+ p i) +va-pages+) (setf (aref *pg-perm* (+ p i)) perm))))
  nil)

(defun ctr-page-state (va)
  (declare (type u32 va))
  (if (< (ash va -12) +va-pages+) (aref *pg-state* (ash va -12)) +ms-free+))

(defun ctr-page-perm (va)
  (declare (type u32 va))
  (if (< (ash va -12) +va-pages+) (aref *pg-perm* (ash va -12)) 0))

(defun ctr-range-free-p (va size)
  "T when no page of [VA, VA + SIZE) is mapped"
  (declare (type u32 va size))
  (let ((p (ash va -12)) (n (ash (+ size #xFFF) -12)) (ok t))
    (dotimes (i n)
      (when (or (>= (+ p i) +va-pages+) (/= (aref *pg-state* (+ p i)) +ms-free+)) (setq ok nil)))
    ok))

(defun ctr-range-mapped-p (va size)
  "T when every page of [VA, VA + SIZE) is mapped"
  (declare (type u32 va size))
  (let ((p (ash va -12)) (n (ash (+ (logand va #xFFF) size #xFFF) -12)) (ok t))
    (dotimes (i n)
      (when (or (>= (+ p i) +va-pages+) (= (aref *pg-state* (+ p i)) +ms-free+)) (setq ok nil)))
    ok))

;;; ---- FCRAM's pages ----------------------------------------------------------------------------------

(defun fc-used ()
  "the application's FCRAM in use, in bytes"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i (floor *app-size* +page+)) (unless (= (aref *fc-owner* i) 0) (setq n (+ n 1))))
    (* n +page+)))

(defun fc-linear (i)
  "the linear heap's address of FCRAM page I"
  (declare (type u32 i))
  (+ *linear-base* (* i +page+)))

(defun linear-p (va)
  "T when VA is in FCRAM's window at the linear base"
  (declare (type u32 va))
  (and (>= va *linear-base*) (< (- va *linear-base*) +fcram-size+)))

(defun mem-set-linear (version)
  "the linear heap's base of a kernel of VERSION (2.44 or later: +LINEAR-NEW+) [SCARLETNX], and FCRAM there one
   memory that each mapping of its pages shows: before the loader's first FC-ALLOC"
  (declare (type u32 version))
  (setq *linear-base* (if (>= version #x22C) +linear-new+ +linear-old+))
  (host-fmem-share *linear-base* +fcram-size+)
  nil)

(defun fc-show (va first n)
  "VA's N pages show the FCRAM pages from FIRST (an alias of their linear addresses, none in the window), and
   the page table says so"
  (declare (type u32 va first n))
  (unless (linear-p va)
    (host-fmem-alias va (fc-linear first) (* n +page+))
    (dotimes (k n)
      (let ((p (+ (ash va -12) k)))
        (when (< p +map-pages+) (setf (aref *pg-fc* p) (+ first k 1))))))
  nil)

(defun fc-alloc (va size keep)
  "SIZE bytes of the application's FCRAM for the mapping at VA (below #x20000000): the highest free pages of the
   region, given in their order -> 1, or 0 when there are not enough free pages (nothing taken). VA shows the
   pages (FC-SHOW); with KEEP 1 they get VA's bytes first (the loader wrote them), else VA's bytes go"
  (declare (type u32 va size keep))
  (let* ((n (ash (+ size #xFFF) -12)) (top (floor *app-size* +page+)) (lo top) (got 0))
    (declare (type u32 n top lo got))
    ;; the lowest page of the N highest free ones
    (loop while (and (< got n) (> lo 0))
          do (setq lo (- lo 1))
             (when (= (aref *fc-owner* lo) 0) (setq got (+ got 1))))
    (if (< got n)
        0
        (let ((k 0) (run-va 0) (run-first 0) (run-n 0))
          (declare (type u32 k run-va run-first run-n))
          (dotimes (j (- top lo))
            (let ((i (+ lo j)))
              (declare (type u32 i))
              (when (= (aref *fc-owner* i) 0)
                (let ((v (+ va (* k +page+))))
                  (declare (type u32 v))
                  (setf (aref *fc-owner* i) +fc-other+)
                  (when (= keep 1) (guest-move (fc-linear i) v +page+))
                  ;; a run of pages that follow each other in FCRAM is one alias
                  (if (and (> run-n 0) (= i (+ run-first run-n)))
                      (setq run-n (+ run-n 1))
                      (progn (unless (= run-n 0) (fc-show run-va run-first run-n))
                             (setq run-va v run-first i run-n 1)))
                  (setq k (+ k 1))))))
          (unless (= run-n 0) (fc-show run-va run-first run-n))
          1))))

(defun fc-alloc-sys (size)
  "SIZE bytes of FCRAM past the application's region, for a service's block -> its physical address, 0 when
   none is left"
  (declare (type u32 size))
  (let ((n (ash (+ size #xFFF) -12)))
    (if (> (+ *fc-sys-next* n) +fc-pages+)
        0
        (let ((first *fc-sys-next*))
          (dotimes (i n) (setf (aref *fc-owner* (+ first i)) +fc-other+))
          (setq *fc-sys-next* (+ first n))
          (+ +fcram-phys+ (* first +page+))))))

(defun fc-alloc-linear (va size)
  "SIZE bytes of the linear heap, at VA (0: the first free run from the bottom) -> its virtual address, 0
   when the run is taken or none is free"
  (declare (type u32 va size))
  (let* ((n (ash (+ size #xFFF) -12)) (top (floor *app-size* +page+))
         (first (if (= va 0) top (floor (- va *linear-base*) +page+))) (run 0))
    (declare (type u32 n top first run))
    (if (= va 0)
        (let ((i 0))
          (declare (type u32 i))
          (loop while (and (< i top) (>= first top))
                do (if (= (aref *fc-owner* i) 0)
                       (progn (setq run (+ run 1))
                              (when (= run n) (setq first (- (+ i 1) n))))
                       (setq run 0))
                   (setq i (+ i 1))))
        (dotimes (i n)
          (when (or (>= (+ first i) top) (/= (aref *fc-owner* (+ first i)) 0)) (setq first top))))
    (if (>= first top)
        0
        (progn
          (dotimes (i n) (setf (aref *fc-owner* (+ first i)) +fc-linear+))
          (+ *linear-base* (* first +page+))))))

(declaim (notinline ctr-gx-sync-mem))
(defun ctr-gx-sync-mem ()
  "drain queued GX commands before unaliasing FCRAM (defined again in gpu.lisp)"
  nil)

(defun fc-free (va size)
  "the FCRAM pages behind [VA, VA + SIZE) are free again; VA's pages outside the window are pages of their own"
  (declare (type u32 va size))
  (ctr-gx-sync-mem)
  (dotimes (i (ash (+ size #xFFF) -12))
    (let ((v (+ va (* i +page+))))
      (cond ((and (>= v *linear-base*) (< v (+ *linear-base* *app-size*)))
             (setf (aref *fc-owner* (floor (- v *linear-base*) +page+)) 0))
            ((< (ash v -12) +map-pages+)
             (let ((f (aref *pg-fc* (ash v -12))))
               (unless (= f 0)
                 (setf (aref *fc-owner* (- f 1)) 0 (aref *pg-fc* (ash v -12)) 0)
                 (host-fmem-unalias v +page+)))))))
  nil)

;;; ---- physical addresses ----------------------------------------------------------------------------

(defun ctr-paddr->vaddr (paddr)
  "the virtual address where the application sees physical PADDR, 0 when it sees none: VRAM and DSP RAM at
   their fixed addresses, an FCRAM page at its linear address (each mapping of it shows the same bytes)"
  (declare (type u32 paddr))
  (cond ((and (>= paddr +vram-phys+) (< paddr (+ +vram-phys+ +vram-size+))) (+ +vram-base+ (- paddr +vram-phys+)))
        ((and (>= paddr +dspram-base+) (< paddr (+ +dspram-base+ +dspram-size+))) paddr)
        ((and (>= paddr +fcram-phys+) (< paddr (+ +fcram-phys+ +fcram-size+))) (+ *linear-base* (- paddr +fcram-phys+)))
        ((and (= *linear-base* +fcram-phys+) (>= paddr #x28000000) (< paddr #x30000000)) paddr)
        (t 0)))

(defun ctr-vaddr->paddr (va)
  "the physical address behind virtual VA, 0 for none"
  (declare (type u32 va))
  (cond ((linear-p va) (+ +fcram-phys+ (- va *linear-base*)))
        ((and (>= va +vram-base+) (< va (+ +vram-base+ +vram-size+))) (+ +vram-phys+ (- va +vram-base+)))
        ((and (>= va +dspram-base+) (< va (+ +dspram-base+ +dspram-size+))) va)
        ((< (ash va -12) +map-pages+)
         (let ((f (aref *pg-fc* (ash va -12))))
           (if (= f 0) 0 (+ +fcram-phys+ (* (- f 1) +page+) (logand va #xFFF)))))
        (t 0)))

;;; ---- aliases: ControlMemory MAP, a memory block at a second address ---------------------------------

;; what CTR-ALIAS-MAP and CTR-ALIAS-UNMAP give back; the kernel makes them its result codes
(defconstant +mm-ok+ 0)
(defconstant +mm-bad-address+ 1)
(defconstant +mm-bad-state+ 2)
(defconstant +mm-full+ 3)
(defconstant +mm-no-pair+ 4)

(defun ctr-mirror (va source size)
  "the SIZE bytes at VA show the FCRAM pages behind SOURCE (which keeps them) -> 1, or 0 when a page of SOURCE
   has no FCRAM page behind it (nothing changed)"
  (declare (type u32 va source size))
  (let ((n (ash size -12)) (ok 1))
    (declare (type u32 n ok))
    (dotimes (k n)
      (let ((p (ctr-vaddr->paddr (+ source (* k +page+)))))
        (when (or (< p +fcram-phys+) (>= (- p +fcram-phys+) +fcram-size+)) (setq ok 0))))
    (when (= ok 1)
      (dotimes (k n)
        (fc-show (+ va (* k +page+)) (ash (- (ctr-vaddr->paddr (+ source (* k +page+))) +fcram-phys+) -12) 1)))
    ok))

(defun ctr-unmirror (va size)
  "the SIZE bytes at VA no longer show other pages: pages of their own again (none in the window)"
  (declare (type u32 va size))
  (ctr-gx-sync-mem)
  (unless (linear-p va)
    (host-fmem-unalias va size)
    (dotimes (k (ash size -12))
      (let ((p (+ (ash va -12) k)))
        (when (< p +map-pages+) (setf (aref *pg-fc* p) 0)))))
  nil)

(defun overlap-p (a b size)
  "T when the SIZE bytes at A and at B overlap"
  (declare (type u32 a b size))
  (or (< (wrap 32 (- b a)) size) (< (wrap 32 (- a b)) size)))

(defun heap-range-p (va size)
  (declare (type u32 va size))
  (and (>= va +heap-base+) (< va +heap-end+) (<= size (- +heap-end+ va))))

(defun heap-private-p (va size)
  "T when each page of [VA, VA + SIZE) is the heap's own: private, readable and writable, with FCRAM behind it"
  (declare (type u32 va size))
  (let ((ok (heap-range-p va size)))
    (when ok
      (dotimes (k (ash size -12))
        (let ((v (+ va (* k +page+))))
          (unless (and (= (ctr-page-state v) +ms-private+) (= (logand (ctr-page-perm v) 3) 3)
                       (/= (aref *pg-fc* (ash v -12)) 0))
            (setq ok nil)))))
    ok))

(defun pair-find (to from size)
  "the entry of the MAP pair TO, FROM, SIZE, or +PAIRS+"
  (declare (type u32 to from size))
  (let ((r +pairs+))
    (declare (type u32 r))
    (dotimes (i +pairs+)
      (when (and (= r +pairs+) (/= (aref *pair-size* i) 0) (= (aref *pair-to* i) to) (= (aref *pair-from* i) from)
                 (= (aref *pair-size* i) size))
        (setq r i)))
    r))

(defun pair-free ()
  "a free entry of the MAP pairs, or +PAIRS+"
  (let ((r +pairs+))
    (declare (type u32 r))
    (dotimes (i +pairs+) (when (and (= r +pairs+) (= (aref *pair-size* i) 0)) (setq r i)))
    r))

(defun ctr-alias-map (target source size perm)
  "ControlMemory MAP: TARGET shows the heap's pages at SOURCE with PERM. SOURCE becomes Aliased (read and
   write), TARGET Alias [SCARLETNX kernel.c, alias] -> +MM-OK+, or what refuses it (nothing changed)"
  (declare (type u32 target source size perm))
  (cond ((not (heap-range-p source size)) +mm-bad-address+)
        ((overlap-p target source size) +mm-bad-state+)
        ((or (> size (- #x20000000 (min target #x20000000))) (not (ctr-range-free-p target size))
             (not (heap-private-p source size)))
         +mm-bad-state+)
        ((= (pair-free) +pairs+) +mm-full+)
        (t (let ((i (pair-free)))
             (ctr-mirror target source size)
             (ctr-map target size +ms-alias+ perm)
             (ctr-map source size +ms-aliased+ (logior +perm-r+ +perm-w+))
             (setf (aref *pair-to* i) target (aref *pair-from* i) source (aref *pair-size* i) size)
             +mm-ok+))))

(defun ctr-alias-unmap (target source size perm)
  "ControlMemory UNMAP of the pair that MAP made: TARGET free again, SOURCE the heap's own with PERM ->
   +MM-OK+, or what refuses it (+MM-NO-PAIR+: not a pair that MAP made; nothing changed)"
  (declare (type u32 target source size perm))
  (cond ((not (heap-range-p source size)) +mm-bad-address+)
        ((overlap-p target source size) +mm-bad-state+)
        (t (let ((i (pair-find target source size)))
             (if (= i +pairs+)
                 +mm-no-pair+
                 (progn
                   (ctr-unmirror target size)
                   (ctr-unmap target size)
                   (ctr-map source size +ms-private+ perm)
                   (setf (aref *pair-size* i) 0)
                   +mm-ok+))))))

(defun view-add (va size key)
  "a memory block's mapping at a second address, VA (SIZE bytes, the block's KEY) -> 1, or 0 when the table is
   full"
  (declare (type u32 va size key))
  (let ((r 0))
    (declare (type u32 r))
    (dotimes (i +views+)
      (when (and (= r 0) (= (aref *view-size* i) 0))
        (setf (aref *view-va* i) va (aref *view-size* i) size (aref *view-key* i) key)
        (setq r 1)))
    r))

(defun view-find (va key)
  "the entry of block KEY's mapping at VA (VA 0: any of KEY's), or +VIEWS+"
  (declare (type u32 va key))
  (let ((r +views+))
    (declare (type u32 r))
    (dotimes (i +views+)
      (when (and (= r +views+) (/= (aref *view-size* i) 0) (= (aref *view-key* i) key)
                 (or (= va 0) (= (aref *view-va* i) va)))
        (setq r i)))
    r))

(defun view-free-p ()
  "T when the table of mappings at a second address has a free entry"
  (let ((r nil))
    (dotimes (i +views+) (when (= (aref *view-size* i) 0) (setq r t)))
    r))

(defun mem-realias ()
  "the aliases again after a state load, which gave guest memory with none: FCRAM shared at the linear base,
   and each page that the page table maps to an FCRAM page outside the window an alias of it"
  (host-fmem-share *linear-base* +fcram-size+)
  (let ((run-p 0) (run-f 0) (run-n 0))
    (declare (type u32 run-p run-f run-n))
    (dotimes (p +map-pages+)
      (let ((f (aref *pg-fc* p)))
        (declare (type u32 f))
        (if (and (/= f 0) (not (linear-p (* p +page+))))
            (if (and (> run-n 0) (= p (+ run-p run-n)) (= (- f 1) (+ run-f run-n)))
                (setq run-n (+ run-n 1))
                (progn (unless (= run-n 0) (host-fmem-alias (* run-p +page+) (fc-linear run-f) (* run-n +page+)))
                       (setq run-p p run-f (- f 1) run-n 1)))
            (progn (unless (= run-n 0) (host-fmem-alias (* run-p +page+) (fc-linear run-f) (* run-n +page+)))
                   (setq run-n 0)))))
    (unless (= run-n 0) (host-fmem-alias (* run-p +page+) (fc-linear run-f) (* run-n +page+))))
  nil)
