;;;; alloc.lisp - alloc: malloc, free and the C library's other allocators, and operator delete, on a guest window.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/alloc.c ([SCARLETNX]).
;;;;
;;;; The C library's allocation functions that a module exports (malloc,
;;;; calloc, realloc, free, aligned_alloc, memalign, posix_memalign, strdup,
;;;; strndup), every operator delete, and the SDK heap's functions that a
;;;; block of malloc's can reach (StandardAllocator::GetSizeOf, CentralHeap's
;;;; Free, FreeWithSize, Realloc, Shrink and GetAllocSize) take their blocks
;;;; from one allocator here, in a window of the wide space that no program
;;;; region reaches (+ALLOC-LO+ to +ALLOC-HI+, params.lisp). ScarletNX puts
;;;; the host's jemalloc on such a window; the kit describes the allocator
;;;; instead, in guest memory:
;;;;
;;;;   * A block of class C is 2^C bytes from a start B on its alignment
;;;;     (16 bytes, a page from class 12), from the window's bump pointer or
;;;;     from the class's free list (its next block at B + 16, past the
;;;;     header of a block P = B + 16).
;;;;   * The pointer P given out is B + 16, or B + a page from class 12, so
;;;;     that a block of a page or more starts on a page as the SDK's
;;;;     allocator starts it (a game hands such blocks to the kernel); an
;;;;     aligned block's P is further on, at its alignment.
;;;;   * The 16 bytes before P hold a header: +ALLOC-MAGIC+ and C, then B.
;;;;     Its first word changes when the block is freed.
;;;;
;;;; A pointer outside the window, which the game's own allocator made, goes
;;;; to the hooked function's own code (hook-original). So does a pointer in
;;;; the window with no header of a live block (a piece of a region that
;;;; the game's allocator carved out of a block of malloc's), counted in
;;;; *ALLOC-FOREIGN*; ScarletNX keeps a table of the live blocks instead. A
;;;; block freed twice is refused and counted (*ALLOC-TWICE*). An operator
;;;; new that finds no room runs its own code, which throws as the game's
;;;; build does.
;;;;
;;;; The window's pages up to the bump pointer are Normal RW in the process's
;;;; memory map (vm-alloc-map), as ScarletNX's extent_alloc maps them: a
;;;; game hands blocks of malloc's to the kernel (CreateTransferMemory,
;;;; SetMemoryAttribute), which refuses free pages with InvalidCurrentMemory.
;;;;
;;;; Not ported yet: TlsHeapCache's functions (patterns); operator new and
;;;; std::vector's destructor are declared in stubs/alloc.lisp while
;;;; dispatch.lisp leaves :check / :pattern hooks undescribed, and their
;;;; A64 code scanners (alloc-vector-shape, alloc-new-shape,
;;;; alloc-object-call, alloc-kept) live below.

(in-package :os.horizon.nn)

(defconstant +alloc-magic+ #x4E4E414C)        ; "LANN"
(defconstant +alloc-freed+ #x4E4E4146)        ; "FANN"
(defconstant +alloc-page+ #x1000)
(defconstant alloc-class-min 5)                ; 32 bytes: 16 of header, 16 to use
(defconstant alloc-class-max 36)               ; 64 GiB
(defconstant +alloc-enomem+ 12)
(defconstant +alloc-einval+ 22)

(defconstant +alloc-copy-loads+ 8)
(defconstant +alloc-copy-walk+ 64)
(defconstant +alloc-copy-window+ 24)
(defconstant +alloc-copy-skips+ 48)
(defconstant +alloc-scan+ 512)
(defconstant +alloc-tail-depth+ 2)
(defconstant +alloc-walk-values+ (+ (* 2 512) 32))

(declaim (type (unsigned-byte 64) *alloc-top* *alloc-mapped* *alloc-sym-len* *alloc-walk-furthest*
               *alloc-made-known* *alloc-del-end* *alloc-copy-first* *alloc-fresh-at* *alloc-by-block*
               *alloc-kept-off*)
         (type (unsigned-byte 32) *alloc-foreign* *alloc-twice* *alloc-said* *alloc-ld-n* *alloc-ld-imm*
               *alloc-del-lookup* *alloc-kept-done* *alloc-kept-sym* *alloc-kept-mod* *alloc-fresh-kind*)
         (type (simple-array (unsigned-byte 64) (40)) *alloc-free*)
         (type (simple-array (signed-byte 8) (16)) *alloc-copied*)
         (type (simple-array (unsigned-byte 64) (32)) *alloc-made-at*)
         (type (simple-array (unsigned-byte 64) (64)) *alloc-pending*)
         (type (simple-array (unsigned-byte 64) (8)) *alloc-sig* *alloc-seen*)
         (type (simple-array (unsigned-byte 64) (48)) *alloc-skip-lo* *alloc-skip-hi*)
         (type (simple-array (unsigned-byte 64) (96)) *alloc-sigs*)
         (type (simple-array (unsigned-byte 32) (12)) *alloc-nloads*)
         (type (simple-array (unsigned-byte 16) (96)) *alloc-val-reg*)
         (type (simple-array (unsigned-byte 16) (3168)) *alloc-val-obj* *alloc-val-tbl*)
         (type (simple-array (unsigned-byte 8) (3168)) *alloc-val-ask*))
(defparameter *alloc-top* +alloc-lo+)          ; the bump pointer
(defparameter *alloc-mapped* +alloc-lo+)       ; the end of the pages in the memory map (vm-alloc-map)
(defparameter *alloc-free* (make-array 40 :element-type '(unsigned-byte 64) :initial-element 0)) ; by class
(defparameter *alloc-foreign* 0)               ; pointers in the window that are no live block
(defparameter *alloc-twice* 0)                 ; blocks freed again
(defparameter *alloc-said* 0)
(defparameter *alloc-copied* (make-array 16 :element-type '(signed-byte 8) :initial-element 0))
(defparameter *alloc-sym-len* 0)
(defparameter *alloc-walk-furthest* 0)
(defparameter *alloc-ld-n* 0)
(defparameter *alloc-ld-imm* 0)
(defparameter *alloc-made-at* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-made-known* 0)
(defparameter *alloc-pending* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-del-end* 0)
(defparameter *alloc-del-lookup* 0)
(defparameter *alloc-sig* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-seen* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-skip-lo* (make-array 48 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-skip-hi* (make-array 48 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-sigs* (make-array 96 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *alloc-nloads* (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *alloc-copy-first* 0)
(defparameter *alloc-fresh-kind* 0)
(defparameter *alloc-fresh-at* 0)
(defparameter *alloc-by-block* 0)
(defparameter *alloc-kept-done* 0)
(defparameter *alloc-kept-sym* 0)
(defparameter *alloc-kept-mod* 0)
(defparameter *alloc-kept-off* 0)
(defparameter *alloc-val-reg* (make-array 96 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *alloc-val-obj* (make-array 3168 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *alloc-val-tbl* (make-array 3168 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *alloc-val-ask* (make-array 3168 :element-type '(unsigned-byte 8) :initial-element 0))

(defun alloc-reset ()
  (setq *alloc-top* +alloc-lo+ *alloc-mapped* +alloc-lo+ *alloc-foreign* 0 *alloc-twice* 0 *alloc-said* 0
        *alloc-kept-done* 0 *alloc-kept-sym* 0 *alloc-kept-mod* 0 *alloc-kept-off* 0)
  (dotimes (i 40) (setf (aref *alloc-free* i) 0))
  (dotimes (i 16) (setf (aref *alloc-copied* i) 0))
  nil)

(defun alloc-head (c)
  "the header's room before P in a block of class C"
  (declare (type (unsigned-byte 32) c))
  (if (>= c 12) +alloc-page+ 16))

(defun align-up (x a)
  (declare (type (unsigned-byte 64) x a))
  (logand (+ x (- a 1)) (lognot (- a 1))))

(defun alloc-map ()
  "the pages up to the bump pointer Normal RW in the process's memory map, as ScarletNX maps them
   (vm-alloc-map). With no room in the map's table they stay free there, and the next block tries again"
  (let ((end (align-up *alloc-top* +alloc-page+)))
    (declare (type (unsigned-byte 64) end))
    (when (and (> end *alloc-mapped*) (= (vm-alloc-map *alloc-mapped* (- end *alloc-mapped*)) 1))
      (setq *alloc-mapped* end)))
  nil)

(defun alloc-block (c)
  "a block of class C -> its start, or 0 when the window is full"
  (declare (type (unsigned-byte 32) c))
  (let ((b (aref *alloc-free* c)))
    (declare (type (unsigned-byte 64) b))
    (if (/= b 0)
        (progn (setf (aref *alloc-free* c) (wr64 (+ b 16))) b)
        (let ((at (align-up *alloc-top* (if (>= c 12) +alloc-page+ 16))))
          (declare (type (unsigned-byte 64) at))
          (if (> (+ at (ash 1 c)) +alloc-hi+)
              0
              (progn (setq *alloc-top* (+ at (ash 1 c)))
                     (alloc-map)
                     at))))))

(defun alloc-take (size align zero)
  "SIZE bytes (1 at least) at ALIGN (16 at least, a power of two; a page
   for a page or more), zeroed with ZERO 1 -> P, or 0 when there is no room"
  (declare (type (unsigned-byte 64) size align) (type (unsigned-byte 32) zero))
  (let* ((n (if (= size 0) 1 size))
         (a (cond ((and (>= n +alloc-page+) (< align +alloc-page+)) +alloc-page+) ((< align 16) 16) (t align)))
         (c alloc-class-min))
    (declare (type (unsigned-byte 64) n a) (type (unsigned-byte 32) c))
    ;; the class: room for the header, the alignment's slack beyond it, and N
    (loop while (and (<= c alloc-class-max)
                     (< (ash 1 c) (+ n (alloc-head c) (if (> a (alloc-head c)) (- a (alloc-head c)) 0))))
          do (setq c (+ c 1)))
    (if (or (> c alloc-class-max) (> n (ash 1 alloc-class-max)))
        0
        (let ((b (alloc-block c)))
          (declare (type (unsigned-byte 64) b))
          (if (= b 0)
              0
              (let ((p (align-up (+ b (alloc-head c)) a)))
                (declare (type (unsigned-byte 64) p))
                (ww64 (- p 16) (logior (ash +alloc-magic+ 32) c))
                (ww64 (- p 8) b)
                (when (= zero 1)
                  (alloc-zero p n))
                p))))))

(defun alloc-say-foreign (p)
  (declare (type (unsigned-byte 64) p))
  (when (< *alloc-said* 4)
    (setq *alloc-said* (+ *alloc-said* 1))
    (say 1 "hooks: " (hex p 10) " is in the allocator's window but no block of it: the function's own code takes it")))

;; (alloc-own p): 1 when P is a live block's, 0 when it is outside the
;; window (the game's allocator's), 2 when it is in the window but no live
;; block (counted, said), 3 when it is a block freed already (counted)
(defun alloc-own (p)
  (declare (type (unsigned-byte 64) p))
  (cond ((or (< p (+ +alloc-lo+ 16)) (>= p +alloc-hi+) (/= (logand p 15) 0)) 0)
        (t (let* ((w (wr64 (- p 16))) (c (logand w #xFFFFFFFF)) (b (wr64 (- p 8))))
             (declare (type (unsigned-byte 64) w c b))
             (cond ((or (< c alloc-class-min) (> c alloc-class-max) (< b +alloc-lo+) (> b p)
                        (> (- p b) (ash 1 c)))
                    (setq *alloc-foreign* (+ *alloc-foreign* 1)) (alloc-say-foreign p) 2)
                   ((= (ash w -32) +alloc-magic+) 1)
                   ((= (ash w -32) +alloc-freed+) (setq *alloc-twice* (+ *alloc-twice* 1)) 3)
                   (t (setq *alloc-foreign* (+ *alloc-foreign* 1)) (alloc-say-foreign p) 2))))))

(defun alloc-usable (p)
  "the bytes the live block P holds"
  (declare (type (unsigned-byte 64) p))
  (- (+ (wr64 (- p 8)) (ash 1 (logand (wr64 (- p 16)) 63))) p))

(defun alloc-give (p)
  "the live block P back to its class's list"
  (declare (type (unsigned-byte 64) p))
  (let ((c (logand (wr64 (- p 16)) 63)) (b (wr64 (- p 8))))
    (declare (type (unsigned-byte 32) c) (type (unsigned-byte 64) b))
    (ww64 (- p 16) (logior (ash +alloc-freed+ 32) c))
    (ww64 (+ b 16) (aref *alloc-free* c))
    (setf (aref *alloc-free* c) b)
    nil))

(defun alloc-span (a n)
  (declare (type (unsigned-byte 64) a n))
  (if (or (= n 0) (> n #xFFFFFFFF))
      0
      (let ((ea (ldb (byte +aspace-bits+ 0) a)))
        (declare (type (unsigned-byte 64) ea))
        (if (> n (- (ash 1 +aspace-bits+) ea))
            0
            (host-wmem-span ea (wrap 32 n))))))

(defun alloc-zero (p n)
  "bulk 64-bit zeroing of N bytes at P"
  (declare (type (unsigned-byte 64) p n))
  (when (= n 0) (return-from alloc-zero nil))
  (let ((dp (alloc-span p n)) (rem n))
    (declare (type (unsigned-byte 64) dp rem))
    (if (/= dp 0)
        (progn
          (loop while (>= rem 32) do
            (span-write 64 dp 0)
            (span-write 64 (+ dp 8) 0)
            (span-write 64 (+ dp 16) 0)
            (span-write 64 (+ dp 24) 0)
            (setq dp (+ dp 32) rem (- rem 32)))
          (loop while (>= rem 8) do
            (span-write 64 dp 0)
            (setq dp (+ dp 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (span-write 8 dp 0)
            (setq dp (+ dp 1) rem (- rem 1))))
        (let ((d p))
          (declare (type (unsigned-byte 64) d))
          (loop while (>= rem 32) do
            (ww64 d 0)
            (ww64 (+ d 8) 0)
            (ww64 (+ d 16) 0)
            (ww64 (+ d 24) 0)
            (setq d (+ d 32) rem (- rem 32)))
          (loop while (>= rem 8) do
            (ww64 d 0)
            (setq d (+ d 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (ww8 d 0)
            (setq d (+ d 1) rem (- rem 1))))))
  nil)

(defun alloc-copy (to from n)
  "bulk 64-bit copy of N non-overlapping bytes from FROM to TO"
  (declare (type (unsigned-byte 64) to from n))
  (when (= n 0) (return-from alloc-copy nil))
  (let ((dp (alloc-span to n))
        (sp (alloc-span from n))
        (rem n))
    (declare (type (unsigned-byte 64) dp sp rem))
    (if (and (/= dp 0) (/= sp 0))
        (progn
          (loop while (>= rem 32) do
            (span-write 64 dp (span-read 64 sp))
            (span-write 64 (+ dp 8) (span-read 64 (+ sp 8)))
            (span-write 64 (+ dp 16) (span-read 64 (+ sp 16)))
            (span-write 64 (+ dp 24) (span-read 64 (+ sp 24)))
            (setq dp (+ dp 32) sp (+ sp 32) rem (- rem 32)))
          (loop while (>= rem 8) do
            (span-write 64 dp (span-read 64 sp))
            (setq dp (+ dp 8) sp (+ sp 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (span-write 8 dp (span-read 8 sp))
            (setq dp (+ dp 1) sp (+ sp 1) rem (- rem 1))))
        (let ((d to) (s from))
          (declare (type (unsigned-byte 64) d s))
          (loop while (>= rem 32) do
            (ww64 d (wr64 s))
            (ww64 (+ d 8) (wr64 (+ s 8)))
            (ww64 (+ d 16) (wr64 (+ s 16)))
            (ww64 (+ d 24) (wr64 (+ s 24)))
            (setq d (+ d 32) s (+ s 32) rem (- rem 32)))
          (loop while (>= rem 8) do
            (ww64 d (wr64 s))
            (setq d (+ d 8) s (+ s 8) rem (- rem 8)))
          (loop while (> rem 0) do
            (ww8 d (wr8 s))
            (setq d (+ d 1) s (+ s 1) rem (- rem 1))))))
  nil)

(defun alloc-resize (p size)
  "the live block P resized to SIZE -> the block, P or a new one with P's
   bytes (P freed), or 0 when there is no room (P kept)"
  (declare (type (unsigned-byte 64) p size))
  (if (<= size (alloc-usable p))
      p
      (let ((q (alloc-take size 16 0)))
        (declare (type (unsigned-byte 64) q))
        (when (/= q 0)
          (alloc-copy q p (alloc-usable p))
          (alloc-give p))
        q)))

(defun pow2-p (a)
  (declare (type (unsigned-byte 64) a))
  (and (/= a 0) (= (logand a (- a 1)) 0)))

;; the free of P: a live block back, a foreign one to the function's own code
(defun alloc-free-or-own (cpu p)
  (declare (type a64 cpu) (type (unsigned-byte 64) p))
  (let ((o (alloc-own p)))
    (declare (type (unsigned-byte 32) o))
    (cond ((= o 1) (alloc-give p))
          ((and (or (= o 0) (= o 2)) (/= p 0)) (hook-original cpu)))
    nil))

;;; ---- the C library's ----------------------------------------------------------------------------------------------

(defhook alloc-malloc "malloc"
  :family alloc :ret :addr :args ((size :u64))
  (alloc-take size 16 0))

(defhook alloc-calloc "calloc"
  :family alloc :ret :addr :args ((count :u64) (size :u64))
  (if (and (/= size 0) (> count (floor #xFFFFFFFFFFFFFFFF size)))
      0
      (alloc-take (* count size) 16 1)))

(defhook alloc-realloc "realloc"
  :family alloc :ret :addr :args ((p :addr) (size :u64))
  (if (= p 0)
      (alloc-take size 16 0)
      (let ((o (alloc-own p)))
        (declare (type (unsigned-byte 32) o))
        (cond ((= o 1) (alloc-resize p (if (= size 0) 1 size)))
              ((= o 3) 0)
              (t (hook-original cpu) 0)))))

(defhook alloc-free "free"
  :family alloc :ret :void :args ((p :addr))
  (alloc-free-or-own cpu p))
(defhook alloc-delete "_ZdaPv"
  :family alloc :ret :void :args ((p :addr))
  (alloc-free-or-own cpu p))

(defhook alloc-delete "_ZdaPvRKSt9nothrow_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdaPvSt11align_val_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdaPvSt11align_val_tRKSt9nothrow_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdaPvm"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdaPvmSt11align_val_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPv"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPvRKSt9nothrow_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPvSt11align_val_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPvSt11align_val_tRKSt9nothrow_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPvm"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-delete "_ZdlPvmSt11align_val_t"
  :family alloc :ret :void :args ((p :addr)))

(defhook alloc-aligned "aligned_alloc"
  :family alloc :ret :addr :args ((align :u64) (size :u64))
  (if (pow2-p align) (alloc-take size align 0) 0))

(defhook alloc-aligned "memalign"
  :family alloc :ret :addr :args ((align :u64) (size :u64)))

(defhook alloc-posix-memalign "posix_memalign"
  :family alloc :ret :i32 :args ((out :addr) (align :u64) (size :u64))
  (if (or (not (pow2-p align)) (/= (logand align 7) 0))
      +alloc-einval+
      (let ((p (alloc-take size align 0)))
        (declare (type (unsigned-byte 64) p))
        (if (= p 0) +alloc-enomem+ (progn (ww64 out p) 0)))))

(defhook alloc-strdup "strdup"
  :family alloc :ret :addr :args ((s :addr))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (loop while (/= (wr8 (+ s n)) 0) do (setq n (+ n 1)))
    (let ((p (alloc-take (+ n 1) 16 0)))
      (declare (type (unsigned-byte 64) p))
      (when (/= p 0) (alloc-copy p s (+ n 1)))
      p)))

(defhook alloc-strndup "strndup"
  :family alloc :ret :addr :args ((s :addr) (max :u64))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (loop while (and (< n max) (/= (wr8 (+ s n)) 0)) do (setq n (+ n 1)))
    (let ((p (alloc-take (+ n 1) 16 0)))
      (declare (type (unsigned-byte 64) p))
      (when (/= p 0) (alloc-copy p s n) (ww8 (+ p n) 0))
      p)))

;;; ---- the SDK heap's, for a block of malloc's --------------------------------------------------------------------
;;; A game whose malloc is its nn::mem::StandardAllocator's hands the
;;; allocator a block that malloc gave, which the heap never saw. These take
;;; a live block as the allocator's, and give any other pointer to their own
;;; code. The results are the heap's: a size, or 0 and an errno.

(defhook alloc-std-size "_ZN2nn7nlibsdk4heap11CentralHeap12GetAllocSizeEPKv"
  :family alloc :ret :u64 :args ((heap :addr) (p :addr))
  (if (= (alloc-own p) 1) (alloc-usable p) (progn (hook-original cpu) 0)))

(defhook alloc-std-size "_ZN2nn7nlibsdk4heap12TlsHeapCache21GetAllocSizeFuncMode0EPS2_PKv"
  :family alloc :ret :u64 :args ((cache :addr) (p :addr)))

(defhook alloc-std-size "_ZN2nn7nlibsdk4heap12TlsHeapCache22GetAllocSizeFunc_Mode0EPS2_PKv"
  :family alloc :ret :u64 :args ((cache :addr) (p :addr)))

(defhook alloc-std-size "_ZNK2nn3mem17StandardAllocator9GetSizeOfEPKv"
  :family alloc :ret :u64 :args ((self :addr) (p :addr)))

(defhook alloc-heap-free "_ZN2nn7nlibsdk4heap11CentralHeap4FreeEPv"
  :family alloc :ret :i32 :args ((heap :addr) (p :addr))
  (if (= (alloc-own p) 1) (progn (alloc-give p) 0) (progn (hook-original cpu) 0)))

(defhook alloc-heap-free "_ZN2nn7nlibsdk4heap12TlsHeapCache13FreeFuncMode0I*EEiPS2_Pv"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr))
  :pattern 1)

(defhook alloc-heap-free "_ZN2nn7nlibsdk4heap12TlsHeapCache14FreeFunc_Mode0I*EEiPS2_Pv"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr))
  :pattern 1)

(defhook alloc-heap-free-size "_ZN2nn7nlibsdk4heap11CentralHeap12FreeWithSizeEPvm"
  :family alloc :ret :i32 :args ((heap :addr) (p :addr) (size :u64))
  (if (= (alloc-own p) 1) (progn (alloc-give p) 0) (progn (hook-original cpu) 0)))

(defhook alloc-heap-free-size "_ZN2nn7nlibsdk4heap12TlsHeapCache17FreeFuncSizeMode0I*EEiPS2_Pvm"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64))
  :pattern 1)

(defhook alloc-heap-free-size "_ZN2nn7nlibsdk4heap12TlsHeapCache18FreeFuncSize_Mode0I*EEiPS2_Pvm"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64))
  :pattern 1)

;; the block resized at *OUT: 0, or ENOMEM with *OUT 0 and the block kept; a
;; size of 0 is EINVAL and one with its top bit set ENOMEM, *OUT untouched
(defhook alloc-heap-realloc "_ZN2nn7nlibsdk4heap11CentralHeap7ReallocEPvmPS3_"
  :family alloc :ret :i32 :args ((heap :addr) (p :addr) (size :u64) (out :addr))
  (cond ((/= (alloc-own p) 1) (hook-original cpu) 0)
        ((= size 0) +alloc-einval+)
        ((/= (ash size -63) 0) +alloc-enomem+)
        (t (let ((r (alloc-resize p size)))
             (declare (type (unsigned-byte 64) r))
             (ww64 out r)
             (if (= r 0) +alloc-enomem+ 0)))))

(defhook alloc-heap-realloc "_ZN2nn7nlibsdk4heap12TlsHeapCache16ReallocFuncMode0I*EEiPS2_PvmPS8_"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64) (out :addr))
  :pattern 1)

(defhook alloc-heap-realloc "_ZN2nn7nlibsdk4heap12TlsHeapCache17ReallocFunc_Mode0I*EEiPS2_PvmPS8_"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64) (out :addr))
  :pattern 1)

;; a shrink in place: 0 when SIZE fits in the block, EINVAL when not
(defhook alloc-heap-shrink "_ZN2nn7nlibsdk4heap11CentralHeap6ShrinkEPvm"
  :family alloc :ret :i32 :args ((heap :addr) (p :addr) (size :u64))
  (cond ((/= (alloc-own p) 1) (hook-original cpu) 0)
        ((/= (ash size -63) 0) +alloc-enomem+)
        ((<= size (alloc-usable p)) 0)
        (t +alloc-einval+)))

(defhook alloc-heap-shrink "_ZN2nn7nlibsdk4heap12TlsHeapCache15ShrinkFuncMode0EPS2_Pvm"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64)))

(defhook alloc-heap-shrink "_ZN2nn7nlibsdk4heap12TlsHeapCache15ShrinkFuncMode0I*EEiPS2_Pvm"
  :family alloc :ret :i32 :args ((cache :addr) (p :addr) (size :u64))
  :pattern 1)

(defhook alloc-vector-free "_ZNSt3__113__vector_baseI*NS_9allocatorI*EEED1Ev"
  :family alloc :ret :void :args ((self :addr))
  :pattern 1 :check alloc-vector-shape
  (when (/= self 0)
    (alloc-free-or-own cpu (wr64 self))))

(defhook alloc-vector-free "_ZNSt3__113__vector_baseI*NS_9allocatorI*EEED2Ev"
  :family alloc :ret :void :args ((self :addr))
  :pattern 1 :check alloc-vector-shape)

(defhook alloc-new "_Znam"
  :family alloc :ret :addr :args ((size :u64)) :check alloc-new-shape
  (alloc-take size 16 0))

(defhook alloc-new "_Znwm"
  :family alloc :ret :addr :args ((size :u64)) :check alloc-new-shape)

(defhook alloc-new-nothrow "_ZnamRKSt9nothrow_t"
  :family alloc :ret :addr :args ((size :u64) (tag :addr)) :check alloc-new-shape
  (alloc-take size 16 0))

(defhook alloc-new-nothrow "_ZnwmRKSt9nothrow_t"
  :family alloc :ret :addr :args ((size :u64) (tag :addr)) :check alloc-new-shape)

(defhook alloc-new-aligned "_ZnamSt11align_val_t"
  :family alloc :ret :addr :args ((size :u64) (align :u64)) :check alloc-new-shape
  (if (pow2-p align) (alloc-take size align 0) 0))

(defhook alloc-new-aligned "_ZnwmSt11align_val_t"
  :family alloc :ret :addr :args ((size :u64) (align :u64)) :check alloc-new-shape)

(defhook alloc-new-aligned-nothrow "_ZnamSt11align_val_tRKSt9nothrow_t"
  :family alloc :ret :addr :args ((size :u64) (align :u64) (tag :addr)) :check alloc-new-shape
  (if (pow2-p align) (alloc-take size align 0) 0))

(defhook alloc-new-aligned-nothrow "_ZnwmSt11align_val_tRKSt9nothrow_t"
  :family alloc :ret :addr :args ((size :u64) (align :u64) (tag :addr)) :check alloc-new-shape)

;;; ---- std::vector, operator new beside copied delete, and game allocator detection ---------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun alloc-fnv-const (s)
    (let ((h #xCBF29CE484222325))
      (loop for c across s do (setq h (ldb (byte 64 0) (* (logxor h (char-code c)) #x100000001B3))))
      h)))

(defmacro alloc-cstr-eq-p (addr text)
  "T when NUL-terminated guest string at ADDR equals compile-time string TEXT"
  (let ((g (gensym "A")))
    `(let ((,g ,addr))
       (declare (type (unsigned-byte 64) ,g))
       (and ,@(loop for c across text for i from 0 collect `(= (wr8 (+ ,g ,i)) ,(char-code c)))
            (= (wr8 (+ ,g ,(length text))) 0)))))

(defun alloc-sym-hash (a)
  "FNV-1a 64 of the NUL-terminated guest string at A (at most 256 bytes); length in *ALLOC-SYM-LEN*"
  (declare (type (unsigned-byte 64) a))
  (let ((h #xCBF29CE484222325) (n 0))
    (declare (type (unsigned-byte 64) h n))
    (loop while (and (< n 256) (/= (wr8 (+ a n)) 0))
          do (setq h (wrap 64 (* (logxor h (wr8 (+ a n))) #x100000001B3)) n (+ n 1)))
    (setq *alloc-sym-len* n)
    h))

(defun alloc-sym-kind (na)
  "classify dynamic symbol name at NA: 1..4 kept-check mallocs, 5..9 other C allocs, 10..17 operator new,
   20..31 operator delete, 0 otherwise"
  (declare (type (unsigned-byte 64) na))
  (let ((h (alloc-sym-hash na)) (n *alloc-sym-len*))
    (declare (type (unsigned-byte 64) h n))
    (cond ((and (= h #.(alloc-fnv-const "malloc")) (= n 6) (alloc-cstr-eq-p na "malloc")) 1)
          ((and (= h #.(alloc-fnv-const "calloc")) (= n 6) (alloc-cstr-eq-p na "calloc")) 2)
          ((and (= h #.(alloc-fnv-const "realloc")) (= n 7) (alloc-cstr-eq-p na "realloc")) 3)
          ((and (= h #.(alloc-fnv-const "aligned_alloc")) (= n 13) (alloc-cstr-eq-p na "aligned_alloc")) 4)
          ((and (= h #.(alloc-fnv-const "free")) (= n 4) (alloc-cstr-eq-p na "free")) 5)
          ((and (= h #.(alloc-fnv-const "memalign")) (= n 8) (alloc-cstr-eq-p na "memalign")) 6)
          ((and (= h #.(alloc-fnv-const "posix_memalign")) (= n 14) (alloc-cstr-eq-p na "posix_memalign")) 7)
          ((and (= h #.(alloc-fnv-const "strdup")) (= n 6) (alloc-cstr-eq-p na "strdup")) 8)
          ((and (= h #.(alloc-fnv-const "strndup")) (= n 7) (alloc-cstr-eq-p na "strndup")) 9)
          ((and (= h #.(alloc-fnv-const "_Znwm")) (= n 5) (alloc-cstr-eq-p na "_Znwm")) 10)
          ((and (= h #.(alloc-fnv-const "_Znam")) (= n 5) (alloc-cstr-eq-p na "_Znam")) 11)
          ((and (= h #.(alloc-fnv-const "_ZnwmSt11align_val_t")) (= n 20)
                (alloc-cstr-eq-p na "_ZnwmSt11align_val_t")) 12)
          ((and (= h #.(alloc-fnv-const "_ZnamSt11align_val_t")) (= n 20)
                (alloc-cstr-eq-p na "_ZnamSt11align_val_t")) 13)
          ((and (= h #.(alloc-fnv-const "_ZnwmRKSt9nothrow_t")) (= n 20)
                (alloc-cstr-eq-p na "_ZnwmRKSt9nothrow_t")) 14)
          ((and (= h #.(alloc-fnv-const "_ZnamRKSt9nothrow_t")) (= n 20)
                (alloc-cstr-eq-p na "_ZnamRKSt9nothrow_t")) 15)
          ((and (= h #.(alloc-fnv-const "_ZnwmSt11align_val_tRKSt9nothrow_t")) (= n 35)
                (alloc-cstr-eq-p na "_ZnwmSt11align_val_tRKSt9nothrow_t")) 16)
          ((and (= h #.(alloc-fnv-const "_ZnamSt11align_val_tRKSt9nothrow_t")) (= n 35)
                (alloc-cstr-eq-p na "_ZnamSt11align_val_tRKSt9nothrow_t")) 17)
          ((and (= h #.(alloc-fnv-const "_ZdlPv")) (= n 6) (alloc-cstr-eq-p na "_ZdlPv")) 20)
          ((and (= h #.(alloc-fnv-const "_ZdaPv")) (= n 6) (alloc-cstr-eq-p na "_ZdaPv")) 21)
          ((and (= h #.(alloc-fnv-const "_ZdlPvm")) (= n 7) (alloc-cstr-eq-p na "_ZdlPvm")) 22)
          ((and (= h #.(alloc-fnv-const "_ZdaPvm")) (= n 7) (alloc-cstr-eq-p na "_ZdaPvm")) 23)
          ((and (= h #.(alloc-fnv-const "_ZdlPvRKSt9nothrow_t")) (= n 21)
                (alloc-cstr-eq-p na "_ZdlPvRKSt9nothrow_t")) 24)
          ((and (= h #.(alloc-fnv-const "_ZdaPvRKSt9nothrow_t")) (= n 21)
                (alloc-cstr-eq-p na "_ZdaPvRKSt9nothrow_t")) 25)
          ((and (= h #.(alloc-fnv-const "_ZdlPvSt11align_val_t")) (= n 21)
                (alloc-cstr-eq-p na "_ZdlPvSt11align_val_t")) 26)
          ((and (= h #.(alloc-fnv-const "_ZdaPvSt11align_val_t")) (= n 21)
                (alloc-cstr-eq-p na "_ZdaPvSt11align_val_t")) 27)
          ((and (= h #.(alloc-fnv-const "_ZdlPvmSt11align_val_t")) (= n 22)
                (alloc-cstr-eq-p na "_ZdlPvmSt11align_val_t")) 28)
          ((and (= h #.(alloc-fnv-const "_ZdaPvmSt11align_val_t")) (= n 22)
                (alloc-cstr-eq-p na "_ZdaPvmSt11align_val_t")) 29)
          ((and (= h #.(alloc-fnv-const "_ZdlPvSt11align_val_tRKSt9nothrow_t")) (= n 36)
                (alloc-cstr-eq-p na "_ZdlPvSt11align_val_tRKSt9nothrow_t")) 30)
          ((and (= h #.(alloc-fnv-const "_ZdaPvSt11align_val_tRKSt9nothrow_t")) (= n 36)
                (alloc-cstr-eq-p na "_ZdaPvSt11align_val_tRKSt9nothrow_t")) 31)
          (t 0))))

(defun alloc-in-module-p (a size)
  "T when [A, A + SIZE) lies inside a loaded module's image (in_module)"
  (declare (type (unsigned-byte 64) a size))
  (dotimes (m *mod-count* nil)
    (let ((base (aref *mod-base* m)) (msize (aref *mod-size* m)))
      (declare (type (unsigned-byte 64) base msize))
      (when (and (>= a base) (<= size msize) (<= (- a base) (- msize size)))
        (return t)))))

;; target of branch W at A whose signed offset in instructions is BITS bits from bit AT (670c15c5f: sext, no signed shifts)
(defmacro alloc-branch-to (a w at bits)
  `(wrap 64 (+ ,a (* (sext ,bits (ldb (byte ,bits ,at) ,w)) 4))))

(defun alloc-adrp-page (pc w)
  "4 KiB page adrp W at PC names (670c15c5f: sext, no signed shifts)"
  (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) w))
  (wrap 64 (+ (logand pc (lognot #xFFF))
              (* (sext 21 (logior (ash (ldb (byte 19 5) w) 2) (ldb (byte 2 29) w))) 4096))))

(defmacro alloc-find-exact-macro (text)
  `(block alloc-find-exact
     (let ((nlen ,(length text)))
       (declare (type (unsigned-byte 32) nlen))
       (dotimes (m *mod-count* 0)
         (let ((base (aref *mod-base* m)) (strsz (aref *mod-strsz* m)))
           (declare (type (unsigned-byte 64) base strsz))
           (dotimes (i (aref *mod-nsyms* m))
             (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
                    (info (wr8 (+ s 4)))
                    (shndx (ash (wr32 (+ s 4)) -16))
                    (nidx (wr32 s))
                    (val (wr64 (+ s 8))))
               (declare (type (unsigned-byte 64) s val) (type (unsigned-byte 32) info shndx nidx))
               (when (and (/= shndx 0) (/= shndx #xFFF2) (/= (logand info 15) 4)
                          (or (= (ash info -4) 1) (= (ash info -4) 2))
                          (/= val 0) (/= nidx 0) (<= (+ nidx nlen 1) strsz))
                 (let ((na (+ base (aref *mod-strtab* m) nidx)))
                   (declare (type (unsigned-byte 64) na))
                   (when (alloc-cstr-eq-p na ,text)
                     (return-from alloc-find-exact (+ base val))))))))))))

(defun alloc-calls-delete-p (target)
  "T when TARGET is _ZdlPv/_ZdlPvm or a PLT stub (adrp x16; ldr x17, [x16, #off]; add; br x17) to one"
  (declare (type (unsigned-byte 64) target))
  (let ((z1 (alloc-find-exact-macro "_ZdlPv"))
        (z2 (alloc-find-exact-macro "_ZdlPvm")))
    (declare (type (unsigned-byte 64) z1 z2))
    (when (or (and (/= z1 0) (= target z1)) (and (/= z2 0) (= target z2)))
      (return-from alloc-calls-delete-p t))
    (when (not (alloc-in-module-p target 16))
      (return-from alloc-calls-delete-p nil))
    (let ((w0 (wr32 target)) (w1 (wr32 (+ target 4))) (w3 (wr32 (+ target 12))))
      (declare (type (unsigned-byte 32) w0 w1 w3))
      (when (or (/= (logand w0 #x9F00001F) #x90000010)
                (/= (logand w1 #xFFC003FF) #xF9400211)
                (/= w3 #xD61F0220))
        (return-from alloc-calls-delete-p nil))
      (let ((got (wrap 64 (+ (alloc-adrp-page target w0) (ash (ldb (byte 12 10) w1) 3)))))
        (declare (type (unsigned-byte 64) got))
        (when (not (alloc-in-module-p got 8))
          (return-from alloc-calls-delete-p nil))
        (let ((to (wr64 got)))
          (declare (type (unsigned-byte 64) to))
          (or (and (/= z1 0) (= to z1)) (and (/= z2 0) (= to z2))))))))

(defun alloc-vector-shape (addr)
  "T when ADDR is a std::vector destructor with no loop calling operator delete once (alloc_vector_shape)"
  (declare (type (unsigned-byte 64) addr))
  (when (not (alloc-in-module-p addr 4))
    (return-from alloc-vector-shape nil))
  (let ((a addr) (limit (+ addr (* 64 4))) (furthest addr) (deletes 0))
    (declare (type (unsigned-byte 64) a limit furthest) (type (unsigned-byte 32) deletes))
    (loop while (and (< a limit) (alloc-in-module-p a 4)) do
      (let ((w (wr32 a)) (ends 0))
        (declare (type (unsigned-byte 32) w ends))
        (cond ((= (logand w #x7C000000) #x14000000) ; b, bl
               (let ((to (alloc-branch-to a w 0 26)) (link (logbitp 31 w)))
                 (declare (type (unsigned-byte 64) to))
                 (cond ((alloc-calls-delete-p to) (setq deletes (+ deletes 1)))
                       ((or link (<= to a)) (return-from alloc-vector-shape nil))
                       ((> to furthest) (setq furthest to)))
                 (unless link (setq ends 1))))
              ((or (= (logand w #xFF000010) #x54000000) (= (logand w #x7E000000) #x34000000)) ; b.cond, cbz, cbnz
               (let ((to (alloc-branch-to a w 5 19)))
                 (declare (type (unsigned-byte 64) to))
                 (when (<= to a) (return-from alloc-vector-shape nil))
                 (when (> to furthest) (setq furthest to))))
              ((= (logand w #x7E000000) #x36000000) ; tbz, tbnz
               (let ((to (alloc-branch-to a w 5 14)))
                 (declare (type (unsigned-byte 64) to))
                 (when (<= to a) (return-from alloc-vector-shape nil))
                 (when (> to furthest) (setq furthest to))))
              ((= (logand w #xFFFFFC1F) #xD65F0000) ; ret
               (setq ends 1))
              ((or (= (logand w #xFE000000) #xD6000000) (= (logand w #xFF000000) #xD4000000))
               (return-from alloc-vector-shape nil)))
        (when (and (= ends 1) (>= a furthest))
          (return-from alloc-vector-shape (= deletes 1))))
      (setq a (+ a 4))))
  nil)

(defun alloc-written-mask (w)
  "bitmask of general registers X0..X30 written by A64 instruction W (written)"
  (declare (type (unsigned-byte 32) w))
  (cond ((= (logand w #x3A400000) #x28400000)
         (logior (ash 1 (logand w 31)) (ash 1 (logand (ash w -10) 31))))
        ((or (= (logand w #x3BC00000) #x39000000) (= (logand w #x3A400000) #x28000000)) 0)
        ((= (logand w #x1C000000) #x14000000)
         (cond ((or (= (logand w #xFC000000) #x94000000) (= (logand w #xFFFFFC1F) #xD63F0000)) (ash 1 30))
               ((= (logand w #xFFF00000) #xD5300000) (ash 1 (logand w 31)))
               (t 0)))
        (t (ash 1 (logand w 31)))))

(defun alloc-made-step (pc w)
  "advance adrp/add/ldr address tracker *ALLOC-MADE-* on instruction W at PC -> loaded guest address, or 0"
  (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) w))
  (let ((d (logand w 31)) (n (ldb (byte 5 5) w)))
    (declare (type (unsigned-byte 32) d n))
    (cond ((= (logand w #x9F000000) #x90000000) ; adrp
           (setf (aref *alloc-made-at* d) (alloc-adrp-page pc w))
           (setq *alloc-made-known* (logior *alloc-made-known* (ash 1 d)))
           0)
          ((= (logand w #xFFC00000) #x91000000) ; add xd, xn, #imm12
           (if (and (/= n 31) (logbitp n *alloc-made-known*))
               (progn (setf (aref *alloc-made-at* d) (wrap 64 (+ (aref *alloc-made-at* n) (ldb (byte 12 10) w))))
                      (setq *alloc-made-known* (logior *alloc-made-known* (ash 1 d))))
               (setq *alloc-made-known* (logand *alloc-made-known* (lognot (ash 1 d)))))
           0)
          ((or (= (logand w #xFFC00000) #xF9400000)
               (= (logand w #xFFC00000) #xB9400000)
               (= (logand w #xFFC00000) #xB9800000))
           (let ((a (if (and (/= n 31) (logbitp n *alloc-made-known*))
                        (wrap 64 (+ (aref *alloc-made-at* n)
                                    (* (ldb (byte 12 10) w) (if (= (ash w -30) 3) 8 4))))
                        0)))
             (declare (type (unsigned-byte 64) a))
             (setq *alloc-made-known* (logand *alloc-made-known* (lognot (ash 1 d))))
             a))
          (t
           (setq *alloc-made-known* (logand *alloc-made-known* (lognot (alloc-written-mask w))))
           0))))

(defun alloc-delete-loads (entry sig-off)
  "collect up to +ALLOC-COPY-LOADS+ guest load addresses from operator delete at ENTRY into *ALLOC-SIGS* at SIG-OFF;
   sets *ALLOC-DEL-END* and *ALLOC-DEL-LOOKUP* -> count of addresses"
  (declare (type (unsigned-byte 64) entry) (type (unsigned-byte 32) sig-off))
  (setq *alloc-made-known* 0 *alloc-del-end* 0 *alloc-del-lookup* 0)
  (let ((l-block 1) (l-offset 0) (pc entry) (n 0) (np 0) (followed 0) (i 0))
    (declare (type (unsigned-byte 32) l-block l-offset n np followed i) (type (unsigned-byte 64) pc))
    (loop while (and (< i +alloc-copy-walk+) (alloc-in-module-p pc 4)) do
      (let ((w (wr32 pc)) (step t))
        (declare (type (unsigned-byte 32) w))
        (cond ((= (logand w #xFC000000) #x14000000) ; b
               (when (= *alloc-del-end* 0) (setq *alloc-del-end* (+ pc 4)))
               (when (or (/= n 0) (/= followed 0)) (return))
               (setq followed 1 pc (alloc-branch-to pc w 0 26) *alloc-made-known* 0 step nil))
              ((= (logand w #xFE000000) #xD6000000) ; br, blr, ret
               (if (and (= (logand (ash w -21) 15) 2) (= n 0) (> np 0))
                   (progn (setq np (- np 1) pc (aref *alloc-pending* np) step nil))
                   (return)))
              ((= (logand w #xFC000000) #x94000000) ; bl
               (return)))
        (when step
          (cond ((or (= (logand w #x7E000000) #x34000000) (= (logand w #xFF000010) #x54000000))
                 (setf (aref *alloc-pending* np) (alloc-branch-to pc w 5 19))
                 (setq np (+ np 1)))
                ((= (logand w #x7E000000) #x36000000)
                 (setf (aref *alloc-pending* np) (alloc-branch-to pc w 5 14))
                 (setq np (+ np 1))))
          ;; lookup_step
          (let* ((rn (ldb (byte 5 5) w)) (rk (ldb (byte 5 16) w)) (to (alloc-written-mask w))
                 (hit (and (= (logand w #xFFE00C00) #xF8600800) (logbitp rk l-offset)))
                 (nb 0) (no 0))
            (declare (type (unsigned-byte 32) rn rk to nb no))
            (cond ((= (logand w #xFFE0FFE0) #xAA0003E0)
                   (setq nb (if (logbitp rk l-block) 1 0) no (if (logbitp rk l-offset) 1 0)))
                  ((= (logand w #xFF20FC00) #xCB000000)
                   (setq no (if (logbitp rn l-block) 1 0)))
                  ((or (= (logand w #xFFC00000) #xD3400000) (= (logand w #xFF800000) #x92000000))
                   (setq no (if (logbitp rn l-offset) 1 0))))
            (setq l-block (logior (logand l-block (lognot to)) (if (/= nb 0) to 0))
                  l-offset (logior (logand l-offset (lognot to)) (if (/= no 0) to 0)))
            (when hit (setq *alloc-del-lookup* 1)))
          (let ((a (alloc-made-step pc w)) (k 0))
            (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) k))
            (when (/= a 0)
              (loop while (and (< k n) (/= (aref *alloc-sigs* (+ sig-off k)) a)) do (setq k (+ k 1)))
              (when (and (= k n) (< n +alloc-copy-loads+))
                (setf (aref *alloc-sigs* (+ sig-off n)) a)
                (setq n (+ n 1)))))
          (setq pc (+ pc 4) i (+ i 1)))))
    (when (= *alloc-del-end* 0) (setq *alloc-del-end* pc))
    n))

(defun alloc-delete-copies (lo hi sig-off n nskip)
  "count places in [LO, HI) outside *ALLOC-SKIP-* loading all N addresses at *ALLOC-SIGS*[SIG-OFF]
   within +ALLOC-COPY-WINDOW+ instructions; sets *ALLOC-COPY-FIRST* -> count"
  (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 32) sig-off n nskip))
  (setq *alloc-made-known* 0 *alloc-copy-first* 0)
  (dotimes (k +alloc-copy-loads+) (setf (aref *alloc-seen* k) 0))
  (let ((count 0) (pc lo))
    (declare (type (unsigned-byte 32) count) (type (unsigned-byte 64) pc))
    (loop while (<= (+ pc 4) hi) do
      (let ((a (alloc-made-step pc (wr32 pc)))
            (at (+ (ash (- pc lo) -2) 1)))
        (declare (type (unsigned-byte 64) a at))
        (when (/= a 0)
          (let ((k 0))
            (declare (type (unsigned-byte 32) k))
            (loop while (and (< k n) (/= (aref *alloc-sigs* (+ sig-off k)) a)) do (setq k (+ k 1)))
            (when (< k n)
              (setf (aref *alloc-seen* k) at)
              (let ((all 1))
                (declare (type (unsigned-byte 32) all))
                (dotimes (j n)
                  (let ((s (aref *alloc-seen* j)))
                    (declare (type (unsigned-byte 64) s))
                    (when (or (= s 0) (>= (- at s) +alloc-copy-window+)) (setq all 0))))
                (when (= all 1)
                  (dotimes (j +alloc-copy-loads+) (setf (aref *alloc-seen* j) 0))
                  (let ((skipped 0))
                    (declare (type (unsigned-byte 32) skipped))
                    (dotimes (j nskip)
                      (when (and (>= pc (aref *alloc-skip-lo* j)) (< pc (aref *alloc-skip-hi* j)))
                        (setq skipped 1)))
                    (when (= skipped 0)
                      (when (= count 0) (setq *alloc-copy-first* pc))
                      (setq count (+ count 1))))))))))
      (setq pc (+ pc 4)))
    count))

(defun alloc-same-loads-p (off-a na off-b nb)
  (declare (type (unsigned-byte 32) off-a na off-b nb))
  (when (/= na nb) (return-from alloc-same-loads-p nil))
  (dotimes (i na t)
    (let ((x (aref *alloc-sigs* (+ off-a i))) (hit nil))
      (declare (type (unsigned-byte 64) x))
      (dotimes (k nb)
        (when (= (aref *alloc-sigs* (+ off-b k)) x) (setq hit t) (return)))
      (unless hit (return-from alloc-same-loads-p nil)))))

(defun alloc-load64 (w)
  "register loaded by 64-bit ldr/ldraa/ldrab W, or -1; sets *ALLOC-LD-N* and *ALLOC-LD-IMM*"
  (declare (type (unsigned-byte 32) w))
  (cond ((= (logand w #xFFC00000) #xF9400000)
         (setq *alloc-ld-n* (ldb (byte 5 5) w) *alloc-ld-imm* (* (ldb (byte 12 10) w) 8))
         (ldb (byte 5 0) w))
        ((= (logand w #xFF200400) #xF8200400)
         (setq *alloc-ld-n* (ldb (byte 5 5) w)
               *alloc-ld-imm* (logior (ldb (byte 9 12) w) (ash (ldb (byte 1 22) w) 9)))
         (ldb (byte 5 0) w))
        (t -1)))

(defun alloc-branch-reg (w)
  "register of indirect branch/call W (br, blr, authenticated forms), or -1"
  (declare (type (unsigned-byte 32) w))
  (if (or (= (logand w #xFFDFFC1F) #xD61F0000) (= (logand w #xFEDFF800) #xD61F0800))
      (ldb (byte 5 5) w)
      -1))

(defun alloc-walk-ends-p (w a end b)
  "T when instruction W at A ends the walk of a function before END (walk_ends)"
  (declare (type (unsigned-byte 32) w) (type (unsigned-byte 64) a end) (type (signed-byte 32) b))
  (cond ((= (logand w #xFC000000) #x14000000)
         (let ((to (alloc-branch-to a w 0 26)))
           (declare (type (unsigned-byte 64) to))
           (when (and (> to a) (< to end))
             (when (> to *alloc-walk-furthest*) (setq *alloc-walk-furthest* to))
             (return-from alloc-walk-ends-p nil))))
        ((or (= (logand w #xFF000010) #x54000000) (= (logand w #x7E000000) #x34000000))
         (let ((to (alloc-branch-to a w 5 19)))
           (declare (type (unsigned-byte 64) to))
           (when (> to *alloc-walk-furthest*) (setq *alloc-walk-furthest* to))
           (return-from alloc-walk-ends-p nil)))
        ((= (logand w #x7E000000) #x36000000)
         (let ((to (alloc-branch-to a w 5 14)))
           (declare (type (unsigned-byte 64) to))
           (when (> to *alloc-walk-furthest*) (setq *alloc-walk-furthest* to))
           (return-from alloc-walk-ends-p nil)))
        ((and (/= (logand w #xFFFFFC1F) #xD65F0000) (/= (logand w #xFFFFFBFF) #xD65F0BFF)
              (or (< b 0) (/= (logand (ash w -21) 1) 0)))
         (return-from alloc-walk-ends-p nil)))
  (>= a *alloc-walk-furthest*))

(defun alloc-object-call-impl (addr size by-block depth)
  "T when function at ADDR (SIZE bytes, 0 unknown) calls through an object's vtable, directly or through
   a tail call up to DEPTH hops; BY-BLOCK: only on an object from a call given x0 (object_call, da73815b8)"
  (declare (type (unsigned-byte 64) addr size) (type (unsigned-byte 32) by-block depth))
  (let* ((rbase (* depth 32))
         (vbase (* depth +alloc-walk-values+))
         (made 32)
         (end (+ addr (if (and (/= size 0) (< size (* +alloc-scan+ 4))) size (* +alloc-scan+ 4))))
         (a addr))
    (declare (type (unsigned-byte 32) rbase vbase made) (type (unsigned-byte 64) end a))
    (dotimes (i +alloc-walk-values+)
      (setf (aref *alloc-val-obj* (+ vbase i)) 0
            (aref *alloc-val-tbl* (+ vbase i)) 0
            (aref *alloc-val-ask* (+ vbase i)) 0))
    (dotimes (k 31) (setf (aref *alloc-val-reg* (+ rbase k)) (+ k 1)))
    (setf (aref *alloc-val-reg* (+ rbase 31)) 0)
    (setq *alloc-walk-furthest* addr)
    (loop while (and (< a end) (alloc-in-module-p a 4)) do
      (let* ((w (wr32 a)) (gone (alloc-written-mask w)) (b (alloc-branch-reg w)) (lt (alloc-load64 w))
             (n *alloc-ld-n*) (imm *alloc-ld-imm*))
        (declare (type (unsigned-byte 32) w gone n imm) (type (signed-byte 32) b lt))
        (when (>= b 0)
          (let ((tbl (aref *alloc-val-tbl* (+ vbase (aref *alloc-val-reg* (+ rbase b))))))
            (declare (type (unsigned-byte 32) tbl))
            (when (/= tbl 0)
              (let ((obj (aref *alloc-val-obj* (+ vbase tbl))))
                (declare (type (unsigned-byte 32) obj))
                (when (and (/= obj 0) (= (aref *alloc-val-reg* rbase) obj)
                           (or (= by-block 0) (/= (aref *alloc-val-ask* (+ vbase obj)) 0)))
                  (return-from alloc-object-call-impl t))))))
        (when (= (logand w #xFC000000) #x14000000) ; b: tail call outside this function
          (let ((to (alloc-branch-to a w 0 26))
                (saved-furthest *alloc-walk-furthest*))
            (declare (type (unsigned-byte 64) to saved-furthest))
            (when (and (or (< to addr) (>= to end)) (> depth 0)
                       (or (= by-block 0) (= (aref *alloc-val-reg* rbase) 1))
                       (alloc-in-module-p to 4))
              (let ((hit (alloc-object-call-impl to 0 by-block (- depth 1))))
                (setq *alloc-walk-furthest* saved-furthest)
                (when hit (return-from alloc-object-call-impl t))))))
        (cond ((or (= (logand w #xFC000000) #x94000000) (and (>= b 0) (/= (logand (ash w -21) 1) 0)))
               (let ((given 0) (nv (if (< made +alloc-walk-values+) made 0)))
                 (declare (type (unsigned-byte 8) given) (type (unsigned-byte 32) nv))
                 (when (< made +alloc-walk-values+) (setq made (+ made 1)))
                 (loop for r from 1 below 8 do
                   (when (= (aref *alloc-val-reg* (+ rbase r)) 1) (setq given 1)))
                 (dotimes (r 19) (setf (aref *alloc-val-reg* (+ rbase r)) 0))
                 (setf (aref *alloc-val-reg* (+ rbase 30)) 0
                       (aref *alloc-val-reg* rbase) nv
                       (aref *alloc-val-ask* (+ vbase nv)) given)))
              ((= (logand w #xFFE0FFE0) #xAA0003E0) ; mov xd, xm
               (let ((rm (ldb (byte 5 16) w)))
                 (declare (type (unsigned-byte 32) rm))
                 (setf (aref *alloc-val-reg* (+ rbase (logand w 31)))
                       (if (= rm 31) 0 (aref *alloc-val-reg* (+ rbase rm))))))
              ((and (>= lt 0) (/= lt 31) (/= n 31))
               (let ((base (aref *alloc-val-reg* (+ rbase n)))
                     (to (if (< made +alloc-walk-values+) made 0)))
                 (declare (type (unsigned-byte 32) base to))
                 (when (< made +alloc-walk-values+) (setq made (+ made 1)))
                 (setf (aref *alloc-val-obj* (+ vbase to)) (if (= imm 0) base 0)
                       (aref *alloc-val-tbl* (+ vbase to))
                       (if (and (/= base 0) (/= (aref *alloc-val-obj* (+ vbase base)) 0)) base 0)
                       (aref *alloc-val-reg* (+ rbase lt)) to)))
              (t
               (dotimes (r 31)
                 (when (logbitp r gone)
                   (let ((nv (if (< made +alloc-walk-values+) made 0)))
                     (declare (type (unsigned-byte 32) nv))
                     (when (< made +alloc-walk-values+) (setq made (+ made 1)))
                     (setf (aref *alloc-val-reg* (+ rbase r)) nv))))))
        (when (or (>= made +alloc-walk-values+) (alloc-walk-ends-p w a end b))
          (return)))
      (setq a (+ a 4))))
  nil)

(defun alloc-object-call (addr size)
  "T when function at ADDR (SIZE bytes, 0 unknown) calls through an object's vtable (alloc_object_call)"
  (declare (type (unsigned-byte 64) addr size))
  (alloc-object-call-impl addr size 0 +alloc-tail-depth+))

(defun alloc-heap-by-block (m)
  "T when module M has an operator new making a virtual call and an operator delete asking for its heap
   by the block; sets *ALLOC-FRESH-KIND*, *ALLOC-FRESH-AT* and *ALLOC-BY-BLOCK*"
  (declare (type (unsigned-byte 32) m))
  (setq *alloc-fresh-kind* 0 *alloc-fresh-at* 0 *alloc-by-block* 0)
  (let ((base (aref *mod-base* m)) (msize (aref *mod-size* m)) (strsz (aref *mod-strsz* m)))
    (declare (type (unsigned-byte 64) base msize strsz))
    (dotimes (i (aref *mod-nsyms* m))
      (when (and (/= *alloc-fresh-kind* 0) (/= *alloc-by-block* 0)) (return))
      (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
             (info (wr8 (+ s 4))) (shndx (ash (wr32 (+ s 4)) -16))
             (nidx (wr32 s)) (val (wr64 (+ s 8))) (ssz (wr64 (+ s 16))))
        (declare (type (unsigned-byte 64) s val ssz) (type (unsigned-byte 32) info shndx nidx))
        (when (and (/= shndx 0) (/= shndx #xFFF2) (/= (logand info 15) 4)
                   (or (= (ash info -4) 1) (= (ash info -4) 2))
                   (/= val 0) (/= nidx 0) (< nidx strsz))
          (let ((a (+ base val)) (kind (alloc-sym-kind (+ base (aref *mod-strtab* m) nidx))))
            (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) kind))
            (when (and (>= a base) (< (- a base) msize))
              (when (and (= *alloc-fresh-kind* 0) (>= kind 10) (<= kind 17)
                         (alloc-object-call-impl a ssz 0 +alloc-tail-depth+))
                (setq *alloc-fresh-kind* kind *alloc-fresh-at* a))
              (when (and (= *alloc-by-block* 0) (>= kind 20) (<= kind 31)
                         (or (alloc-object-call-impl a ssz 1 +alloc-tail-depth+)
                             (alloc-object-call-impl a ssz 0 +alloc-tail-depth+)))
                (setq *alloc-by-block* a))))))))
  (and (/= *alloc-fresh-kind* 0) (/= *alloc-by-block* 0)))

(defun alloc-new-shape (addr)
  "T when operator new at ADDR may be hooked; NIL when its module copies an operator delete lookup or
   uses a block-indexed heap (alloc_new_shape)"
  (declare (type (unsigned-byte 64) addr))
  (let ((mod-idx *mod-count*))
    (declare (type (unsigned-byte 32) mod-idx))
    (dotimes (m *mod-count*)
      (let ((base (aref *mod-base* m)) (msize (aref *mod-size* m)))
        (declare (type (unsigned-byte 64) base msize))
        (when (and (>= addr base) (< (- addr base) msize))
          (setq mod-idx m)
          (return))))
    (when (= mod-idx *mod-count*) (return-from alloc-new-shape t))
    (when (and (< mod-idx 16) (/= (aref *alloc-copied* mod-idx) 0))
      (return-from alloc-new-shape (> (aref *alloc-copied* mod-idx) 0)))
    (let ((base (aref *mod-base* mod-idx)) (msize (aref *mod-size* mod-idx)) (strsz (aref *mod-strsz* mod-idx))
          (nskip 0) (nsig 0) (count 0))
      (declare (type (unsigned-byte 64) base msize strsz) (type (unsigned-byte 32) nskip nsig count))
      (dotimes (i (aref *mod-nsyms* mod-idx))
        (when (= nskip +alloc-copy-skips+) (return))
        (let* ((s (+ base (aref *mod-symtab* mod-idx) (* i +sym-size+)))
               (info (wr8 (+ s 4))) (shndx (ash (wr32 (+ s 4)) -16))
               (nidx (wr32 s)) (val (wr64 (+ s 8))) (ssz (wr64 (+ s 16))))
          (declare (type (unsigned-byte 64) s val ssz) (type (unsigned-byte 32) info shndx nidx))
          (when (and (/= shndx 0) (/= shndx #xFFF2) (/= (logand info 15) 4)
                     (or (= (ash info -4) 1) (= (ash info -4) 2))
                     (/= val 0) (/= nidx 0) (< nidx strsz))
            (let ((a (+ base val)) (kind (alloc-sym-kind (+ base (aref *mod-strtab* mod-idx) nidx))))
              (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) kind))
              (when (and (>= a base) (< (- a base) msize))
                (cond ((and (>= kind 1) (<= kind 17))
                       (when (/= ssz 0)
                         (setf (aref *alloc-skip-lo* nskip) a (aref *alloc-skip-hi* nskip) (+ a ssz))
                         (setq nskip (+ nskip 1))))
                      ((and (>= kind 20) (<= kind 31))
                       (let* ((off (* nsig +alloc-copy-loads+))
                              (n (alloc-delete-loads a off))
                              (hi (if (> *alloc-del-end* (+ a ssz)) *alloc-del-end* (+ a ssz))))
                         (declare (type (unsigned-byte 32) off n) (type (unsigned-byte 64) hi))
                         (setf (aref *alloc-skip-lo* nskip) a (aref *alloc-skip-hi* nskip) hi)
                         (setq nskip (+ nskip 1))
                         (when (and (/= *alloc-del-lookup* 0) (>= n 2) (< nsig 12))
                           (let ((dup nil))
                             (dotimes (k nsig)
                               (when (alloc-same-loads-p (* k +alloc-copy-loads+) (aref *alloc-nloads* k) off n)
                                 (setq dup t) (return)))
                             (unless dup
                               (setf (aref *alloc-nloads* nsig) n)
                               (setq nsig (+ nsig 1)))))))))))))
      (let ((tlo (+ base (aref *mod-text* mod-idx)))
            (thi (+ base (aref *mod-text* mod-idx) (aref *mod-text-size* mod-idx))))
        (declare (type (unsigned-byte 64) tlo thi))
        (dotimes (k nsig)
          (setq count (+ count (alloc-delete-copies tlo thi (* k +alloc-copy-loads+) (aref *alloc-nloads* k) nskip)))))
      (let ((by-heap (and (= count 0) (alloc-heap-by-block mod-idx))))
        (when (and (= count 0) by-heap)
          (say 1 "hooks: module " (udec mod-idx) " uses a block-indexed heap at 0x" (hex *alloc-by-block* 10)
               ": operator new keeps its own code"))
        (when (> count 0)
          (say 1 "hooks: module " (udec mod-idx) " copies an operator delete lookup (" (udec count)
               " place(s)): operator new keeps its own code"))
        (when (< mod-idx 16) (setf (aref *alloc-copied* mod-idx) (if (or (> count 0) by-heap) -1 1)))
        (and (= count 0) (not by-heap))))))

(defun alloc-kept ()
  "non-zero (*ALLOC-KEPT-SYM* = 1..6) when the game's malloc/calloc/realloc/aligned_alloc/free runs through its
   own allocator object (1..5, alloc_kept) or a module uses a block-indexed heap (6), 0 otherwise"
  (when (/= *alloc-kept-done* 0) (return-from alloc-kept *alloc-kept-sym*))
  (setq *alloc-kept-done* 1)
  (dotimes (m *mod-count* 0)
    (let ((base (aref *mod-base* m)) (msize (aref *mod-size* m)) (strsz (aref *mod-strsz* m)))
      (declare (type (unsigned-byte 64) base msize strsz))
      (dotimes (i (aref *mod-nsyms* m))
        (let* ((s (+ base (aref *mod-symtab* m) (* i +sym-size+)))
               (info (wr8 (+ s 4))) (shndx (ash (wr32 (+ s 4)) -16))
               (nidx (wr32 s)) (val (wr64 (+ s 8))) (ssz (wr64 (+ s 16))))
          (declare (type (unsigned-byte 64) s val ssz) (type (unsigned-byte 32) info shndx nidx))
          (when (and (/= shndx 0) (/= shndx #xFFF2) (/= (logand info 15) 4)
                     (or (= (ash info -4) 1) (= (ash info -4) 2))
                     (/= val 0) (/= nidx 0) (< nidx strsz))
            (let ((a (+ base val)) (kind (alloc-sym-kind (+ base (aref *mod-strtab* m) nidx))))
              (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) kind))
              (when (and (>= kind 1) (<= kind 5) (>= a base) (< (- a base) msize)
                         (alloc-object-call a ssz))
                (setq *alloc-kept-sym* kind *alloc-kept-mod* m *alloc-kept-off* (- a base))
                (return-from alloc-kept kind))))))
      (when (alloc-heap-by-block m)
        (setq *alloc-kept-sym* 6 *alloc-kept-mod* m *alloc-kept-off* (- *alloc-by-block* base))
        (say 1 "hooks: module " (udec m) " uses a block-indexed heap at 0x" (hex *alloc-by-block* 10)
             ": the alloc family is off")
        (return-from alloc-kept 6)))))
