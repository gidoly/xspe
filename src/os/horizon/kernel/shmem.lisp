;;;; shmem.lisp - shared memory: a block a service writes and the program maps, MapSharedMemory and UnmapSharedMemory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/svc/svc_mem.c (svc_map_shm,
;;;; svc_unmap_shm, check_range) and its kernel's shared memory
;;;; ([SCARLETNX]).
;;;;
;;;; A shared memory of a service (hid's input, time's clocks) is a slot of
;;;; the table here: its size, the permission the program may map it with,
;;;; its references and where the program mapped it. Its bytes are in a
;;;; backing block of the wide space that no program region uses
;;;; (+SHM-BASE+, params.lisp): one block of +SHM-SLOT+ bytes for each of
;;;; the SHM-SMALL slots, then one large block of +SHM-LARGE+ bytes, the
;;;; size of the console's shared fonts (pl's, src/os/horizon/service/
;;;; pl.lisp; the maintainer's answer B of #609: a larger slot for pl
;;;; only). A shared memory of more than +SHM-SLOT+ bytes takes the large
;;;; slot, and pl's is the only one that size. One mapping at a time, which
;;;; is what a program makes. The mode
;;;; decides how the mapping gets the bytes (the shm-alias switch, the
;;;; maintainer's answer to question A2):
;;;;
;;;;   * mle (the switch off): MapSharedMemory copies the backing block to
;;;;     the mapping, and UnmapSharedMemory copies the mapping back, as
;;;;     ScarletNX does. A service writes at (shm-at s), the mapping or the
;;;;     backing block.
;;;;   * hle (the switch on): MapSharedMemory makes the mapping a second view
;;;;     of the backing block's pages (HOST-WMEM-ALIAS, src/core/mem.lisp), with no copy,
;;;;     and UnmapSharedMemory takes the view away: the range then reads as
;;;;     zero. (shm-at s) is always the backing block.
;;;;
;;;;   * (shm-new size perm) a shared memory of SIZE bytes (at most
;;;;     +SHM-SLOT+, or +SHM-LARGE+ in the large slot), zeroed, that the
;;;;     caller keeps -> its slot, or SHM-MAX
;;;;   * (shm-new-handle s) a handle to it -> the handle, or 0
;;;;   * (shm-at s) where a service reads and writes its bytes now
;;;;
;;;; The SVCs (Switchbrew "SVC"; the checks and their order ScarletNX's):
;;;;
;;;;   * MapSharedMemory (0x13): an address not on a page, InvalidAddress; a
;;;;     size of 0 or not of whole pages, InvalidSize; a range that wraps,
;;;;     InvalidCurrentMemory; a permission other than R (1) or RW (3), or
;;;;     one more than the object allows, InvalidNewMemoryPermission; another
;;;;     handle, InvalidHandle; an object mapped already, InvalidState. A
;;;;     size other than the object's whole pages maps the object's (said
;;;;     once), as ScarletNX does.
;;;;   * UnmapSharedMemory (0x14): the same checks of the range; an address
;;;;     where the object is not mapped, InvalidCurrentMemory.
;;;;
;;;; The memory map (vmem.lisp) records a mapping as Shared memory with its
;;;; permission, and the range as free after the unmap.
;;;;
;;;; Not done yet: the memory map's checks (the range free and in a region
;;;; that may hold shared memory: InvalidMemoryRegion), and the permission
;;;; of the mapped pages (the wide space has none).

(in-package :os.horizon.kernel)

;;; ---- the shared memories ----------------------------------------------------------------------------------------

(defconstant shm-small 8)        ; the slots of +SHM-SLOT+ bytes, 0 to 7
(defconstant shm-max 9)          ; every slot: the small ones, then the large one (8); also "no slot"
(defconstant handle-shmem 3)     ; the handle kind: shared memory INDEX
(defconstant perm-dontcare #x10000000) ; MemoryPermission::DontCare for CreateSharedMemory
(defconstant +shm-slot+ #x100000)
(defconstant +shm-large+ #x1100000) ; the large slot: the console's shared fonts, 17 MiB ([SCARLETNX] pl.c, PL_SHM_SIZE)

(declaim (type (simple-array (unsigned-byte 32) (9)) *shm-refs* *shm-size*)
         (type (simple-array (unsigned-byte 8) (9)) *shm-perm*)
         (type (simple-array (unsigned-byte 64) (9)) *shm-addr*)
         (type (unsigned-byte 8) *shm-said*))
(defparameter *shm-refs* (make-array 9 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *shm-size* (make-array 9 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *shm-perm* (make-array 9 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *shm-addr* (make-array 9 :element-type '(unsigned-byte 64) :initial-element 0)) ; 0: not mapped
(defparameter *shm-said* 0)

(defun shm-reset ()
  (dotimes (i shm-max) (setf (aref *shm-refs* i) 0 (aref *shm-size* i) 0 (aref *shm-perm* i) 0 (aref *shm-addr* i) 0))
  (setq *shm-said* 0)
  (pl-reset)
  nil)

(defun shm-backing (s)
  "where slot S's bytes are: the small slots one after the other, the large slot after them"
  (declare (type (unsigned-byte 32) s))
  (+ +shm-base+ (* s +shm-slot+)))

(defun shm-at (s)
  "where a service reads and writes the bytes of shared memory S now: its mapping, else its backing block (mle);
   always its backing block, which the mapping shows (hle)"
  (declare (type (unsigned-byte 32) s))
  (build-case (:shm-alias (shm-backing s))
              (t (if (/= (aref *shm-addr* s) 0) (aref *shm-addr* s) (shm-backing s)))))

(defun shm-pages (s)
  "the size of S in whole pages"
  (declare (type (unsigned-byte 32) s))
  (logand (+ (aref *shm-size* s) #xFFF) (lognot #xFFF)))

(defun shm-copy (from to n)
  "N bytes (a multiple of 8) from FROM to TO in the wide space"
  (declare (type (unsigned-byte 64) from to) (type (unsigned-byte 32) n))
  (dotimes (i (ash n -3)) (ww64 (+ to (* 8 i)) (wr64 (+ from (* 8 i)))))
  nil)

(defun shm-take (i size perm)
  "slot I, free, for a shared memory of SIZE bytes, zeroed -> I. mle gives the pages back as zeros (HOST-WMEM-ZERO);
   hle writes the zeros, since a backing block that an alias showed stays the memory the next alias maps (the unix
   resolute keeps it)"
  (declare (type (unsigned-byte 32) i size perm))
  (setf (aref *shm-refs* i) 1 (aref *shm-size* i) size (aref *shm-perm* i) perm (aref *shm-addr* i) 0)
  (build-case (:shm-alias (dotimes (k (ash (shm-pages i) -3)) (ww64 (+ (shm-backing i) (* 8 k)) 0)))
              (t (host-wmem-zero (shm-backing i) (shm-pages i))))
  i)

(defun shm-new (size perm)
  "a shared memory of SIZE bytes, zeroed, that the program may map with PERM -> its slot, or SHM-MAX: a free
   small slot, or the large slot for more than +SHM-SLOT+ bytes"
  (declare (type (unsigned-byte 32) size perm))
  (cond ((or (= size 0) (> size +shm-large+)) shm-max)
        ((> size +shm-slot+)
         (if (= (aref *shm-refs* shm-small) 0) (shm-take shm-small size perm) shm-max))
        (t (dotimes (i shm-small shm-max)
             (when (= (aref *shm-refs* i) 0)
               (return (shm-take i size perm)))))))

(defun shm-unref (s)
  (declare (type (unsigned-byte 32) s))
  (when (and (< s shm-max) (> (aref *shm-refs* s) 0))
    (setf (aref *shm-refs* s) (- (aref *shm-refs* s) 1)))
  nil)

(defun shm-new-handle (s)
  "a handle to shared memory S -> the handle, or 0 when the table is full"
  (declare (type (unsigned-byte 32) s))
  (let ((h (handle-new-kind handle-shmem s)))
    (declare (type (unsigned-byte 32) h))
    (when (/= h 0) (setf (aref *shm-refs* s) (+ (aref *shm-refs* s) 1)))
    h))

(defun shm-check-range (a size)
  (declare (type (unsigned-byte 64) a size))
  (cond ((/= (logand a #xFFF) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size #xFFF) 0)) rc-invalid-size)
        ((<= (wrap 64 (+ a size)) a) rc-invalid-current-memory)
        (t rc-ok)))

(defun shm-can-contain (a size)
  "a range where shared memory may go (can_contain(MS_SHARED)): in the ASLR region, outside heap and alias regions"
  (declare (type (unsigned-byte 64) a size))
  (and (vm-in-region a size (aspace-aslr-base) (aspace-aslr-size))
       (not (vm-overlaps a size (aspace-heap-base) (aspace-heap-size)))
       (not (vm-overlaps a size (aspace-alias-base) (aspace-alias-size)))))

;; svcMapSharedMemory
(defsvc map-shared-memory
  (let ((r (shm-check-range address size)))
    (cond ((/= r rc-ok) r)
          ((and (/= map-perm 1) (/= map-perm 3)) rc-invalid-new-memory-permission)
          (t
           (let ((s (handle-object shmem-handle handle-shmem)))
             (if (= s handle-none)
                 rc-invalid-handle
                 (let* ((whole (shm-pages s))
                        (map-size (max size whole)))
                   (declare (type (unsigned-byte 64) whole map-size))
                   (cond ((not (shm-can-contain address map-size)) rc-invalid-memory-region)
                         ((/= (logand map-perm (lognot (aref *shm-perm* s))) 0) rc-invalid-new-memory-permission)
                         ((/= (aref *shm-addr* s) 0) rc-invalid-state)
                         ((not (vm-range-ok address whole ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
                         (t
                          (if (= (vm-change address whole 7 ms-shared map-perm ma-all 0) 0)
                              rc-out-of-resource
                              (progn
                                (when (and (/= size whole) (= (logand *shm-said* 1) 0))
                                  (setq *shm-said* (logior *shm-said* 1))
                                  (say 1 "kernel: the program maps a shared memory of " (hex whole 8) " bytes as "
                                       (hex size 8) ": its own size is mapped"))
                                (build-case (:shm-alias (host-wmem-alias address (shm-backing s) whole))
                                            (t (shm-copy (shm-backing s) address whole)))
                                (setf (aref *shm-addr* s) address (aref *shm-refs* s) (+ (aref *shm-refs* s) 1))
                                rc-ok)))))))))))

;; svcUnmapSharedMemory
(defsvc unmap-shared-memory
  (let ((r (shm-check-range address size)))
    (if (/= r rc-ok)
        r
        (let ((s (handle-object shmem-handle handle-shmem)))
          (cond ((= s handle-none) rc-invalid-handle)
                ((not (shm-can-contain address (max size (shm-pages s)))) rc-invalid-memory-region)
                ((or (= (aref *shm-addr* s) 0) (/= (aref *shm-addr* s) address)) rc-invalid-current-memory)
                (t (if (= (vm-change address (shm-pages s) 7 ms-free perm-none ma-all 0) 0)
                       rc-out-of-resource
                       (progn
                         (build-case (:shm-alias (host-wmem-unalias address (shm-pages s)))
                                     (t (shm-copy address (shm-backing s) (shm-pages s))))
                         (setf (aref *shm-addr* s) 0)
                         (shm-unref s)
                         rc-ok))))))))

;; svcCreateSharedMemory (0x50, UNVERIFIED: stub in ScarletNX hos.svc)
(defsvc create-shared-memory
  (cond ((or (= size 0) (/= (logand size #xFFF) 0)) rc-invalid-size)
        ((> size +shm-large+) rc-out-of-memory)
        ((and (/= owner-perm perm-r) (/= owner-perm perm-rw)) rc-invalid-new-memory-permission)
        ((and (/= remote-perm perm-none) (/= remote-perm perm-r) (/= remote-perm perm-rw)
              (/= remote-perm perm-dontcare))
         rc-invalid-new-memory-permission)
        (t
         (let ((s (shm-new (wrap 32 size) owner-perm)))
           (declare (type (unsigned-byte 32) s))
           (if (= s shm-max)
               rc-out-of-resource
               (let ((h (shm-new-handle s)))
                 (declare (type (unsigned-byte 32) h))
                 (shm-unref s)
                 (if (= h 0) rc-out-of-handles (progn (setq out-handle h) rc-ok))))))))

(defun shm-mapped-at (s)
  "guest VA where shared memory slot S is mapped, or 0"
  (declare (type (unsigned-byte 32) s))
  (if (< s shm-max) (aref *shm-addr* s) 0))

(defun shm-map-free (s perm)
  "map shared memory S with PERM into the lowest free guest address -> its VA, or 0 (kshmem_map_free)"
  (declare (type (unsigned-byte 32) s perm))
  (when (or (>= s shm-max) (= (aref *shm-refs* s) 0) (/= (aref *shm-addr* s) 0)
            (and (/= perm 1) (/= perm 3)) (/= (logand perm (lognot (aref *shm-perm* s))) 0))
    (return-from shm-map-free 0))
  (let* ((pages (shm-pages s))
         (addr (vm-find-free pages 0)))
    (declare (type (unsigned-byte 32) pages) (type (unsigned-byte 64) addr))
    (when (= addr 0) (return-from shm-map-free 0))
    (build-case (:shm-alias (host-wmem-alias addr (shm-backing s) pages))
                (t (shm-copy (shm-backing s) addr pages)))
    (when (= (vm-change addr pages 7 ms-shared perm ma-all 0) 0)
      (build-case (:shm-alias (host-wmem-unalias addr pages)) (t nil))
      (return-from shm-map-free 0))
    (setf (aref *shm-addr* s) addr (aref *shm-refs* s) (+ (aref *shm-refs* s) 1))
    addr))

;;; ---- the shared fonts backing (pl:u and nn::pl share this large slot) -----------------------------------------

(defconstant +pl-shm-size+ #x1100000)     ; what the SDK maps ([SCARLETNX] pl.c, PL_SHM_SIZE)
(defconstant +pl-decrypted+ #x7F9A0218)   ; a .bfttf's first word decrypted, the header's first word
(defconstant +pl-key+ #x49621806)         ; 0x36F81A1E (a .bfttf's first word) XOR +pl-decrypted+
(defconstant +pl-fonts+ 6)                ; nn::pl::SharedFontType: Standard, ChineseSimplified,
                                          ; ExtendedChineseSimplified, ChineseTraditional, Korean, NintendoExtended

;; the stand-in of shared font TYPE (0 to 5) that the build compiled in: its bytes -> their count, 0 for none.
;; The reference has a small one of each type: 10 + TYPE bytes, a TrueType file's first word then TYPE
(defhost host-pl-font-size ((type u32)) u32
  (if (< type 6) (+ 10 type) 0))
;; its bytes at TO in the wide space
(defhost host-pl-font-copy ((type u32) (to u64)) nil
  (dotimes (i (host-pl-font-size type))
    (host-wmem-write8 (+ to i) (case i (1 1) ((0 2 3) 0) (t type))))
  nil)

(declaim (type (simple-array (unsigned-byte 32) (6)) *pl-off* *pl-size*)
         (type (unsigned-byte 32) *pl-shm* *pl-made*))
(defparameter *pl-off* (make-array 6 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pl-size* (make-array 6 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pl-shm* shm-max)           ; the shared memory's slot, SHM-MAX for none
(defparameter *pl-made* 0)                ; 1 once the first command made it (or found no slot)

(defun pl-reset ()
  "the shared fonts' memory and table as at boot"
  (setq *pl-shm* shm-max *pl-made* 0)
  (dotimes (i +pl-fonts+) (setf (aref *pl-off* i) 0 (aref *pl-size* i) 0))
  nil)

(defun pl-place (at type size)
  "font TYPE's SIZE bytes at AT of the shared memory, behind its header -> where the next font goes, AT when it does
   not fit"
  (declare (type (unsigned-byte 32) at type size))
  (let ((padded (logand (+ size 3) (lognot 3))) (p (+ (shm-at *pl-shm*) at)))
    (declare (type (unsigned-byte 64) padded p))
    (if (> (+ padded 8) (- +pl-shm-size+ at))
        at
        (progn
          (ww32 p (bswap 32 +pl-decrypted+))
          (ww32 (+ p 4) (bswap 32 (logxor padded +pl-key+)))
          (host-pl-font-copy type (+ p 8))
          (setf (aref *pl-off* type) (+ at 8) (aref *pl-size* type) size)
          (+ at 8 padded)))))

(defun pl-place-fw (at type)
  "try loading shared font TYPE from --firmware at AT of the shared memory -> next offset, or AT if not provided/fits"
  (declare (type (unsigned-byte 32) at type))
  (when (or (= *fw-dir-len* 0) (<= (- +pl-shm-size+ at) 8))
    (return-from pl-place-fw at))
  (let* ((p (+ (shm-at *pl-shm*) at))
         (max-sz (- (- +pl-shm-size+ at) 8))
         (size (fw-load-font type (+ p 8) max-sz)))
    (declare (type (unsigned-byte 64) p max-sz) (type (unsigned-byte 32) size))
    (if (= size 0)
        at
        (let ((padded (logand (+ size 3) (lognot 3))))
          (declare (type (unsigned-byte 64) padded))
          (if (> (+ padded 8) (- +pl-shm-size+ at))
              at
              (progn
                (ww32 p (bswap 32 +pl-decrypted+))
                (ww32 (+ p 4) (bswap 32 (logxor padded +pl-key+)))
                (let ((k size))
                  (declare (type (unsigned-byte 64) k))
                  (loop while (< k padded) do (ww8 (+ p 8 k) 0) (setq k (+ k 1))))
                (setf (aref *pl-off* type) (+ at 8) (aref *pl-size* type) size)
                (say 1 "pl: shared font " (udec type) " loaded from firmware (" (udec size) " bytes)")
                (+ at 8 padded)))))))

(defun pl-make ()
  "the shared memory and its fonts, at pl's first use -> 1, or 0 when no slot was free"
  (when (= *pl-made* 0)
    (setq *pl-made* 1 *pl-shm* (shm-new +pl-shm-size+ 1))
    (if (= *pl-shm* shm-max)
        (say 0 "pl: no shared memory is free for the shared fonts")
        (let ((at 0) (missing 0))
          (declare (type (unsigned-byte 32) at missing))
          (dotimes (type +pl-fonts+)
            (let ((fw-next (pl-place-fw at type)))
              (declare (type (unsigned-byte 32) fw-next))
              (if (/= fw-next at)
                  (setq at fw-next)
                  (if (and (= type 2) (/= (aref *pl-size* 1) 0))
                      (setf (aref *pl-off* 2) (aref *pl-off* 1) (aref *pl-size* 2) (aref *pl-size* 1))
                      (let ((size (host-pl-font-size type)))
                        (declare (type (unsigned-byte 32) size))
                        (if (= size 0)
                            (setq missing (+ missing 1))
                            (let ((next (pl-place at type size)))
                              (declare (type (unsigned-byte 32) next))
                              (if (= next at)
                                  (say 0 "pl: shared font " (udec type) " (" (udec size)
                                       " bytes) does not fit in the shared memory: it has none")
                                  (setq at next)))))))))
          (when (> missing 0)
            (say 0 "pl: the build has no stand-in for " (udec missing) " of the six shared fonts "
                 "(cmake/plfont.cmake, XSPE_PL_FONT_DIR): they have a size of 0")))))
  (if (= *pl-shm* shm-max) 0 1))
