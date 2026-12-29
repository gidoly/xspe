;;;; gpuown.lisp - guest- and host-neutral GPU-resident memory ownership state machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks guest physical/virtual address spans — both 1D linear byte ranges and
;;;; 2D pitched rectangles inside strided surfaces — whose authoritative bytes
;;;; currently live on the host GPU (owners) or have pending GPU render-target
;;;; writes (watches).  Host OS page-trap calls (mprotect / VirtualProtect /
;;;; userfaultfd) and backend readback/publish hooks stay outside this module:
;;;; every operation here is pure static-subset Lisp (ctil-lowerable to C99,
;;;; zero consing on hot paths) returning explicit action flags and populating
;;;; fixed output arrays.
;;;;
;;;; Machines with CPU-addressable unified memory arm host page traps and leave
;;;; go-page-size at the host page size (gpuown-init-host-page-size) so faults in an owner's
;;;; tail page still land the owner.  When gpuown-touch returns lc > 0, the
;;;; caller lands every owner in go-land-*[0 .. lc - 1] and lowers page traps
;;;; on each page of every landed entry where gpuown-trapped-p returns 0
;;;; (go-lower-trap reports only whether the touched page span itself is clear).
;;;; If gpuown-begin or gpuown-begin-rect returns 0 (table full with 512 active
;;;; owners), no existing owner was modified; the caller must write the new
;;;; bytes back and release/invalidate old owners before retrying.
;;;;
;;;; Non-CPU-addressable GPU machines with 2D pitched VRAM (such as PS1 1024x512
;;;; halfwords at 2048-byte pitch, or PS2 GS) call gpuown-configure with
;;;; page-size = 0 and drive gpuown-begin-rect / gpuown-touch-rect /
;;;; gpuown-lookup-rect / gpuown-invalidate-rect directly from draw and transfer
;;;; commands.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gpuown-max+ +gpuown-granule-shift+ +gpuown-cool-cap+ +gpuown-cool-span-cap+
            +gpuown-cpu-asked-cooldown+ +gpuown-cpu-wrote-cooldown+
            +gpuown-kind-free+ +gpuown-kind-owner+ +gpuown-kind-watch+
            gpuown make-gpuown *gpuown*
            go-base go-size go-pitch go-row-bytes go-rows
            go-kind go-resource go-tag go-gen go-last-present
            go-active go-active-pos go-active-count
            go-land-base go-land-size go-land-pitch go-land-row-bytes go-land-rows
            go-land-kind go-land-resource go-land-tag go-land-gen go-land-count
            go-lower-trap
            go-granule-shift go-asked-cooldown go-wrote-cooldown go-page-size
            go-watches-armed go-owners-active go-cpu-traps go-lands
            go-bytes-saved go-bytes-landed go-present-seq
            gpuown-configure gpuown-init-host-page-size gpuown-reset gpuown-advance-present
            host-page-size
            gpuown-granule-cooldown-p gpuown-rect-cooldown-p
            gpuown-watch gpuown-begin gpuown-begin-rect
            gpuown-lookup gpuown-lookup-rect
            gpuown-trapped-p gpuown-trapped-rect-p
            gpuown-touch gpuown-touch-rect gpuown-subtract-rect
            gpuown-release gpuown-invalidate gpuown-invalidate-rect)))

(defmacro define-gpuown-max ()
  (let ((n (max 512 (getf (find-model 'build nil) :rt-targets 512))))
    `(defconstant +gpuown-max+ ,n)))
(define-gpuown-max)
(defconstant +gpuown-granule-shift+ 16)
(defconstant +gpuown-cool-cap+ 4096)
(defconstant +gpuown-cool-mask+ 4095)
(defconstant +gpuown-cool-prune-at+ 3072)
(defconstant +gpuown-cool-span-cap+ 4096)
(defconstant +gpuown-cpu-asked-cooldown+ 1200)
(defconstant +gpuown-cpu-wrote-cooldown+ 120)
(defconstant +gpuown-kind-free+ 0)
(defconstant +gpuown-kind-owner+ 1)
(defconstant +gpuown-kind-watch+ 2)

(defmacro define-gpuown-struct ()
  (let ((n (max 512 (getf (find-model 'build nil) :rt-targets 512))))
    `(defstruct (gpuown (:conc-name go-))
       ;; Live ownership & watch entries (indexed 0 .. +gpuown-max+ - 1)
       ;; pitch = 0: 1D linear span [base, base + size).
       ;; pitch > 0: 2D pitched rectangle of rows x row-bytes bytes at byte stride pitch,
       ;;            starting at base, with bounding linear span size = (rows - 1) * pitch + row-bytes.
       (base (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (size (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (pitch (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (row-bytes (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (rows (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (kind (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,n)))
       (resource (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (tag (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (gen (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (last-present (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       ;; Compact list of active entry slots for O(active) scans
       (active (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (active-pos (make-array ,n :element-type '(unsigned-byte 32) :initial-element ,n)
        :type (simple-array (unsigned-byte 32) (,n)))
       (active-count 0 :type (unsigned-byte 32))
       (next-slot 0 :type (unsigned-byte 32))
       ;; Non-consing output buffer populated by gpuown-touch / gpuown-touch-rect for caller to resolve/land
       (land-base (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (land-size (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (land-pitch (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (land-row-bytes (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (land-rows (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (land-kind (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,n)))
       (land-resource (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (land-tag (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (land-gen (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (land-count 0 :type (unsigned-byte 32))
       (lower-trap 0 :type (unsigned-byte 8))
       ;; Non-consing scratch buffer for surviving trimmed pieces during 2D box subtraction
       (split-base (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (split-size (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       (split-pitch (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (split-row-bytes (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (split-rows (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (split-kind (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,n)))
       (split-resource (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (split-tag (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,n)))
       (split-gen (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,n)))
       ;; Per-machine configuration (defaults: 64 KiB granules, 1200/120 presents, exact spans)
       (granule-shift 16 :type (unsigned-byte 8))
       (asked-cooldown 1200 :type (unsigned-byte 32))
       (wrote-cooldown 120 :type (unsigned-byte 32))
       (page-size 0 :type (unsigned-byte 64))
       ;; Open-addressed granule cooldown table (key = (addr >> granule-shift) + 1 for 1D,
       ;; or bit-63-tagged (pitch, tile-x, tile-y) for 2D pitched rects; 0 = empty)
       (cool-key (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (4096)))
       (cool-asked (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4096)))
       (cool-wrote (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4096)))
       (cool-tmp-key (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (4096)))
       (cool-tmp-asked (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4096)))
       (cool-tmp-wrote (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4096)))
       (cool-count 0 :type (unsigned-byte 32))
       ;; Telemetry & present clock (1-based so 0 means never)
       (watches-armed 0 :type (unsigned-byte 64))
       (owners-active 0 :type (unsigned-byte 64))
       (cpu-traps 0 :type (unsigned-byte 64))
       (lands 0 :type (unsigned-byte 64))
       (bytes-saved 0 :type (unsigned-byte 64))
       (bytes-landed 0 :type (unsigned-byte 64))
       (present-seq 1 :type (unsigned-byte 32)))))
(define-gpuown-struct)

(declaim (type gpuown *gpuown*))
(defparameter *gpuown* (make-gpuown))

(defun gpuown-configure (o granule-shift asked-cooldown wrote-cooldown page-size)
  "Configure per-machine granule shift, read/write cooldown windows (in presents),
   and host trap page size (0 for non-page-trapped transfer-command machines)."
  (declare (type gpuown o)
           (type u8 granule-shift)
           (type u32 asked-cooldown wrote-cooldown)
           (type u64 page-size))
  (setf (go-granule-shift o) granule-shift
        (go-asked-cooldown o) asked-cooldown
        (go-wrote-cooldown o) wrote-cooldown
        (go-page-size o) page-size)
  nil)

(defun gpuown-init-host-page-size (o)
  "Initialize the protection granularity. An explicit zero in GPUOWN-CONFIGURE retains exact spans."
  (declare (type gpuown o))
  (setf (go-page-size o) (ash 1 (gpu-page-shift (host-page-size)))))

(defun gpuown-overlap-p (a-base a-size b-base b-size)
  "Non-nil when half-open spans [A-BASE, A-BASE+A-SIZE) and [B-BASE, B-BASE+B-SIZE) overlap."
  (declare (type u64 a-base a-size b-base b-size))
  (and (> a-size 0) (> b-size 0)
       (< a-base (+ b-base b-size))
       (< b-base (+ a-base a-size))))

(defun gpuown-rect-span (pitch row-bytes rows)
  "Bounding linear byte span of a 2D pitched rectangle (ROWS x ROW-BYTES at stride PITCH)."
  (declare (type u32 pitch row-bytes rows))
  (cond ((or (= row-bytes 0) (= rows 0)) 0)
        ((= pitch 0) (* (the u64 row-bytes) (the u64 rows)))
        (t (+ (* (the u64 (- rows 1)) (the u64 pitch)) (the u64 row-bytes)))))

(defun gpuown-entry-bytes (size pitch row-bytes rows)
  "Exact owned byte count of an entry (ROW-BYTES * ROWS for 2D pitched entries, SIZE for 1D)."
  (declare (type u64 size) (type u32 pitch row-bytes rows))
  (if (and (> pitch 0) (> row-bytes 0) (> rows 0))
      (* (the u64 row-bytes) (the u64 rows))
      size))

(defun gpuown-entry-overlap-p (ab as ap arw arh bb bs bp brw brh)
  "Non-nil when two entries (1D or 2D pitched) overlap.
   Same-pitch non-wrapping 2D rectangles use exact 2D box intersection; mixed 1D/2D or
   differing pitches fall back conservatively to bounding linear span overlap."
  (declare (type u64 ab as bb bs) (type u32 ap arw arh bp brw brh))
  (unless (gpuown-overlap-p ab as bb bs)
    (return-from gpuown-entry-overlap-p nil))
  (when (and (> ap 0) (= ap bp) (> arw 0) (> arh 0) (> brw 0) (> brh 0))
    (let* ((p (the u64 ap))
           (ay (floor ab p))
           (ax (mod ab p))
           (by (floor bb p))
           (bx (mod bb p)))
      (declare (type u64 p ay ax by bx))
      (when (and (<= (+ ax arw) p) (<= (+ bx brw) p))
        (return-from gpuown-entry-overlap-p
          (and (< ax (+ bx brw)) (< bx (+ ax arw))
               (< ay (+ by brh)) (< by (+ ay arh)))))))
  t)

(defun gpuown-page-align-start (o addr)
  "Round ADDR down to go-page-size when go-page-size > 0, else return ADDR."
  (declare (type gpuown o) (type u64 addr))
  (let ((ps (go-page-size o)))
    (declare (type u64 ps))
    (if (> ps 0)
        (logand addr (logxor #xFFFFFFFFFFFFFFFF (- ps 1)))
        addr)))

(defun gpuown-page-align-size (o addr size)
  "Size of [ADDR, ADDR+SIZE) expanded outward to go-page-size boundaries when go-page-size > 0."
  (declare (type gpuown o) (type u64 addr size))
  (when (= size 0) (return-from gpuown-page-align-size 0))
  (let ((ps (go-page-size o)))
    (declare (type u64 ps))
    (if (> ps 0)
        (let* ((mask (logxor #xFFFFFFFFFFFFFFFF (- ps 1)))
               (p-start (logand addr mask))
               (p-end (logand (+ addr size (- ps 1)) mask)))
          (declare (type u64 mask p-start p-end))
          (if (> p-end p-start) (- p-end p-start) ps))
        size)))

(defun gpuown-cool-hash (k)
  (declare (type u64 k))
  (let* ((h (wrap 64 (logxor k (ash k -30))))
         (h (wrap 64 (* h #xBF58476D1CE4E5B9)))
         (h (wrap 64 (logxor h (ash h -27)))))
    (declare (type u64 h))
    (logand (wrap 32 h) +gpuown-cool-mask+)))

(defun gpuown-cool-active-p (now stamp window)
  "Non-nil when STAMP is non-zero and strictly within WINDOW presents of NOW."
  (declare (type u32 now stamp window))
  (and (/= stamp 0)
       (< (wrap 32 (- now stamp)) window)))

(defun gpuown-cool-reset (o)
  (declare (type gpuown o))
  (dotimes (i +gpuown-cool-cap+)
    (setf (aref (go-cool-key o) i) 0
          (aref (go-cool-asked o) i) 0
          (aref (go-cool-wrote o) i) 0))
  (setf (go-cool-count o) 0)
  nil)

(defun gpuown-cool-prune (o)
  "Drop expired cooldown entries while retaining still-active ones; full reset only if still saturated."
  (declare (type gpuown o))
  (let ((now (go-present-seq o))
        (asked-win (go-asked-cooldown o))
        (wrote-win (go-wrote-cooldown o))
        (kept 0)
        (keys (go-cool-key o))
        (asked (go-cool-asked o))
        (wrote (go-cool-wrote o))
        (tkeys (go-cool-tmp-key o))
        (tasked (go-cool-tmp-asked o))
        (twrote (go-cool-tmp-wrote o)))
    (declare (type u32 now asked-win wrote-win kept))
    (dotimes (i +gpuown-cool-cap+)
      (let ((k (aref keys i)))
        (declare (type u64 k))
        (when (/= k 0)
          (let ((a (aref asked i)) (w (aref wrote i)))
            (declare (type u32 a w))
            (when (or (gpuown-cool-active-p now a asked-win)
                      (gpuown-cool-active-p now w wrote-win))
              (setf (aref tkeys kept) k
                    (aref tasked kept) (if (gpuown-cool-active-p now a asked-win) a 0)
                    (aref twrote kept) (if (gpuown-cool-active-p now w wrote-win) w 0))
              (setq kept (+ kept 1)))))))
    (gpuown-cool-reset o)
    (when (< kept +gpuown-cool-prune-at+)
      (dotimes (j kept)
        (let ((k (aref tkeys j))
              (idx (gpuown-cool-hash (aref tkeys j))))
          (declare (type u64 k) (type u32 idx))
          (dotimes (step +gpuown-cool-cap+)
            (when (= (aref keys idx) 0)
              (setf (aref keys idx) k
                    (aref asked idx) (aref tasked j)
                    (aref wrote idx) (aref twrote j)
                    (go-cool-count o) (+ (go-cool-count o) 1))
              (return))
            (setq idx (logand (+ idx 1) +gpuown-cool-mask+)))))))
  nil)

(defun gpuown-cool-find (o key)
  "Find slot for non-zero granule KEY in cooldown table, or +GPUOWN-COOL-CAP+ if absent."
  (declare (type gpuown o) (type u64 key))
  (let ((idx (gpuown-cool-hash key))
        (keys (go-cool-key o)))
    (declare (type u32 idx))
    (dotimes (step +gpuown-cool-cap+ +gpuown-cool-cap+)
      (let ((k (aref keys idx)))
        (declare (type u64 k))
        (when (= k key) (return-from gpuown-cool-find idx))
        (when (= k 0) (return-from gpuown-cool-find +gpuown-cool-cap+)))
      (setq idx (logand (+ idx 1) +gpuown-cool-mask+)))))

(defun gpuown-cool-record-granule (o key is-write)
  "Record a CPU read (IS-WRITE = 0) or CPU write (IS-WRITE /= 0) at present-seq for granule KEY."
  (declare (type gpuown o) (type u64 key) (type u32 is-write))
  (when (>= (go-cool-count o) +gpuown-cool-prune-at+)
    (gpuown-cool-prune o))
  (let ((idx (gpuown-cool-hash key))
        (keys (go-cool-key o))
        (now (go-present-seq o)))
    (declare (type u32 idx now))
    (dotimes (step +gpuown-cool-cap+)
      (let ((k (aref keys idx)))
        (declare (type u64 k))
        (when (or (= k key) (= k 0))
          (when (= k 0)
            (setf (aref keys idx) key
                  (aref (go-cool-asked o) idx) 0
                  (aref (go-cool-wrote o) idx) 0
                  (go-cool-count o) (+ (go-cool-count o) 1)))
          (if (= is-write 0)
              (setf (aref (go-cool-asked o) idx) now)
              (setf (aref (go-cool-wrote o) idx) now))
          (return)))
      (setq idx (logand (+ idx 1) +gpuown-cool-mask+))))
  nil)

(defun gpuown-cool-record-span (o base size is-write)
  "Record CPU read/write cooldown on every granule overlapping [BASE, BASE+SIZE)."
  (declare (type gpuown o) (type u64 base size) (type u32 is-write))
  (when (= size 0) (return-from gpuown-cool-record-span nil))
  (let* ((shift (- 0 (go-granule-shift o)))
         (g0 (ash base shift))
         (g1 (ash (+ base (- size 1)) shift))
         (g g0)
         (steps 0))
    (declare (type (signed-byte 32) shift) (type u64 g0 g1 g) (type u32 steps))
    (loop while (and (<= g g1) (< steps +gpuown-cool-span-cap+)) do
      (gpuown-cool-record-granule o (+ g 1) is-write)
      (setq g (+ g 1) steps (+ steps 1))))
  nil)

(defun gpuown-cool-rect-key (pitch tx ty)
  "Non-zero 64-bit cooldown key for 2D tile (TX, TY) in a surface of byte stride PITCH."
  (declare (type u32 pitch) (type u64 tx ty))
  (logior #x8000000000000000
          (ash (the u64 (logand pitch #xFFFF)) 40)
          (ash (logand tx #xFFFFF) 20)
          (logand ty #xFFFFF)))

(defun gpuown-cool-record-rect (o base pitch row-bytes rows is-write)
  "Record CPU read/write cooldown on 2D tiles (128B x 32 rows) overlapping a pitched rectangle."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows is-write))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-cool-record-rect nil))
  (when (= pitch 0)
    (gpuown-cool-record-span o base (* (the u64 row-bytes) (the u64 rows)) is-write)
    (return-from gpuown-cool-record-rect nil))
  (let* ((p (the u64 pitch))
         (y0 (floor base p))
         (x0 (mod base p))
         (tx0 (ash x0 -7))
         (tx1 (ash (+ x0 (- row-bytes 1)) -7))
         (ty0 (ash y0 -5))
         (ty1 (ash (+ y0 (- rows 1)) -5))
         (ty ty0)
         (steps 0))
    (declare (type u64 p y0 x0 tx0 tx1 ty0 ty1 ty) (type u32 steps))
    (loop while (and (<= ty ty1) (< steps +gpuown-cool-span-cap+)) do
      (let ((tx tx0))
        (declare (type u64 tx))
        (loop while (and (<= tx tx1) (< steps +gpuown-cool-span-cap+)) do
          (gpuown-cool-record-granule o (gpuown-cool-rect-key pitch tx ty) is-write)
          (setq tx (+ tx 1) steps (+ steps 1))))
      (setq ty (+ ty 1))))
  nil)

(defun gpuown-granule-cooldown-p (o base size)
  "Return 1 if any granule in [BASE, BASE+SIZE) is in cpu-asked or cpu-wrote cooldown, else 0."
  (declare (type gpuown o) (type u64 base size))
  (when (= size 0) (return-from gpuown-granule-cooldown-p 0))
  (let* ((shift (- 0 (go-granule-shift o)))
         (g0 (ash base shift))
         (g1 (ash (+ base (- size 1)) shift))
         (g g0)
         (now (go-present-seq o))
         (asked-win (go-asked-cooldown o))
         (wrote-win (go-wrote-cooldown o))
         (steps 0))
    (declare (type (signed-byte 32) shift)
             (type u64 g0 g1 g)
             (type u32 now asked-win wrote-win steps))
    (loop while (and (<= g g1) (< steps +gpuown-cool-span-cap+)) do
      (let ((idx (gpuown-cool-find o (+ g 1))))
        (declare (type u32 idx))
        (when (< idx +gpuown-cool-cap+)
          (when (or (gpuown-cool-active-p now (aref (go-cool-asked o) idx) asked-win)
                    (gpuown-cool-active-p now (aref (go-cool-wrote o) idx) wrote-win))
            (return-from gpuown-granule-cooldown-p 1))))
      (setq g (+ g 1) steps (+ steps 1))))
  0)

(defun gpuown-rect-cooldown-p (o base pitch row-bytes rows)
  "Return 1 if any 2D tile overlapping a pitched rectangle is in cpu-asked or cpu-wrote cooldown, else 0."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-rect-cooldown-p 0))
  (when (= pitch 0)
    (return-from gpuown-rect-cooldown-p (gpuown-granule-cooldown-p o base (* (the u64 row-bytes) (the u64 rows)))))
  (let* ((p (the u64 pitch))
         (y0 (floor base p))
         (x0 (mod base p))
         (tx0 (ash x0 -7))
         (tx1 (ash (+ x0 (- row-bytes 1)) -7))
         (ty0 (ash y0 -5))
         (ty1 (ash (+ y0 (- rows 1)) -5))
         (now (go-present-seq o))
         (asked-win (go-asked-cooldown o))
         (wrote-win (go-wrote-cooldown o))
         (ty ty0)
         (steps 0))
    (declare (type u64 p y0 x0 tx0 tx1 ty0 ty1 ty)
             (type u32 now asked-win wrote-win steps))
    (loop while (and (<= ty ty1) (< steps +gpuown-cool-span-cap+)) do
      (let ((tx tx0))
        (declare (type u64 tx))
        (loop while (and (<= tx tx1) (< steps +gpuown-cool-span-cap+)) do
          (let ((idx (gpuown-cool-find o (gpuown-cool-rect-key pitch tx ty))))
            (declare (type u32 idx))
            (when (< idx +gpuown-cool-cap+)
              (when (or (gpuown-cool-active-p now (aref (go-cool-asked o) idx) asked-win)
                        (gpuown-cool-active-p now (aref (go-cool-wrote o) idx) wrote-win))
                (return-from gpuown-rect-cooldown-p 1))))
          (setq tx (+ tx 1) steps (+ steps 1))))
      (setq ty (+ ty 1))))
  0)

(defun gpuown-reset (o)
  "Reset all ownership entries, watches, cooldowns, and counters (preserving per-machine config)."
  (declare (type gpuown o))
  (dotimes (i +gpuown-max+)
    (setf (aref (go-base o) i) 0
          (aref (go-size o) i) 0
          (aref (go-pitch o) i) 0
          (aref (go-row-bytes o) i) 0
          (aref (go-rows o) i) 0
          (aref (go-kind o) i) +gpuown-kind-free+
          (aref (go-resource o) i) 0
          (aref (go-tag o) i) 0
          (aref (go-gen o) i) 0
          (aref (go-last-present o) i) 0
          (aref (go-active o) i) 0
          (aref (go-active-pos o) i) +gpuown-max+))
  (setf (go-active-count o) 0
        (go-next-slot o) 0
        (go-land-count o) 0
        (go-lower-trap o) 0
        (go-watches-armed o) 0
        (go-owners-active o) 0
        (go-cpu-traps o) 0
        (go-lands o) 0
        (go-bytes-saved o) 0
        (go-bytes-landed o) 0
        (go-present-seq o) 1)
  (gpuown-cool-reset o)
  nil)

(defun gpuown-advance-present (o)
  "Advance the monotonic present counter (skipping 0 on u32 wrap)."
  (declare (type gpuown o))
  (let ((n (wrap 32 (+ (go-present-seq o) 1))))
    (declare (type u32 n))
    (when (= n 0) (setq n 1))
    (setf (go-present-seq o) n)
    n))

(defun gpuown-active-add (o slot)
  (declare (type gpuown o) (type u32 slot))
  (when (= (aref (go-active-pos o) slot) +gpuown-max+)
    (let ((pos (go-active-count o)))
      (declare (type u32 pos))
      (setf (aref (go-active o) pos) slot
            (aref (go-active-pos o) slot) pos
            (go-active-count o) (+ pos 1))))
  nil)

(defun gpuown-free-slot (o slot)
  "Clear SLOT and remove it from the compact active list in O(1)."
  (declare (type gpuown o) (type u32 slot))
  (let ((k (aref (go-kind o) slot)))
    (declare (type u8 k))
    (when (= k +gpuown-kind-owner+)
      (when (> (go-owners-active o) 0)
        (setf (go-owners-active o) (- (go-owners-active o) 1))))
    (setf (aref (go-kind o) slot) +gpuown-kind-free+
          (aref (go-base o) slot) 0
          (aref (go-size o) slot) 0
          (aref (go-pitch o) slot) 0
          (aref (go-row-bytes o) slot) 0
          (aref (go-rows o) slot) 0
          (aref (go-resource o) slot) 0
          (aref (go-tag o) slot) 0
          (aref (go-gen o) slot) 0
          (aref (go-last-present o) slot) 0)
    (let ((pos (aref (go-active-pos o) slot)))
      (declare (type u32 pos))
      (when (< pos +gpuown-max+)
        (let* ((last-pos (- (go-active-count o) 1))
               (last-slot (aref (go-active o) last-pos)))
          (declare (type u32 last-pos last-slot))
          (setf (aref (go-active o) pos) last-slot
                (aref (go-active-pos o) last-slot) pos
                (aref (go-active-pos o) slot) +gpuown-max+
                (go-active-count o) last-pos)))))
  nil)

(defun gpuown-alloc-slot (o)
  "Find a free entry slot, or evict the oldest watch when full.
   Never silently evicts an active owner; returns +GPUOWN-MAX+ if all 512 slots are active owners."
  (declare (type gpuown o))
  (let ((start (go-next-slot o)))
    (declare (type u32 start))
    (dotimes (step +gpuown-max+)
      (let ((s (logand (+ start step) (- +gpuown-max+ 1))))
        (declare (type u32 s))
        (when (= (aref (go-kind o) s) +gpuown-kind-free+)
          (setf (go-next-slot o) (logand (+ s 1) (- +gpuown-max+ 1)))
          (return-from gpuown-alloc-slot s))))
    ;; All slots occupied: evict the oldest watch (largest age from present-seq)
    (let ((now (go-present-seq o))
          (best +gpuown-max+)
          (best-age 0))
      (declare (type u32 now best best-age))
      (dotimes (s +gpuown-max+)
        (when (= (aref (go-kind o) s) +gpuown-kind-watch+)
          (let ((age (wrap 32 (- now (aref (go-last-present o) s)))))
            (declare (type u32 age))
            (when (or (= best +gpuown-max+) (> age best-age))
              (setq best s best-age age)))))
      (when (< best +gpuown-max+)
        (gpuown-free-slot o best)
        (setf (go-next-slot o) (logand (+ best 1) (- +gpuown-max+ 1)))
        (return-from gpuown-alloc-slot best)))
    +gpuown-max+))

(defun gpuown-insert-rect (o base size pitch row-bytes rows kind resource tag gen &optional (count-saved 1))
  (declare (type gpuown o)
           (type u64 base size gen)
           (type u32 pitch row-bytes rows resource tag)
           (type u8 kind count-saved))
  (let ((s (gpuown-alloc-slot o)))
    (declare (type u32 s))
    (when (>= s +gpuown-max+)
      (return-from gpuown-insert-rect +gpuown-max+))
    (setf (aref (go-base o) s) base
          (aref (go-size o) s) size
          (aref (go-pitch o) s) pitch
          (aref (go-row-bytes o) s) row-bytes
          (aref (go-rows o) s) rows
          (aref (go-kind o) s) kind
          (aref (go-resource o) s) resource
          (aref (go-tag o) s) tag
          (aref (go-gen o) s) gen
          (aref (go-last-present o) s) (go-present-seq o))
    (gpuown-active-add o s)
    (cond ((= kind +gpuown-kind-owner+)
           (setf (go-owners-active o) (+ (go-owners-active o) 1))
           (when (/= count-saved 0)
             (setf (go-bytes-saved o) (+ (go-bytes-saved o) (gpuown-entry-bytes size pitch row-bytes rows)))))
          ((= kind +gpuown-kind-watch+)
           (setf (go-watches-armed o) (+ (go-watches-armed o) 1))))
    s))

(defun gpuown-insert (o base size kind resource tag gen &optional (count-saved 1))
  (declare (type gpuown o)
           (type u64 base size gen)
           (type u8 kind count-saved)
           (type u32 resource tag))
  (gpuown-insert-rect o base size 0 0 0 kind resource tag gen count-saved))

(defun gpuown-watch (o base size tag)
  "Arm watch entries on [BASE, BASE+SIZE) only in gaps not covered by active owners or watches.
   Returns 0 if SIZE is 0, if any granule in the span is in cpu-asked or cpu-wrote cooldown,
   or if no new watch gap could be armed; otherwise returns 1."
  (declare (type gpuown o) (type u64 base size) (type u32 tag))
  (when (or (= size 0) (/= (gpuown-granule-cooldown-p o base size) 0))
    (return-from gpuown-watch 0))
  (let ((cur base)
        (end (+ base size))
        (armed 0))
    (declare (type u64 cur end) (type u32 armed))
    (loop while (< cur end) do
      ;; Find the earliest overlapping entry (owner or watch) covering or starting after CUR
      (let ((cover-end 0)
            (next-start end)
            (i 0)
            (n (go-active-count o)))
        (declare (type u64 cover-end next-start) (type u32 i n))
        (loop while (< i n) do
          (let* ((s (aref (go-active o) i))
                 (eb (aref (go-base o) s))
                 (ee (+ eb (aref (go-size o) s))))
            (declare (type u32 s) (type u64 eb ee))
            (when (and (<= eb cur) (> ee cur))
              (when (> ee cover-end) (setq cover-end ee)))
            (when (and (> eb cur) (< eb next-start))
              (setq next-start eb)))
          (setq i (+ i 1)))
        (if (> cover-end cur)
            (setq cur (if (< cover-end end) cover-end end))
            (let ((gap-size (- next-start cur)))
              (declare (type u64 gap-size))
              (when (> gap-size 0)
                (when (< (gpuown-insert o cur gap-size +gpuown-kind-watch+ 0 tag 0 0) +gpuown-max+)
                  (setq armed 1)))
              (setq cur next-start)))))
    armed))

(defun gpuown-stage-split (o idx base size pitch row-bytes rows kind res tag gen)
  (declare (type gpuown o)
           (type u32 idx pitch row-bytes rows res tag)
           (type u64 base size gen)
           (type u8 kind))
  (if (< idx +gpuown-max+)
      (progn
        (setf (aref (go-split-base o) idx) base
              (aref (go-split-size o) idx) size
              (aref (go-split-pitch o) idx) pitch
              (aref (go-split-row-bytes o) idx) row-bytes
              (aref (go-split-rows o) idx) rows
              (aref (go-split-kind o) idx) kind
              (aref (go-split-resource o) idx) res
              (aref (go-split-tag o) idx) tag
              (aref (go-split-gen o) idx) gen)
        (+ idx 1))
      idx))

(defun gpuown-2d-cut-top (eb ep ey ey2 base)
  "First row r in [EY, EY2] of 2D rect (EB, EP) whose row start (r*EP + ex) >= BASE."
  (declare (type u64 eb ey ey2 base) (type u32 ep))
  (if (<= base eb)
      ey
      (let* ((p (the u64 ep))
             (ex (mod eb p))
             (r (floor (+ (- base ex) (- p 1)) p)))
        (declare (type u64 p ex r))
        (if (< r ey) ey (if (> r ey2) ey2 r)))))

(defun gpuown-2d-cut-bot (eb ep erw ey ey2 end)
  "First row r in [EY, EY2] of 2D rect (EB, EP, ERW) whose row end (r*EP + ex + ERW) > END."
  (declare (type u64 eb ey ey2 end) (type u32 ep erw))
  (let* ((p (the u64 ep))
         (row-end0 (+ (mod eb p) (the u64 erw))))
    (declare (type u64 p row-end0))
    (if (< end row-end0)
        ey
        (let ((r (+ (floor (- end row-end0) p) 1)))
          (declare (type u64 r))
          (if (< r ey) ey (if (> r ey2) ey2 r))))))

(defun gpuown-begin (o base size resource tag gen)
  "Mark [BASE, BASE+SIZE) as GPU-owned by RESOURCE, trimming or removing any overlapping
   entries.  Overlapping 2D pitched entries only drop rows fully contained inside [BASE, BASE+SIZE)
   and keep their 2D pitch/width (never widened to 1D).  Returns 1 if host trap should be armed,
   else 0 (e.g. zero size or all 512 slots occupied by active owners)."
  (declare (type gpuown o) (type u64 base size gen) (type u32 resource tag))
  (when (= size 0) (return-from gpuown-begin 0))
  (let ((end (+ base size))
        ;; Pass 1: capacity check across owners before mutating any slot.
        (owners-freed 0)
        (owner-splits 0)
        (j 0)
        (n (go-active-count o)))
    (declare (type u64 end) (type u32 owners-freed owner-splits j n))
    (loop while (< j n) do
      (let* ((s (aref (go-active o) j))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s))
             (ep (aref (go-pitch o) s))
             (erw (aref (go-row-bytes o) s))
             (erh (aref (go-rows o) s))
             (ek (aref (go-kind o) s)))
        (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek))
        (when (and (= ek +gpuown-kind-owner+)
                   (gpuown-entry-overlap-p eb es ep erw erh base size 0 0 0))
          (if (and (> ep 0) (> erw 0) (> erh 0) (<= (+ (mod eb (the u64 ep)) erw) (the u64 ep)))
              (let* ((p (the u64 ep))
                     (ey (floor eb p))
                     (ey2 (+ ey erh))
                     (top-end (gpuown-2d-cut-top eb ep ey ey2 base))
                     (bot-start (gpuown-2d-cut-bot eb ep erw ey ey2 end)))
                (declare (type u64 p ey ey2 top-end bot-start))
                (when (< top-end bot-start)
                  (setq owners-freed (+ owners-freed 1))
                  (when (> top-end ey) (setq owner-splits (+ owner-splits 1)))
                  (when (< bot-start ey2) (setq owner-splits (+ owner-splits 1)))))
              (let ((ee (+ eb es)))
                (declare (type u64 ee))
                (setq owners-freed (+ owners-freed 1))
                (when (< eb base) (setq owner-splits (+ owner-splits 1)))
                (when (> ee end) (setq owner-splits (+ owner-splits 1)))))))
      (setq j (+ j 1)))
    (let ((owners-after (+ (- (go-owners-active o) owners-freed) owner-splits 1)))
      (declare (type u64 owners-after))
      (when (> owners-after +gpuown-max+)
        (return-from gpuown-begin 0)))
    ;; Pass 2: stage owner splits first, then watch splits, so watches can never crowd out owners.
    (let ((nsplits 0))
      (declare (type u32 nsplits))
      (dotimes (phase 2)
        (let ((want-owner (if (= phase 0) 1 0))
              (i (go-active-count o)))
          (declare (type u8 want-owner) (type u32 i))
          (loop while (> i 0) do
            (setq i (- i 1))
            (let* ((s (aref (go-active o) i))
                   (eb (aref (go-base o) s))
                   (es (aref (go-size o) s))
                   (ep (aref (go-pitch o) s))
                   (erw (aref (go-row-bytes o) s))
                   (erh (aref (go-rows o) s))
                   (ek (aref (go-kind o) s))
                   (is-own (if (= ek +gpuown-kind-owner+) 1 0)))
              (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek is-own))
              (when (and (= is-own want-owner)
                         (gpuown-entry-overlap-p eb es ep erw erh base size 0 0 0))
                (let ((eres (aref (go-resource o) s))
                      (etag (aref (go-tag o) s))
                      (egen (aref (go-gen o) s)))
                  (declare (type u32 eres etag) (type u64 egen))
                  (if (and (> ep 0) (> erw 0) (> erh 0) (<= (+ (mod eb (the u64 ep)) erw) (the u64 ep)))
                      (let* ((p (the u64 ep))
                             (ey (floor eb p))
                             (ex (mod eb p))
                             (ey2 (+ ey erh))
                             (top-end (gpuown-2d-cut-top eb ep ey ey2 base))
                             (bot-start (gpuown-2d-cut-bot eb ep erw ey ey2 end)))
                        (declare (type u64 p ey ex ey2 top-end bot-start))
                        (when (< top-end bot-start)
                          (when (> top-end ey)
                            (let* ((th (wrap 32 (- top-end ey)))
                                   (ts (gpuown-rect-span ep erw th)))
                              (declare (type u32 th) (type u64 ts))
                              (setq nsplits (gpuown-stage-split o nsplits eb ts ep erw th ek eres etag egen))))
                          (when (< bot-start ey2)
                            (let* ((bh (wrap 32 (- ey2 bot-start)))
                                   (bb (+ (* bot-start p) ex))
                                   (bs (gpuown-rect-span ep erw bh)))
                              (declare (type u32 bh) (type u64 bb bs))
                              (setq nsplits (gpuown-stage-split o nsplits bb bs ep erw bh ek eres etag egen))))
                          (gpuown-free-slot o s)))
                      (let ((ee (+ eb es)))
                        (declare (type u64 ee))
                        (when (< eb base)
                          (setq nsplits (gpuown-stage-split o nsplits eb (- base eb) 0 0 0 ek eres etag egen)))
                        (when (> ee end)
                          (setq nsplits (gpuown-stage-split o nsplits end (- ee end) 0 0 0 ek eres etag egen)))
                        (gpuown-free-slot o s)))))))))
      ;; Pass 3: insert surviving owners first, then watches, then the new 1D owner.
      (dotimes (k nsplits)
        (when (= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (dotimes (k nsplits)
        (when (/= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (if (< (gpuown-insert o base size +gpuown-kind-owner+ resource tag gen 1) +gpuown-max+)
          1
          0))))

(defun gpuown-begin-rect (o base pitch row-bytes rows resource tag gen)
  "Mark a 2D pitched rectangle (ROWS rows of ROW-BYTES bytes at stride PITCH, starting at BASE)
   as GPU-owned by RESOURCE.  Disjoint side-by-side rectangles in the same rows do not conflict;
   overlapping same-pitch rectangles are trimmed by 2D box subtraction (up to 4 disjoint strips).
   Overlapping 1D or differing-pitch entries stay intact (conservative, no geometry widening).
   Returns 1 on success, or 0 if empty or all 512 slots would overflow."
  (declare (type gpuown o) (type u64 base gen) (type u32 pitch row-bytes rows resource tag))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-begin-rect 0))
  (when (= pitch 0)
    (return-from gpuown-begin-rect
      (gpuown-begin o base (* (the u64 row-bytes) (the u64 rows)) resource tag gen)))
  (let* ((size (gpuown-rect-span pitch row-bytes rows))
         (p (the u64 pitch))
         (ny (floor base p))
         (nx (mod base p))
         (nx2 (+ nx row-bytes))
         (ny2 (+ ny rows))
         (new-2d (if (<= nx2 p) 1 0))
         (owners-freed 0)
         (owner-splits 0)
         (j 0)
         (n (go-active-count o)))
    (declare (type u64 size p ny nx nx2 ny2)
             (type u8 new-2d)
             (type u32 owners-freed owner-splits j n))
    ;; Pass 1: atomic capacity check before mutating any slot.
    (loop while (< j n) do
      (let* ((s (aref (go-active o) j))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s))
             (ep (aref (go-pitch o) s))
             (erw (aref (go-row-bytes o) s))
             (erh (aref (go-rows o) s))
             (ek (aref (go-kind o) s)))
        (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek))
        (when (and (= ek +gpuown-kind-owner+)
                   (= new-2d 1) (= ep pitch) (> erw 0) (> erh 0) (<= (+ (mod eb p) erw) p)
                   (gpuown-entry-overlap-p eb es ep erw erh base size pitch row-bytes rows))
          (setq owners-freed (+ owners-freed 1))
          (let* ((ey (floor eb p)) (ex (mod eb p))
                 (ex2 (+ ex erw)) (ey2 (+ ey erh))
                 (my1 (if (> ey ny) ey ny))
                 (my2 (if (< ey2 ny2) ey2 ny2)))
            (declare (type u64 ey ex ex2 ey2 my1 my2))
            (when (< ey ny) (setq owner-splits (+ owner-splits 1)))
            (when (> ey2 ny2) (setq owner-splits (+ owner-splits 1)))
            (when (< my1 my2)
              (when (< ex nx) (setq owner-splits (+ owner-splits 1)))
              (when (> ex2 nx2) (setq owner-splits (+ owner-splits 1)))))))
      (setq j (+ j 1)))
    (let ((owners-after (+ (- (go-owners-active o) owners-freed) owner-splits 1)))
      (declare (type u64 owners-after))
      (when (> owners-after +gpuown-max+)
        (return-from gpuown-begin-rect 0)))
    ;; Pass 2: stage owner splits first, then watch splits (same-pitch non-wrapping 2D only).
    (let ((nsplits 0))
      (declare (type u32 nsplits))
      (dotimes (phase 2)
        (let ((want-owner (if (= phase 0) 1 0))
              (i (go-active-count o)))
          (declare (type u8 want-owner) (type u32 i))
          (loop while (> i 0) do
            (setq i (- i 1))
            (let* ((s (aref (go-active o) i))
                   (eb (aref (go-base o) s))
                   (es (aref (go-size o) s))
                   (ep (aref (go-pitch o) s))
                   (erw (aref (go-row-bytes o) s))
                   (erh (aref (go-rows o) s))
                   (ek (aref (go-kind o) s))
                   (is-own (if (= ek +gpuown-kind-owner+) 1 0)))
              (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek is-own))
              (when (and (= is-own want-owner)
                         (= new-2d 1) (= ep pitch) (> erw 0) (> erh 0) (<= (+ (mod eb p) erw) p)
                         (gpuown-entry-overlap-p eb es ep erw erh base size pitch row-bytes rows))
                (let* ((eres (aref (go-resource o) s))
                       (etag (aref (go-tag o) s))
                       (egen (aref (go-gen o) s))
                       (ey (floor eb p)) (ex (mod eb p))
                       (ex2 (+ ex erw)) (ey2 (+ ey erh))
                       (my1 (if (> ey ny) ey ny))
                       (my2 (if (< ey2 ny2) ey2 ny2)))
                  (declare (type u32 eres etag) (type u64 egen ey ex ex2 ey2 my1 my2))
                  ;; Top strip: [ex, ex2) x [ey, ny)
                  (when (< ey ny)
                    (let* ((th (wrap 32 (- ny ey)))
                           (tb (+ (* ey p) ex))
                           (ts (gpuown-rect-span ep erw th)))
                      (declare (type u32 th) (type u64 tb ts))
                      (setq nsplits (gpuown-stage-split o nsplits tb ts ep erw th ek eres etag egen))))
                  ;; Bottom strip: [ex, ex2) x [ny2, ey2)
                  (when (> ey2 ny2)
                    (let* ((bh (wrap 32 (- ey2 ny2)))
                           (bb (+ (* ny2 p) ex))
                           (bs (gpuown-rect-span ep erw bh)))
                      (declare (type u32 bh) (type u64 bb bs))
                      (setq nsplits (gpuown-stage-split o nsplits bb bs ep erw bh ek eres etag egen))))
                  ;; Middle left/right strips clipped to [my1, my2)
                  (when (< my1 my2)
                    (let ((mh (wrap 32 (- my2 my1))))
                      (declare (type u32 mh))
                      (when (< ex nx)
                        (let* ((lw (wrap 32 (- nx ex)))
                               (lb (+ (* my1 p) ex))
                               (ls (gpuown-rect-span ep lw mh)))
                          (declare (type u32 lw) (type u64 lb ls))
                          (setq nsplits (gpuown-stage-split o nsplits lb ls ep lw mh ek eres etag egen))))
                      (when (> ex2 nx2)
                        (let* ((rw (wrap 32 (- ex2 nx2)))
                               (rb (+ (* my1 p) nx2))
                               (rs (gpuown-rect-span ep rw mh)))
                          (declare (type u32 rw) (type u64 rb rs))
                          (setq nsplits (gpuown-stage-split o nsplits rb rs ep rw mh ek eres etag egen))))))
                  (gpuown-free-slot o s)))))))
      ;; Pass 3: insert surviving owners first, then watches, then the new 2D owner.
      (dotimes (k nsplits)
        (when (= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (dotimes (k nsplits)
        (when (/= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (if (< (gpuown-insert-rect o base size pitch row-bytes rows +gpuown-kind-owner+ resource tag gen 1)
             +gpuown-max+)
          1
          0))))

(defun gpuown-lookup (o addr size)
  "Return active owner slot index overlapping [ADDR, ADDR+SIZE) (skipping watches), or +GPUOWN-MAX+."
  (declare (type gpuown o) (type u64 addr size))
  (when (= size 0) (return-from gpuown-lookup +gpuown-max+))
  (let ((i 0) (n (go-active-count o)))
    (declare (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                   (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                           (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                           addr size 0 0 0))
          (return-from gpuown-lookup s)))
      (setq i (+ i 1))))
  +gpuown-max+)

(defun gpuown-lookup-rect (o base pitch row-bytes rows)
  "Return active owner slot index overlapping a 2D pitched rectangle (skipping watches), or +GPUOWN-MAX+."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-lookup-rect +gpuown-max+))
  (when (= pitch 0)
    (return-from gpuown-lookup-rect (gpuown-lookup o base (* (the u64 row-bytes) (the u64 rows)))))
  (let ((size (gpuown-rect-span pitch row-bytes rows))
        (i 0) (n (go-active-count o)))
    (declare (type u64 size) (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                   (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                           (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                           base size pitch row-bytes rows))
          (return-from gpuown-lookup-rect s)))
      (setq i (+ i 1))))
  +gpuown-max+)

(defun gpuown-trapped-p (o addr size)
  "Return 1 if any active owner or watch overlaps [ADDR, ADDR+SIZE), else 0."
  (declare (type gpuown o) (type u64 addr size))
  (when (= size 0) (return-from gpuown-trapped-p 0))
  (let ((i 0) (n (go-active-count o)))
    (declare (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                      (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                      addr size 0 0 0)
          (return-from gpuown-trapped-p 1)))
      (setq i (+ i 1))))
  0)

(defun gpuown-trapped-rect-p (o base pitch row-bytes rows)
  "Return 1 if any active owner or watch overlaps a 2D pitched rectangle, else 0."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-trapped-rect-p 0))
  (when (= pitch 0)
    (return-from gpuown-trapped-rect-p (gpuown-trapped-p o base (* (the u64 row-bytes) (the u64 rows)))))
  (let ((size (gpuown-rect-span pitch row-bytes rows))
        (i 0) (n (go-active-count o)))
    (declare (type u64 size) (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                      (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                      base size pitch row-bytes rows)
          (return-from gpuown-trapped-rect-p 1)))
      (setq i (+ i 1))))
  0)

(defun gpuown-land-slot (o s lc is-write)
  "Copy slot S into go-land-*[LC], record cooldown, update land telemetry, free slot S -> next LC."
  (declare (type gpuown o) (type u32 s lc is-write))
  (let ((eb (aref (go-base o) s))
        (es (aref (go-size o) s))
        (ep (aref (go-pitch o) s))
        (erw (aref (go-row-bytes o) s))
        (erh (aref (go-rows o) s))
        (ek (aref (go-kind o) s))
        (eres (aref (go-resource o) s))
        (etag (aref (go-tag o) s))
        (egen (aref (go-gen o) s)))
    (declare (type u64 eb es egen) (type u32 ep erw erh eres etag) (type u8 ek))
    (when (< lc +gpuown-max+)
      (setf (aref (go-land-base o) lc) eb
            (aref (go-land-size o) lc) es
            (aref (go-land-pitch o) lc) ep
            (aref (go-land-row-bytes o) lc) erw
            (aref (go-land-rows o) lc) erh
            (aref (go-land-kind o) lc) ek
            (aref (go-land-resource o) lc) eres
            (aref (go-land-tag o) lc) etag
            (aref (go-land-gen o) lc) egen)
      (setq lc (+ lc 1)))
    (if (> ep 0)
        (gpuown-cool-record-rect o eb ep erw erh is-write)
        (gpuown-cool-record-span o eb es is-write))
    (when (= ek +gpuown-kind-owner+)
      (setf (go-lands o) (+ (go-lands o) 1)
            (go-bytes-landed o) (+ (go-bytes-landed o) (gpuown-entry-bytes es ep erw erh))))
    (gpuown-free-slot o s)
    lc))

(defun gpuown-touch (o addr size &optional (is-write 0))
  "Handle CPU access/trap on [ADDR, ADDR+SIZE).  When go-page-size > 0, expands the
   overlap test outward to host page boundaries so a fault in an owner's tail page
   still lands that owner.  Records cooldowns, removes overlapping owners & watches,
   populates go-land-* (0 .. go-land-count - 1), sets go-lower-trap, and returns go-land-count."
  (declare (type gpuown o) (type u64 addr size) (type u32 is-write))
  (setf (go-land-count o) 0
        (go-lower-trap o) 0)
  (when (= size 0) (return-from gpuown-touch 0))
  (setf (go-cpu-traps o) (+ (go-cpu-traps o) 1))
  (let ((t-start (gpuown-page-align-start o addr))
        (t-size (gpuown-page-align-size o addr size)))
    (declare (type u64 t-start t-size))
    (gpuown-cool-record-span o t-start t-size is-write)
    (let ((i (go-active-count o))
          (lc 0))
      (declare (type u32 i lc))
      (loop while (> i 0) do
        (setq i (- i 1))
        (let ((s (aref (go-active o) i)))
          (declare (type u32 s))
          (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                        (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                        t-start t-size 0 0 0)
            (setq lc (gpuown-land-slot o s lc is-write)))))
      (setf (go-land-count o) lc
            (go-lower-trap o) (if (and (> lc 0) (= (gpuown-trapped-p o t-start t-size) 0)) 1 0))
      lc)))

(defun gpuown-any-page-clear-p (o base size)
  "Return 1 if any host page in [BASE, BASE+SIZE) is now completely untrapped, else 0.
   When go-page-size = 0, checks the exact byte span."
  (declare (type gpuown o) (type u64 base size))
  (when (= size 0) (return-from gpuown-any-page-clear-p 0))
  (let ((ps (go-page-size o)))
    (declare (type u64 ps))
    (if (= ps 0)
        (if (= (gpuown-trapped-p o base size) 0) 1 0)
        (let* ((pstart (gpuown-page-align-start o base))
               (psize (gpuown-page-align-size o base size))
               (pend (+ pstart psize))
               (pg pstart))
          (declare (type u64 pstart psize pend pg))
          (loop while (< pg pend) do
            (when (= (gpuown-trapped-p o pg ps) 0)
              (return-from gpuown-any-page-clear-p 1))
            (setq pg (+ pg ps)))
          0))))

(defun gpuown-any-rect-page-clear-p (o base pitch row-bytes rows)
  "Return 1 if any host page overlapping a 2D pitched rectangle (when go-page-size > 0)
   or the exact 2D rectangle (when go-page-size = 0) is now completely untrapped, else 0."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows))
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-any-rect-page-clear-p 0))
  (let ((ps (go-page-size o)))
    (declare (type u64 ps))
    (if (= ps 0)
        (if (= (gpuown-trapped-rect-p o base pitch row-bytes rows) 0) 1 0)
        (let ((r 0))
          (declare (type u32 r))
          (loop while (< r rows) do
            (let ((row-base (+ base (* (the u64 r) (the u64 pitch)))))
              (declare (type u64 row-base))
              (when (/= (gpuown-any-page-clear-p o row-base (the u64 row-bytes)) 0)
                (return-from gpuown-any-rect-page-clear-p 1)))
            (setq r (+ r 1)))
          0))))

(defun gpuown-touch-rect (o base pitch row-bytes rows &optional (is-write 0))
  "Handle CPU/DMA access on a 2D pitched rectangle (ROWS rows of ROW-BYTES at stride PITCH).
   Records 2D tile cooldowns, removes overlapping owners & watches (leaving disjoint
   side-by-side rectangles intact), populates go-land-* (0 .. go-land-count - 1), and returns go-land-count."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows is-write))
  (setf (go-land-count o) 0
        (go-lower-trap o) 0)
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-touch-rect 0))
  (when (= pitch 0)
    (return-from gpuown-touch-rect
      (gpuown-touch o base (* (the u64 row-bytes) (the u64 rows)) is-write)))
  (setf (go-cpu-traps o) (+ (go-cpu-traps o) 1))
  (gpuown-cool-record-rect o base pitch row-bytes rows is-write)
  (let ((size (gpuown-rect-span pitch row-bytes rows))
        (i (go-active-count o))
        (lc 0))
    (declare (type u64 size) (type u32 i lc))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                      (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                      base size pitch row-bytes rows)
          (setq lc (gpuown-land-slot o s lc is-write)))))
    (setf (go-land-count o) lc
          (go-lower-trap o) (if (and (> lc 0) (/= (gpuown-any-rect-page-clear-p o base pitch row-bytes rows) 0)) 1 0))
    lc))

(defun gpuown-subtract-rect (o base pitch row-bytes rows &optional (is-write 1))
  "Subtract a CPU-overwritten 2D pitched rectangle from overlapping same-pitch 2D owners without
   landing their unwritten surviving strips (splitting each into up to 4 disjoint 2D strips).
   If 512 owner slots would overflow, falls back to gpuown-touch-rect so overlapping owners are
   landed into go-land-* rather than dropped.  Any overlapping 1D or differing-pitch owners are
   also landed into go-land-*.  Returns go-land-count (0 on normal 2D trim)."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows is-write))
  (setf (go-land-count o) 0
        (go-lower-trap o) 0)
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-subtract-rect 0))
  (when (= pitch 0)
    (return-from gpuown-subtract-rect
      (gpuown-touch o base (* (the u64 row-bytes) (the u64 rows)) is-write)))
  (let* ((size (gpuown-rect-span pitch row-bytes rows))
         (p (the u64 pitch))
         (ny (floor base p))
         (nx (mod base p))
         (nx2 (+ nx row-bytes))
         (ny2 (+ ny rows))
         (new-2d (if (<= nx2 p) 1 0))
         (owners-freed 0)
         (owner-splits 0)
         (j 0)
         (n (go-active-count o)))
    (declare (type u64 size p ny nx nx2 ny2)
             (type u8 new-2d)
             (type u32 owners-freed owner-splits j n))
    ;; Pass 1: check owner capacity before mutating any slot.
    (loop while (< j n) do
      (let* ((s (aref (go-active o) j))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s))
             (ep (aref (go-pitch o) s))
             (erw (aref (go-row-bytes o) s))
             (erh (aref (go-rows o) s))
             (ek (aref (go-kind o) s)))
        (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek))
        (when (and (= ek +gpuown-kind-owner+)
                   (gpuown-entry-overlap-p eb es ep erw erh base size pitch row-bytes rows))
          (setq owners-freed (+ owners-freed 1))
          (when (and (= new-2d 1) (= ep pitch) (> erw 0) (> erh 0) (<= (+ (mod eb p) erw) p))
            (let* ((ey (floor eb p)) (ex (mod eb p))
                   (ex2 (+ ex erw)) (ey2 (+ ey erh))
                   (my1 (if (> ey ny) ey ny))
                   (my2 (if (< ey2 ny2) ey2 ny2)))
              (declare (type u64 ey ex ex2 ey2 my1 my2))
              (when (< ey ny) (setq owner-splits (+ owner-splits 1)))
              (when (> ey2 ny2) (setq owner-splits (+ owner-splits 1)))
              (when (< my1 my2)
                (when (< ex nx) (setq owner-splits (+ owner-splits 1)))
                (when (> ex2 nx2) (setq owner-splits (+ owner-splits 1))))))))
      (setq j (+ j 1)))
    (let ((owners-after (+ (- (go-owners-active o) owners-freed) owner-splits)))
      (declare (type u64 owners-after))
      (when (> owners-after +gpuown-max+)
        (return-from gpuown-subtract-rect
          (gpuown-touch-rect o base pitch row-bytes rows is-write))))
    (gpuown-cool-record-rect o base pitch row-bytes rows is-write)
    ;; Pass 2: owners first, watches second so watch splits never crowd out owner strips.
    (let ((nsplits 0)
          (lc 0)
          (touched 0))
      (declare (type u32 nsplits lc touched))
      (dotimes (phase 2)
        (let ((want-owner (if (= phase 0) 1 0))
              (i (go-active-count o)))
          (declare (type u8 want-owner) (type u32 i))
          (loop while (> i 0) do
            (setq i (- i 1))
            (let* ((s (aref (go-active o) i))
                   (eb (aref (go-base o) s))
                   (es (aref (go-size o) s))
                   (ep (aref (go-pitch o) s))
                   (erw (aref (go-row-bytes o) s))
                   (erh (aref (go-rows o) s))
                   (ek (aref (go-kind o) s))
                   (is-own (if (= ek +gpuown-kind-owner+) 1 0)))
              (declare (type u32 s ep erw erh) (type u64 eb es) (type u8 ek is-own))
              (when (and (= is-own want-owner)
                         (gpuown-entry-overlap-p eb es ep erw erh base size pitch row-bytes rows))
                (setq touched (+ touched 1))
                (if (and (= new-2d 1) (= ep pitch) (> erw 0) (> erh 0) (<= (+ (mod eb p) erw) p))
                    (let* ((eres (aref (go-resource o) s))
                           (etag (aref (go-tag o) s))
                           (egen (aref (go-gen o) s))
                           (ey (floor eb p)) (ex (mod eb p))
                           (ex2 (+ ex erw)) (ey2 (+ ey erh))
                           (my1 (if (> ey ny) ey ny))
                           (my2 (if (< ey2 ny2) ey2 ny2)))
                      (declare (type u32 eres etag) (type u64 egen ey ex ex2 ey2 my1 my2))
                      (when (< ey ny)
                        (let* ((th (wrap 32 (- ny ey)))
                               (tb (+ (* ey p) ex))
                               (ts (gpuown-rect-span ep erw th)))
                          (declare (type u32 th) (type u64 tb ts))
                          (setq nsplits (gpuown-stage-split o nsplits tb ts ep erw th ek eres etag egen))))
                      (when (> ey2 ny2)
                        (let* ((bh (wrap 32 (- ey2 ny2)))
                               (bb (+ (* ny2 p) ex))
                               (bs (gpuown-rect-span ep erw bh)))
                          (declare (type u32 bh) (type u64 bb bs))
                          (setq nsplits (gpuown-stage-split o nsplits bb bs ep erw bh ek eres etag egen))))
                      (when (< my1 my2)
                        (let ((mh (wrap 32 (- my2 my1))))
                          (declare (type u32 mh))
                          (when (< ex nx)
                            (let* ((lw (wrap 32 (- nx ex)))
                                   (lb (+ (* my1 p) ex))
                                   (ls (gpuown-rect-span ep lw mh)))
                              (declare (type u32 lw) (type u64 lb ls))
                              (setq nsplits (gpuown-stage-split o nsplits lb ls ep lw mh ek eres etag egen))))
                          (when (> ex2 nx2)
                            (let* ((rw (wrap 32 (- ex2 nx2)))
                                   (rb (+ (* my1 p) nx2))
                                   (rs (gpuown-rect-span ep rw mh)))
                              (declare (type u32 rw) (type u64 rb rs))
                              (setq nsplits (gpuown-stage-split o nsplits rb rs ep rw mh ek eres etag egen))))))
                      (gpuown-free-slot o s))
                    (if (= is-own 1)
                        (setq lc (gpuown-land-slot o s lc is-write))
                        (gpuown-free-slot o s))))))))
      ;; Pass 3: insert surviving owner strips first, then watch strips.
      (dotimes (k nsplits)
        (when (= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (dotimes (k nsplits)
        (when (/= (aref (go-split-kind o) k) +gpuown-kind-owner+)
          (gpuown-insert-rect o (aref (go-split-base o) k) (aref (go-split-size o) k)
                              (aref (go-split-pitch o) k) (aref (go-split-row-bytes o) k)
                              (aref (go-split-rows o) k) (aref (go-split-kind o) k)
                              (aref (go-split-resource o) k) (aref (go-split-tag o) k)
                              (aref (go-split-gen o) k) 0)))
      (setf (go-land-count o) lc
            (go-lower-trap o) (if (and (> touched 0) (/= (gpuown-any-rect-page-clear-p o base pitch row-bytes rows) 0)) 1 0))
      lc)))

(defun gpuown-release (o resource)
  "Drop all active owner entries for RESOURCE. Sets go-lower-trap = 1 if any host page
   of any released entry is now completely untrapped. Returns number of entries released."
  (declare (type gpuown o) (type u32 resource))
  (setf (go-lower-trap o) 0)
  (let ((i (go-active-count o))
        (removed 0)
        (any-clear 0))
    (declare (type u32 i removed any-clear))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                   (= (aref (go-resource o) s) resource))
          (let* ((eb (aref (go-base o) s))
                 (es (aref (go-size o) s))
                 (ep (aref (go-pitch o) s))
                 (erw (aref (go-row-bytes o) s))
                 (erh (aref (go-rows o) s)))
            (declare (type u64 eb es) (type u32 ep erw erh))
            (gpuown-free-slot o s)
            (setq removed (+ removed 1))
            (if (> ep 0)
                (when (/= (gpuown-any-rect-page-clear-p o eb ep erw erh) 0)
                  (setq any-clear 1))
                (when (/= (gpuown-any-page-clear-p o eb es) 0)
                  (setq any-clear 1)))))))
    (setf (go-lower-trap o) any-clear)
    removed))

(defun gpuown-invalidate (o base size)
  "Drop all active entries overlapping [BASE, BASE+SIZE) (e.g. guest memory unmap).
   Sets go-lower-trap = 1 if any entry was removed and any host page in [BASE, BASE+SIZE)
   is now untrapped.  Returns count removed."
  (declare (type gpuown o) (type u64 base size))
  (setf (go-lower-trap o) 0)
  (when (= size 0) (return-from gpuown-invalidate 0))
  (let ((i (go-active-count o))
        (removed 0))
    (declare (type u32 i removed))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                      (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                      base size 0 0 0)
          (gpuown-free-slot o s)
          (setq removed (+ removed 1)))))
    (setf (go-lower-trap o) (if (and (> removed 0) (/= (gpuown-any-page-clear-p o base size) 0)) 1 0))
    removed))

(defun gpuown-invalidate-rect (o base pitch row-bytes rows)
  "Drop all active entries overlapping a 2D pitched rectangle. Sets go-lower-trap = 1 if any
   entry was removed and any host page (or exact rect when go-page-size = 0) is now untrapped.
   Returns count removed."
  (declare (type gpuown o) (type u64 base) (type u32 pitch row-bytes rows))
  (setf (go-lower-trap o) 0)
  (when (or (= row-bytes 0) (= rows 0)) (return-from gpuown-invalidate-rect 0))
  (when (= pitch 0)
    (return-from gpuown-invalidate-rect
      (gpuown-invalidate o base (* (the u64 row-bytes) (the u64 rows)))))
  (let ((size (gpuown-rect-span pitch row-bytes rows))
        (i (go-active-count o))
        (removed 0))
    (declare (type u64 size) (type u32 i removed))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-entry-overlap-p (aref (go-base o) s) (aref (go-size o) s)
                                      (aref (go-pitch o) s) (aref (go-row-bytes o) s) (aref (go-rows o) s)
                                      base size pitch row-bytes rows)
          (gpuown-free-slot o s)
          (setq removed (+ removed 1)))))
    (setf (go-lower-trap o) (if (and (> removed 0) (/= (gpuown-any-rect-page-clear-p o base pitch row-bytes rows) 0)) 1 0))
    removed))
