;;;; gpuown.lisp - guest- and host-neutral GPU-resident memory ownership state machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks guest physical/virtual address spans whose authoritative bytes currently
;;;; live on the host GPU (owners) or have pending GPU render-target writes (watches).
;;;; Host OS page-trap calls (mprotect / VirtualProtect / userfaultfd) and backend
;;;; readback/publish hooks stay outside this module: every operation here is pure
;;;; static-subset Lisp (ctil-lowerable to C99, zero consing on hot paths) returning
;;;; explicit action flags and populating fixed output arrays.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gpuown-max+ +gpuown-granule-shift+ +gpuown-cool-cap+
            +gpuown-cpu-asked-cooldown+ +gpuown-cpu-wrote-cooldown+
            +gpuown-kind-free+ +gpuown-kind-owner+ +gpuown-kind-watch+
            gpuown make-gpuown *gpuown*
            go-base go-size go-kind go-resource go-tag go-gen go-last-present
            go-active go-active-pos go-active-count
            go-land-base go-land-size go-land-kind go-land-resource go-land-tag go-land-gen go-land-count
            go-lower-trap
            go-watches-armed go-owners-active go-cpu-traps go-lands
            go-bytes-saved go-bytes-landed go-present-seq
            gpuown-reset gpuown-advance-present gpuown-granule-cooldown-p
            gpuown-watch gpuown-begin gpuown-lookup gpuown-trapped-p
            gpuown-touch gpuown-release gpuown-invalidate)))

(defconstant +gpuown-max+ 512)
(defconstant +gpuown-granule-shift+ 16)
(defconstant +gpuown-cool-cap+ 2048)
(defconstant +gpuown-cool-mask+ 2047)
(defconstant +gpuown-cpu-asked-cooldown+ 1200)
(defconstant +gpuown-cpu-wrote-cooldown+ 120)
(defconstant +gpuown-kind-free+ 0)
(defconstant +gpuown-kind-owner+ 1)
(defconstant +gpuown-kind-watch+ 2)

(defstruct (gpuown (:conc-name go-))
  ;; Live ownership & watch entries (indexed 0 .. +gpuown-max+ - 1)
  (base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (resource (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (tag (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (gen (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (last-present (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  ;; Compact list of active entry slots for O(active) scans
  (active (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-pos (make-array 512 :element-type '(unsigned-byte 32) :initial-element 512)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-count 0 :type (unsigned-byte 32))
  (next-slot 0 :type (unsigned-byte 32))
  ;; Non-consing output buffer populated by gpuown-touch for caller to resolve/land
  (land-base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (land-resource (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (land-tag (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (land-gen (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-count 0 :type (unsigned-byte 32))
  (lower-trap 0 :type (unsigned-byte 8))
  ;; Open-addressed 64 KiB granule cooldown table (key = (addr >> 16) + 1; 0 = empty)
  (cool-key (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2048)))
  (cool-asked (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (cool-wrote (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (cool-count 0 :type (unsigned-byte 32))
  ;; Telemetry & present clock (1-based so 0 means never)
  (watches-armed 0 :type (unsigned-byte 64))
  (owners-active 0 :type (unsigned-byte 64))
  (cpu-traps 0 :type (unsigned-byte 64))
  (lands 0 :type (unsigned-byte 64))
  (bytes-saved 0 :type (unsigned-byte 64))
  (bytes-landed 0 :type (unsigned-byte 64))
  (present-seq 1 :type (unsigned-byte 32)))

(declaim (type gpuown *gpuown*))
(defparameter *gpuown* (make-gpuown))

(defun gpuown-overlap-p (a-base a-size b-base b-size)
  "Non-nil when half-open spans [A-BASE, A-BASE+A-SIZE) and [B-BASE, B-BASE+B-SIZE) overlap."
  (declare (type u64 a-base a-size b-base b-size))
  (and (> a-size 0) (> b-size 0)
       (< a-base (+ b-base b-size))
       (< b-base (+ a-base a-size))))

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
  "Record a CPU ask (and optional write) at present-seq for 64 KiB granule KEY."
  (declare (type gpuown o) (type u64 key) (type u32 is-write))
  (when (>= (go-cool-count o) 1536)
    (gpuown-cool-reset o))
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
          (setf (aref (go-cool-asked o) idx) now)
          (when (/= is-write 0)
            (setf (aref (go-cool-wrote o) idx) now))
          (return)))
      (setq idx (logand (+ idx 1) +gpuown-cool-mask+))))
  nil)

(defun gpuown-cool-record-span (o base size is-write)
  "Record CPU ask/write cooldown on every 64 KiB granule overlapping [BASE, BASE+SIZE)."
  (declare (type gpuown o) (type u64 base size) (type u32 is-write))
  (when (= size 0) (return-from gpuown-cool-record-span nil))
  (let* ((g0 (ash base (- +gpuown-granule-shift+)))
         (g1 (ash (+ base (- size 1)) (- +gpuown-granule-shift+)))
         (g g0)
         (steps 0))
    (declare (type u64 g0 g1 g) (type u32 steps))
    (loop while (and (<= g g1) (< steps 256)) do
      (gpuown-cool-record-granule o (+ g 1) is-write)
      (setq g (+ g 1) steps (+ steps 1))))
  nil)

(defun gpuown-granule-cooldown-p (o base size)
  "Return 1 if any 64 KiB granule in [BASE, BASE+SIZE) is in cpu-asked (1200) or cpu-wrote (120) cooldown, else 0."
  (declare (type gpuown o) (type u64 base size))
  (when (= size 0) (return-from gpuown-granule-cooldown-p 0))
  (let* ((g0 (ash base (- +gpuown-granule-shift+)))
         (g1 (ash (+ base (- size 1)) (- +gpuown-granule-shift+)))
         (g g0)
         (now (go-present-seq o))
         (steps 0))
    (declare (type u64 g0 g1 g) (type u32 now steps))
    (loop while (and (<= g g1) (< steps 256)) do
      (let ((idx (gpuown-cool-find o (+ g 1))))
        (declare (type u32 idx))
        (when (< idx +gpuown-cool-cap+)
          (when (or (gpuown-cool-active-p now (aref (go-cool-asked o) idx) +gpuown-cpu-asked-cooldown+)
                    (gpuown-cool-active-p now (aref (go-cool-wrote o) idx) +gpuown-cpu-wrote-cooldown+))
            (return-from gpuown-granule-cooldown-p 1))))
      (setq g (+ g 1) steps (+ steps 1))))
  0)

(defun gpuown-reset (o)
  "Reset all ownership entries, watches, cooldowns, and counters."
  (declare (type gpuown o))
  (dotimes (i +gpuown-max+)
    (setf (aref (go-base o) i) 0
          (aref (go-size o) i) 0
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
  "Find a free entry slot, or evict the oldest watch (falling back to round-robin) when full."
  (declare (type gpuown o))
  (let ((start (go-next-slot o)))
    (declare (type u32 start))
    (dotimes (step +gpuown-max+)
      (let ((s (logand (+ start step) (- +gpuown-max+ 1))))
        (declare (type u32 s))
        (when (= (aref (go-kind o) s) +gpuown-kind-free+)
          (setf (go-next-slot o) (logand (+ s 1) (- +gpuown-max+ 1)))
          (return-from gpuown-alloc-slot s))))
    ;; Prefer evicting a watch over an active owner
    (dotimes (step +gpuown-max+)
      (let ((s (logand (+ start step) (- +gpuown-max+ 1))))
        (declare (type u32 s))
        (when (= (aref (go-kind o) s) +gpuown-kind-watch+)
          (gpuown-free-slot o s)
          (setf (go-next-slot o) (logand (+ s 1) (- +gpuown-max+ 1)))
          (return-from gpuown-alloc-slot s))))
    (gpuown-free-slot o start)
    (setf (go-next-slot o) (logand (+ start 1) (- +gpuown-max+ 1)))
    start))

(defun gpuown-insert (o base size kind resource tag gen)
  (declare (type gpuown o) (type u64 base size gen) (type u8 kind) (type u32 resource tag))
  (let ((s (gpuown-alloc-slot o)))
    (declare (type u32 s))
    (setf (aref (go-base o) s) base
          (aref (go-size o) s) size
          (aref (go-kind o) s) kind
          (aref (go-resource o) s) resource
          (aref (go-tag o) s) tag
          (aref (go-gen o) s) gen
          (aref (go-last-present o) s) (go-present-seq o))
    (gpuown-active-add o s)
    (cond ((= kind +gpuown-kind-owner+)
           (setf (go-owners-active o) (+ (go-owners-active o) 1)
                 (go-bytes-saved o) (+ (go-bytes-saved o) size)))
          ((= kind +gpuown-kind-watch+)
           (setf (go-watches-armed o) (+ (go-watches-armed o) 1))))
    s))

(defun gpuown-watch (o base size tag)
  "Arm watch entries on [BASE, BASE+SIZE) only in gaps not covered by active owners or watches,
   skipping spans in cpu-asked (1200) or cpu-wrote (120) cooldown. Returns 1 if any watch was armed, else 0."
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
                (gpuown-insert o cur gap-size +gpuown-kind-watch+ 0 tag 0)
                (setq armed 1))
              (setq cur next-start)))))
    armed))

(defun gpuown-begin (o base size resource tag gen)
  "Mark [BASE, BASE+SIZE) as GPU-owned by RESOURCE (replacing overlapping watches and trimming/replacing
   overlapping owners). Returns 1 if host trap should be armed, else 0."
  (declare (type gpuown o) (type u64 base size gen) (type u32 resource tag))
  (when (= size 0) (return-from gpuown-begin 0))
  (let ((end (+ base size))
        (i (go-active-count o)))
    (declare (type u64 end) (type u32 i))
    ;; Walk backward over compact active list so removals are safe
    (loop while (> i 0) do
      (setq i (- i 1))
      (let* ((s (aref (go-active o) i))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s))
             (ee (+ eb es))
             (ek (aref (go-kind o) s)))
        (declare (type u32 s) (type u64 eb es ee) (type u8 ek))
        (when (gpuown-overlap-p eb es base size)
          (cond
            ;; Exact or fully contained inside new owner -> remove
            ((and (>= eb base) (<= ee end))
             (gpuown-free-slot o s))
            ;; Existing watch partially overlaps -> trim or split outside [base, end)
            ((= ek +gpuown-kind-watch+)
             (let ((wtag (aref (go-tag o) s)))
               (declare (type u32 wtag))
               (gpuown-free-slot o s)
               (when (< eb base)
                 (gpuown-insert o eb (- base eb) +gpuown-kind-watch+ 0 wtag 0))
               (when (> ee end)
                 (gpuown-insert o end (- ee end) +gpuown-kind-watch+ 0 wtag 0))))
            ;; Overlapping existing owner -> replace if same resource, else trim/drop
            (t
             (let ((ores (aref (go-resource o) s))
                   (otag (aref (go-tag o) s))
                   (ogen (aref (go-gen o) s)))
               (declare (type u32 ores otag) (type u64 ogen))
               (gpuown-free-slot o s)
               (when (< eb base)
                 (gpuown-insert o eb (- base eb) +gpuown-kind-owner+ ores otag ogen))
               (when (> ee end)
                 (gpuown-insert o end (- ee end) +gpuown-kind-owner+ ores otag ogen))))))))
    (gpuown-insert o base size +gpuown-kind-owner+ resource tag gen)
    1))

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
                   (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) addr size))
          (return-from gpuown-lookup s)))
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
        (when (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) addr size)
          (return-from gpuown-trapped-p 1)))
      (setq i (+ i 1))))
  0)

(defun gpuown-touch (o addr size &optional (is-write 0))
  "Handle CPU access/trap on [ADDR, ADDR+SIZE). Records cooldowns, removes overlapping owners & watches,
   populates go-land-* (0 .. go-land-count - 1), sets go-lower-trap, and returns go-land-count."
  (declare (type gpuown o) (type u64 addr size) (type u32 is-write))
  (setf (go-land-count o) 0
        (go-lower-trap o) 0)
  (when (= size 0) (return-from gpuown-touch 0))
  (setf (go-cpu-traps o) (+ (go-cpu-traps o) 1))
  (gpuown-cool-record-span o addr size is-write)
  (let ((i (go-active-count o))
        (lc 0))
    (declare (type u32 i lc))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let* ((s (aref (go-active o) i))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s)))
        (declare (type u32 s) (type u64 eb es))
        (when (gpuown-overlap-p eb es addr size)
          (let ((ek (aref (go-kind o) s))
                (eres (aref (go-resource o) s))
                (etag (aref (go-tag o) s))
                (egen (aref (go-gen o) s)))
            (declare (type u8 ek) (type u32 eres etag) (type u64 egen))
            (when (< lc +gpuown-max+)
              (setf (aref (go-land-base o) lc) eb
                    (aref (go-land-size o) lc) es
                    (aref (go-land-kind o) lc) ek
                    (aref (go-land-resource o) lc) eres
                    (aref (go-land-tag o) lc) etag
                    (aref (go-land-gen o) lc) egen)
              (setq lc (+ lc 1)))
            (gpuown-cool-record-span o eb es is-write)
            (setf (go-lands o) (+ (go-lands o) 1)
                  (go-bytes-landed o) (+ (go-bytes-landed o) es))
            (gpuown-free-slot o s)))))
    (setf (go-land-count o) lc
          (go-lower-trap o) (if (and (> lc 0) (= (gpuown-trapped-p o addr size) 0)) 1 0))
    lc))

(defun gpuown-release (o resource)
  "Drop all active owner entries for RESOURCE. Sets go-lower-trap = 1 if any released span is now untrapped.
   Returns number of entries released."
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
          (let ((eb (aref (go-base o) s))
                (es (aref (go-size o) s)))
            (declare (type u64 eb es))
            (gpuown-free-slot o s)
            (setq removed (+ removed 1))
            (when (= (gpuown-trapped-p o eb es) 0)
              (setq any-clear 1))))))
    (setf (go-lower-trap o) any-clear)
    removed))

(defun gpuown-invalidate (o base size)
  "Drop all active entries overlapping [BASE, BASE+SIZE) (e.g. guest memory unmap).
   Sets go-lower-trap = 1 if any entry was removed and range is now untrapped. Returns count removed."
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
        (when (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) base size)
          (gpuown-free-slot o s)
          (setq removed (+ removed 1)))))
    (setf (go-lower-trap o) (if (and (> removed 0) (= (gpuown-trapped-p o base size) 0)) 1 0))
    removed))
