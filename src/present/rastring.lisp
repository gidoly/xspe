;;;; rastring.lisp - shared declarative compute-rasterizer submission ring, 4 KiB dirty-chunk
;;;; upload tracker, retired-show FIFO, block/data allocator, and deferred FNV-1a RGB hash glue
;;;; over src/core/gfx/gputrack.lisp (shared by swgrvraster.lisp, i9raster.lisp, amraster.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rr-sym (prefix suffix)
    (intern (concatenate 'string (string prefix) (string suffix)) :present))
  (defun rr-var (prefix suffix)
    (intern (concatenate 'string "*" (string prefix) (string suffix) "*") :present)))

;;; ---- 1. Shared ring state variables and utility helpers ----------------------------------------

(defmacro define-raster-ring-state (prefix &key (mem-bits 32) (chunk-hashes t) (param-shadow nil))
  "Declare the shared gputrack-backed rasterizer ring state variables and utility helpers for PREFIX."
  (let ((slot-hash-set     (rr-var prefix "-SLOT-HASH-SET"))
        (slot-show-pending (rr-var prefix "-SLOT-SHOW-PENDING"))
        (slot-show-fence   (rr-var prefix "-SLOT-SHOW-FENCE"))
        (slot-show-w       (rr-var prefix "-SLOT-SHOW-W"))
        (slot-show-h       (rr-var prefix "-SLOT-SHOW-H"))
        (chunk-hashes-v    (rr-var prefix "-CHUNK-HASHES"))
        (param-shadow-v    (rr-var prefix "-PARAM-SHADOW"))
        (open-v            (rr-var prefix "-OPEN"))
        (gpu-wrote-vram    (rr-var prefix "-GPU-WROTE-VRAM"))
        (mem-w             (rr-var prefix "-MEM-W"))
        (mem-h             (rr-var prefix "-MEM-H"))
        (mem-bits-v        (rr-var prefix "-MEM-BITS"))
        (up-slot-bytes     (rr-var prefix "-UP-SLOT-BYTES"))
        (pic-slot-bytes    (rr-var prefix "-PIC-SLOT-BYTES"))
        (up-total          (rr-var prefix "-UP-TOTAL"))
        (out-total         (rr-var prefix "-OUT-TOTAL"))
        (slot-v            (rr-var prefix "-SLOT"))
        (last-out-off      (rr-var prefix "-LAST-OUT-OFF"))
        (track-hi          (rr-var prefix "-TRACK-HI"))
        (up-pos            (rr-var prefix "-UP-POS"))
        (pending-v         (rr-var prefix "-PENDING"))
        (out-w             (rr-var prefix "-OUT-W"))
        (out-h             (rr-var prefix "-OUT-H"))
        (npipes            (rr-var prefix "-NPIPES"))
        (dispatches        (rr-var prefix "-DISPATCHES"))
        (submits           (rr-var prefix "-SUBMITS"))
        (early             (rr-var prefix "-EARLY"))
        (uploads           (rr-var prefix "-UPLOADS"))
        (reads             (rr-var prefix "-READS"))
        (outputs           (rr-var prefix "-OUTPUTS"))
        (gpu-write-fence   (rr-var prefix "-GPU-WRITE-FENCE"))
        (budget            (rr-var prefix "-BUDGET"))
        (align-up-fn       (rr-sym prefix "-ALIGN-UP"))
        (slot-slice-fn     (rr-sym prefix "-SLOT-SLICE"))
        (flush-vram-fn     (rr-sym prefix "-FLUSH-GPU-VRAM-WRITES"))
        (shadow-clear-fn   (rr-sym prefix "-PARAM-SHADOW-CLEAR")))
    `(progn
       (declaim (type (simple-array u8 (3))  ,slot-hash-set ,slot-show-pending))
       (declaim (type (simple-array u64 (3)) ,slot-show-fence))
       (declaim (type (simple-array u32 (3)) ,slot-show-w ,slot-show-h))
       (defvar ,slot-hash-set     (make-array 3 :element-type 'u8  :initial-element 0))
       (defvar ,slot-show-pending (make-array 3 :element-type 'u8  :initial-element 0))
       (defvar ,slot-show-fence   (make-array 3 :element-type 'u64 :initial-element 0))
       (defvar ,slot-show-w       (make-array 3 :element-type 'u32 :initial-element 0))
       (defvar ,slot-show-h       (make-array 3 :element-type 'u32 :initial-element 0))
       ,@(when chunk-hashes
           `((declaim (type (simple-array u64 (4096)) ,chunk-hashes-v))
             (defvar ,chunk-hashes-v (make-array 4096 :element-type 'u64 :initial-element 0))))
       ,@(when param-shadow
           `((declaim (type (simple-array u32 (7)) ,param-shadow-v))
             (defvar ,param-shadow-v (make-array 7 :element-type 'u32 :initial-element 0)
               "CPU-side shadow of param words 0..6 of the active block (avoids WC readback)")))
       (declaim (type u8 ,open-v ,gpu-wrote-vram))
       (declaim (type u32 ,mem-w ,mem-h ,mem-bits-v ,up-slot-bytes ,pic-slot-bytes
                      ,up-total ,out-total ,slot-v ,last-out-off ,track-hi
                      ,up-pos ,pending-v ,out-w ,out-h ,npipes))
       (declaim (type u64 ,dispatches ,submits ,early ,uploads ,reads ,outputs ,gpu-write-fence))
       (defparameter ,open-v 0)
       (defparameter ,gpu-wrote-vram 0)
       (defparameter ,mem-w 0)
       (defparameter ,mem-h 0)
       (defparameter ,mem-bits-v ,mem-bits)
       (defparameter ,up-slot-bytes 0)
       (defparameter ,pic-slot-bytes 0)
       (defparameter ,up-total 0)
       (defparameter ,out-total 0)
       (defparameter ,slot-v 0)
       (defparameter ,last-out-off 0)
       (defparameter ,track-hi 0)
       (defparameter ,up-pos 0)
       (defparameter ,pending-v 0)
       (defparameter ,out-w 0)
       (defparameter ,out-h 0)
       (defparameter ,npipes 0)
       (defparameter ,dispatches 0)
       (defparameter ,submits 0)
       (defparameter ,early 0)
       (defparameter ,uploads 0)
       (defparameter ,reads 0)
       (defparameter ,outputs 0)
       (defparameter ,gpu-write-fence 0)
       (declaim (type gputrack:gputrack-budget ,budget))
       (defvar ,budget (gputrack:make-gputrack-budget))

       (defun ,align-up-fn (v align)
         (declare (type u32 v align))
         (logand (+ v (- align 1)) (lognot (- align 1))))

       (defun ,slot-slice-fn (total n-slots)
         "4 KiB-aligned per-slot slice partitioning TOTAL evenly across N-SLOTS (0 if < 4 KiB per slot)"
         (declare (type u32 total n-slots))
         (if (= n-slots 0)
             0
             (logand (floor total n-slots) #xFFFFF000)))

       (defun ,flush-vram-fn ()
         "propagate pending compute VRAM writes into *GPUTRACK* so CPU upload hash-skips remain sound"
         (when (/= ,gpu-wrote-vram 0)
           (when (> ,track-hi 0)
             (gputrack:gputrack-mark-gpu-write gputrack:*gputrack* 0
                                               (ash (wrap 64 ,track-hi) gputrack:+gputrack-chunk-shift+)
                                               ,gpu-write-fence))
           (setq ,gpu-wrote-vram 0))
         nil)

       ,@(when param-shadow
           `((defun ,shadow-clear-fn ()
               (dotimes (i 7) (setf (aref ,param-shadow-v i) 0))
               nil))))))

;;; ---- 2. Shared FNV-1a RGB hash, retired-show FIFO drain, wait-all & poll-complete --------------

(defmacro define-raster-ring-shows (prefix &key
                                    (gpu-guard nil)
                                    (pre-drain nil)
                                    (show-slot-call nil)
                                    (hash-extra-guard nil)
                                    (hash-pre-body nil)
                                    (hash-let nil)
                                    (hash-let-vars nil)
                                    (hash-read-px nil)
                                    (show-guard nil)
                                    (show-let nil)
                                    (show-let-vars nil)
                                    (show-pre-body nil)
                                    (show-read-px nil)
                                    (before-wait nil)
                                    (wait-fail 0)
                                    (define-slot-hash-hook t))
  "Define <PREFIX>-HASH-RGB-AT, <PREFIX>-SHOW-SLOT-PICTURE, <PREFIX>-DRAIN-SHOWS,
   <PREFIX>-DRAIN-RETIRED-SHOWS, <PREFIX>-WAIT-ALL, and <PREFIX>-POLL-COMPLETE."
  (let ((open-v            (rr-var prefix "-OPEN"))
        (out-total         (rr-var prefix "-OUT-TOTAL"))
        (outputs           (rr-var prefix "-OUTPUTS"))
        (slot-show-pending (rr-var prefix "-SLOT-SHOW-PENDING"))
        (slot-show-fence   (rr-var prefix "-SLOT-SHOW-FENCE"))
        (slot-show-w       (rr-var prefix "-SLOT-SHOW-W"))
        (slot-show-h       (rr-var prefix "-SLOT-SHOW-H"))
        (hash-rgb-fn       (rr-sym prefix "-HASH-RGB-AT"))
        (show-slot-fn      (rr-sym prefix "-SHOW-SLOT-PICTURE"))
        (drain-shows-fn    (rr-sym prefix "-DRAIN-SHOWS"))
        (drain-retired-fn  (rr-sym prefix "-DRAIN-RETIRED-SHOWS"))
        (wait-all-fn       (rr-sym prefix "-WAIT-ALL"))
        (poll-complete-fn  (rr-sym prefix "-POLL-COMPLETE")))
    `(progn
       ,@(when hash-read-px
           `((defun ,hash-rgb-fn (pic-off w h)
               "compute 64-bit FNV-1a RGB hash of W x H RGBA8 pixels at byte PIC-OFF"
               (declare (type u32 pic-off w h))
               (when (or (= ,open-v 0) (= w 0) (= h 0) (> (+ pic-off (* w h 4)) ,out-total)
                         ,@(when hash-extra-guard (list hash-extra-guard)))
                 (return-from ,hash-rgb-fn 0))
               (let (,@hash-let
                     (hash #xCBF29CE484222325))
                 (declare ,@(when hash-let-vars `((type u32 ,@hash-let-vars)))
                          (type u64 hash))
                 ,@hash-pre-body
                 (dotimes (i (* w h))
                   (let* ((px ,hash-read-px)
                          (rgb (logior (ash (ldb (byte 8 0) px) 16)
                                       (ash (ldb (byte 8 8) px) 8)
                                       (ldb (byte 8 16) px))))
                     (declare (type u32 px rgb))
                     (setq hash (wrap 64 (* (logxor hash rgb) #x100000001B3)))))
                 hash))))

       ,@(when (and hash-read-px define-slot-hash-hook)
           `((defun gputrack:gputrack-slot-hash-rgb (slot pic-off width height)
               "gputrack backend hook: compute deferred FNV-1a RGB picture hash for retired SLOT at PIC-OFF"
               (declare (type u32 slot pic-off width height) (ignore slot))
               (,hash-rgb-fn pic-off width height))))

       ,@(when show-read-px
           `((defun ,show-slot-fn (s)
               "present retired slot S's finished picture (or black) to the screen and clear its pending flag"
               (declare (type u32 s))
               (let ((kind (aref ,slot-show-pending s))
                     (w (aref ,slot-show-w s))
                     (h (aref ,slot-show-h s)))
                 (declare (type u8 kind) (type u32 w h))
                 (setf (aref ,slot-show-pending s) 0
                       (aref ,slot-show-fence s) 0)
                 (cond
                   ((= kind 1)
                    (if (and (= ,open-v 1) ,@(when show-guard (list show-guard))
                             (> w 0) (> h 0) (= (present-picture w h) 1))
                        (let (,@show-let
                              (n (* w h)))
                          (declare (type u32 ,@show-let-vars n))
                          ,@show-pre-body
                          (dotimes (i n)
                            (present-picture-put i ,show-read-px))
                          (present-show)
                          (setq ,outputs (+ ,outputs 1)))
                        (present-show-black)))
                   ((= kind 2)
                    (present-show-black))))
               nil)))

       (defun ,drain-shows-fn (limit)
         "present completed slot pictures with show-fence <= min(LIMIT, completed-fence) in strict FIFO order"
         (declare (type u64 limit))
         ,@pre-drain
         (let ((done (min limit (gputrack:gt-completed-fence gputrack:*gputrack*))))
           (declare (type u64 done))
           (dotimes (iter gputrack:+gputrack-max-slots+)
             (declare (ignore iter))
             (let ((best #xFFFFFFFF) (best-f #xFFFFFFFFFFFFFFFF))
               (declare (type u32 best) (type u64 best-f))
               (dotimes (s gputrack:+gputrack-max-slots+)
                 (when (and (/= (aref ,slot-show-pending s) 0)
                            (<= (aref ,slot-show-fence s) done)
                            (< (aref ,slot-show-fence s) best-f))
                   (setq best s best-f (aref ,slot-show-fence s))))
               (if (= best #xFFFFFFFF)
                   (return)
                   ,(or show-slot-call `(,show-slot-fn best))))))
         nil)

       (defun ,drain-retired-fn ()
         "present all completed slot pictures (show-fence <= completed-fence) in strict FIFO fence order"
         (,drain-shows-fn (gputrack:gt-completed-fence gputrack:*gputrack*)))

       (defun ,wait-all-fn ()
         "wait for every in-flight ring slot to finish in FIFO order and drain retired shows -> 1 or 0"
         (when (or (= ,open-v 0) ,@(when gpu-guard (list gpu-guard)))
           (return-from ,wait-all-fn 0))
         ,@before-wait
         (let ((ok (gputrack:gputrack-wait-all gputrack:*gputrack*)))
           (declare (type u32 ok))
           (when (= ok 0)
             (return-from ,wait-all-fn ,wait-fail))
           (,drain-retired-fn)
           1))

       (defun ,poll-complete-fn (completed-fence)
         "non-blocking completion update through GPUTRACK-POLL-COMPLETE, draining any newly-retired shows"
         (declare (type u64 completed-fence))
         (when (= ,open-v 1)
           (gputrack:gputrack-poll-complete gputrack:*gputrack* completed-fence)
           (,drain-retired-fn))
         nil))))

;;; ---- 3. Shared block/data allocation, upload put/get, read-older-pages & default stubs ---------

(defmacro define-raster-ring-ops (prefix &key
                                  (int64-p 1)
                                  (param-bytes 512)
                                  (param-shadow nil)
                                  (block-ensure-room nil)
                                  (block-data-ensure-room nil)
                                  (block-room-ensure-room nil)
                                  (block-alloc-mode :slot)
                                  (block-alloc-fn nil)
                                  (block-data-limit nil)
                                  (block-room-limit nil)
                                  (block-data-err nil)
                                  (on-block-alloc nil)
                                  (on-block-data-alloc nil)
                                  (up-let nil)
                                  (up-let-vars nil)
                                  (up-read32 nil)
                                  (up-write32 nil)
                                  (put-array-fast nil)
                                  (define-put-spans nil)
                                  (define-get nil)
                                  (rb-var nil)
                                  (rb-bytes nil)
                                  (define-xfer-stubs nil)
                                  (define-recs-stubs nil)
                                  (define-read-older-pages nil))
  "Define PRESENT-RASTER-INT64-P, -BLOCK, -BLOCK-DATA, -BLOCK-ROOM, -DATA-WORD, -PUT*, -GET*,
   -READ-OLDER-PAGES, and optional default xfer/recs stubs for PREFIX."
  (let ((open-v         (rr-var prefix "-OPEN"))
        (up-total       (rr-var prefix "-UP-TOTAL"))
        (up-slot-bytes  (rr-var prefix "-UP-SLOT-BYTES"))
        (up-pos         (rr-var prefix "-UP-POS"))
        (slot-v         (rr-var prefix "-SLOT"))
        (last-block-at  (rr-var prefix "-LAST-BLOCK-AT"))
        (param-shadow-v (rr-var prefix "-PARAM-SHADOW"))
        (align-up-fn    (rr-sym prefix "-ALIGN-UP"))
        (shadow-clr-fn  (rr-sym prefix "-PARAM-SHADOW-CLEAR")))
    `(progn
       ,@(when block-ensure-room
           `((defun present-raster-int64-p ()
               ,int64-p)

             (defun present-raster-data-word (at)
               "u32 word index into binding 3 of the first bulk data word of block AT (at AT + 1024)"
               (declare (type u32 at))
               (ash (+ at 1024) -2))

             (defun present-raster-block ()
               "allocate one 512-byte parameter block in the upload ring -> byte offset, or #xFFFFFFFF"
               (when (= ,block-ensure-room 0)
                 (return-from present-raster-block #xFFFFFFFF))
               ,(if (eq block-alloc-mode :custom)
                    `(let ((at (,block-alloc-fn ,param-bytes ,param-bytes)))
                       (declare (type u32 at))
                       (when (= at #xFFFFFFFF)
                         (return-from present-raster-block #xFFFFFFFF))
                       ,@on-block-alloc
                       ,@(when param-shadow `((,shadow-clr-fn)))
                       at)
                    `(let* ((rel (,align-up-fn ,up-pos ,param-bytes))
                            (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* ,slot-v) rel)))
                       (declare (type u32 rel at))
                       (setq ,up-pos (+ rel ,param-bytes))
                       ,@on-block-alloc
                       ,@(when param-shadow `((,shadow-clr-fn)))
                       at)))

             (defun present-raster-block-data (bytes)
               "allocate a 1024-byte parameter block followed by BYTES of bulk data -> byte offset, or #xFFFFFFFF"
               (declare (type u32 bytes))
               (let ((need64 ,(if (eq block-alloc-mode :custom)
                                  `(if (= bytes 0) (wrap 64 ,param-bytes) (+ (wrap 64 1024) (wrap 64 bytes)))
                                  `(+ (wrap 64 1024) (wrap 64 bytes) (wrap 64 ,param-bytes))))
                     (lim (wrap 64 ,(or block-data-limit up-slot-bytes))))
                 (declare (type u64 need64 lim))
                 (when (or (= ,open-v 0)
                           ,(if (eq block-alloc-mode :custom)
                                `(> (+ need64 (wrap 64 ,param-bytes)) lim)
                                `(> need64 lim)))
                   ,@block-data-err
                   (return-from present-raster-block-data #xFFFFFFFF))
                 (let ((need (wrap 32 need64)))
                   (declare (type u32 need))
                   (when (= ,block-data-ensure-room 0)
                     (return-from present-raster-block-data #xFFFFFFFF))
                   ,(if (eq block-alloc-mode :custom)
                        `(let ((at (,block-alloc-fn need ,param-bytes)))
                           (declare (type u32 at))
                           (when (= at #xFFFFFFFF)
                             (return-from present-raster-block-data #xFFFFFFFF))
                           ,@on-block-data-alloc
                           ,@(when param-shadow `((,shadow-clr-fn)))
                           at)
                        `(let* ((rel (,align-up-fn ,up-pos ,param-bytes))
                                (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* ,slot-v) rel)))
                           (declare (type u32 rel at))
                           (setq ,up-pos (if (= bytes 0) (+ rel ,param-bytes) (+ rel 1024 bytes)))
                           ,@on-block-data-alloc
                           ,@(when param-shadow `((,shadow-clr-fn)))
                           at)))))

             (defun present-raster-block-room (bytes)
               "ensure BYTES of upload room fit in one active slot -> 1, or 0"
               (declare (type u32 bytes))
               ,(if block-room-limit
                    `(let ((lim ,block-room-limit))
                       (declare (type u32 lim))
                       (if (and (= ,open-v 1) (<= bytes lim) (= ,block-room-ensure-room 1)) 1 0))
                    `(if (and (= ,open-v 1) (= ,block-room-ensure-room 1)) 1 0)))))

       ,@(when up-write32
           `((defun present-raster-put32 (at v)
               (declare (type u32 at v))
               (when (and (= ,open-v 1) (<= (+ at 4) ,up-total))
                 (let (,@up-let (off at) (val v))
                   (declare (type u32 ,@up-let-vars off val))
                   ,up-write32)
                 ,@(when param-shadow
                     `((let ((blk ,last-block-at))
                         (declare (type u32 blk))
                         (when (and (/= blk #xFFFFFFFF) (>= at blk) (< (- at blk) 28))
                           (setf (aref ,param-shadow-v (ash (- at blk) -2)) v))))))
               nil)

             ,(if put-array-fast
                  `(defmacro present-raster-put-array (at arr count)
                     "bulk-copy COUNT u32 words from ARR[0..COUNT-1] into upload memory at byte offset AT"
                     (let ((atv (gensym "AT")) (cntv (gensym "CNT")) (w0v (gensym "W0")) (iv (gensym "I")))
                       `(let ((,atv ,at) (,cntv ,count))
                          (declare (type u32 ,atv ,cntv))
                          (when (and (= ,',open-v 1) (> ,cntv 0)
                                     (<= (+ (wrap 64 ,atv) (wrap 64 (* (wrap 64 ,cntv) 4))) (wrap 64 ,',up-total)))
                            (let ((,w0v (ash ,atv -2)))
                              (declare (type u32 ,w0v))
                              (dotimes (,iv ,cntv)
                                (setf (aref ,',put-array-fast (+ ,w0v ,iv)) (aref ,arr ,iv)))))
                          nil)))
                  `(defmacro present-raster-put-array (at arr count)
                     "bulk-copy COUNT u32 words from ARR[0..COUNT-1] into upload memory at byte offset AT"
                     (let ((offv (gensym "OFF")) (cntv (gensym "CNT")) (iv (gensym "I")))
                       `(let ((,offv ,at) (,cntv ,count))
                          (declare (type u32 ,offv ,cntv))
                          (dotimes (,iv ,cntv)
                            (present-raster-put32 ,offv (aref ,arr ,iv))
                            (setq ,offv (wrap 32 (+ ,offv 4))))
                          nil))))

             (defun present-raster-put16 (at v)
               (declare (type u32 at v))
               (when (and (= ,open-v 1) (<= (+ at 2) ,up-total))
                 (let* (,@up-let
                        (off (logand at #xFFFFFFFC))
                        (old ,up-read32)
                        (val (if (= (logand at 2) 0)
                                 (logior (logand old #xFFFF0000) (logand v #xFFFF))
                                 (logior (logand old #x0000FFFF) (ash (logand v #xFFFF) 16)))))
                   (declare (type u32 ,@up-let-vars off old val))
                   ,up-write32))
               nil)

             (defun present-raster-put-words (at words from count)
               (declare (type u32 at from count) (type (simple-array u32 (256)) words))
               (when (= ,open-v 1)
                 (let (,@up-let
                       ,@(when param-shadow `((blk ,last-block-at))))
                   ,@(when (or up-let-vars param-shadow)
                       `((declare (type u32 ,@up-let-vars ,@(when param-shadow '(blk))))))
                   (dotimes (i count)
                     (let ((off64 (+ (wrap 64 at) (* (wrap 64 i) 4)))
                           (idx64 (+ (wrap 64 from) (wrap 64 i))))
                       (declare (type u64 off64 idx64))
                       (when (and (< idx64 256) (<= (+ off64 4) (wrap 64 ,up-total)))
                         (let ((off (wrap 32 off64))
                               (val (aref words (wrap 32 idx64))))
                           (declare (type u32 off val))
                           ,up-write32
                           ,@(when param-shadow
                               `((when (and (/= blk #xFFFFFFFF) (>= off blk) (< (- off blk) 28))
                                   (setf (aref ,param-shadow-v (ash (- off blk) -2)) val))))))))))
               nil)))

       ,@(when (and up-write32 define-put-spans)
           `((defun present-raster-put-span (at words from count)
               (declare (type u32 at from count) (type (simple-array u32 (262144)) words))
               (when (= ,open-v 1)
                 (let (,@up-let)
                   ,@(when up-let-vars `((declare (type u32 ,@up-let-vars))))
                   (dotimes (i count)
                     (let ((off64 (+ (wrap 64 at) (* (wrap 64 i) 4)))
                           (idx64 (+ (wrap 64 from) (wrap 64 i))))
                       (declare (type u64 off64 idx64))
                       (when (and (< idx64 262144) (<= (+ off64 4) (wrap 64 ,up-total)))
                         (let ((off (wrap 32 off64))
                               (val (aref words (wrap 32 idx64))))
                           (declare (type u32 off val))
                           ,up-write32))))))
               nil)

             (defun present-raster-put-pages (at words from count)
               (declare (type u32 at from count) (type (simple-array u32 (1048576)) words))
               (when (= ,open-v 1)
                 (let (,@up-let)
                   ,@(when up-let-vars `((declare (type u32 ,@up-let-vars))))
                   (dotimes (i count)
                     (let ((off64 (+ (wrap 64 at) (* (wrap 64 i) 4)))
                           (idx64 (+ (wrap 64 from) (wrap 64 i))))
                       (declare (type u64 off64 idx64))
                       (when (and (< idx64 1048576) (<= (+ off64 4) (wrap 64 ,up-total)))
                         (let ((off (wrap 32 off64))
                               (val (aref words (wrap 32 idx64))))
                           (declare (type u32 off val))
                           ,up-write32))))))
               nil)

             (defun present-raster-put-span64 (at words from count)
               (declare (type u32 at from count) (type (simple-array u64 (524288)) words))
               (when (= ,open-v 1)
                 (let (,@up-let)
                   ,@(when up-let-vars `((declare (type u32 ,@up-let-vars))))
                   (dotimes (i count)
                     (let ((off64 (+ (wrap 64 at) (* (wrap 64 i) 8)))
                           (idx64 (+ (wrap 64 from) (wrap 64 i))))
                       (declare (type u64 off64 idx64))
                       (when (and (< idx64 524288) (<= (+ off64 8) (wrap 64 ,up-total)))
                         (let* ((off (wrap 32 off64))
                                (v64 (aref words (wrap 32 idx64)))
                                (val (wrap 32 v64)))
                           (declare (type u64 v64) (type u32 off val))
                           ,up-write32
                           (setq off (+ off 4) val (ldb (byte 32 32) v64))
                           ,up-write32))))))
               nil)))

       ,@(when define-get
           `((defun present-raster-get (at bytes)
               "read 2-byte or 4-byte little-endian value from the readback buffer at byte offset AT"
               (declare (type u32 at bytes))
               (when (or (= ,open-v 0) (= bytes 0) (> (+ (wrap 64 at) (wrap 64 bytes)) (wrap 64 ,rb-bytes)))
                 (return-from present-raster-get 0))
               (let ((w (aref ,rb-var (ash at -2))))
                 (declare (type u32 w))
                 (if (= bytes 2)
                     (if (= (logand at 2) 0) (logand w #xFFFF) (ldb (byte 16 16) w))
                     w)))

             (defun present-raster-get-span (at words from count)
               "copy COUNT 32-bit words from the readback buffer at byte offset AT into WORDS[FROM..]"
               (declare (type u32 at from count) (type (simple-array u32 (1048576)) words))
               (when (and (= ,open-v 1) (> count 0)
                          (<= (+ (wrap 64 from) (wrap 64 count)) 1048576)
                          (<= (+ (wrap 64 at) (* (wrap 64 count) 4)) (wrap 64 ,rb-bytes)))
                 (let ((w0 (ash at -2)))
                   (declare (type u32 w0))
                   (dotimes (i count)
                     (setf (aref words (+ from i)) (aref ,rb-var (+ w0 i))))))
               nil)))

       ,@(when define-xfer-stubs
           `((defmacro present-raster-xfer-in-place-p () 0)
             (defmacro present-raster-tail-shadow-p () 1)
             (defun present-raster-put64 (at v) (declare (type u32 at) (type u64 v) (ignore at v)) nil)
             (defun present-raster-up-get64 (at) (declare (type u32 at) (ignore at)) 0)
             (defun present-raster-up-alloc (bytes align) (declare (type u32 bytes align) (ignore bytes align)) #xFFFFFFFF)
             (defun present-raster-up-grow (at cur extra) (declare (type u32 at cur extra) (ignore at cur extra)) 0)
             (defun present-raster-up-shrink (at cur used) (declare (type u32 at cur used) (ignore at cur used)) nil)
             (defun present-raster-up-word (at) (declare (type u32 at)) (ash at -2))
             (defun present-raster-up-same-chunk-p (a b) (declare (type u32 a b) (ignore a b)) 1)
             (defun present-raster-xfer-slice-cap () 524288)))

       ,@(when define-recs-stubs
           `((defmacro present-raster-recs-in-place-p () 0)
             (defun present-raster-recs-begin () 0)
             (defun present-raster-recs-room-p (rw sw) (declare (type u32 rw sw) (ignore rw sw)) 0)
             (defun present-raster-recs-flush () nil)
             (defun present-raster-recs-alloc (w) (declare (type u32 w) (ignore w)) #xFFFFFFFF)
             (defun present-raster-recs-alloc-state (w) (declare (type u32 w) (ignore w)) #xFFFFFFFF)
             (defun present-raster-recs-put32 (at v) (declare (type u32 at v) (ignore at v)) nil)
             (defun present-raster-recs-word (at) (declare (type u32 at)) (ash at -2))
             (defun present-raster-dispatch-recs (p at w h) (declare (type u64 p) (type u32 at w h)) (present-raster-dispatch p at w h))))

       ,@(when define-read-older-pages
           `((defun present-raster-read-older-pages (words want older)
               "read back wanted & GPU-newer GS pages into WORDS and clear OLDER -> 0 or -1"
               (declare (type (simple-array u32 (1048576)) words) (type (simple-array u8 (512)) want older))
               (let ((lo 512) (hi 0))
                 (declare (type u32 lo hi))
                 (dotimes (p 512)
                   (when (and (= (aref want p) 1) (= (aref older p) 1))
                     (setq lo (min lo p) hi (max hi p))))
                 (when (> lo hi) (return-from present-raster-read-older-pages 0))
                 (if (/= (present-raster-read 0 (* 2 lo) 1024 (* 2 (+ 1 (- hi lo)))) 0)
                     -1
                     (let ((p lo))
                       (declare (type u32 p))
                       (loop while (<= p hi) do
                         (if (and (= (aref want p) 1) (= (aref older p) 1))
                             (let ((q p))
                               (declare (type u32 q))
                               (loop while (and (<= q hi) (= (aref want q) 1) (= (aref older q) 1)) do
                                 (setf (aref older q) 0)
                                 (setq q (+ q 1)))
                               (present-raster-get-span (* (- p lo) 8192) words (* p 2048) (* (- q p) 2048))
                               (setq p q))
                             (setq p (+ p 1))))
                       0)))))))))

;;; ---- 4. Shared 4 KiB dirty-chunk upload tracking & coalescing ----------------------------------

(defmacro define-raster-ring-upload (prefix &key
                                     (gpu-guard nil)
                                     ensure-room-expr
                                     (up-let nil)
                                     (up-let-vars nil)
                                     row-hash-body
                                     uploaded-hash-body
                                     (sync-before-copy nil)
                                     copy-full-row-expr
                                     copy-subrect-expr)
  "Define PRESENT-RASTER-UPLOAD-BEGIN and PRESENT-RASTER-UPLOAD with 4 KiB dirty-chunk hash-skip
   and contiguous range coalescing over GPUTRACK for slot-ring backends."
  (let ((open-v          (rr-var prefix "-OPEN"))
        (mem-w           (rr-var prefix "-MEM-W"))
        (mem-h           (rr-var prefix "-MEM-H"))
        (mem-bits        (rr-var prefix "-MEM-BITS"))
        (slot-v          (rr-var prefix "-SLOT"))
        (up-slot-bytes   (rr-var prefix "-UP-SLOT-BYTES"))
        (up-pos          (rr-var prefix "-UP-POS"))
        (track-hi        (rr-var prefix "-TRACK-HI"))
        (uploads         (rr-var prefix "-UPLOADS"))
        (align-up-fn     (rr-sym prefix "-ALIGN-UP"))
        (ensure-slot-fn  (rr-sym prefix "-ENSURE-SLOT"))
        (flush-vram-fn   (rr-sym prefix "-FLUSH-GPU-VRAM-WRITES")))
    `(progn
       (defun present-raster-upload-begin (w h)
         "reserve room for W x H elements in the active slot's upload slice -> byte offset, or #xFFFFFFFF"
         (declare (type u32 w h))
         (let* ((elem (if (= ,mem-bits 32) 4 2))
                (bytes64 (* (wrap 64 elem) (wrap 64 w) (wrap 64 h))))
           (declare (type u32 elem) (type u64 bytes64))
           (when (or (= ,open-v 0) (> (+ bytes64 16) (wrap 64 ,up-slot-bytes)))
             (return-from present-raster-upload-begin #xFFFFFFFF))
           (let ((bytes (wrap 32 bytes64)))
             (declare (type u32 bytes))
             (when (= ,ensure-room-expr 0)
               (return-from present-raster-upload-begin #xFFFFFFFF))
             (let* ((rel (,align-up-fn ,up-pos 16))
                    (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* ,slot-v) rel)))
               (declare (type u32 rel at))
               (setq ,up-pos (+ rel bytes))
               at))))

       (defun present-raster-upload (x y w h at)
         "copy W x H elements from upload slice offset AT into local memory (X, Y, W, H), tracking
          4 KiB dirty chunks via GPUTRACK (skipping unchanged full-row 4 KiB chunks and coalescing dirty runs)"
         (declare (type u32 x y w h at))
         (when (or (= ,open-v 0) ,@(when gpu-guard (list gpu-guard)) (= w 0) (= h 0))
           (return-from present-raster-upload nil))
         (when (= (,ensure-slot-fn) 0)
           (return-from present-raster-upload nil))
         (,flush-vram-fn)
         (let (,@up-let
               (tr gputrack:*gputrack*))
           ,@(when up-let-vars `((declare (type u32 ,@up-let-vars))))
           (if (and (= x 0) (= w ,mem-w) (= ,mem-w 1024) (<= (+ y h) ,mem-h) (<= h 4096))
               ;; Full-row 4 KiB chunk path (PS1 & PS2 VRAM: 1024 texels x 4 bytes = 4096 bytes/row == 1 chunk/row)
               (let* ((row-up-bytes (if (= ,mem-bits 32) 4096 2048))
                      (vram-addr (ash (wrap 64 y) gputrack:+gputrack-chunk-shift+))
                      (vram-bytes (ash (wrap 64 h) gputrack:+gputrack-chunk-shift+))
                      (end-c (+ y h))
                      ,@(when sync-before-copy '((synced 0))))
                 (declare (type u32 row-up-bytes end-c ,@(when sync-before-copy '(synced)))
                          (type u64 vram-addr vram-bytes))
                 (gputrack:gputrack-mark-cpu-write tr vram-addr vram-bytes)
                 (when (> end-c ,track-hi)
                   (setq ,track-hi end-c))
                 ,row-hash-body
                 (let ((cursor y))
                   (declare (type u32 cursor))
                   (loop while (< cursor end-c)
                         do (let ((cnt (gputrack:gputrack-next-upload-range tr cursor 0 gputrack:+gt-coalesce-any+)))
                              (declare (type u32 cnt))
                              (when (= cnt 0) (return))
                              (let ((first (gputrack:gt-range-first tr)))
                                (declare (type u32 first))
                                (when (>= first end-c) (return))
                                (let* ((run (min cnt (- end-c first)))
                                       (rel-y (- first y))
                                       (src-at (+ at (* rel-y row-up-bytes))))
                                  (declare (type u32 run rel-y src-at))
                                  ,@(when sync-before-copy
                                      `((when (= synced 0)
                                          (when (= ,sync-before-copy 0)
                                            (return-from present-raster-upload nil))
                                          (setq synced 1))))
                                  ,copy-full-row-expr
                                  ,uploaded-hash-body
                                  (setq ,uploads (+ ,uploads 1)
                                        cursor (+ first run))))))))
               ;; General sub-rectangle upload: track bounding VRAM chunks without hashing partial chunks
               (let* ((vram-addr (wrap 64 (* (+ (* y ,mem-w) x) 4)))
                      (vram-end (wrap 64 (* (+ (* (+ y (- h 1)) ,mem-w) x w) 4)))
                      (vram-bytes (if (> vram-end vram-addr) (- vram-end vram-addr) 0)))
                 (declare (type u64 vram-addr vram-end vram-bytes))
                 (when (> vram-bytes 0)
                   (gputrack:gputrack-mark-cpu-write tr vram-addr vram-bytes)
                   (let ((end-c (wrap 32 (ash (+ vram-end (- gputrack:+gputrack-chunk-bytes+ 1))
                                              (- gputrack:+gputrack-chunk-shift+)))))
                     (declare (type u32 end-c))
                     (when (> end-c ,track-hi)
                       (setq ,track-hi (min end-c (gputrack:gt-chunk-count tr))))))
                 ,@(when sync-before-copy
                     `((when (= ,sync-before-copy 0)
                         (return-from present-raster-upload nil))))
                 ,copy-subrect-expr
                 (when (> vram-bytes 0)
                   (gputrack:gputrack-mark-uploaded tr vram-addr vram-bytes 0 0))
                 (setq ,uploads (+ ,uploads 1)))))
         nil))))

;;; ---- 5. Shared output, sync/deferred RGB hashing, frame-end & status ---------------------------

(defmacro define-raster-ring-tail (prefix &key
                                   (gpu-guard nil)
                                   (ensure-out-slot nil)
                                   (on-output nil)
                                   submit-for-hash
                                   submit-for-settle
                                   (before-settle-wait nil)
                                   (on-hash-later nil)
                                   (pre-frame-end nil)
                                   submit-for-frame
                                   (post-frame-submit nil)
                                   show-settled
                                   (post-frame-end nil)
                                   status-label
                                   (status-after-waits nil)
                                   (status-after-skips nil))
  "Define PRESENT-RASTER-OUTPUT, -HASH-RGB, -HASH-LATER, -HASHES, -HASH-TAKE, -HASHES-SETTLE,
   PRESENT-FRAME-END, and PRESENT-RASTER-STATUS over GPUTRACK for PREFIX."
  (let ((open-v            (rr-var prefix "-OPEN"))
        (pic-slot-bytes    (rr-var prefix "-PIC-SLOT-BYTES"))
        (slot-v            (rr-var prefix "-SLOT"))
        (out-w             (rr-var prefix "-OUT-W"))
        (out-h             (rr-var prefix "-OUT-H"))
        (last-out-off      (rr-var prefix "-LAST-OUT-OFF"))
        (pending-v         (rr-var prefix "-PENDING"))
        (slot-hash-set     (rr-var prefix "-SLOT-HASH-SET"))
        (slot-show-pending (rr-var prefix "-SLOT-SHOW-PENDING"))
        (slot-show-fence   (rr-var prefix "-SLOT-SHOW-FENCE"))
        (slot-show-w       (rr-var prefix "-SLOT-SHOW-W"))
        (slot-show-h       (rr-var prefix "-SLOT-SHOW-H"))
        (npipes            (rr-var prefix "-NPIPES"))
        (dispatches        (rr-var prefix "-DISPATCHES"))
        (submits           (rr-var prefix "-SUBMITS"))
        (early             (rr-var prefix "-EARLY"))
        (uploads           (rr-var prefix "-UPLOADS"))
        (reads             (rr-var prefix "-READS"))
        (outputs           (rr-var prefix "-OUTPUTS"))
        (ensure-slot-fn    (or ensure-out-slot (rr-sym prefix "-ENSURE-SLOT")))
        (wait-all-fn       (rr-sym prefix "-WAIT-ALL"))
        (hash-rgb-fn       (rr-sym prefix "-HASH-RGB-AT"))
        (drain-retired-fn  (rr-sym prefix "-DRAIN-RETIRED-SHOWS")))
    `(progn
       (defun present-raster-output (w h)
         "prepare the active slot's W x H linear RGBA8 output slice (binding 2) before dispatch -> 1, or 0"
         (declare (type u32 w h))
         (when (or (= ,open-v 0) ,@(when gpu-guard (list gpu-guard))
                   (= w 0) (= h 0) (> (* w h 4) ,pic-slot-bytes))
           (return-from present-raster-output 0))
         (when (= (,ensure-slot-fn) 0)
           (return-from present-raster-output 0))
         (let* ((s ,slot-v)
                (pic-off (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s)))
           (declare (type u32 s pic-off))
           (setq ,out-w w
                 ,out-h h
                 ,last-out-off pic-off)
           ,@on-output)
         1)

       (defun present-raster-hash-rgb (image w h)
         "flush pending work, wait for all in-flight slots (retiring older deferred hashes in FIFO order),
          and return the 64-bit FNV-1a RGB hash of W x H RGBA8 pixels"
         (declare (type u32 image w h))
         (when (or (= ,open-v 0) (= image 0) (= w 0) (= h 0) (> (* w h 4) ,pic-slot-bytes))
           (return-from present-raster-hash-rgb 0))
         (let ((pic-off ,last-out-off))
           (declare (type u32 pic-off))
           (when (> ,pending-v 0)
             (setq pic-off (gputrack:gputrack-slot-pic-off gputrack:*gputrack* ,slot-v))
             ,submit-for-hash)
           (when (= (,wait-all-fn) 0)
             (return-from present-raster-hash-rgb 0))
           (setq ,last-out-off pic-off)
           (,hash-rgb-fn pic-off w h)))

       (defun present-raster-hash-later (image w h)
         "defer the FNV-1a RGB hash of picture IMAGE (W x H) until the active slot retires -> 0, or -1"
         (declare (type u32 image w h))
         (when (or (= ,open-v 0) ,@(when gpu-guard (list gpu-guard))
                   (= image 0) (= w 0) (= h 0)
                   (= ,pending-v 0) (> (* w h 4) ,pic-slot-bytes))
           (return-from present-raster-hash-later -1))
         (let ((s ,slot-v))
           (declare (type u32 s))
           (when (/= (aref ,slot-hash-set s) 0)
             (return-from present-raster-hash-later -1))
           (setf (aref ,slot-hash-set s) 1)
           ,@on-hash-later
           (gputrack:gputrack-slot-defer-hash gputrack:*gputrack* s w h)
           0))

       (defun present-raster-hashes ()
         "number of completed deferred RGB picture hashes available in strict FIFO order"
         (if (= ,open-v 0) 0 (gputrack:gputrack-hashes-ready gputrack:*gputrack*)))

       (defun present-raster-hash-take ()
         "pop the oldest completed deferred RGB picture hash (0 when empty)"
         (if (= ,open-v 0) 0 (gputrack:gputrack-hash-take gputrack:*gputrack*)))

       (defun present-raster-hashes-settle ()
         "submit any pending work and wait for every in-flight slot so all deferred hashes and shows finish"
         (when (= ,open-v 1)
           (when (> ,pending-v 0)
             ,submit-for-settle)
           ,@before-settle-wait
           (gputrack:gputrack-hashes-settle gputrack:*gputrack*)
           (,drain-retired-fn))
         nil)

       (defun present-frame-end (p image)
         "end the frame, submitting the active slot onto the gputrack ring and scheduling IMAGE (0: black)
          for FIFO presentation when its slot retires"
         (declare (type present p) (type u32 image) (ignore p))
         (when (= ,open-v 0)
           (present-show-black)
           (return-from present-frame-end nil))
         (gputrack:gputrack-next-epoch gputrack:*gputrack*)
         ,@pre-frame-end
         (if (> ,pending-v 0)
             (let* ((s ,slot-v)
                    (has-img (if (and (/= image 0) (> ,out-w 0) (> ,out-h 0)) 1 0))
                    (f ,submit-for-frame))
               (declare (type u32 s has-img) (type u64 f))
               (if (= f 0)
                   (present-show-black)
                   (progn
                     ,@post-frame-submit
                     (setq ,last-out-off (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s))
                     (setf (aref ,slot-show-pending s) (if (= has-img 1) 1 2)
                           (aref ,slot-show-fence s) f
                           (aref ,slot-show-w s) ,out-w
                           (aref ,slot-show-h s) ,out-h))))
             ;; Nothing pending in the active slot (e.g. synchronous present-raster-hash-rgb already settled it)
             (if (and (/= image 0) (> ,out-w 0) (> ,out-h 0))
                 ,show-settled
                 (present-show-black)))
         ,@post-frame-end
         nil)

       (defun present-raster-status ()
         "print rasterizer counts"
         (let ((tr gputrack:*gputrack*))
           (host-write-string ,(concatenate 'string "present: " status-label " raster: pipelines "))
           (host-write-udec ,npipes)
           (host-write-string ", dispatches ") (host-write-udec ,dispatches)
           (host-write-string ", submissions ") (host-write-udec ,submits)
           (host-write-string " (early ") (host-write-udec ,early) (host-write-string ")")
           (host-write-string ", uploads ") (host-write-udec ,uploads)
           (host-write-string ", reads ") (host-write-udec ,reads)
           (host-write-string ", outputs ") (host-write-udec ,outputs)
           (host-write-string ", ring ") (host-write-udec (gputrack:gt-slot-count tr))
           (host-write-string " slots, waits ") (host-write-udec (gputrack:gt-waits tr))
           ,@status-after-waits
           (host-write-string ", hash-skips ") (host-write-udec (gputrack:gt-hash-skips tr))
           ,@status-after-skips
           (host-newline))
         nil))))
