;;;; upload.lisp - inline to memory: a launch latches a destination, and the data words that follow write it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/gpu.c (i2m_launch, i2m_data,
;;;; upload_linear, gpu_i2m_block_now) and src/nx/gpu/maxwell/inline_to_memory_regs.h
;;;; ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/engine_upload.cpp and engine_upload.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2019 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The 3D engine, compute and the inline-to-memory class each have the
;;;; same block of upload registers at method 0x60 (Eden's
;;;; Upload::Registers), with the launch at 0x6C and the data at 0x6D:
;;;;
;;;;   0x60 the bytes of a line      0x64 the destination's pitch (bytes)
;;;;   0x61 the lines                0x65 to 0x6B a block linear
;;;;   0x62 the destination's            destination's block, size, layer
;;;;        address, bits 39:32          and origin
;;;;   0x63 its bits 31:0            0x6C the launch: bit 0, a pitch linear
;;;;                                      destination
;;;;
;;;; The launch owes (bytes of a line) x (lines) bytes; each data word
;;;; brings 4 of them, the low byte first, and a byte goes to its line's
;;;; place: line k at the address plus k x pitch. A data word past the
;;;; bytes owed does nothing.
;;;;
;;;; A block linear destination (the launch's bit 0 clear) is a surface of
;;;; SET_DST_WIDTH bytes by SET_DST_HEIGHT rows in blocks of SET_DST_
;;;; BLOCK_SIZE (gob.lisp): byte c of line k goes to byte ORIGIN_BYTES_X + c
;;;; of row ORIGIN_SAMPLES_Y + k of slice SET_DST_LAYER, as ScarletNX's
;;;; gpu_i2m_block_now (Eden's SwizzleSubrect) places it. A block height
;;;; or depth past the header's THIRTYTWO_GOBS (5) is refused (counted,
;;;; said once): ScarletNX cuts it to 5.
;;;;
;;;; ScarletNX collects the bytes in a buffer that grows to the launch's
;;;; size (64 MiB at most), and writes them all with the last data word.
;;;; Here each data word writes its bytes as it comes, as the engine
;;;; streams its data to memory: no buffer, so no size to fix at build
;;;; time. The bytes in memory at the end are the same; only a read of the
;;;; destination between two data words of one launch sees the difference.
;;;; A launch of more than 64 MiB is still refused (ScarletNX's I2M_MAX: a
;;;; bad register value), counted and said once.
;;;;
;;;; Not done yet: a block linear destination (the launch's bit 0 clear).
;;;; Its data words are taken and dropped; the launch is counted
;;;; (*MX-UNRUN*) and named once. It comes with the block linear layout.

(in-package :dev.gpu.nvgpu)

(defconstant +i2m-max+ (ash 64 20))     ; ScarletNX's I2M_MAX

;; the three classes' upload blocks lie at the same methods, with the same launch fields (gen/methods.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (m '(line-length-in line-count offset-out-upper offset-out pitch-out set-dst-block-size set-dst-width
               set-dst-height set-dst-depth set-dst-layer set-dst-origin-bytes-x set-dst-origin-samples-y launch-dma
               load-inline-data))
    (unless (= (mx-method-index :3d m) (mx-method-index :compute m) (mx-method-index :i2m m))
      (error "the upload method ~A differs between the 3D, compute and inline-to-memory classes" m)))
  (unless (equal (mx-field-find :3d 'launch-dma 'dst-memory-layout) (mx-field-find :i2m 'launch-dma 'dst-memory-layout))
    (error "the upload's launch differs between the 3D and inline-to-memory classes")))

(defun mx-i2m-write8 (ch gva v)
  "Write byte V to GVA for channel CH's upload, accumulating the pending invalidation hull instead of
   calling mx-wrote per byte; flushed on upload completion or at any engine/read sync point."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) gva) (type (unsigned-byte 8) v))
  (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p gva 1) 0))
    (mx-zpass-flush))
  (let ((refused *mx-unmapped*))
    (declare (type (unsigned-byte 64) refused))
    (pt-write gmmu 8 gva v)
    (when (= refused *mx-unmapped*)
      (let ((hi (if (< gva #xFFFFFFFFFFFFFFFF) (+ gva 1) gva)))
        (declare (type (unsigned-byte 64) hi))
        (if (= (aref *mx-i2m-wact* ch) 0)
            (progn
              (setf (aref *mx-i2m-wlo* ch) gva
                    (aref *mx-i2m-whi* ch) hi
                    (aref *mx-i2m-wact* ch) 1)
              (setq *mx-i2m-pending* (+ *mx-i2m-pending* 1)))
            (progn
              (when (< gva (aref *mx-i2m-wlo* ch))
                (setf (aref *mx-i2m-wlo* ch) gva))
              (when (> hi (aref *mx-i2m-whi* ch))
                (setf (aref *mx-i2m-whi* ch) hi)))))))
  nil)

(defun mx-i2m-flush (ch)
  "Issue one mx-wrote-dense (when contiguous linear) or mx-wrote (when 2D pitch/BL hull) for channel CH's pending upload range."
  (declare (type (unsigned-byte 32) ch))
  (when (/= (aref *mx-i2m-wact* ch) 0)
    (let* ((lo (aref *mx-i2m-wlo* ch))
           (hi (aref *mx-i2m-whi* ch))
           (span (if (> hi lo) (- hi lo) 1))
           (len (aref *mx-i2m-len* ch))
           (size (aref *mx-i2m-size* ch))
           (pitch (aref *mx-i2m-pitch* ch))
           (dense (and (= (aref *mx-i2m-linear* ch) 1)
                       (> len 0)
                       (or (<= size len) (= pitch len)))))
      (declare (type (unsigned-byte 64) lo hi span) (type (unsigned-byte 32) len size pitch))
      (setf (aref *mx-i2m-wact* ch) 0
            (aref *mx-i2m-wlo* ch) 0
            (aref *mx-i2m-whi* ch) 0)
      (when (> *mx-i2m-pending* 0)
        (setq *mx-i2m-pending* (- *mx-i2m-pending* 1)))
      (mx-bump-cb-mem-gen)
      (if dense
          (mx-wrote-dense lo span)
          (mx-wrote lo span))))
  nil)

(defun mx-i2m-flush-all ()
  "Flush pending inline-to-memory upload invalidations across all channels (O(1) no-op when none active)."
  (when (/= *mx-i2m-pending* 0)
    (dotimes (ch +channels+)
      (when (/= (aref *mx-i2m-wact* ch) 0)
        (mx-i2m-flush ch))))
  nil)

(defun mx-i2m-release-sem (ch)
  "release channel CH's latched I2M completion semaphore, if any, and clear it"
  (declare (type (unsigned-byte 32) ch))
  (when (/= (aref *mx-i2m-sem-act* ch) 0)
    (let* ((a (aref *mx-i2m-sem-addr* ch))
           (val (aref *mx-i2m-sem-val* ch))
           (one (aref *mx-i2m-sem-one* ch))
           (four (if (= one 0) 1 0)))
      (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) val four) (type (unsigned-byte 8) one))
      (setf (aref *mx-i2m-sem-act* ch) 0)
      (mx-zpass-flush)
      (mx-i2m-flush-all)
      (unless (and (= (mx-syncpt-shim-find a) +no-syncpt+)
                   (/= (mx-try-gpu-semaphore a val 0 four) 0))
        (mx-flush-targets)
        (mx-before-sem-write a (if (= one 0) 16 4))
        (mx-write32 a val)
        (when (= one 0)
          (mx-write32 (+ a 4) 0)
          (mx-write32 (+ a 8) (ldb (byte 32 0) *maxwell-ticks*))
          (mx-write32 (+ a 12) (ldb (byte 32 32) *maxwell-ticks*))))
      (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-gva a) val)))
  nil)

(defun mx-i2m-launch (ch e len lines hi lo pitch exec)
  "the launch of engine E's upload block on channel CH: the destination latched, the bytes owed"
  (declare (type (unsigned-byte 32) ch len lines hi lo pitch exec) (type (unsigned-byte 8) e))
  (mx-i2m-flush ch)
  (let ((size (* len lines)))
    (declare (type (unsigned-byte 64) size))
    (setf (aref *mx-i2m-off* ch) 0 (aref *mx-i2m-size* ch) 0 (aref *mx-i2m-sem-act* ch) 0)
    (if (> size +i2m-max+)
        (mx-refuse-once 0)
        (progn
          (let ((dst-addr (logior (ash (logand hi #xFF) 32) lo))
                (span (max size (* (the (unsigned-byte 64) pitch) (the (unsigned-byte 64) lines)))))
            (declare (type (unsigned-byte 64) dst-addr span))
            (mx-async-cwb-before-write dst-addr span)
            (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p dst-addr span) 0))
              (mx-zpass-flush))
            (setf (aref *mx-i2m-addr* ch) dst-addr (aref *mx-i2m-len* ch) len
                  (aref *mx-i2m-pitch* ch) pitch (aref *mx-i2m-size* ch) size
                  (aref *mx-i2m-linear* ch) (mxf :i2m launch-dma dst-memory-layout exec)))
          (when (mx-is :i2m launch-dma dst-memory-layout blocklinear exec)
            (macrolet ((latch (reg)
                         `(let ((blk (,reg ch set-dst-block-size)))
                            (setf (aref *mx-i2m-x* ch) (,reg ch set-dst-origin-bytes-x)
                                  (aref *mx-i2m-y* ch) (,reg ch set-dst-origin-samples-y)
                                  (aref *mx-i2m-layer* ch) (,reg ch set-dst-layer)
                                  (aref *mx-i2m-width* ch) (,reg ch set-dst-width)
                                  (aref *mx-i2m-height* ch) (,reg ch set-dst-height)
                                  (aref *mx-i2m-blk* ch) (logior (mxf :i2m set-dst-block-size height blk)
                                                                 (ash (mxf :i2m set-dst-block-size depth blk) 4))))))
              (case e (0 (latch reg-3d)) (1 (latch reg-comp)) (otherwise (latch reg-i2m))))
            ;; the origin's fields: the 3D and compute classes' X is 20 bits and Y 16, the I2M class's 21 and 17
            ;; (ScarletNX takes the whole words)
            (setf (aref *mx-i2m-x* ch) (if (= e 2)
                                           (mxf :i2m set-dst-origin-bytes-x v (aref *mx-i2m-x* ch))
                                           (mxf :3d set-dst-origin-bytes-x v (aref *mx-i2m-x* ch)))
                  (aref *mx-i2m-y* ch) (if (= e 2)
                                           (mxf :i2m set-dst-origin-samples-y v (aref *mx-i2m-y* ch))
                                           (mxf :3d set-dst-origin-samples-y v (aref *mx-i2m-y* ch))))
            (when (or (> (logand (aref *mx-i2m-blk* ch) 15) 5) (> (ash (aref *mx-i2m-blk* ch) -4) 5))
              (setf (aref *mx-i2m-size* ch) 0)
              (mx-refuse-once 3)))
          (when (mx-is :i2m launch-dma completion-type release-semaphore exec)
            (macrolet ((latch-sem (reg)
                         `(setf (aref *mx-i2m-sem-addr* ch)
                                (logior (ash (logand (,reg ch set-i2m-semaphore-a) #xFF) 32)
                                        (,reg ch set-i2m-semaphore-b))
                                (aref *mx-i2m-sem-val* ch) (,reg ch set-i2m-semaphore-c))))
              (case e (0 (latch-sem reg-3d)) (1 (latch-sem reg-comp)) (otherwise (latch-sem reg-i2m))))
            (setf (aref *mx-i2m-sem-one* ch)
                  (if (mx-is :i2m launch-dma semaphore-struct-size one-word exec) 1 0)
                  (aref *mx-i2m-sem-act* ch) 1))
          (if (> (aref *mx-i2m-size* ch) 0)
              (mx-stream-note-i2m (aref *mx-i2m-addr* ch) (aref *mx-i2m-size* ch)
                                  (if (mx-is :i2m launch-dma dst-memory-layout blocklinear exec) 1 0))
              (when (= size 0)
                (mx-i2m-release-sem ch))))))
  nil)

(defun mx-i2m-note-hull (ch lo hi)
  "Extend channel CH's pending I2M invalidation hull with [LO, HI)."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) lo hi))
  (if (= (aref *mx-i2m-wact* ch) 0)
      (progn
        (setf (aref *mx-i2m-wlo* ch) lo
              (aref *mx-i2m-whi* ch) hi
              (aref *mx-i2m-wact* ch) 1)
        (setq *mx-i2m-pending* (+ *mx-i2m-pending* 1)))
      (progn
        (when (< lo (aref *mx-i2m-wlo* ch))
          (setf (aref *mx-i2m-wlo* ch) lo))
        (when (> hi (aref *mx-i2m-whi* ch))
          (setf (aref *mx-i2m-whi* ch) hi))))
  nil)

(defun mx-i2m-burst (ch eng use-pool pool-idx src-pa n)
  "Bulk LOAD_INLINE_DATA burst of N words on channel CH for contiguous linear uploads -> words consumed."
  (declare (type (unsigned-byte 32) ch eng pool-idx n) (type (unsigned-byte 8) use-pool)
           (type (unsigned-byte 64) src-pa))
  (when (/= (aref *mx-mme-collecting* ch) 0)
    (return-from mx-i2m-burst 0))
  (let ((off (aref *mx-i2m-off* ch))
        (size (aref *mx-i2m-size* ch))
        (len (aref *mx-i2m-len* ch))
        (pitch (aref *mx-i2m-pitch* ch)))
    (declare (type (unsigned-byte 32) off size len pitch))
    (when (or (>= off size)
              (/= (aref *mx-i2m-linear* ch) 1)
              (/= len pitch))
      (return-from mx-i2m-burst 0))
    (let* ((rem-words (ash (- size off) -2))
           (total (if (< n rem-words) n rem-words))
           (base (aref *mx-i2m-addr* ch))
           (done 0)
           (last-v 0))
      (declare (type (unsigned-byte 32) rem-words total done last-v)
               (type (unsigned-byte 64) base))
      (when (< total 2) (return-from mx-i2m-burst 0))
      (loop while (< done total) do
        (let* ((dst-gva (wrap 64 (+ base off (* 4 (the (unsigned-byte 64) done)))))
               (pg-words (ash (- 4096 (logand dst-gva #xFFF)) -2))
               (rem (- total done))
               (chunk (if (< rem pg-words) rem pg-words))
               (chunk-bytes (* 4 chunk)))
          (declare (type (unsigned-byte 64) dst-gva)
                   (type (unsigned-byte 32) pg-words rem chunk chunk-bytes))
          (when (= chunk 0) (return))
          (let ((wsp (pt-span gmmu dst-gva chunk-bytes +pt-write+)))
            (declare (type (unsigned-byte 128) wsp))
            (when (< (ldb (byte 64 64) wsp) chunk-bytes) (return))
            (let ((dst-pa (ldb (byte 39 0) wsp)))
              (declare (type (unsigned-byte 64) dst-pa))
              (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p dst-gva chunk-bytes) 0))
                (mx-zpass-flush))
              (if (/= use-pool 0)
                  (let ((pbase (+ pool-idx done)))
                    (declare (type (unsigned-byte 32) pbase))
                    (dotimes (k chunk)
                      (let ((v (aref *mx-pb-pool* (+ pbase k))))
                        (declare (type (unsigned-byte 32) v))
                        (setq last-v v)
                        (wmem-write 32 (+ dst-pa (* 4 (the (unsigned-byte 64) k))) v))))
                  (let ((sbase (+ src-pa (* 4 (the (unsigned-byte 64) done))))
                        (k 0))
                    (declare (type (unsigned-byte 64) sbase) (type (unsigned-byte 32) k))
                    (loop while (<= (+ k 2) chunk) do
                      (let* ((b (* 4 (the (unsigned-byte 64) k)))
                             (q (wmem-read 64 (+ sbase b))))
                        (declare (type (unsigned-byte 64) b q))
                        (wmem-write 64 (+ dst-pa b) q)
                        (setq last-v (ldb (byte 32 32) q)
                              k (+ k 2))))
                    (when (< k chunk)
                      (let* ((b (* 4 (the (unsigned-byte 64) k)))
                             (v (wmem-read 32 (+ sbase b))))
                        (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) v))
                        (wmem-write 32 (+ dst-pa b) v)
                        (setq last-v v)))))
              (setq done (+ done chunk))))))
      (when (> done 0)
        (let* ((bytes (* 4 (the (unsigned-byte 64) done)))
               (lo (wrap 64 (+ base off)))
               (hi (wrap 64 (+ lo bytes)))
               (new-off (+ off (* 4 done))))
          (declare (type (unsigned-byte 64) bytes lo hi) (type (unsigned-byte 32) new-off))
          (case eng
            (#x97 (setf (reg-3d ch load-inline-data) last-v))
            (#xC0 (setf (reg-comp ch load-inline-data) last-v))
            (otherwise (setf (reg-i2m ch load-inline-data) last-v)))
          (mx-i2m-note-hull ch lo hi)
          (setf (aref *mx-i2m-off* ch) new-off)
          (when (= new-off size)
            (mx-i2m-flush ch)
            (mx-i2m-release-sem ch))))
      done)))

(defun mx-i2m-data (ch v)
  "a data word of channel CH's launch: its bytes, the low first, up to the bytes owed"
  (declare (type (unsigned-byte 32) ch v))
  (let ((off (aref *mx-i2m-off* ch)) (size (aref *mx-i2m-size* ch)))
    (declare (type (unsigned-byte 32) off size))
    (when (< off size)
      (let ((n (min 4 (- size off))) (len (aref *mx-i2m-len* ch)))
        (declare (type (unsigned-byte 32) n len))
        (if (and (= (aref *mx-i2m-linear* ch) 1) (= n 4) (> len 0))
            (let* ((line (floor off len))
                   (col (- off (* line len))))
              (declare (type (unsigned-byte 32) line col))
              (if (<= (+ col 4) len)
                  (let* ((gva (+ (aref *mx-i2m-addr* ch) (* line (aref *mx-i2m-pitch* ch)) col))
                         (wsp (pt-span gmmu gva 4 +pt-write+)))
                    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 128) wsp))
                    (if (>= (ldb (byte 64 64) wsp) 4)
                        (progn
                          (when (and (> *mx-zpass-n* 0) (/= (mx-zpass-pending-overlaps-p gva 4) 0))
                            (mx-zpass-flush))
                          (wmem-write 32 (ldb (byte 39 0) wsp) v)
                          (mx-i2m-note-hull ch gva (wrap 64 (+ gva 4))))
                        (dotimes (k 4)
                          (mx-i2m-write8 ch (+ gva k) (ldb (byte 8 (* 8 k)) v)))))
                  (dotimes (k 4)
                    (let* ((o (+ off k)) (ln (floor o len)) (cl (- o (* ln len))))
                      (declare (type (unsigned-byte 32) o ln cl))
                      (mx-i2m-write8 ch (+ (aref *mx-i2m-addr* ch) (* ln (aref *mx-i2m-pitch* ch)) cl)
                                     (ldb (byte 8 (* 8 k)) v))))))
            (dotimes (k n)
              (let* ((o (+ off k)) (line (floor o len)) (col (- o (* line len))))
                (declare (type (unsigned-byte 32) o line col))
                (mx-i2m-write8 ch
                               (if (= (aref *mx-i2m-linear* ch) 1)
                                   (+ (aref *mx-i2m-addr* ch) (* line (aref *mx-i2m-pitch* ch)) col)
                                   (let ((blk (aref *mx-i2m-blk* ch)))
                                     (declare (type (unsigned-byte 32) blk))
                                     (wrap 64 (+ (aref *mx-i2m-addr* ch)
                                                 (mx-bl-offset (wrap 32 (+ (aref *mx-i2m-x* ch) col))
                                                               (wrap 32 (+ (aref *mx-i2m-y* ch) line))
                                                               (aref *mx-i2m-layer* ch) (aref *mx-i2m-width* ch)
                                                               (aref *mx-i2m-height* ch) (logand blk 15) (ash blk -4))))))
                               (ldb (byte 8 (* 8 k)) v)))))
        (setf (aref *mx-i2m-off* ch) (+ off n))
        (when (= (+ off n) size)
          (mx-i2m-flush ch)
          (mx-i2m-release-sem ch)))))
  nil)
