;;;; m3d.lisp - the 3D engine (MAXWELL_B, 0xB197): the macro unit's upload and calls, the shadow RAM, uploads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/engines.c (maxwell3d_method,
;;;; method_acts, macro_call, shadow_ram, shadowed), mme.c (mme_upload,
;;;; mme_bind, mme_out, mme_reg, mme_run), maxwell3d.c (r3d_const_upload)
;;;; and maxwell_3d_regs.h ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/maxwell_3d.cpp and maxwell_3d.h,
;;;; src/video_core/macro.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2022 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; What this file describes of the 3D engine:
;;;;
;;;;   * the macro code's upload: 0x45 sets where the next code word goes,
;;;;     0x46 is a code word; 0x47 sets the start slot, 0x48 is a macro's
;;;;     start address (both pointers move by one after each word; on GA10F,
;;;;     0x45 and 0x48 name 96-bit instruction groups, three words each)
;;;;   * the macro calls, methods 0xE00 to 0xFFF (open-gpu-doc clb197.h
;;;;     CALL_MME_MACRO / CALL_MME_DATA and NVN/Nouveau driver behaviour):
;;;;     even 0xE00 + 2*n starts macro n with its first parameter, odd
;;;;     0xE01 + 2*n appends parameters to macro n, flushing on a
;;;;     non-matching method, a new even CALL_MME_MACRO, or job end, on the
;;;;     model's macro unit (macro-mme.lisp, macro-mme2.lisp). Drivers send
;;;;     multi-parameter calls with INCREASE_ONCE (mode 5), whereas an
;;;;     INCREASING (mode 1) packet crossing into higher even methods starts
;;;;     new macro calls
;;;;   * the shadow RAM (0x49, its mode in bits 1:0): with mode 0 or 1 a
;;;;     write of a register from 0x80 up also goes to the shadow RAM, with
;;;;     mode 2 it does not, with mode 3 the shadow RAM's value replaces the
;;;;     value written. The inline index and constant buffer data methods
;;;;     are not shadowed
;;;;   * the upload block (0x60 to 0x6D, upload.lisp)
;;;;   * SYNC_INFO (0xB2): with bit 20 (the ROP's writes done), an
;;;;     increment of the syncpoint in bits 15:0; without it, nothing
;;;;     (counted, said once), as ScarletNX does
;;;;   * the constant buffer's data (0x8E4 to 0x8F3): each word goes to the
;;;;     buffer's address (0x8E1, 0x8E2) plus its offset (0x8E3), and the
;;;;     offset moves by 4. ScarletNX holds the words of a batch and writes
;;;;     them together; the bytes are the same
;;;;   * FIRMWARE_CALL_4 (0x8C4): the scratch register 0xD00 becomes 1
;;;;
;;;; The barriers and cache invalidations (0x44, 0x87, 0x369, 0x378, 0x3DD,
;;;; 0x3DF, 0x4A2, 0x509, 0x50A) order the GPU's work: every method call
;;;; here is done before the next, so they only store their value. The
;;;; methods that draw, clear or bind (DEFINE-MX-UNRUN below) come with the
;;;; 3D state; the report semaphore is report.lisp's.
;;;;
;;;; A channel starts from the register defaults of MX-3D-RESET (below).
;;;; A macro that a method stops (a report acquire that waits) goes on
;;;; from there in ScarletNX; here each macro runs to its end, and the wait
;;;; starts after it (report.lisp, said once).

(in-package :dev.gpu.nvgpu)

;;; ---- the macro calls --------------------------------------------------------------------------------------------
;;;
;;; The model's macro unit (its :macro, model/<name>.lisp) runs a call: macro-mme.lisp (the GM20B's, src/isa/nvmme model mme)
;;; or macro-mme2.lisp (the GA10F's, src/isa/nvmme model mme2) defines MX-MACRO-RUN, MX-MACRO-CHANNEL-RESET and
;;; MX-MACRO-COUNTS-RESET. This file collects a call's parameters, the same for both.

(declaim (type (unsigned-byte 64) *mx-macros*) (type (unsigned-byte 8) *mx-in-macro*)
         (type (simple-array (unsigned-byte 8) (128)) *mx-xfb-reload*))
(defparameter *mx-xfb-reload* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mx-xfb-reload (ch)
  "Bitmask (bits 0..3) of stream-out buffers whose write pointer was reloaded on channel CH."
  (declare (type (unsigned-byte 32) ch))
  (aref *mx-xfb-reload* ch))

(defun mx-xfb-clear-reload (ch &optional (mask #xF))
  "Clear reload bits in MASK from channel CH's stream-out reload bitmask."
  (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 8) mask))
  (setf (aref *mx-xfb-reload* ch) (logand (aref *mx-xfb-reload* ch) (lognot mask)))
  nil)
(defparameter *mx-macros* 0)            ; the calls run
(defparameter *mx-in-macro* 0)          ; 1 while a call runs: a method that waits says so (report.lisp)

;;; ---- the methods ------------------------------------------------------------------------------------------------

(defun mx-mme-set-ptr (ch v)
  "set channel CH's MME code upload word pointer from register value V"
  (declare (type (unsigned-byte 32) ch v))
  (setf (aref *mx-mme-upload* ch) (mx-model-case (:ga10f (wrap 32 (* v 3))) (t v)))
  nil)

(declaim (notinline mx-macro-code-invalidate))
(defun mx-macro-code-invalidate (ch pc)
  "drop any cached decode for channel CH's macro word PC (defined by macro-mme.lisp)"
  (declare (type (unsigned-byte 32) ch pc) (ignorable ch pc))
  nil)

(defun mx-mme-load-code (ch v)
  "write code word V at channel CH's upload pointer and advance it"
  (declare (type (unsigned-byte 32) ch v))
  (let ((ptr (aref *mx-mme-upload* ch)))
    (declare (type (unsigned-byte 32) ptr))
    (setf (mx-mme-code ch ptr) v
          (aref *mx-mme-upload* ch) (wrap 32 (1+ ptr)))
    (mx-macro-code-invalidate ch ptr))
  nil)

(defun mx-mme-set-start-ptr (ch v)
  "set channel CH's MME start-address slot pointer to V"
  (declare (type (unsigned-byte 32) ch v))
  (setf (aref *mx-mme-start-ptr* ch) v)
  nil)

(defun mx-mme-load-start (ch v)
  "bind the next macro start slot of channel CH to V and advance the slot pointer"
  (declare (type (unsigned-byte 32) ch v))
  (let ((slot (aref *mx-mme-start-ptr* ch)))
    (declare (type (unsigned-byte 32) slot))
    (setf (mx-mme-start ch slot) (mx-model-case (:ga10f (wrap 32 (* v 3))) (t v))
          (aref *mx-mme-start-ptr* ch) (wrap 32 (1+ slot))))
  nil)

(defmethod-mx :3d load-mme-instruction-ram-pointer (ch v i last) (mx-mme-set-ptr ch v))
(defmethod-mx :3d load-mme-instruction-ram (ch v i last) (mx-mme-load-code ch v))
(defmethod-mx :3d load-mme-start-address-ram-pointer (ch v i last) (mx-mme-set-start-ptr ch v))
(defmethod-mx :3d load-mme-start-address-ram (ch v i last) (mx-mme-load-start ch v))
(defmethod-mx :3d set-mme-shadow-ram-control (ch v i last)
  (setf (aref *mx-shadow-mode* ch) (mxf :3d set-mme-shadow-ram-control mode v)))

(defmethod-mx :3d launch-dma (ch v i last)
  (mx-i2m-launch ch 0 (reg-3d ch line-length-in) (reg-3d ch line-count) (reg-3d ch offset-out-upper)
                 (reg-3d ch offset-out) (reg-3d ch pitch-out) v))
(defmethod-mx :3d load-inline-data (ch v i last)
  (mx-i2m-data ch v))

(defmethod-mx :3d increment-sync-point (ch v i last)
  (if (mx-is :3d increment-sync-point condition rop-writes-done v)
      (let ((sid (mxf :3d increment-sync-point index v)))
        (declare (type (unsigned-byte 32) sid))
        (when (= (mx-async-cwb-try-defer-syncpt sid) 0)
          (maxwell-syncpt-incr sid)
          (mx-stream-note-signal +mx-q-3d+ (mx-stream-sync-id-sp sid) (maxwell-syncpt-read sid))))
      (progn (setq *mx-skipped* (+ *mx-skipped* 1))
             (when (mx-say-once 9)
               (say 0 "maxwell: SYNC_INFO 0x" (hex v 8) " without bit 20 does not increment its syncpoint")))))

(defmethod-mx :3d set-falcon04 (ch v i last)
  (setf (reg-3d ch set-mme-shadow-scratch 0) 1))

(defmethod-mx :3d (load-constant-buffer 16) (ch v i last)
  (let ((addr (+ (logior (ash (mxf :3d set-constant-buffer-selector-b address-upper
                                   (reg-3d ch set-constant-buffer-selector-b))
                              32)
                         (reg-3d ch set-constant-buffer-selector-c))
                 (reg-3d ch load-constant-buffer-offset))))
    (declare (type (unsigned-byte 64) addr))
    (let ((wb-pruned (mx-before-cb-write addr 4)))
      (declare (type (unsigned-byte 32) wb-pruned))
      (when (or (/= wb-pruned 0) (/= (mx-read32 addr) v))
        (mx-write32 addr v)
        (mx-bump-cb-mem-gen))))
  (setf (reg-3d ch load-constant-buffer-offset) (wrap 32 (+ (reg-3d ch load-constant-buffer-offset) 4))))

(defun mx-3d-cb-burst (ch m mode use-pool pool-idx src-pa n)
  "Bulk LOAD_CONSTANT_BUFFER burst of N words on channel CH from *MX-PB-POOL* (USE-POOL=1) or guest PA SRC-PA -> words consumed."
  (declare (type (unsigned-byte 32) ch m pool-idx n) (type (unsigned-byte 8) mode use-pool)
           (type (unsigned-byte 64) src-pa))
  (when (/= (aref *mx-mme-collecting* ch) 0)
    (return-from mx-3d-cb-burst 0))
  (let* ((cb-base (logior (ash (mxf :3d set-constant-buffer-selector-b address-upper
                                    (reg-3d ch set-constant-buffer-selector-b))
                               32)
                          (reg-3d ch set-constant-buffer-selector-c)))
         (cb-off (reg-3d ch load-constant-buffer-offset))
         (done 0)
         (dirty-act 0)
         (dirty-lo 0)
         (dirty-hi 0)
         (last-v 0))
    (declare (type (unsigned-byte 64) cb-base dirty-lo dirty-hi)
             (type (unsigned-byte 32) cb-off done last-v)
             (type (unsigned-byte 8) dirty-act))
    ;; Unaligned CB base/offset: fall back to per-word dispatch
    (when (/= (logand (+ cb-base cb-off) 3) 0)
      (return-from mx-3d-cb-burst 0))
    (loop while (< done n) do
      (let* ((cur-off (wrap 32 (+ cb-off (* 4 done))))
             (wrap-words (ash (- #x100000000 (the (unsigned-byte 64) cur-off)) -2))
             (dst-gva (+ cb-base cur-off))
             (pg-words (ash (- 4096 (logand dst-gva #xFFF)) -2))
             (rem (- n done))
             (chunk (min rem pg-words (wrap 32 (min wrap-words #xFFFFFFFF))))
             (chunk-bytes (* 4 chunk)))
        (declare (type (unsigned-byte 32) cur-off pg-words rem chunk chunk-bytes)
                 (type (unsigned-byte 64) wrap-words dst-gva))
        (when (= chunk 0) (return))
        ;; Guard against syncpt shim pages or MMIO syncpt window
        (when (or (and (< dst-gva #x1000300) (> (+ dst-gva chunk-bytes) #x1000000))
                  (and (/= *sp-gva-lo* 0) (< dst-gva *sp-gva-hi*) (> (+ dst-gva chunk-bytes) *sp-gva-lo*)))
          (return))
        (let ((wsp (pt-span gmmu dst-gva chunk-bytes +pt-write+)))
          (declare (type (unsigned-byte 128) wsp))
          (when (< (ldb (byte 64 64) wsp) chunk-bytes) (return))
          ;; In :fine mode also ensure read permission since load-constant-buffer reads before writing
          (when (eq (pt-form gmmu) :fine)
            (let ((rsp (pt-span gmmu dst-gva chunk-bytes +pt-read+)))
              (declare (type (unsigned-byte 128) rsp))
              (when (< (ldb (byte 64 64) rsp) chunk-bytes) (return))))
          (let ((dst-pa (ldb (byte 39 0) wsp)))
            (declare (type (unsigned-byte 64) dst-pa))
            (when (and (> *mx-zpass-n* 0)
                       (/= (mx-zpass-pending-overlaps-p dst-gva chunk-bytes) 0))
              (mx-zpass-flush))
            (when (/= (mx-before-cb-write dst-gva chunk-bytes) 0)
              (if (= dirty-act 0)
                  (setq dirty-act 1 dirty-lo dst-gva dirty-hi (+ dst-gva chunk-bytes))
                  (progn
                    (when (< dst-gva dirty-lo) (setq dirty-lo dst-gva))
                    (when (> (+ dst-gva chunk-bytes) dirty-hi) (setq dirty-hi (+ dst-gva chunk-bytes))))))
            (if (/= use-pool 0)
                (let ((pbase (+ pool-idx done)))
                  (declare (type (unsigned-byte 32) pbase))
                  (if (= mode +pb-non-increasing+)
                      (dotimes (k chunk)
                        (let ((v (aref *mx-pb-pool* (+ pbase k)))
                              (off-b (* 4 (the (unsigned-byte 64) k))))
                          (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) off-b))
                          (setq last-v v)
                          (unless (= (wmem-read 32 (+ dst-pa off-b)) v)
                            (wmem-write 32 (+ dst-pa off-b) v)
                            (let ((g (+ dst-gva off-b)))
                              (declare (type (unsigned-byte 64) g))
                              (if (= dirty-act 0)
                                  (setq dirty-act 1 dirty-lo g dirty-hi (+ g 4))
                                  (progn
                                    (when (< g dirty-lo) (setq dirty-lo g))
                                    (when (> (+ g 4) dirty-hi) (setq dirty-hi (+ g 4)))))))))
                      (dotimes (k chunk)
                        (let ((v (aref *mx-pb-pool* (+ pbase k)))
                              (off-b (* 4 (the (unsigned-byte 64) k))))
                          (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) off-b))
                          (setq last-v v)
                          (setf (mx-r3d ch (+ m done k)) v)
                          (unless (= (wmem-read 32 (+ dst-pa off-b)) v)
                            (wmem-write 32 (+ dst-pa off-b) v)
                            (let ((g (+ dst-gva off-b)))
                              (declare (type (unsigned-byte 64) g))
                              (if (= dirty-act 0)
                                  (setq dirty-act 1 dirty-lo g dirty-hi (+ g 4))
                                  (progn
                                    (when (< g dirty-lo) (setq dirty-lo g))
                                    (when (> (+ g 4) dirty-hi) (setq dirty-hi (+ g 4)))))))))))
                (let ((sbase (+ src-pa (* 4 (the (unsigned-byte 64) done)))))
                  (declare (type (unsigned-byte 64) sbase))
                  (if (= mode +pb-non-increasing+)
                      (dotimes (k chunk)
                        (let* ((off-b (* 4 (the (unsigned-byte 64) k)))
                               (v (wmem-read 32 (+ sbase off-b))))
                          (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) off-b))
                          (setq last-v v)
                          (unless (= (wmem-read 32 (+ dst-pa off-b)) v)
                            (wmem-write 32 (+ dst-pa off-b) v)
                            (let ((g (+ dst-gva off-b)))
                              (declare (type (unsigned-byte 64) g))
                              (if (= dirty-act 0)
                                  (setq dirty-act 1 dirty-lo g dirty-hi (+ g 4))
                                  (progn
                                    (when (< g dirty-lo) (setq dirty-lo g))
                                    (when (> (+ g 4) dirty-hi) (setq dirty-hi (+ g 4)))))))))
                      (dotimes (k chunk)
                        (let* ((off-b (* 4 (the (unsigned-byte 64) k)))
                               (v (wmem-read 32 (+ sbase off-b))))
                          (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) off-b))
                          (setq last-v v)
                          (setf (mx-r3d ch (+ m done k)) v)
                          (unless (= (wmem-read 32 (+ dst-pa off-b)) v)
                            (wmem-write 32 (+ dst-pa off-b) v)
                            (let ((g (+ dst-gva off-b)))
                              (declare (type (unsigned-byte 64) g))
                              (if (= dirty-act 0)
                                  (setq dirty-act 1 dirty-lo g dirty-hi (+ g 4))
                                  (progn
                                    (when (< g dirty-lo) (setq dirty-lo g))
                                    (when (> (+ g 4) dirty-hi) (setq dirty-hi (+ g 4))))))))))))
            (setq done (+ done chunk))))))
    (when (> done 0)
      (when (= mode +pb-non-increasing+)
        (setf (mx-r3d ch m) last-v))
      (setf (reg-3d ch load-constant-buffer-offset) (wrap 32 (+ cb-off (* 4 done))))
      (when (/= dirty-act 0)
        (mx-wrote dirty-lo (- dirty-hi dirty-lo))
        (mx-bump-cb-mem-gen)))
    done))

(defun mx-mme-flush (ch)
  "if channel CH has a pending macro call collecting parameters, execute it now"
  (declare (type (unsigned-byte 32) ch))
  (when (/= (aref *mx-mme-collecting* ch) 0)
    (let ((idx (aref *mx-mme-index* ch))
          (np (aref *mx-mme-np* ch))
          (comp (aref *mx-mme-comp* ch)))
      (declare (type (unsigned-byte 32) idx np) (type (unsigned-byte 8) comp))
      (setf (aref *mx-mme-collecting* ch) 0)
      (let ((prev-in *mx-in-macro*))
        (declare (type (unsigned-byte 8) prev-in))
        (setq *mx-in-macro* 1)
        (if (= comp 1)
            (mx-model-case (:ga10f (mx-macro-run-in ch idx np 1))
                           (t (mx-macro-run ch idx np)))
            (mx-macro-run ch idx np))
        (setq *mx-in-macro* prev-in))))
  nil)

(defun mx-mme-before-method (ch cls m)
  "flush any pending macro call on channel CH unless (CLS, M) is a matching CALL_MME_DATA continuation"
  (declare (type (unsigned-byte 32) ch cls m))
  (when (/= (aref *mx-mme-collecting* ch) 0)
    (let ((eng (logand cls #xFF))
          (base (mxr :3d call-mme-macro)))
      (declare (type (unsigned-byte 32) eng base))
      (unless (and (if (= (aref *mx-mme-comp* ch) 1) (= eng #xC0) (= eng #x97))
                   (>= m base)
                   (< m (+ base 512))
                   (= (logand (- m base) 1) 1)
                   (= (ash (- m base) -1) (aref *mx-mme-index* ch)))
        (mx-mme-flush ch))))
  nil)

(defun mx-mme-collect-param (ch v i comp)
  "collect one parameter V of a macro call on method offset I of channel CH on engine COMP (0 :3d, 1 :compute)"
  (declare (type (unsigned-byte 32) ch v i) (type (unsigned-byte 8) comp))
  (let ((idx (ash i -1))
        (is-data (= (logand i 1) 1)))
    (declare (type (unsigned-byte 32) idx))
    (if is-data
        (unless (and (/= (aref *mx-mme-collecting* ch) 0)
                     (= (aref *mx-mme-index* ch) idx)
                     (= (aref *mx-mme-comp* ch) comp))
          (mx-mme-flush ch)
          (return-from mx-mme-collect-param nil))
        (progn
          (when (/= (aref *mx-mme-collecting* ch) 0)
            (mx-mme-flush ch))
          (setf (aref *mx-mme-collecting* ch) 1
                (aref *mx-mme-index* ch) idx
                (aref *mx-mme-comp* ch) comp
                (aref *mx-mme-np* ch) 0)))
    (if (< (aref *mx-mme-np* ch) +mme-params+)
        (setf (mx-mme-param ch (aref *mx-mme-np* ch)) v
              (aref *mx-mme-np* ch) (+ (aref *mx-mme-np* ch) 1))
        (progn (setq *mx-skipped* (+ *mx-skipped* 1))
               (when (mx-say-once 10)
                 (say 0 "maxwell: a macro call's parameters past " (udec +mme-params+) " are dropped")))))
  nil)

(defmethod-mx :3d (call-mme-macro 512) (ch v i last)
  (mx-mme-collect-param ch v i 0))

(defmethod-mx :3d invalidate-shader-caches-no-wfi (ch v i last)
  (declare (ignore ch i last))
  (when (/= (mxf :3d invalidate-shader-caches-no-wfi instruction v) 0)
    (mx-bump-prog-gen)
    (dotimes (c 128) (setf (aref *mx-3d-dirty* c) (logior (aref *mx-3d-dirty* c) #x100)))
    (mx-invalidate-shader-cache))
  nil)

(defmethod-mx :3d invalidate-shader-caches (ch v i last)
  (declare (ignore ch i last))
  (when (/= (mxf :3d invalidate-shader-caches instruction v) 0)
    (mx-bump-prog-gen)
    (dotimes (c 128) (setf (aref *mx-3d-dirty* c) (logior (aref *mx-3d-dirty* c) #x100)))
    (mx-invalidate-shader-cache))
  nil)

(defmethod-mx :3d set-attribute-default (ch v i last)
  (declare (ignore ch i last))
  (mx-bump-prog-gen)
  (when (mx-say-once 31)
    (say 0 "maxwell: SET_ATTRIBUTE_DEFAULT (0x584) set to 0x" (hex v 8)
         " (diffuse=" (udec (mxf :3d set-attribute-default color-front-diffuse v))
         " specular=" (udec (mxf :3d set-attribute-default color-front-specular v))
         " generic=" (udec (mxf :3d set-attribute-default generic-vector v))
         " tex=" (udec (mxf :3d set-attribute-default fixed-fnc-texture v))
         " dx9c0=" (udec (mxf :3d set-attribute-default dx9-color0 v))
         " dx9c1=" (udec (mxf :3d set-attribute-default dx9-color1-to-color15 v))
         ")"))
  nil)

;; The GPU keeps the texture headers and samplers that it read until a program says that they changed, or sets another pool
(defmacro define-mx-tex-units-forget (&rest methods)
  `(progn ,@(mapcar (lambda (m) `(defmethod-mx :3d ,m (ch v i last) (declare (ignore ch v i last)) (mx-bump-tex-pool-gen) (mx-tex-units-forget 0) nil)) methods)))
(define-mx-tex-units-forget invalidate-texture-header-cache invalidate-texture-header-cache-no-wfi
                            invalidate-sampler-cache invalidate-sampler-cache-no-wfi)
(mx-model-case (:ga10f nil)
               (t (define-mx-tex-units-forget invalidate-texture-header-cache-all invalidate-sampler-cache-all)))

(declaim (type (simple-array (unsigned-byte 64) (7)) *mx-pools-seen*))
(defparameter *mx-pools-seen* (make-array 7 :element-type '(unsigned-byte 64) :initial-element 0)
  "the channel and the value of the last write to each register that says where a handle's header and sampler are")
(defmacro define-mx-pool-methods (&rest methods)
  "a pool that is set again as it was is the same pool: programs do so at the start of each command buffer"
  `(progn ,@(loop for m in methods for k from 0
                  collect `(defmethod-mx :3d ,m (ch v i last)
                             (declare (ignore i last))
                             (let ((now (logior v (ash (the (unsigned-byte 64) ch) 32))))
                               (declare (type (unsigned-byte 64) now))
                               (unless (= (aref *mx-pools-seen* ,k) now)
                                 (setf (aref *mx-pools-seen* ,k) now)
                                 (mx-bump-tex-pool-gen)
                                 (mx-tex-units-forget 0)))
                             ,@(unless (eq m 'set-sampler-binding)
                                 '((mx-tic-tsc-pool-note-3d ch)))
                             nil))))
(define-mx-pool-methods set-tex-header-pool-a set-tex-header-pool-b set-tex-header-pool-c
                        set-tex-sampler-pool-a set-tex-sampler-pool-b set-tex-sampler-pool-c set-sampler-binding)

;; Methods that MAXWELL_B's header leaves as holes, which Eden's Maxwell3D::Regs and ScarletNX's
;; maxwell_3d_regs.h ([SCARLETNX]) name: DRAW_TEXTURE's 12 registers (the destination's x, y, width and height
;; in 20.12, du and dv in 32.32 with the low word first, the texture and the sampler, the source's x and y in
;; 20.12; the last starts the draw) and two cache operations that only order work (ScarletNX names 0x3DD
;; INVALIDATE_TEXTURE_DATA_CACHE; the header's method of that name is 0x4CE)
(define-mx-extra :3d
  (draw-texture-dst-x0 #x420 () ((v 31 0))) (draw-texture-dst-y0 #x421 () ((v 31 0)))
  (draw-texture-dst-width #x422 () ((v 31 0))) (draw-texture-dst-height #x423 () ((v 31 0)))
  (draw-texture-dx-du-frac #x424 () ((v 31 0))) (draw-texture-dx-du-int #x425 () ((v 31 0)))
  (draw-texture-dy-dv-frac #x426 () ((v 31 0))) (draw-texture-dy-dv-int #x427 () ((v 31 0)))
  (draw-texture-src-sampler #x428 () ((index 11 0))) (draw-texture-src-texture #x429 () ((index 19 0)))
  (draw-texture-src-x0 #x42A () ((v 31 0))) (draw-texture-src-y0 #x42B () ((v 31 0)))
  (texture-data-cache-3dd #x3DD () ((v 31 0))) (tiled-cache-barrier #x3DF () ((v 31 0))))
(defmacro define-mx-tex-barrier (&rest methods)
  `(progn ,@(mapcar (lambda (m) `(defmethod-mx :3d ,m (ch v i last) (declare (ignore ch v i last)) (mx-bump-tex-barrier-gen) (mx-texture-barrier) nil)) methods)))
(define-mx-tex-barrier invalidate-texture-data-cache invalidate-texture-data-cache-no-wfi
                       texture-data-cache-3dd tiled-cache-barrier)
;; AMPERE_B (0xC797, clc797.h) omits 0x982 (0x2608) from the header while retaining the bindless texture bank
;; register at 0x982 ([SCARLETNX] src/nx/gpu/maxwell/draw_state.c, engines.c) and compute 0xC7C0's 0x982.
(mx-model-case
  (:ga10f
   (define-mx-extra :3d
     (set-bindless-texture #x982 () ((constant-buffer-slot-select 4 0))))))

;; UNVERIFIED: derived from ScarletNX src/nx/gpu/maxwell/engines.c (XFB_START_OFFSET -> xfb_reload);
;; end-to-end XFB capture is not yet exercised in Amberlith until the presenter wires stream-out.
(defmacro define-mx-xfb-reload ()
  `(progn
     ,@(loop for b from 0 below 4
             collect `(defmethod-mx :3d (set-stream-out-buffer-load-write-pointer 1 ,b) (ch v i last)
                        (declare (ignore v i last))
                        (setf (aref *mx-xfb-reload* ch) (logior (aref *mx-xfb-reload* ch) ,(ash 1 b)))
                        nil))))
(define-mx-xfb-reload)

(define-mx-unrun :3d
  draw-inline-index4x8
  draw-inline-index draw-inline-index2x16)

;;; ---- the shadow RAM in front of the dispatch ----------------------------------------------------------------------

(defun mx-shadowed (m)
  "a method whose write the shadow RAM tracks or replays: from 0x80 to the macros', but the data streams"
  (declare (type (unsigned-byte 32) m))
  (and (>= m #x80) (< m (mxr :3d call-mme-macro)) (/= m (mxr :3d draw-inline-index4x8))
       (/= m (mxr :3d draw-inline-index)) (/= m (mxr :3d draw-inline-index2x16))
       (mx-model-case (:ga10f (/= m (mxr :3d load-root-table))) (t t))
       (not (and (>= m (mxr :3d load-constant-buffer 0)) (<= m (mxr :3d load-constant-buffer 15))))))

(declaim (type (simple-array (unsigned-byte 16) (128)) *mx-3d-dirty*)
         (type (simple-array (unsigned-byte 16) (4096)) *mx-3d-dirty-lut*)
         (type (unsigned-byte 8) *mx-3d-dirty-lut-ready*)
         (type (unsigned-byte 16) *mx-3d-copy-dirty*)
         (type (unsigned-byte 32) *mx-3d-last-ch* *mx-3d-dyn-dirty* *mx-3d-pso-dirty* *mx-3d-last-topology*)
         (type (unsigned-byte 64) *mx-prog-gen* *mx-cb-bind-gen* *mx-cb-mem-gen* *mx-vb-bind-gen*
               *mx-tex-pool-gen* *mx-tex-barrier-gen* *mx-rt-gen*))
(defparameter *mx-3d-dirty* (make-array 128 :element-type '(unsigned-byte 16) :initial-element #xFFFF))
(defparameter *mx-3d-dirty-lut* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element #xFFFF))
(defparameter *mx-3d-dirty-lut-ready* 0)
(defparameter *mx-3d-copy-dirty* #xFFFF)
(defparameter *mx-3d-last-ch* #xFFFFFFFF)
(defparameter *mx-3d-dyn-dirty* 63)
(defparameter *mx-3d-pso-dirty* 1)
(defparameter *mx-3d-last-topology* #xFFFFFFFF)
(defparameter *mx-prog-gen* 1)
(defparameter *mx-cb-bind-gen* 1)
(defparameter *mx-cb-mem-gen* 1)
(defparameter *mx-vb-bind-gen* 1)
(defparameter *mx-tex-pool-gen* 1)
(defparameter *mx-tex-barrier-gen* 1)
(defparameter *mx-rt-gen* 1)

(defun mx-bump-prog-gen () (setq *mx-prog-gen* (wrap 64 (+ *mx-prog-gen* 1))) nil)
(defun mx-bump-cb-bind-gen () (setq *mx-cb-bind-gen* (wrap 64 (+ *mx-cb-bind-gen* 1))) nil)
(defun mx-bump-cb-mem-gen () (setq *mx-cb-mem-gen* (wrap 64 (+ *mx-cb-mem-gen* 1))) nil)
(defun mx-bump-vb-bind-gen () (setq *mx-vb-bind-gen* (wrap 64 (+ *mx-vb-bind-gen* 1))) nil)
(defun mx-bump-tex-pool-gen () (setq *mx-tex-pool-gen* (wrap 64 (+ *mx-tex-pool-gen* 1))) nil)
(defun mx-bump-tex-barrier-gen () (setq *mx-tex-barrier-gen* (wrap 64 (+ *mx-tex-barrier-gen* 1))) nil)
(defun mx-bump-rt-gen () (setq *mx-rt-gen* (wrap 64 (+ *mx-rt-gen* 1))) nil)
(defun mx-bump-all-gens ()
  (mx-bump-prog-gen)
  (mx-bump-cb-bind-gen)
  (mx-bump-cb-mem-gen)
  (mx-bump-vb-bind-gen)
  (mx-bump-tex-pool-gen)
  (mx-bump-tex-barrier-gen)
  (mx-bump-rt-gen)
  nil)

(defun mx-3d-dirty-lut-init ()
  "Populate 4096-entry O(1) per-group dirty-bit lookup table for 3D engine methods once:
   bit 0 (#x001) targets, bit 1 (#x002) viewports/scissors, bit 2 (#x004) raster,
   bit 3 (#x008) tests (depth/stencil/alpha), bit 4 (#x010) blend/colour,
   bit 5 (#x020) stream-out, bit 6 (#x040) constants, bit 7 (#x080) programs,
   bit 8 (#x100) vformat, bit 9 (#x200) vbuf/index, bit 10 (#x400) strip-cut/index-type;
   unclassified methods default to #xFFFF."
  (dotimes (m 4096) (setf (aref *mx-3d-dirty-lut* m) #xFFFF))
  (macrolet ((set-bit (m-form bit)
               `(let ((m-idx ,m-form))
                  (declare (type (unsigned-byte 32) m-idx))
                  (when (< m-idx 4096)
                    (setf (aref *mx-3d-dirty-lut* m-idx)
                          (if (= (aref *mx-3d-dirty-lut* m-idx) #xFFFF)
                              ,bit
                              (logior (aref *mx-3d-dirty-lut* m-idx) ,bit)))))))
    ;; Known draw, CB-load, MME, and TIC/TSC pool methods: bit 0 (no *MX-GFX* state group)
    (dotimes (m 4096)
      (when (or (>= m (mxr :3d call-mme-macro))
                (and (>= m (mxr :3d load-constant-buffer 0)) (<= m (mxr :3d load-constant-buffer 15)))
                (= m (mxr :3d load-constant-buffer-offset))
                (= m (mxr :3d begin)) (= m (mxr :3d end))
                (= m (mxr :3d draw-index-buffer))
                (= m (mxr :3d set-index-buffer-f))
                (= m (mxr :3d set-global-base-vertex-index))
                (= m (mxr :3d set-global-base-instance-index))
                (= m (mxr :3d set-reserved-sw-method00))
                (= m (mxr :3d set-vertex-array-start))
                (= m (mxr :3d draw-vertex-array))
                (= m (mxr :3d set-tex-header-pool-a)) (= m (mxr :3d set-tex-header-pool-b)) (= m (mxr :3d set-tex-header-pool-c))
                (= m (mxr :3d set-tex-sampler-pool-a)) (= m (mxr :3d set-tex-sampler-pool-b)) (= m (mxr :3d set-tex-sampler-pool-c))
                (= m (mxr :3d set-constant-buffer-selector-a))
                (= m (mxr :3d set-constant-buffer-selector-b))
                (= m (mxr :3d set-constant-buffer-selector-c))
                (= m (mxr :3d set-sampler-binding))
                (= m (mxr :3d set-bindless-texture)))
        (setf (aref *mx-3d-dirty-lut* m) 0)))
    (dotimes (s 5)
      (let ((m-idx (mxr :3d bind-group-constant-buffer s)))
        (declare (type (unsigned-byte 32) m-idx))
        (when (< m-idx 4096) (setf (aref *mx-3d-dirty-lut* m-idx) 0))))
    ;; #x01: targets
    (set-bit (mxr :3d set-ct-select) #x01)
    (set-bit (mxr :3d set-zt-select) #x01)
    (set-bit (mxr :3d set-zt-format) #x01)
    (set-bit (mxr :3d set-zt-block-size) #x01)
    (set-bit (mxr :3d set-zt-a) #x01)
    (set-bit (mxr :3d set-zt-b) #x01)
    (set-bit (mxr :3d set-zt-size-a) #x01)
    (set-bit (mxr :3d set-zt-size-c) #x01)
    (dotimes (i 8)
      (set-bit (mxr :3d set-color-target-a i) #x01)
      (set-bit (mxr :3d set-color-target-b i) #x01)
      (set-bit (mxr :3d set-color-target-width i) #x01)
      (set-bit (mxr :3d set-color-target-format i) #x01)
      (set-bit (mxr :3d set-color-target-memory i) #x01)
      (set-bit (mxr :3d set-color-target-third-dimension i) #x01))
    ;; #x01 | #x02: surface clip affects both targets and viewports
    (set-bit (mxr :3d set-surface-clip-horizontal) (logior #x01 #x02))
    (set-bit (mxr :3d set-surface-clip-vertical) (logior #x01 #x02))
    ;; #x02: viewports and scissors
    (set-bit (mxr :3d set-viewport-scale-offset) #x02)
    (set-bit (mxr :3d set-viewport-z-clip) #x02)
    (set-bit (mxr :3d set-window-origin) #x02)
    (dotimes (j 16)
      (set-bit (mxr :3d set-viewport-scale-x j) #x02)
      (set-bit (mxr :3d set-viewport-scale-y j) #x02)
      (set-bit (mxr :3d set-viewport-scale-z j) #x02)
      (set-bit (mxr :3d set-viewport-offset-x j) #x02)
      (set-bit (mxr :3d set-viewport-offset-y j) #x02)
      (set-bit (mxr :3d set-viewport-offset-z j) #x02)
      (set-bit (mxr :3d set-viewport-coordinate-swizzle j) #x02)
      (set-bit (mxr :3d set-scissor-enable j) #x02)
      (set-bit (mxr :3d set-scissor-horizontal j) #x02)
      (set-bit (mxr :3d set-scissor-vertical j) #x02))
    ;; #x04 (raster), #x08 (tests), #x10 (blend/colour): derived declaratively from *MX-STATE*
    ;; Clear default #xFF to 0 on declared state3d methods first, then OR each group's exact bit.
    (let ((tmp (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)))
      (declare (type (simple-array (unsigned-byte 8) (4096)) tmp))
      (mx-state-dirty-lut-fill tmp raster #x04)
      (mx-state-dirty-lut-fill tmp tests #x08)
      (mx-state-dirty-lut-fill tmp colour #x10)
      (dotimes (m 4096)
        (let ((b (aref tmp m)))
          (declare (type (unsigned-byte 8) b))
          (when (/= b 0) (set-bit m b)))))
    ;; Extra raster/multisample registers read directly by mx-derive-raster
    (set-bit (mxr :3d set-anti-alias) #x04)
    (set-bit (mxr :3d set-anti-alias-alpha-control) #x04)
    (set-bit (mxr :3d set-sample-mask-x0-y0) #x04)
    (set-bit (mxr :3d set-sample-mask-x1-y0) #x04)
    (set-bit (mxr :3d set-sample-mask-x0-y1) #x04)
    (set-bit (mxr :3d set-sample-mask-x1-y1) #x04)
    (set-bit (mxr :3d set-tir) #x04)
    ;; #x20: stream-out
    (set-bit (mxr :3d set-stream-output) #x20)
    (dotimes (i 4)
      (set-bit (mxr :3d set-stream-out-buffer-enable i) #x20)
      (set-bit (mxr :3d set-stream-out-buffer-address-a i) #x20)
      (set-bit (mxr :3d set-stream-out-buffer-address-b i) #x20)
      (set-bit (mxr :3d set-stream-out-buffer-size i) #x20)
      (set-bit (mxr :3d set-stream-out-buffer-load-write-pointer i) #x20)
      (set-bit (mxr :3d set-stream-out-control-stride i) #x20)
      (set-bit (mxr :3d set-stream-out-control-component-count i) #x20)
      (set-bit (mxr :3d set-stream-out-control-stream i) #x20)
      (let ((lb (+ (mxr :3d set-stream-out-layout-select 0) (* i 32))))
        (declare (type (unsigned-byte 32) lb))
        (dotimes (w 32) (set-bit (+ lb w) #x20))))
    ;; #x40: constant buffer bindings are dirtied directly in mx-cb-bind only when new-a/new-s changes
    ;; #x080: shader programs
    (dotimes (i 6)
      (set-bit (mxr :3d set-pipeline-shader i) #x080)
      (mx-model-case
       (:ga10f
        (set-bit (mxr :3d set-pipeline-program-address-a i) #x080)
        (set-bit (mxr :3d set-pipeline-program-address-b i) #x080))
       (t
        (set-bit (mxr :3d set-pipeline-program i) #x080))))
    (mx-model-case
     (:ga10f nil)
     (t
      (set-bit (mxr :3d set-program-region-a) #x080)
      (set-bit (mxr :3d set-program-region-b) #x080)))
    ;; #x100: vertex format (attributes, stream format/enable/stride/frequency/instance)
    (dotimes (i 32)
      (set-bit (mxr :3d set-vertex-attribute-a i) #x100))
    (dotimes (s 16)
      ;; stream-a-format enable also gates vertex-buffer address/size -> #x100 | #x200
      (set-bit (mxr :3d set-vertex-stream-a-format s) (logior #x100 #x200))
      (set-bit (mxr :3d set-vertex-stream-a-frequency s) #x100)
      (set-bit (mxr :3d set-vertex-stream-instance-a s) #x100)
      ;; #x200: vertex buffer locations/limits
      (set-bit (mxr :3d set-vertex-stream-a-location-a s) #x200)
      (set-bit (mxr :3d set-vertex-stream-a-location-b s) #x200)
      (mx-model-case
       (:ga10f
        (set-bit (mxr :3d set-vertex-stream-size-a s) #x200)
        (set-bit (mxr :3d set-vertex-stream-size-b s) #x200))
       (t
        (set-bit (mxr :3d set-vertex-stream-limit-a-a s) #x200)
        (set-bit (mxr :3d set-vertex-stream-limit-a-b s) #x200))))
    ;; #x200 (and #x400 for strip-cut/index-type): index buffer, primitive restart, patch/tess levels
    (set-bit (mxr :3d set-index-buffer-a) #x200)
    (set-bit (mxr :3d set-index-buffer-b) #x200)
    (mx-model-case
     (:ga10f
      (set-bit (mxr :3d set-index-buffer-size-a) #x200)
      (set-bit (mxr :3d set-index-buffer-size-b) #x200))
     (t
      (set-bit (mxr :3d set-index-buffer-c) #x200)
      (set-bit (mxr :3d set-index-buffer-d) #x200)))
    (set-bit (mxr :3d set-index-buffer-e) (logior #x200 #x400))
    (set-bit (mxr :3d set-da-primitive-restart) (logior #x200 #x400))
    (set-bit (mxr :3d set-da-primitive-restart-index) (logior #x200 #x400))
    (set-bit (mxr :3d set-patch) (logior #x200 #x400))
    (set-bit (mxr :3d set-tessellation-lod-u0-or-density) #x200)
    (set-bit (mxr :3d set-tessellation-lod-v0-or-detail) #x200)
    (set-bit (mxr :3d set-tessellation-lod-u1-or-w0) #x200)
    (set-bit (mxr :3d set-tessellation-lod-v1) #x200)
    (set-bit (mxr :3d set-tg-lod-interior-u) #x200)
    (set-bit (mxr :3d set-tg-lod-interior-v) #x200))
  (setq *mx-3d-dirty-lut-ready* 1)
  nil)

(defun mx-3d-method-dirty-bits (m)
  "Dirty group bitmask for 3D method M (O(1) lookup via *MX-3D-DIRTY-LUT*; #xFFFF when M >= 4096)."
  (declare (type (unsigned-byte 32) m))
  (when (>= m 4096) (return-from mx-3d-method-dirty-bits #xFFFF))
  (when (= *mx-3d-dirty-lut-ready* 0) (mx-3d-dirty-lut-init))
  (aref *mx-3d-dirty-lut* m))

(defun mx-3d-method (ch m v last)
  "a 3D engine method of channel CH: the shadow RAM's part, then the store and the method's body"
  (declare (type (unsigned-byte 32) ch m v) (type (unsigned-byte 8) last))
  (when (= *mx-3d-dirty-lut-ready* 0) (mx-3d-dirty-lut-init))
  (let ((m (logand m #xFFF)) (v v))
    (declare (type (unsigned-byte 32) m v))
    (when (mx-shadowed m)
      (let ((mode (aref *mx-shadow-mode* ch)))
        (declare (type (unsigned-byte 8) mode))
        (cond ((= mode 3) (setq v (mx-r3d-shadow ch m)))
              ((<= mode 1) (setf (mx-r3d-shadow ch m) v)))))
    (let ((bits (aref *mx-3d-dirty-lut* m))
          (changed (/= (mx-r3d ch m) v)))
      (declare (type (unsigned-byte 16) bits))
      (when (and (= m (mxr :3d set-bindless-texture)) changed)
        (mx-bump-tex-pool-gen))
      (when (and (/= bits 0) changed)
        (setf (aref *mx-3d-dirty* ch) (logior (aref *mx-3d-dirty* ch) bits))
        (when (/= (logand bits #x080) 0) (mx-bump-prog-gen))
        (when (/= (logand bits #x001) 0) (mx-bump-rt-gen))
        (when (/= (logand bits #x200) 0) (mx-bump-vb-bind-gen))))
    (mx-3d-dispatch ch m v last))
  nil)

;;; ---- the state a channel starts from (ScarletNX's reset_3d and channel_reset) -----------------------------------
;;;
;;; Every register is 0 (mx-engines-reset), but for what games expect without setting it (Eden's
;;; InitializeRegisterDefaults, as ScarletNX's reset_3d keeps it) and ScarletNX's own:
;;;   * each viewport's far depth 1.0 and an identity swizzle (+x +y +z +w)
;;;   * blending off in effect, the common state's and each target's: dst = src * ONE + dst * ZERO (D3D values)
;;;   * stencil: both faces keep each value and always pass, masks all ones, two-sided on; depth test ALWAYS
;;;   * clockwise front faces (NVN's default; Eden starts counter-clockwise), cull the back faces
;;;   * point size, line widths and the six tessellation levels 1.0 (a patch drawn with no control program and no
;;;     level set is not culled), every sample of the sample masks (as deko3d), filled polygons
;;;   * each vertex attribute inactive (it reads a constant) until set
;;;   * the rasterizer and multiple render targets on, sRGB writes on (else sRGB targets come out too dark)
;;;   * each target's colour write on: R, G, B and A, the class header's four fields. ScarletNX writes
;;;     #x11111111, a 1 also in bits 16 to 28, which the header does not name: this is the header's #x1111
;;;   * rendering enabled (SET_RENDER_ENABLE_C TRUE; deko3d never writes it), its override USE_RENDER_ENABLE
;;;   * the 2D engine's source and destination depth 1, as NVIDIA's driver assumes (Eden's Fermi2D)
;;; ScarletNX copies the defaults into the shadow RAM too: a replay before any tracked write gives them.

(defconstant +mx-f32-one+ #x3F800000)   ; 1.0 as an IEEE single

(defun mx-3d-reset (ch)
  "channel CH's 3D and 2D registers as a channel starts them, and its shadow RAM the same"
  (declare (type (unsigned-byte 32) ch))
  (mx-cb-reset ch)                      ; cbuf.lisp: no constant buffer bound
  (mx-tic-cache-reset)
  (mx-invalidate-shader-cache)
  (setf (aref *mx-xfb-reload* ch) 0
        (aref *mx-3d-dirty* ch) #xFFFF
        *mx-3d-dyn-dirty* 63
        *mx-3d-pso-dirty* 1
        *mx-3d-last-topology* #xFFFFFFFF)
  (mx-bump-all-gens)
  (dotimes (i 16)
    (setf (reg-3d ch set-viewport-clip-max-z i) +mx-f32-one+
          (reg-3d ch set-viewport-coordinate-swizzle i)
          (mxw :3d set-viewport-coordinate-swizzle (x pos-x) (y pos-y) (z pos-z) (w pos-w))))
  (setf (reg-3d ch set-blend-color-op) (mxv :3d set-blend-color-op v d3d-add)
        (reg-3d ch set-blend-color-source-coeff) (mxv :3d set-blend-color-source-coeff v d3d-one)
        (reg-3d ch set-blend-color-dest-coeff) (mxv :3d set-blend-color-dest-coeff v d3d-zero)
        (reg-3d ch set-blend-alpha-op) (mxv :3d set-blend-alpha-op v d3d-add)
        (reg-3d ch set-blend-alpha-source-coeff) (mxv :3d set-blend-alpha-source-coeff v d3d-one)
        (reg-3d ch set-blend-alpha-dest-coeff) (mxv :3d set-blend-alpha-dest-coeff v d3d-zero))
  (dotimes (i 8)
    (setf (reg-3d ch set-blend-per-target-color-op i) (mxv :3d set-blend-per-target-color-op v d3d-add)
          (reg-3d ch set-blend-per-target-color-source-coeff i)
          (mxv :3d set-blend-per-target-color-source-coeff v d3d-one)
          (reg-3d ch set-blend-per-target-color-dest-coeff i) (mxv :3d set-blend-per-target-color-dest-coeff v d3d-zero)
          (reg-3d ch set-blend-per-target-alpha-op i) (mxv :3d set-blend-per-target-alpha-op v d3d-add)
          (reg-3d ch set-blend-per-target-alpha-source-coeff i)
          (mxv :3d set-blend-per-target-alpha-source-coeff v d3d-one)
          (reg-3d ch set-blend-per-target-alpha-dest-coeff i) (mxv :3d set-blend-per-target-alpha-dest-coeff v d3d-zero)
          (reg-3d ch set-ct-write i) (mxw :3d set-ct-write (r-enable true) (g-enable true) (b-enable true) (a-enable true))))
  (setf (reg-3d ch set-stencil-op-fail) (mxv :3d set-stencil-op-fail v d3d-keep)
        (reg-3d ch set-stencil-op-zfail) (mxv :3d set-stencil-op-zfail v d3d-keep)
        (reg-3d ch set-stencil-op-zpass) (mxv :3d set-stencil-op-zpass v d3d-keep)
        (reg-3d ch set-stencil-func) (mxv :3d set-stencil-func v ogl-always)
        (reg-3d ch set-back-stencil-op-fail) (mxv :3d set-back-stencil-op-fail v d3d-keep)
        (reg-3d ch set-back-stencil-op-zfail) (mxv :3d set-back-stencil-op-zfail v d3d-keep)
        (reg-3d ch set-back-stencil-op-zpass) (mxv :3d set-back-stencil-op-zpass v d3d-keep)
        (reg-3d ch set-back-stencil-func) (mxv :3d set-back-stencil-func v ogl-always)
        ;; the masks' words all ones, as a method write of #xFFFFFFFF leaves them (the fields are 8 bits)
        (reg-3d ch set-stencil-func-mask) #xFFFFFFFF (reg-3d ch set-stencil-mask) #xFFFFFFFF
        (reg-3d ch set-back-stencil-func-mask) #xFFFFFFFF (reg-3d ch set-back-stencil-mask) #xFFFFFFFF
        (reg-3d ch set-two-sided-stencil-test) (mxv :3d set-two-sided-stencil-test enable true)
        (reg-3d ch set-depth-func) (mxv :3d set-depth-func v ogl-always)
        (reg-3d ch ogl-set-front-face) (mxv :3d ogl-set-front-face v cw)
        (reg-3d ch ogl-set-cull-face) (mxv :3d ogl-set-cull-face v back)
        (reg-3d ch set-point-size) +mx-f32-one+
        (reg-3d ch set-tessellation-lod-u0-or-density) +mx-f32-one+
        (reg-3d ch set-tessellation-lod-v0-or-detail) +mx-f32-one+
        (reg-3d ch set-tessellation-lod-u1-or-w0) +mx-f32-one+
        (reg-3d ch set-tessellation-lod-v1) +mx-f32-one+
        (reg-3d ch set-tg-lod-interior-u) +mx-f32-one+
        (reg-3d ch set-tg-lod-interior-v) +mx-f32-one+
        (reg-3d ch set-sample-mask-x0-y0) #xFFFF (reg-3d ch set-sample-mask-x1-y0) #xFFFF
        (reg-3d ch set-sample-mask-x0-y1) #xFFFF (reg-3d ch set-sample-mask-x1-y1) #xFFFF)
  (dotimes (i 32)
    (setf (reg-3d ch set-vertex-attribute-a i) (mxw :3d set-vertex-attribute-a (source inactive))))
  (setf (reg-3d ch set-raster-enable) (mxv :3d set-raster-enable v true)
        (reg-3d ch set-ct-mrt-enable) (mxv :3d set-ct-mrt-enable v true)
        (reg-3d ch set-line-width-float) +mx-f32-one+
        (reg-3d ch set-aliased-line-width-float) +mx-f32-one+
        (reg-3d ch set-front-polygon-mode) (mxv :3d set-front-polygon-mode v fill)
        (reg-3d ch set-back-polygon-mode) (mxv :3d set-back-polygon-mode v fill)
        (reg-3d ch set-srgb-write) (mxv :3d set-srgb-write enable true)
        (reg-3d ch set-render-enable-c) (mxv :3d set-render-enable-c mode true)
        (reg-3d ch set-render-enable-override) (mxv :3d set-render-enable-override mode use-render-enable)
        ;; VertexB (pipeline slot 1) is always enabled on Maxwell/Ampere hardware; retail NVN binds its
        ;; program offset without writing SET_PIPELINE_SHADER(1)
        (reg-3d ch set-pipeline-shader 1) (mxw :3d set-pipeline-shader (enable true) (type vertex))
        ;; Default generic varyings to (0, 0, 0, 1) on reset per NVN/GL practice (hardware reset value UNVERIFIED; #3975)
        (reg-3d ch set-attribute-default) (mxw :3d set-attribute-default (generic-vector vector-0001))
        (reg-2d ch set-dst-depth) 1
        (reg-2d ch set-src-depth) 1)
  (dotimes (m +m3d-shadow-regs+) (setf (mx-r3d-shadow ch m) (mx-r3d ch m)))
  nil)
