;;;; dma_cwb_prune_widen_unit.lisp - Unit test for:
;;;;   1. Full-overwrite DMA dst pruning pending gfx-win-wb windows -> 0 GPU flushes (wait caller 11 == 0)
;;;;      and exact final guest RAM bytes (1D, 2D dense pitch, fill).
;;;;   2. Partial-overlap DMA dst (partial window overlap, 2D non-dense pitch gap, remap with no-write) ->
;;;;      flushes pending CWB window first and preserves non-overwritten bytes 100% accurately.
;;;;   3. Widened host-neutral mx-try-gpu-dma for multi-window / partial-overlap CWB sources & destinations
;;;;      (mixed CWB + CPU RAM gaps, adjacent CWB windows, partial-overlap dst, full-cover dst, trapped gap).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *dcp-fail* 0)
(defvar *dcp-flush-calls* 0)
(defvar *dcp-flush-caller11* 0)
(defvar *dcp-ssbo* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *dcp-up* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *dcp-up-ptr* 0)
(defvar *dcp-ssbo-cap* 4096)

(defun dcp-check (name ok)
  (unless ok
    (setq *dcp-fail* (+ *dcp-fail* 1))
    (format t "FAIL: ~A~%" name))
  nil)

(defun dcp-mem-w8 (gva v)
  (pt-write gmmu 8 gva v))

(defun dcp-mem-r8 (gva)
  (pt-read gmmu 8 gva))

(defun dcp-mem-fill (gva len base-byte)
  (dotimes (i len)
    (dcp-mem-w8 (+ gva i) (logand (+ base-byte i) #xFF))))

(defun dcp-ssbo-fill (off len base-byte)
  (dotimes (i len)
    (setf (aref *dcp-ssbo* (+ (logand off #x7FFFFFFF) i)) (logand (+ base-byte i) #xFF))))

(defun dcp-flush-win-to-ram (idx)
  "Simulate flushing gfx-win-wb window IDX from *dcp-ssbo* back to guest RAM."
  (let ((wa (present:gfx-win-wb-addr idx))
        (ws (present:gfx-win-wb-size idx))
        (wo (logand (present:gfx-win-wb-off idx) #x7FFFFFFF)))
    (dotimes (j ws)
      (dcp-mem-w8 (+ wa j) (aref *dcp-ssbo* (+ wo j))))))

(defun dcp-flush-all-to-ram ()
  "Flush all pending gfx-win-wb windows in chronological order 0..n-1 into guest RAM and reset."
  (let ((n (present:gfx-win-wb-count)))
    (dotimes (i n)
      (dcp-flush-win-to-ram i)))
  (present:gfx-win-wb-reset))

(defun dcp-flush-range (gva bytes caller)
  (setq *dcp-flush-calls* (+ *dcp-flush-calls* 1))
  (when (= caller 11)
    (setq *dcp-flush-caller11* (+ *dcp-flush-caller11* 1)))
  (let ((n (present:gfx-win-wb-count)))
    (dotimes (i n)
      (let ((wa (present:gfx-win-wb-addr i))
            (ws (present:gfx-win-wb-size i)))
        (when (if (>= gva wa) (< (- gva wa) ws) (< (- wa gva) bytes))
          (dcp-flush-win-to-ram i)))))
  (present:gfx-win-wb-extract-range gva bytes)
  nil)

(defun dcp-valid-va-p (va) (> va 0))
(defun dcp-post-write (dst bytes32 goff)
  (declare (ignore dst bytes32 goff))
  (present:gfx-win-wb-write-gen-bump)
  nil)

;; Instantiate the real shared host-neutral define-mx-try-gpu-dma from src/sys/nx/gpuwb.lisp
(define-mx-try-gpu-dma
  :valid-va-fn dcp-valid-va-p
  :flush-targets-form nil
  :copy-to-cwb-fn present:present-vk-dma-copy-to-cwb
  :copy-to-new-cwb-fn present:present-vk-dma-copy-to-new-cwb
  :post-write-fn dcp-post-write)

;; Wire presenter-equivalent mx-before-read / mx-before-sem-write / mx-wrote for mx-dma-sync tests
(defun mx-before-read (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (when (and present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (dcp-flush-range gva bytes 11))
  nil)

(defun mx-before-sem-write (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-sem-shadow-invalidate-range gva bytes)
  (when (and present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (let ((pruned (present:gfx-win-wb-prune-covered gva (the (unsigned-byte 32) (min bytes #xFFFFFFFF)))))
      (declare (type (unsigned-byte 32) pruned))
      (when (> pruned 0)
        (mx-gpuown-cwb-release-pruned-range gva bytes))
      (when (= (present:gfx-win-wb-overlaps-p gva bytes) 1)
        (dcp-flush-range gva bytes 15))))
  nil)

(defun mx-wrote (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (mx-sem-shadow-invalidate-range gva bytes)
  (when (and present:*present* (> bytes 0) (= (present:gfx-win-wb-overlaps-p gva bytes) 1))
    (dcp-flush-range gva bytes 13))
  nil)

(defun dcp-dmm (ch m v)
  (maxwell-method ch 4 #xB0B5 m v 1))

(defun dcp-dma-exec (ch src dst width lines spitch dpitch launch-val)
  (dcp-dmm ch (mxr :dma offset-in-upper) (ash src -32))
  (dcp-dmm ch (mxr :dma offset-in-lower) (logand src #xFFFFFFFF))
  (dcp-dmm ch (mxr :dma offset-out-upper) (ash dst -32))
  (dcp-dmm ch (mxr :dma offset-out-lower) (logand dst #xFFFFFFFF))
  (dcp-dmm ch (mxr :dma pitch-in) spitch)
  (dcp-dmm ch (mxr :dma pitch-out) dpitch)
  (dcp-dmm ch (mxr :dma line-length-in) width)
  (dcp-dmm ch (mxr :dma line-count) lines)
  (dcp-dmm ch (mxr :dma launch-dma) launch-val))

(defun run-dma-cwb-prune-widen-unit ()
  (maxwell-reset)
  (core:gpuown-reset core:*gpuown*)
  (mx-gpuown-init-page-size)
  (present:gfx-win-wb-reset)
  (present:rtcache-reset)
  ;; Map 64 KiB guest VA regions backed by distinct physical pages.
  (gmmu-map #x400000 #x200000 #x10000 0)
  (gmmu-map #x500000 #x210000 #x10000 0)
  (gmmu-map #x600000 #x220000 #x10000 0)

  ;; ------------------------------------------------------------------------
  ;; 1. gfx-win-wb-gap-from edge cases
  ;; ------------------------------------------------------------------------
  (present:gfx-win-wb-reset)
  (dcp-check "gap-empty" (= (present:gfx-win-wb-gap-from #x400000 128) 128))
  (present:gfx-win-wb-record #x400020 32 (logior #x80000000 0))
  (present:gfx-win-wb-record #x400060 32 (logior #x80000000 32))
  (dcp-check "gap-before-w1" (= (present:gfx-win-wb-gap-from #x400000 128) 32))
  (dcp-check "gap-inside-w1" (= (present:gfx-win-wb-gap-from #x400020 128) 0))
  (dcp-check "gap-between-w1-w2" (= (present:gfx-win-wb-gap-from #x400040 128) 32))
  (dcp-check "gap-after-w2" (= (present:gfx-win-wb-gap-from #x400080 128) 128))
  (dcp-check "gap-clamped" (= (present:gfx-win-wb-gap-from #x400000 16) 16))
  (present:gfx-win-wb-reset)

  ;; Install mock presenter + simulated SSBO/upload hooks so both CPU fallback and GPU DMA paths run.
  (let* ((saved-pr present:*present*)
         (mock-pr (present::make-present))
         (saved-present-frame (symbol-function 'present:present-frame))
         (saved-end-pass (symbol-function 'present:present-end-pass))
         (saved-ssbo-size (symbol-function 'present::host-vkp-ssbo-size))
         (saved-up-block (symbol-function 'present::present-upload-block))
         (saved-guest-put (symbol-function 'present::present-guest-put))
         (saved-copy-ssbo (symbol-function 'present::host-vkp-copy-ssbo))
         (saved-copy-up (symbol-function 'present::host-vkp-copy-up-to-ssbo))
         (saved-try-arm (symbol-function 'mx-gpuown-cwb-try-arm)))
    (unwind-protect
        (progn
          (setf (present:pr-open mock-pr) 1
                (present:pr-cb mock-pr) 1
                present:*present* mock-pr
                present::*present-vk-ssbo-ptr* 0)
          (setf (symbol-function 'present:present-frame) (lambda (p) (declare (ignore p)) nil))
          (setf (symbol-function 'present:present-end-pass) (lambda (p) (declare (ignore p)) nil))
          (setf (symbol-function 'present::host-vkp-ssbo-size) (lambda () *dcp-ssbo-cap*))
          (setf (symbol-function 'present::present-upload-block)
                (lambda (p bytes)
                  (declare (ignore p))
                  (let ((at *dcp-up-ptr*))
                    (if (> (+ at bytes) 4096)
                        #xFFFFFFFF
                        (progn (setq *dcp-up-ptr* (+ at bytes)) at)))))
          (setf (symbol-function 'present::present-guest-put)
                (lambda (at addr bytes)
                  (dotimes (i bytes)
                    (setf (aref *dcp-up* (+ at i)) (dcp-mem-r8 (+ addr i))))
                  1))
          (setf (symbol-function 'present::host-vkp-copy-ssbo)
                (lambda (dst-off src-off bytes)
                  (let ((d (logand dst-off #x7FFFFFFF))
                        (s (logand src-off #x7FFFFFFF)))
                    (dotimes (i bytes)
                      (setf (aref *dcp-ssbo* (+ d i)) (aref *dcp-ssbo* (+ s i))))
                    1)))
          (setf (symbol-function 'present::host-vkp-copy-up-to-ssbo)
                (lambda (ssbo-off up-off bytes)
                  (dotimes (i bytes)
                    (setf (aref *dcp-ssbo* (+ ssbo-off i)) (aref *dcp-up* (+ up-off i))))
                  1))
          (setf (symbol-function 'mx-gpuown-cwb-try-arm)
                (lambda (gva span &optional (allow-merge 1))
                  (declare (ignore gva span allow-merge))
                  1))

          ;; ------------------------------------------------------------------
          ;; 2. Full-overwrite DMA dst pruning pending CWB -> 0 flushes!
          ;;    Use 2D dense pitch (lines=2, width=32, pitch=32) so launch-dma
          ;;    takes CPU fallback and exercises mx-dma-sync dst pruning.
          ;; ------------------------------------------------------------------
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-flush-caller11* 0)
          (dcp-mem-fill #x400000 64 #x10) ; src
          (dcp-mem-fill #x500000 64 #xEE) ; stale RAM at dst
          (dcp-ssbo-fill 0 64 #xAA)       ; pending CWB at dst [#x500000, #x500040)
          (present:gfx-win-wb-record #x500000 64 (logior #x80000000 0))
          (dcp-dma-exec 0 #x400000 #x500000 32 2 32 32
                        (mxw :dma launch-dma (data-transfer-type non-pipelined)
                             (src-memory-layout pitch) (dst-memory-layout pitch)
                             (multi-line-enable true)))
          (dcp-check "full-overwrite-0-flushes" (= *dcp-flush-calls* 0))
          (dcp-check "full-overwrite-0-caller11" (= *dcp-flush-caller11* 0))
          (dcp-check "full-overwrite-pruned" (= (present:gfx-win-wb-count) 0))
          (let ((ok t))
            (dotimes (i 64)
              (unless (= (dcp-mem-r8 (+ #x500000 i)) (logand (+ #x10 i) #xFF))
                (setq ok nil)))
            (dcp-check "full-overwrite-exact-bytes" ok))

          ;; 2B. Fill DMA (remap with const-a/const-b only) full-overwrite -> 0 flushes!
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-flush-caller11* 0)
          (dcp-mem-fill #x500000 64 #xEE)
          (dcp-ssbo-fill 0 64 #xBB)
          (present:gfx-win-wb-record #x500000 64 (logior #x80000000 0))
          (dcp-dmm 0 (mxr :dma set-remap-const-a) #x5A5A5A5A)
          (dcp-dmm 0 (mxr :dma set-remap-components)
                     (logior (mxv :dma set-remap-components dst-x const-a)
                             (ash 3 16) ; component-size = 4 bytes
                             (ash 0 24))) ; num-dst-components = 1
          (dcp-dma-exec 0 #x400000 #x500000 16 1 64 64
                        (mxw :dma launch-dma (data-transfer-type non-pipelined)
                             (remap-enable true)))
          (dcp-check "fill-overwrite-0-flushes" (= *dcp-flush-calls* 0))
          (dcp-check "fill-overwrite-pruned" (= (present:gfx-win-wb-count) 0))
          (let ((ok t))
            (dotimes (i 64)
              (unless (= (dcp-mem-r8 (+ #x500000 i)) #x5A)
                (setq ok nil)))
            (dcp-check "fill-overwrite-exact-bytes" ok))

          ;; ------------------------------------------------------------------
          ;; 3. Partial-overlap DMA dst -> MUST flush & preserve non-overwritten bytes!
          ;; ------------------------------------------------------------------
          ;; 3A. CWB [#x500000, #x500040), DMA dst [#x500000, #x500020) via 2D dense (2x16)
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0)
          (dcp-mem-fill #x400000 32 #x30)
          (dcp-mem-fill #x500000 64 #xEE)
          (dcp-ssbo-fill 0 64 #x80)
          (present:gfx-win-wb-record #x500000 64 (logior #x80000000 0))
          (dcp-dma-exec 0 #x400000 #x500000 16 2 16 16
                        (mxw :dma launch-dma (data-transfer-type non-pipelined)
                             (src-memory-layout pitch) (dst-memory-layout pitch)
                             (multi-line-enable true)))
          (dcp-check "partial-overlap-flushed" (= *dcp-flush-calls* 1))
          (let ((ok t))
            (dotimes (i 32)
              (unless (= (dcp-mem-r8 (+ #x500000 i)) (logand (+ #x30 i) #xFF))
                (setq ok nil)))
            (dotimes (i 32)
              (unless (= (dcp-mem-r8 (+ #x500020 i)) (logand (+ #x80 32 i) #xFF))
                (setq ok nil)))
            (dcp-check "partial-overlap-preserves-tail" ok))

          ;; 3B. 2D non-dense pitch gap (lines=2, width=16, pitch=32):
          ;;     CWB sits in pitch gap [#x500010, #x500020) -> MUST NOT prune!
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0)
          (dcp-mem-fill #x400000 64 #x40)
          (dcp-mem-fill #x500000 64 #xEE)
          (dcp-ssbo-fill 0 16 #xC0)
          (present:gfx-win-wb-record #x500010 16 (logior #x80000000 0))
          (dcp-dma-exec 0 #x400000 #x500000 16 2 32 32
                        (mxw :dma launch-dma (data-transfer-type non-pipelined)
                             (src-memory-layout pitch) (dst-memory-layout pitch)
                             (multi-line-enable true)))
          (dcp-check "pitch-gap-not-pruned" (= *dcp-flush-calls* 1))
          (let ((ok t))
            (dotimes (i 16)
              (unless (= (dcp-mem-r8 (+ #x500010 i)) (logand (+ #xC0 i) #xFF))
                (setq ok nil)))
            (dcp-check "pitch-gap-preserves-cwb" ok))

          ;; 3C. Remap with NO_WRITE component -> MUST NOT prune!
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0)
          (dcp-mem-fill #x400000 64 #x50)
          (dcp-mem-fill #x500000 64 #xEE)
          (dcp-ssbo-fill 0 32 #x90)
          (present:gfx-win-wb-record #x500000 32 (logior #x80000000 0))
          (dcp-dmm 0 (mxr :dma set-remap-components)
                     (logior (mxv :dma set-remap-components dst-x src-x)
                             (ash (mxv :dma set-remap-components dst-y no-write) 4)
                             (ash 0 16) ; component-size = 1 byte
                             (ash 1 20) ; num-src-components = 2
                             (ash 1 24))) ; num-dst-components = 2
          (dcp-dma-exec 0 #x400000 #x500000 16 1 32 32
                        (mxw :dma launch-dma (data-transfer-type non-pipelined)
                             (remap-enable true)))
          (dcp-check "remap-nowrite-flushed" (= *dcp-flush-calls* 1))
          (let ((ok t))
            (dotimes (k 16)
              (unless (and (= (dcp-mem-r8 (+ #x500000 (* 2 k))) (logand (+ #x50 (* 2 k)) #xFF))
                           (= (dcp-mem-r8 (+ #x500000 (* 2 k) 1)) (logand (+ #x90 (* 2 k) 1) #xFF)))
                (setq ok nil)))
            (dcp-check "remap-nowrite-preserves-y" ok))

          ;; ------------------------------------------------------------------
          ;; 4. Widened mx-try-gpu-dma: multi-window & partial-overlap CWB on GPU!
          ;; ------------------------------------------------------------------
          ;; 4A. src spans [W1][CPU RAM gap][W2] -> existing dst CWB window
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-up-ptr* 0 present::*present-vk-ssbo-ptr* 512)
          (dcp-ssbo-fill 0 32 #x11)    ; W1 at #x400000..#x400020
          (dcp-mem-fill #x400020 32 #x22) ; CPU RAM gap at #x400020..#x400040
          (dcp-ssbo-fill 64 32 #x33)   ; W2 at #x400040..#x400060
          (dcp-ssbo-fill 128 96 #xEE)  ; dst CWB at #x500000..#x500060
          (present:gfx-win-wb-record #x400000 32 (logior #x80000000 0))
          (present:gfx-win-wb-record #x400040 32 (logior #x80000000 64))
          (present:gfx-win-wb-record #x500000 96 (logior #x80000000 128))
          (let ((gcopies0 *mx-dma-gpu-copies*))
            (dcp-check "gpu-mixed-to-cwb-hit" (not (null (mx-try-gpu-dma 0 #x400000 #x500000 96))))
            (dcp-check "gpu-mixed-to-cwb-cnt" (= *mx-dma-gpu-copies* (+ gcopies0 1)))
            (dcp-check "gpu-mixed-to-cwb-0-flushes" (= *dcp-flush-calls* 0)))
          (let ((ok t))
            (dotimes (i 32)
              (unless (and (= (aref *dcp-ssbo* (+ 128 i)) (logand (+ #x11 i) #xFF))
                           (= (aref *dcp-ssbo* (+ 128 32 i)) (logand (+ #x22 i) #xFF))
                           (= (aref *dcp-ssbo* (+ 128 64 i)) (logand (+ #x33 i) #xFF)))
                (setq ok nil)))
            (dcp-check "gpu-mixed-to-cwb-bytes" ok))

          ;; 4B. src spans [W1][W2] (2 adjacent CWB windows) -> fresh dst (no CWB overlap)
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-up-ptr* 0 present::*present-vk-ssbo-ptr* 256)
          (dcp-ssbo-fill 0 32 #x41)    ; W1 at #x400000..#x400020
          (dcp-ssbo-fill 64 32 #x61)   ; W2 at #x400020..#x400040
          (present:gfx-win-wb-record #x400000 32 (logior #x80000000 0))
          (present:gfx-win-wb-record #x400020 32 (logior #x80000000 64))
          (dcp-check "gpu-adj-to-new-hit" (not (null (mx-try-gpu-dma 0 #x400000 #x600000 64))))
          (dcp-check "gpu-adj-to-new-0-flushes" (= *dcp-flush-calls* 0))
          (let ((dgoff (present:gfx-win-wb-locate #x600000 64))
                (ok t))
            (dcp-check "gpu-adj-to-new-located" (/= dgoff #xFFFFFFFF))
            (when (/= dgoff #xFFFFFFFF)
              (let ((base (logand dgoff #x7FFFFFFF)))
                (dotimes (i 32)
                  (unless (and (= (aref *dcp-ssbo* (+ base i)) (logand (+ #x41 i) #xFF))
                               (= (aref *dcp-ssbo* (+ base 32 i)) (logand (+ #x61 i) #xFF)))
                    (setq ok nil)))))
            (dcp-check "gpu-adj-to-new-bytes" ok))

          ;; 4C. dst PARTIALLY overlaps existing W_dst [#x500020, #x500060):
          ;;     src [#x400000, #x400040) = [CPU RAM 32B][W1 32B] -> dst [#x500000, #x500040)
          ;;     Must stay on GPU (0 flushes), keep W_dst, record dst after W_dst, and
          ;;     preserve W_dst's non-overwritten tail [#x500040, #x500060) on flush!
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-up-ptr* 0 present::*present-vk-ssbo-ptr* 256)
          (dcp-mem-fill #x400000 32 #x70) ; CPU RAM
          (dcp-ssbo-fill 0 32 #x90)       ; W1 at #x400020..#x400040
          (dcp-ssbo-fill 64 64 #xB0)      ; W_dst at #x500020..#x500060
          (dcp-mem-fill #x500000 96 #x00)
          (present:gfx-win-wb-record #x400020 32 (logior #x80000000 0))
          (present:gfx-win-wb-record #x500020 64 (logior #x80000000 64))
          (dcp-check "gpu-partial-dst-hit" (not (null (mx-try-gpu-dma 0 #x400000 #x500000 64))))
          (dcp-check "gpu-partial-dst-0-flushes" (= *dcp-flush-calls* 0))
          (dcp-check "gpu-partial-dst-count=3" (= (present:gfx-win-wb-count) 3))
          (dcp-flush-all-to-ram)
          (let ((ok t))
            (dotimes (i 32)
              (unless (and (= (dcp-mem-r8 (+ #x500000 i)) (logand (+ #x70 i) #xFF))
                           (= (dcp-mem-r8 (+ #x500020 i)) (logand (+ #x90 i) #xFF))
                           (= (dcp-mem-r8 (+ #x500040 i)) (logand (+ #xB0 32 i) #xFF)))
                (setq ok nil)))
            (dcp-check "gpu-partial-dst-exact-bytes" ok))

          ;; 4D. dst COMPLETELY covers existing W_dst [#x500010, #x500030):
          ;;     Must stay on GPU (0 flushes), prune W_dst, and record dst!
          (present:gfx-win-wb-reset)
          (setq *dcp-flush-calls* 0 *dcp-up-ptr* 0 present::*present-vk-ssbo-ptr* 256)
          (dcp-ssbo-fill 0 64 #xD0)       ; W1 at #x400000..#x400040
          (dcp-ssbo-fill 64 32 #xEE)      ; W_dst at #x500010..#x500030
          (present:gfx-win-wb-record #x400000 64 (logior #x80000000 0))
          (present:gfx-win-wb-record #x500010 32 (logior #x80000000 64))
          (dcp-check "gpu-cover-dst-hit" (not (null (mx-try-gpu-dma 0 #x400000 #x500000 64))))
          (dcp-check "gpu-cover-dst-0-flushes" (= *dcp-flush-calls* 0))
          ;; W_dst was pruned, leaving W1 + dst = 2 windows!
          (dcp-check "gpu-cover-dst-pruned-old" (= (present:gfx-win-wb-count) 2))

          ;; 4E. Trapped CPU gap in src -> must refuse cleanly with zero GPU writes!
          (present:gfx-win-wb-reset)
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-init-page-size)
          (setq *dcp-flush-calls* 0 *dcp-up-ptr* 0 present::*present-vk-ssbo-ptr* 256)
          (present:gfx-win-wb-record #x400000 32 (logior #x80000000 0))
          (present:gfx-win-wb-record #x500000 64 (logior #x80000000 64))
          ;; Arm gpuown on physical page of #x400020 (#x200000) so CPU gap #x400020..#x400040 is trapped.
          (core:gpuown-begin core:*gpuown* #x200000 #x1000 1 0 1)
          (dcp-check "gpu-trapped-gap-refused" (null (mx-try-gpu-dma 0 #x400000 #x500000 64)))
          (core:gpuown-reset core:*gpuown*)

          ;; 5. Unit test for host-neutral gfx-win-wb-next-piece (newest-window-wins + clean-WMEM gaps).
          (present:gfx-win-wb-reset)
          (multiple-value-bind (k0 g0 l0) (present:gfx-win-wb-next-piece 0 64)
            (dcp-check "next-piece-zero-addr" (and (= k0 0) (= g0 0) (= l0 0))))
          (multiple-value-bind (k0 g0 l0) (present:gfx-win-wb-next-piece #x800000 0)
            (dcp-check "next-piece-zero-rem" (and (= k0 0) (= g0 0) (= l0 0))))
          (multiple-value-bind (k0 g0 l0) (present:gfx-win-wb-next-piece #x800000 128)
            (dcp-check "next-piece-empty-gap" (and (= k0 0) (= g0 0) (= l0 128))))
          ;; W0 [#x800000, +128) @ 0, newer W1 [#x800020, +32) @ 256 (overlaps middle of W0),
          ;; clean gap [#x800080, +64), W2 [#x8000C0, +64) @ 512.
          (present:gfx-win-wb-record #x800000 128 (logior #x80000000 0))
          (present:gfx-win-wb-record #x800020 32  (logior #x80000000 256))
          (present:gfx-win-wb-record #x8000C0 64  (logior #x80000000 512))
          (let ((pos 0) (step 0) (ok t))
            (loop while (< pos 256) do
              (multiple-value-bind (k g l)
                  (present:gfx-win-wb-next-piece (+ #x800000 pos) (- 256 pos))
                (case step
                  (0 (unless (and (= k 1) (= g (logior #x80000000 0)) (= l 32)) (setq ok nil)))
                  (1 (unless (and (= k 1) (= g (logior #x80000000 256)) (= l 32)) (setq ok nil)))
                  (2 (unless (and (= k 1) (= g (logior #x80000000 64)) (= l 64)) (setq ok nil)))
                  (3 (unless (and (= k 0) (= g 0) (= l 64)) (setq ok nil)))
                  (4 (unless (and (= k 1) (= g (logior #x80000000 512)) (= l 64)) (setq ok nil)))
                  (otherwise (setq ok nil)))
                (when (= l 0) (setq ok nil) (return))
                (setq pos (+ pos l) step (+ step 1))))
            (dcp-check "next-piece-5-pieces-newest-wins" (and ok (= step 5) (= pos 256))))
          (present:gfx-win-wb-reset)

          ;; 6. Trapped kind=0 clean-WMEM gap on a shared 4 KiB page cleanly refuses before any assembly!
          (core:gpuown-reset core:*gpuown*)
          (mx-gpuown-init-page-size)
          (present:gfx-win-wb-record #x400000 256 (logior #x80000000 0))
          ;; Physical page #x200000 backs #x400000..#x401000 (both CWB [0..256) and gap [256..512)).
          (core:gpuown-begin core:*gpuown* #x200000 #x1000 1 0 1)
          (dcp-check "cwb-gaps-pure-kind1-allowed" (= (mx-cwb-gaps-trapped-p #x400000 256) 0))
          (dcp-check "cwb-gaps-trapped-kind0-refused" (= (mx-cwb-gaps-trapped-p #x400000 512) 1))
          (core:gpuown-reset core:*gpuown*)
          (dcp-check "cwb-gaps-untrapped-kind0-allowed" (= (mx-cwb-gaps-trapped-p #x400000 512) 0))
          (present:gfx-win-wb-reset)

          ;; 7. Vulkan bl=1 piecewise present-vk-tex-cwb-assemble atomic validation:
          ;;    failure on a later piece (kind=0 guest-put failure or kind=1 OOB goff) must emit 0 stray vkCmdCopyBuffer!
          (let ((saved-copy-to-up (symbol-function 'present::host-vkp-copy-ssbo-to-upload))
                (saved-up-chunk (symbol-function 'present::host-vkp-upload-chunk))
                (saved-gp (symbol-function 'present::present-guest-put))
                (vk-copy-calls 0)
                (fail-gap-addr 0))
            (unwind-protect
                (progn
                  (setf (symbol-function 'present::host-vkp-upload-chunk) (lambda () 65536))
                  (setf (symbol-function 'present::host-vkp-copy-ssbo-to-upload)
                        (lambda (up-off ssbo-off bytes)
                          (declare (ignore up-off ssbo-off bytes))
                          (setq vk-copy-calls (+ vk-copy-calls 1))
                          1))
                  (setf (symbol-function 'present::present-guest-put)
                        (lambda (at addr bytes)
                          (declare (ignore at bytes))
                          (if (= addr fail-gap-addr) 0 1)))
                  ;; 7A: piece 0 = valid kind=1 SSBO, piece 1 = kind=0 gap failing present-guest-put -> 0 GPU copies!
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x800000 256 (logior #x80000000 0))
                  (setq vk-copy-calls 0 fail-gap-addr #x800100)
                  (dcp-check "vk-assemble-gap-fail-returns-0"
                             (= (present::present-vk-tex-cwb-assemble 64 #x800000 512) 0))
                  (dcp-check "vk-assemble-gap-fail-0-stray-copies" (= vk-copy-calls 0))
                  ;; 7B: piece 0 = valid kind=1 SSBO, piece 1 = kind=1 OOB SSBO offset -> 0 GPU copies!
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x800000 256 (logior #x80000000 0))
                  (present:gfx-win-wb-record #x800100 256 (logior #x80000000 *dcp-ssbo-cap*))
                  (setq vk-copy-calls 0 fail-gap-addr 0)
                  (dcp-check "vk-assemble-oob-goff-returns-0"
                             (= (present::present-vk-tex-cwb-assemble 64 #x800000 512) 0))
                  (dcp-check "vk-assemble-oob-goff-0-stray-copies" (= vk-copy-calls 0))
                  ;; 7C: valid 2-piece (kind=1 + kind=0) succeeds and emits exactly 1 GPU copy.
                  (present:gfx-win-wb-reset)
                  (present:gfx-win-wb-record #x800000 256 (logior #x80000000 0))
                  (setq vk-copy-calls 0 fail-gap-addr 0)
                  (dcp-check "vk-assemble-valid-returns-1"
                             (= (present::present-vk-tex-cwb-assemble 64 #x800000 512) 1))
                  (dcp-check "vk-assemble-valid-1-copy" (= vk-copy-calls 1)))
              (setf (symbol-function 'present::host-vkp-copy-ssbo-to-upload) saved-copy-to-up
                    (symbol-function 'present::host-vkp-upload-chunk) saved-up-chunk
                    (symbol-function 'present::present-guest-put) saved-gp)))
          (present:gfx-win-wb-reset))
      (setf present:*present* saved-pr
            (symbol-function 'present:present-frame) saved-present-frame
            (symbol-function 'present:present-end-pass) saved-end-pass
            (symbol-function 'present::host-vkp-ssbo-size) saved-ssbo-size
            (symbol-function 'present::present-upload-block) saved-up-block
            (symbol-function 'present::present-guest-put) saved-guest-put
            (symbol-function 'present::host-vkp-copy-ssbo) saved-copy-ssbo
            (symbol-function 'present::host-vkp-copy-up-to-ssbo) saved-copy-up
            (symbol-function 'mx-gpuown-cwb-try-arm) saved-try-arm)))

  (format t "PASS: present_dma_cwb_prune_widen_unit fails=~D~%" *dcp-fail*)
  (unless (= *dcp-fail* 0) (error "present_dma_cwb_prune_widen_unit failed")))

(run-dma-cwb-prune-widen-unit)
