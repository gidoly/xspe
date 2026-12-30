;;;; swgrvraster.lisp - CPU compute rasterizer over sxgrv.lisp + grvrun.lisp + rastring.lisp (XSPE_GPU=sw and adreno).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements the PRESENT-RASTER-* compute surface (and PRESENT-FRAME-END) on the CPU by
;;;; snapshotting each compiled grv graph into flat Data-Oriented pools, executing 8-lane
;;;; compute waves via ISEL::GRVRUN-WAVE (*GRV-GROUP-LOG2* = 3), and tracking 4 KiB dirty
;;;; uploads, budget-predicted N-in-flight ring slices, and pipelined FIFO deferred FNV-1a
;;;; RGB picture hashing through gputrack.lisp (:GPUTRACK).
;;;;
;;;; Bindings (matching sxgrv.lisp and amraster.lisp):
;;;;   0  local memory (*SWG-MEM*: linear u32 words, row stride *SWG-MEM-W*; 16-bit texels in low 16 bits)
;;;;   1  parameter block (*SWG-UP* at byte offset param 0, N disjoint slot slices; words 0..6 in params 1..7)
;;;;   2  picture output (*SWG-OUT* at active slot slice GT-SLOT-PIC-OFF, linear RGBA8 words, row stride :W)
;;;;   3  bulk upload data (*SWG-UP* at block-offset + 1024)

(in-package :present)

(defmacro define-swg-pools ()
  "Declare swgrvraster static pools sized for the target platform (PS3 LV2 uses compact pools to
   save ~41 MiB of XDR RAM while still covering PS1/NDS/Saturn and all 2D consoles)."
  (let* ((lv2 (eq (build-value :platform :unix) :lv2))
         (max-nodes   (if lv2 65536   524288))
         (max-args    (if lv2 196608  1572864))
         (max-regions (if lv2 4096    16384))
         (mem-words   (if lv2 1048576 4194304))
         (up-words    (if lv2 1048576 1572864))
         (out-words   (if lv2 1048576 2073600))
         (rb-words    (if lv2 262144  1048576)))
    `(progn
       (defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
       (defconstant +swg-param-bytes+ 512 "parameter block alignment & size (matching raster.lisp)")
       (defconstant +swg-max-pipes+ 512 "maximum snapshotted grv compute pipelines")
       (defconstant +swg-max-nodes+ ,max-nodes "total grv nodes across all snapshotted pipelines")
       (defconstant +swg-max-args+ ,max-args "total grv arg slots across all snapshotted pipelines")
       (defconstant +swg-max-regions+ ,max-regions "total grv regions across all snapshotted pipelines")
       (defconstant +swg-mem-words+ ,mem-words "local memory u32 words (16 MiB default; 4 MiB on LV2)")
       (defconstant +swg-up-words+ ,up-words "upload buffer u32 words (6 MiB default; 4 MiB on LV2)")
       (defconstant +swg-up-bytes+ ,(* up-words 4))
       (defconstant +swg-out-words+ ,out-words "linear RGBA8 picture output u32 words (8 MiB default; 4 MiB on LV2)")
       (defconstant +swg-out-bytes+ ,(* out-words 4))
       (defconstant +swg-rb-words+ ,rb-words "readback staging buffer u32 words (4 MiB default; 1 MiB on LV2)")
       (defconstant +swg-rb-bytes+ ,(* rb-words 4))
       (declaim (type (simple-array u32 (,mem-words)) *swg-mem*)
                (type (simple-array u32 (,up-words)) *swg-up*)
                (type (simple-array u32 (,out-words)) *swg-out*)
                (type (simple-array u32 (,rb-words)) *swg-rb*)
                (type (simple-array u32 (8192)) *swg-frame*)
                (type (simple-array u32 (4096)) *swg-banks*)
                (type (simple-array u32 (512)) *swg-p-n0* *swg-p-n* *swg-p-a0* *swg-p-a* *swg-p-r0* *swg-p-r*)
                (type (simple-array (unsigned-byte 16) (,max-nodes)) *swg-n-kind* *swg-n-region*)
                (type (simple-array (unsigned-byte 8) (,max-nodes)) *swg-n-type* *swg-n-flags* *swg-n-nargs*)
                (type (simple-array u32 (,max-nodes)) *swg-n-arg0* *swg-n-next-out*)
                (type (simple-array u64 (,max-nodes)) *swg-n-imm*)
                (type (simple-array u32 (,max-args)) *swg-a-val*)
                (type (simple-array u32 (,max-regions)) *swg-r-first* *swg-r-end* *swg-r-res* *swg-r-args*))
       (defvar *swg-mem* (make-array ,mem-words :element-type 'u32 :initial-element 0))
       (defvar *swg-up* (make-array ,up-words :element-type 'u32 :initial-element 0))
       (defvar *swg-out* (make-array ,out-words :element-type 'u32 :initial-element 0))
       ,@(when (fboundp 'define-aligned)
           '((define-aligned *swg-mem* 128)
             (define-aligned *swg-up* 128)
             (define-aligned *swg-out* 128)))
       (defvar *swg-rb* (make-array ,rb-words :element-type 'u32 :initial-element 0))
       (defvar *swg-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
       (defvar *swg-banks* (make-array 4096 :element-type 'u32 :initial-element 0))
       (defvar *swg-p-n0* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-p-n* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-p-a0* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-p-a* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-p-r0* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-p-r* (make-array +swg-max-pipes+ :element-type 'u32 :initial-element 0))
       (defvar *swg-n-kind* (make-array ,max-nodes :element-type '(unsigned-byte 16) :initial-element 0))
       (defvar *swg-n-region* (make-array ,max-nodes :element-type '(unsigned-byte 16) :initial-element 0))
       (defvar *swg-n-type* (make-array ,max-nodes :element-type '(unsigned-byte 8) :initial-element 0))
       (defvar *swg-n-flags* (make-array ,max-nodes :element-type '(unsigned-byte 8) :initial-element 0))
       (defvar *swg-n-nargs* (make-array ,max-nodes :element-type '(unsigned-byte 8) :initial-element 0))
       (defvar *swg-n-arg0* (make-array ,max-nodes :element-type 'u32 :initial-element 0))
       (defvar *swg-n-next-out* (make-array ,max-nodes :element-type 'u32 :initial-element 0))
       (defvar *swg-n-imm* (make-array ,max-nodes :element-type 'u64 :initial-element 0))
       (defvar *swg-a-val* (make-array ,max-args :element-type 'u32 :initial-element 0))
       (defvar *swg-r-first* (make-array ,max-regions :element-type 'u32 :initial-element 0))
       (defvar *swg-r-end* (make-array ,max-regions :element-type 'u32 :initial-element 0))
       (defvar *swg-r-res* (make-array ,max-regions :element-type 'u32 :initial-element 0))
       (defvar *swg-r-args* (make-array ,max-regions :element-type 'u32 :initial-element 0)))))

(define-swg-pools)

;; Configurable ring caps & depth (tests may shrink before PRESENT-RASTER-MEMORY)
(declaim (type u32 *swg-up-bytes* *swg-out-bytes* *swg-ring-slots* *swg-recs-bytes* *swg-recs-states*))
(defparameter *swg-up-bytes*  +swg-up-bytes+  "total upload ring cap across ring slots")
(defparameter *swg-out-bytes* +swg-out-bytes+ "total picture output ring cap across ring slots")
(defparameter *swg-recs-bytes* 0 "the bytes of the records that are written in place, as a card has them; 0: none")
(defparameter *swg-recs-states* 0 "the bytes of the states behind them")
(defparameter *swg-ring-slots* 0 "in-flight ring depth (0 = gputrack budget default 2..3; 1..3 explicit)")

;;; ---- run-time state (Data-Oriented, zero dynamic allocation) -------------------------------------

(define-raster-ring-state swg :mem-bits 32 :chunk-hashes t :param-shadow nil)

(declaim (type u32 *swg-cur-out-word* *swg-cur-pipe* *swg-n-used* *swg-a-used* *swg-r-used* *swg-last-why*))

;; Optional accelerator hooks (overridden by src/os/lv2/swspu.lisp on LV2 Cell SPU builds)
(declaim (notinline swg-spu-open swg-spu-close swg-spu-compile-pipe swg-spu-dispatch swg-spu-status))
(defun swg-spu-open () 0)
(defun swg-spu-close () nil)
(defun swg-spu-compile-pipe (handle) (declare (type u32 handle) (ignore handle)) 0)
(defun swg-spu-dispatch (handle at w h gx-n) (declare (type u32 handle at w h gx-n) (ignore handle at w h gx-n)) 0)
(defun swg-spu-status () nil)

(defparameter *swg-cur-out-word* 0)
(defparameter *swg-cur-pipe* 0)
(defparameter *swg-n-used* 0)
(defparameter *swg-a-used* 0)
(defparameter *swg-r-used* 0)
(defparameter *swg-last-why* 0)

;;; ---- grvrun compute binding hooks ----------------------------------------------------------------

(defun isel::grvrun-load (binding addr)
  "dword at byte ADDR of compute BINDING -> u32"
  (declare (type u32 binding addr))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (case binding
      (0 (if (< w +swg-mem-words+) (aref *swg-mem* w) 0))
      ((1 3) (if (< w +swg-up-words+) (aref *swg-up* w) 0))
      (2 (let ((ow (+ *swg-cur-out-word* w)))
           (declare (type u32 ow))
           (if (< ow +swg-out-words+) (aref *swg-out* ow) 0)))
      (t 0))))

(defun isel::grvrun-store (binding addr val)
  "write u32 VAL to byte ADDR of compute BINDING"
  (declare (type u32 binding addr val))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (case binding
      (0 (when (< w +swg-mem-words+) (setf (aref *swg-mem* w) val)))
      ((1 3) (when (< w +swg-up-words+) (setf (aref *swg-up* w) val)))
      (2 (let ((ow (+ *swg-cur-out-word* w)))
           (declare (type u32 ow))
           (when (< ow +swg-out-words+) (setf (aref *swg-out* ow) val))))))
  nil)

(defun isel::grvrun-atomic (op binding addr val)
  "atomic OP (0 add, 1 and, 2 or) of VAL at byte ADDR of compute BINDING -> old u32"
  (declare (type u32 op binding addr val))
  (let* ((w (ash addr -2))
         (old (if (and (= binding 0) (< w +swg-mem-words+)) (aref *swg-mem* w) 0))
         (nv (cond ((= op 0) (wrap 32 (+ old val)))
                   ((= op 1) (logand old val))
                   (t (logior old val)))))
    (declare (type u32 w old nv))
    (when (and (= binding 0) (< w +swg-mem-words+)) (setf (aref *swg-mem* w) nv))
    old))

;;; ---- gputrack backend hooks (CPU fence retire & deferred FNV-1a RGB hashing) ---------------------

(defun gputrack:gputrack-wait-fence (fence)
  "gputrack backend hook: synchronous CPU grvrun execution is already complete -> 1 ok, 0 if closed"
  (declare (type u64 fence) (ignore fence))
  (if (= *swg-open* 1) 1 0))

(define-raster-ring-shows swg
  :hash-let ((w0 (ash pic-off -2)))
  :hash-let-vars (w0)
  :hash-read-px (aref *swg-out* (+ w0 i))
  :show-let ((w0 (ash (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s) -2)))
  :show-let-vars (w0)
  :show-read-px (aref *swg-out* (+ w0 i)))

;;; ---- slot acquisition & submission ---------------------------------------------------------------

(defun swg-ensure-slot ()
  "acquire the active gputrack ring slot (retiring ONLY the oldest slot when full) and reset cursors -> 1 or 0"
  (when (= *swg-open* 0)
    (return-from swg-ensure-slot 0))
  (let ((tr gputrack:*gputrack*))
    (when (/= (gputrack:gt-slot-acquired tr) 0)
      (return-from swg-ensure-slot 1))
    (let ((s (gputrack:gputrack-slot-acquire tr)))
      (declare (type u32 s))
      (when (= s #xFFFFFFFF)
        (return-from swg-ensure-slot 0))
      (swg-drain-retired-shows)
      (setf (aref *swg-slot-hash-set* s) 0
            (aref *swg-slot-show-pending* s) 0
            (aref *swg-slot-show-fence* s) 0)
      (setq *swg-slot* s
            *swg-cur-out-word* (ash (gputrack:gputrack-slot-pic-off tr s) -2)
            *swg-up-pos* 0
            *swg-pending* 0)
      1)))

(defun swg-submit-slot ()
  "submit active slot's completed CPU waves onto the gputrack ring -> fence (>= 1), or 0"
  (when (or (= *swg-open* 0) (= *swg-pending* 0))
    (return-from swg-submit-slot 0))
  (setq *swg-submits* (+ *swg-submits* 1)
        *swg-pending* 0)
  (gputrack:gputrack-slot-submit gputrack:*gputrack*))

;;; ---- memory and pipelines ------------------------------------------------------------------------

(defun swg-reset-state ()
  (dotimes (s gputrack:+gputrack-max-slots+)
    (setf (aref *swg-slot-hash-set* s) 0
          (aref *swg-slot-show-pending* s) 0
          (aref *swg-slot-show-fence* s) 0
          (aref *swg-slot-show-w* s) 0
          (aref *swg-slot-show-h* s) 0))
  (gputrack:gputrack-reset gputrack:*gputrack*)
  (setq *swg-open* 0 *swg-gpu-wrote-vram* 0 *swg-gpu-write-fence* 0
        *swg-track-hi* 0 *swg-slot* 0 *swg-cur-out-word* 0 *swg-last-out-off* 0
        *swg-up-pos* 0 *swg-pending* 0 *swg-up-total* 0 *swg-out-total* 0
        *swg-npipes* 0 *swg-cur-pipe* 0 *swg-n-used* 0 *swg-a-used* 0 *swg-r-used* 0)
  nil)

(defun present-raster-memory (width height bits)
  "open CPU compute local memory (WIDTH x HEIGHT x BITS, 16 or 32, powers of two) with gputrack ring -> 0 or negative"
  (declare (type u32 width height bits))
  (when (= (pr-open *present*) 0)
    (return-from present-raster-memory -1))
  (when (or (= width 0) (= height 0)
            (/= (logand width (- width 1)) 0)
            (/= (logand height (- height 1)) 0)
            (and (/= bits 16) (/= bits 32))
            (> (* width height) +swg-mem-words+))
    (return-from present-raster-memory -2))
  (when (= *swg-open* 1)
    (present-raster-hashes-settle)
    (swg-reset-state))
  (let* ((mem-words (* width height))
         (mem-bytes (* mem-words 4))
         (up-cap (min (- +swg-up-bytes+ *swg-recs-bytes* *swg-recs-states*) *swg-up-bytes*))
         (out-cap (min +swg-out-bytes+ *swg-out-bytes*)))
    (declare (type u32 mem-words mem-bytes up-cap out-cap))
    (gputrack:gputrack-predict-budget *swg-budget* (wrap 64 mem-bytes) *swg-ring-slots* 0 0 0 gputrack:+gputrack-chunk-bytes+)
    (let* ((n-slots (gputrack:gtb-slots *swg-budget*))
           (up-slot (swg-slot-slice up-cap n-slots))
           (pic-slot (swg-slot-slice out-cap n-slots))
           (up-total (* n-slots up-slot))
           (out-total (* n-slots pic-slot)))
      (declare (type u32 n-slots up-slot pic-slot up-total out-total))
      (when (or (= up-slot 0) (= pic-slot 0))
        (return-from present-raster-memory -2))
      (setf (gputrack:gtb-upload-slot-bytes *swg-budget*) up-slot
            (gputrack:gtb-pic-slot-bytes *swg-budget*) pic-slot
            (gputrack:gtb-upload-ring-bytes *swg-budget*) (wrap 64 up-total))
      (gputrack:gputrack-apply-budget gputrack:*gputrack* 0 *swg-budget*)
      (dotimes (i mem-words) (setf (aref *swg-mem* i) 0))
      (setq isel::*grv-group-log2* 3
            *sx-mem-w* width *sx-mem-h* height *sx-mem-bits* bits
            *swg-mem-w* width *swg-mem-h* height *swg-mem-bits* bits
            *swg-up-slot-bytes* up-slot *swg-pic-slot-bytes* pic-slot
            *swg-up-total* up-total *swg-out-total* out-total
            *swg-slot* 0 *swg-cur-out-word* 0 *swg-last-out-off* 0 *swg-track-hi* 0
            *swg-up-pos* 0 *swg-pending* 0 *swg-out-w* 0 *swg-out-h* 0
            *swg-npipes* 0 *swg-cur-pipe* 0 *swg-n-used* 0 *swg-a-used* 0 *swg-r-used* 0
            *swg-last-why* 0 *swg-gpu-wrote-vram* 0 *swg-gpu-write-fence* 0
            *swg-dispatches* 0 *swg-submits* 0 *swg-early* 0
            *swg-uploads* 0 *swg-reads* 0 *swg-outputs* 0
            *swg-open* 1)
      (when (= (swg-ensure-slot) 0)
        (swg-reset-state)
        (return-from present-raster-memory -2))
      (swg-spu-open)
      0)))

(defun present-raster-module-failed (name)
  "say why shader NAME failed to prepare on grv/grvrun"
  (declare (type string name))
  (host-write-string "gsvk: the ") (host-write-string name)
  (host-write-string " shader was not built: grv has ")
  (host-write-udec isel::*grv-n*) (host-write-string " nodes, full ")
  (host-write-udec isel::*grv-full*) (host-write-string ", pipes ")
  (host-write-udec *swg-npipes*) (host-newline)
  nil)

(defun present-raster-module-pipeline ()
  "prepare and snapshot the current grv graph into the flat pipeline pool -> 1-based handle, or 0"
  (when (or (= *swg-open* 0) (/= isel::*grv-full* 0) (>= *swg-npipes* +swg-max-pipes+))
    (setq *swg-cur-pipe* 0)
    (return-from present-raster-module-pipeline 0))
  (isel::grv-p-optimize)
  (when (/= isel::*grv-full* 0)
    (setq *swg-cur-pipe* 0)
    (return-from present-raster-module-pipeline 0))
  (isel::grvrun-prepare)
  (let ((n isel::*grv-n*)
        (a isel::*grv-nargs-used*)
        (r isel::*grv-nregions*)
        (n0 *swg-n-used*)
        (a0 *swg-a-used*)
        (r0 *swg-r-used*)
        (idx *swg-npipes*))
    (declare (type u32 n a r n0 a0 r0 idx))
    (when (or (= n 0) (> (+ n0 n) +swg-max-nodes+) (> (+ a0 a) +swg-max-args+) (> (+ r0 r) +swg-max-regions+))
      (setq *swg-cur-pipe* 0)
      (return-from present-raster-module-pipeline 0))
    (dotimes (i n)
      (setf (aref *swg-n-kind* (+ n0 i)) (aref isel::*grv-kind* i)
            (aref *swg-n-region* (+ n0 i)) (aref isel::*grv-region* i)
            (aref *swg-n-type* (+ n0 i)) (aref isel::*grv-type* i)
            (aref *swg-n-flags* (+ n0 i)) (aref isel::*grv-flags* i)
            (aref *swg-n-nargs* (+ n0 i)) (aref isel::*grv-nargs* i)
            (aref *swg-n-arg0* (+ n0 i)) (aref isel::*grv-arg0* i)
            (aref *swg-n-next-out* (+ n0 i)) (aref isel::*gr-next-out* i)
            (aref *swg-n-imm* (+ n0 i)) (aref isel::*grv-imm* i)))
    (dotimes (i a)
      (setf (aref *swg-a-val* (+ a0 i)) (aref isel::*grv-args* i)))
    (dotimes (i r)
      (setf (aref *swg-r-first* (+ r0 i)) (aref isel::*grv-rg-first* i)
            (aref *swg-r-end* (+ r0 i)) (aref isel::*grv-rg-end* i)
            (aref *swg-r-res* (+ r0 i)) (aref isel::*grv-rg-res* i)
            (aref *swg-r-args* (+ r0 i)) (aref isel::*grv-rg-args* i)))
    (setf (aref *swg-p-n0* idx) n0 (aref *swg-p-n* idx) n
          (aref *swg-p-a0* idx) a0 (aref *swg-p-a* idx) a
          (aref *swg-p-r0* idx) r0 (aref *swg-p-r* idx) r)
    (setq *swg-n-used* (+ n0 n)
          *swg-a-used* (+ a0 a)
          *swg-r-used* (+ r0 r)
          *swg-npipes* (+ idx 1)
          *swg-cur-pipe* *swg-npipes*)
    (swg-spu-compile-pipe *swg-npipes*)
    *swg-npipes*))

(defun swg-load-pipe (handle)
  "restore snapshotted pipeline HANDLE (1..*SWG-NPIPES*) into ISEL::*GRV-* if not already active"
  (declare (type u32 handle))
  (let* ((idx (- handle 1))
         (n0 (aref *swg-p-n0* idx)) (n (aref *swg-p-n* idx))
         (a0 (aref *swg-p-a0* idx)) (a (aref *swg-p-a* idx))
         (r0 (aref *swg-p-r0* idx)) (r (aref *swg-p-r* idx)))
    (declare (type u32 idx n0 n a0 a r0 r))
    (unless (and (= *swg-cur-pipe* handle)
                 (= isel::*grv-n* n)
                 (= isel::*grv-nargs-used* a)
                 (= isel::*grv-nregions* r))
      (dotimes (i n)
        (setf (aref isel::*grv-kind* i) (aref *swg-n-kind* (+ n0 i))
              (aref isel::*grv-region* i) (aref *swg-n-region* (+ n0 i))
              (aref isel::*grv-type* i) (aref *swg-n-type* (+ n0 i))
              (aref isel::*grv-flags* i) (aref *swg-n-flags* (+ n0 i))
              (aref isel::*grv-nargs* i) (aref *swg-n-nargs* (+ n0 i))
              (aref isel::*grv-arg0* i) (aref *swg-n-arg0* (+ n0 i))
              (aref isel::*gr-next-out* i) (aref *swg-n-next-out* (+ n0 i))
              (aref isel::*grv-imm* i) (aref *swg-n-imm* (+ n0 i))))
      (dotimes (i a)
        (setf (aref isel::*grv-args* i) (aref *swg-a-val* (+ a0 i))))
      (dotimes (i r)
        (setf (aref isel::*grv-rg-first* i) (aref *swg-r-first* (+ r0 i))
              (aref isel::*grv-rg-end* i) (aref *swg-r-end* (+ r0 i))
              (aref isel::*grv-rg-res* i) (aref *swg-r-res* (+ r0 i))
              (aref isel::*grv-rg-args* i) (aref *swg-r-args* (+ r0 i))))
      (setq isel::*grv-n* n
            isel::*grv-nargs-used* a
            isel::*grv-nregions* r
            *swg-cur-pipe* handle)))
  nil)

;;; ---- upload ring (per-slot disjoint parameter blocks, bulk data, and direct puts) ----------------

(defun swg-ensure-room (up-bytes)
  "rotate ring slot when active slot's upload slice lacks UP-BYTES -> 1 or 0"
  (declare (type u32 up-bytes))
  (when (= (swg-ensure-slot) 0)
    (return-from swg-ensure-room 0))
  (when (> up-bytes *swg-up-slot-bytes*)
    (return-from swg-ensure-room 0))
  (when (> (+ *swg-up-pos* up-bytes) *swg-up-slot-bytes*)
    (if (> *swg-pending* 0)
        (progn
          (setq *swg-early* (+ *swg-early* 1))
          (when (= (swg-submit-slot) 0)
            (return-from swg-ensure-room 0))
          (when (= (swg-ensure-slot) 0)
            (return-from swg-ensure-room 0)))
        (setq *swg-up-pos* 0)))
  1)

(define-raster-ring-ops swg
  :int64-p 1
  :param-bytes +swg-param-bytes+
  :block-ensure-room (swg-ensure-room (* 2 +swg-param-bytes+))
  :block-data-ensure-room (swg-ensure-room need)
  :block-room-ensure-room (swg-ensure-room bytes)
  :up-read32 (aref *swg-up* (ash off -2))
  :up-write32 (setf (aref *swg-up* (ash off -2)) val)
  :put-array-fast *swg-up*
  :define-put-spans t
  :define-get t
  :rb-var *swg-rb*
  :rb-bytes +swg-rb-bytes+
  :define-xfer-stubs t)

;;; ---- 8-lane synchronous compute dispatch ---------------------------------------------------------

(defun present-raster-dispatch (pipeline at w h)
  "execute snapshotted PIPELINE (1..*SWG-NPIPES*) over W x H invocations in 8-lane waves -> 1 or 0"
  (declare (type u64 pipeline) (type u32 at w h))
  (when (or (= *swg-open* 0) (= pipeline 0) (> pipeline *swg-npipes*) (= w 0) (= h 0))
    (return-from present-raster-dispatch 0))
  (when (= (swg-ensure-slot) 0)
    (return-from present-raster-dispatch 0))
  (let* ((tr gputrack:*gputrack*)
         (w0 (ash at -2))
         (lim (ash *swg-up-total* -2))
         (gx-n (floor (+ w 7) 8))
         (why 0))
    (declare (type u32 w0 lim gx-n why))
    (setq *swg-cur-out-word* (ash (gputrack:gputrack-slot-pic-off tr *swg-slot*) -2))
    ;; Write :w (word 3) and :h (word 4) into parameter block
    (when (< (+ w0 4) lim)
      (setf (aref *swg-up* (+ w0 3)) w
            (aref *swg-up* (+ w0 4)) h))
    (when (= (swg-spu-dispatch (wrap 32 pipeline) at w h gx-n) 0)
      (swg-load-pipe (wrap 32 pipeline))
      (setf (aref *swg-frame* isel::+gf-ctl+) 255
            (aref *swg-frame* isel::+gf-param+) at)
      (dotimes (k 7)
        (setf (aref *swg-frame* (+ isel::+gf-param+ 1 k))
              (if (< (+ w0 k) lim) (aref *swg-up* (+ w0 k)) 0)))
      (dotimes (gy h)
        (dotimes (gx gx-n)
          (let ((r (isel::grvrun-wave *swg-frame* *swg-banks* gx gy 0 0)))
            (declare (type u32 r))
            (when (/= r 0) (setq why r))))))
    (setq *swg-last-why* why
          *swg-pending* (+ *swg-pending* 1)
          *swg-dispatches* (+ *swg-dispatches* 1)
          *swg-gpu-wrote-vram* 1
          *swg-gpu-write-fence* (gputrack:gt-next-fence tr))
    (if (= why 0) 1 0)))

;;; ---- local memory upload (4 KiB dirty tracking, hash-skip & coalescing) & readback ---------------

(defun swg-hash-upload-row (byte-off nwords)
  "64-bit FNV-1a digest of NWORDS u32 words in *SWG-UP* starting at BYTE-OFF"
  (declare (type u32 byte-off nwords))
  (let ((w0 (ash byte-off -2))
        (h #xCBF29CE484222325))
    (declare (type u32 w0) (type u64 h))
    (dotimes (i nwords h)
      (setq h (gputrack:gputrack-hash-mix h (aref *swg-up* (+ w0 i)))))))

(defun swg-copy-rect-to-mem (x y w h at)
  "copy W x H elements from *SWG-UP* at byte offset AT into *SWG-MEM* rectangle (X, Y, W, H)"
  (declare (type u32 x y w h at))
  (if (= *swg-mem-bits* 16)
      (let ((off at))
        (declare (type u32 off))
        (dotimes (j h)
          (let ((row (* (+ y j) *swg-mem-w*)))
            (declare (type u32 row))
            (dotimes (i w)
              (let* ((word (aref *swg-up* (ash off -2)))
                     (hv (if (= (logand off 2) 0) (logand word #xFFFF) (ldb (byte 16 16) word)))
                     (dst (+ row x i)))
                (declare (type u32 word hv dst))
                (when (< dst +swg-mem-words+) (setf (aref *swg-mem* dst) hv))
                (setq off (+ off 2)))))))
      (let ((src (ash at -2))
            (lim (ash *swg-up-total* -2)))
        (declare (type u32 src lim))
        (dotimes (j h)
          (let ((row (* (+ y j) *swg-mem-w*)))
            (declare (type u32 row))
            (dotimes (i w)
              (let ((dst (+ row x i)))
                (declare (type u32 dst))
                (when (and (< src lim) (< dst +swg-mem-words+))
                  (setf (aref *swg-mem* dst) (aref *swg-up* src)))
                (setq src (+ src 1))))))))
  nil)

(define-raster-ring-upload swg
  :ensure-room-expr (swg-ensure-room (+ bytes 16))
  :row-hash-body
  (let ((row-up-words (ash row-up-bytes -2)))
    (declare (type u32 row-up-words))
    (dotimes (r h)
      (let* ((c (+ y r))
             (digest (swg-hash-upload-row (+ at (* r row-up-bytes)) row-up-words)))
        (declare (type u32 c) (type u64 digest))
        (when (= (gputrack:gputrack-check-chunk-hash tr c digest) 0)
          (setf (aref *swg-chunk-hashes* r) digest)))))
  :copy-full-row-expr (swg-copy-rect-to-mem 0 first w run src-at)
  :uploaded-hash-body
  (dotimes (k run)
    (gputrack:gputrack-chunk-uploaded-hash tr (+ first k) 0
                                           (aref *swg-chunk-hashes* (+ rel-y k))))
  :copy-subrect-expr (swg-copy-rect-to-mem x y w h at))

(defun present-raster-read (x y w h)
  "copy rectangle (X, Y, W, H) from *SWG-MEM* into *SWG-RB* (packed 16-bit or 32-bit) -> 0 or -1"
  (declare (type u32 x y w h))
  (when (or (= *swg-open* 0) (= w 0) (= h 0))
    (return-from present-raster-read -1))
  (let ((bytes (* (if (= *swg-mem-bits* 32) 4 2) w h)))
    (declare (type u32 bytes))
    (when (> bytes +swg-rb-bytes+)
      (return-from present-raster-read -1))
    (if (= *swg-mem-bits* 16)
        (let ((off 0))
          (declare (type u32 off))
          (dotimes (j h)
            (let ((row (* (+ y j) *swg-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let* ((src (+ row x i))
                       (hv (if (< src +swg-mem-words+) (logand (aref *swg-mem* src) #xFFFF) 0))
                       (wi (ash off -2)))
                  (declare (type u32 src hv wi))
                  (if (= (logand off 2) 0)
                      (setf (aref *swg-rb* wi) hv)
                      (setf (aref *swg-rb* wi) (logior (aref *swg-rb* wi) (ash hv 16))))
                  (setq off (+ off 2)))))))
        (let ((dst 0))
          (declare (type u32 dst))
          (dotimes (j h)
            (let ((row (* (+ y j) *swg-mem-w*)))
              (declare (type u32 row))
              (dotimes (i w)
                (let ((src (+ row x i)))
                  (declare (type u32 src))
                  (setf (aref *swg-rb* dst) (if (< src +swg-mem-words+) (aref *swg-mem* src) 0))
                  (setq dst (+ dst 1))))))))
    (let* ((vram-addr (wrap 64 (* (+ (* y *swg-mem-w*) x) 4)))
           (vram-end (wrap 64 (* (+ (* (+ y (- h 1)) *swg-mem-w*) x w) 4)))
           (vram-bytes (if (> vram-end vram-addr) (- vram-end vram-addr) 0)))
      (declare (type u64 vram-addr vram-end vram-bytes))
      (when (> vram-bytes 0)
        (gputrack:gputrack-mark-downloaded gputrack:*gputrack* vram-addr vram-bytes 0)))
    (setq *swg-reads* (+ *swg-reads* 1))
    0))

(defmacro present-raster-recs-in-place-p () '(if (> *swg-recs-bytes* 0) 1 0))
;; records in place: a slot at the end of the upload memory. As on a card, a frame has to begin its slot before it puts anything
;; there, a full one gives no place, and one that was begun again has other words
(declaim (type u32 *swg-recs-begun* *swg-recs-pos* *swg-recs-states-pos* *swg-recs-full* *swg-recs-refused*))
(defparameter *swg-recs-begun* 0 "1: this frame's slot was begun")
(defparameter *swg-recs-pos* 0) (defparameter *swg-recs-states-pos* 0)
(defparameter *swg-recs-full* 0 "how many slots were left because they were full")
(defparameter *swg-recs-refused* 0 "how many records and states had no place")
(defun swg-recs-at () (- +swg-up-bytes+ *swg-recs-bytes* *swg-recs-states*))
(defun present-raster-recs-begin ()
  (when (and (> *swg-recs-bytes* 0) (= *swg-recs-begun* 0))
    (dotimes (i (ash (+ *swg-recs-bytes* *swg-recs-states*) -2)) (setf (aref *swg-up* (+ (ash (swg-recs-at) -2) i)) #xDEADBEEF))
    (setq *swg-recs-begun* 1 *swg-recs-pos* 0 *swg-recs-states-pos* 0))
  *swg-recs-begun*)
(defun present-raster-recs-room-p (rw sw)
  (declare (type u32 rw sw))
  (if (and (= *swg-recs-begun* 1) (<= (+ *swg-recs-pos* (* 4 rw)) *swg-recs-bytes*) (<= (+ *swg-recs-states-pos* (* 4 sw)) *swg-recs-states*)) 1 0))
(defun present-raster-recs-flush ()
  (setq *swg-recs-full* (+ *swg-recs-full* 1) *swg-recs-begun* 0)
  (present-raster-recs-begin)
  nil)
(defun present-raster-recs-alloc (w)
  (declare (type u32 w))
  (cond ((or (= *swg-recs-begun* 0) (> (+ *swg-recs-pos* (* 4 w)) *swg-recs-bytes*)) (setq *swg-recs-refused* (+ *swg-recs-refused* 1)) #xFFFFFFFF)
        (t (setq *swg-recs-pos* (+ *swg-recs-pos* (* 4 w))) (+ (swg-recs-at) (- *swg-recs-pos* (* 4 w))))))
(defun present-raster-recs-alloc-state (w)
  (declare (type u32 w))
  (cond ((or (= *swg-recs-begun* 0) (> (+ *swg-recs-states-pos* (* 4 w)) *swg-recs-states*)) (setq *swg-recs-refused* (+ *swg-recs-refused* 1)) #xFFFFFFFF)
        (t (setq *swg-recs-states-pos* (+ *swg-recs-states-pos* (* 4 w))) (+ (swg-recs-at) *swg-recs-bytes* (- *swg-recs-states-pos* (* 4 w))))))
(defun present-raster-recs-put32 (at v) (declare (type u32 at v)) (setf (aref *swg-up* (ash at -2)) v) nil)
(defun present-raster-recs-word (at) (declare (type u32 at)) (ash at -2))
(defun present-raster-dispatch-recs (p at w h) (declare (type u64 p) (type u32 at w h)) (present-raster-dispatch p at w h))
(define-raster-ring-ops swg :define-read-older-pages t)

;;; ---- picture output, pipelined frame presentation & deferred FNV-1a RGB hashing ------------------

(define-raster-ring-tail swg
  :on-output ((setq *swg-cur-out-word* (ash pic-off -2)))
  :submit-for-hash (when (= (swg-submit-slot) 0) (return-from present-raster-hash-rgb 0))
  :submit-for-settle (swg-submit-slot)
  :submit-for-frame (swg-submit-slot)
  :show-settled
  (if (= (present-picture *swg-out-w* *swg-out-h*) 1)
      (let ((w0 (ash *swg-last-out-off* -2))
            (n (* *swg-out-w* *swg-out-h*)))
        (declare (type u32 w0 n))
        (dotimes (i n)
          (present-picture-put i (aref *swg-out* (+ w0 i))))
        (present-show)
        (setq *swg-outputs* (+ *swg-outputs* 1)))
      (present-show-black))
  :status-label "swgrv"
  :status-after-skips ((swg-spu-status)))

(defun present-raster-flush ()
  "submit pending slot work and retire all in-flight slots in FIFO order -> 1 or 0"
  (when (= *swg-open* 0)
    (return-from present-raster-flush 0))
  (when (> *swg-pending* 0)
    (when (= (swg-submit-slot) 0)
      (return-from present-raster-flush 0)))
  (swg-wait-all))

(defun present-sw-raster-close ()
  "settle in-flight ring slots and reset swgrv rasterizer state on close when opened"
  (when (= *swg-open* 1)
    (present-raster-hashes-settle)
    (swg-spu-close)
    (swg-reset-state))
  nil)
