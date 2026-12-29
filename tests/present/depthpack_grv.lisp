;;;; depthpack_grv.lisp - Verify shared core:grv depth/stencil pack compute shader (src/present/depthpack.lisp):
;;;; 1) Bit-exact grvrun-wave execution vs CPU reference across all 4 modes (Z32F_S8, S8_Z24, Z24_S8, Z24_X8)
;;;;    for both depth_float=0 and depth_float=1 (including 0.0, -0.0, 1.0, -0.5, 1.5, 0.5, 0.75 roundEven, NaN,
;;;;    high-byte mask, and non-multiple-of-64 tail guard).
;;;; 2) Clean lowering through grvspv (SPIR-V) and grvdxil (DXIL cs_6_0), with optional .spv/.dxo dump for
;;;;    external spirv-val and dxc/dxil.dll validation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defvar *dp-fail* 0)
(defun dp-check (name got want)
  (unless (equal got want)
    (setq *dp-fail* (+ *dp-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun dp-dump-u32s (path arr count)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i count)
      (let ((w (aref arr i)))
        (write-byte (ldb (byte 8 0) w) s)
        (write-byte (ldb (byte 8 8) w) s)
        (write-byte (ldb (byte 8 16) w) s)
        (write-byte (ldb (byte 8 24) w) s)))))

(defun dp-dump-bytes (path arr len)
  (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i len) (write-byte (aref arr i) s))))

(defparameter *dp-float-cases*
  (make-array 12 :element-type 'u32
              :initial-contents '(#x00000000 ; 0.0f
                                  #x80000000 ; -0.0f
                                  #x3F800000 ; 1.0f
                                  #xBF000000 ; -0.5f -> clamp 0.0
                                  #x3FC00000 ; 1.5f  -> clamp 1.0
                                  #x3F000000 ; 0.5f  -> 8388607.5 -> roundEven #x800000
                                  #x3F400000 ; 0.75f -> 12582911.25 -> roundEven #xBFFFFF (catches +0.5 bug)
                                  #x3E800000 ; 0.25f -> 4194303.75 -> roundEven #x400000
                                  #x7FC00000 ; qNaN  -> 0
                                  #x3DCCCCCD ; 0.1f
                                  #x3F7FFFFF ; 1.0 - 1 ulp
                                  #x33800000))) ; 2^-24 -> 0.99999994 -> roundEven 1

(defparameter *dp-int-cases*
  (make-array 12 :element-type 'u32
              :initial-contents '(#x00000000
                                  #x00FFFFFF
                                  #x00800000
                                  #x00BFFFFF
                                  #x00123456
                                  #xAB567890 ; high byte garbage -> must mask to #x567890
                                  #xFF000001
                                  #xDEAD0000
                                  #x00000001
                                  #x007FFFFF
                                  #x00ABCDEF
                                  #x00FEDCBA)))

(defvar *dp-mem* (make-array 512 :element-type 'u32 :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr) (ignore binding))
  (let ((w (ash addr -2)))
    (if (< w (length *dp-mem*)) (aref *dp-mem* w) 0)))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val) (ignore binding))
  (let ((w (ash addr -2)))
    (when (< w (length *dp-mem*)) (setf (aref *dp-mem* w) val)))
  nil)

(defun dp-run-wave-case (mode depth-float)
  "Execute DEPTHPACK-BODY via grvrun-wave for 70 pixels (2 workgroups) and verify bit-exact match + tail guard."
  (let* ((npix 70)
         (d-off 16)
         (s-off 96)    ; 16 + 70 rounded up to 96
         (o-off 128)   ; 96 + ceil(70/4)=18 rounded up to 128
         (groups 2)    ; ceil(70/64) = 2
         (invrow (* 64 groups))
         (mem *dp-mem*)
         (frame (make-array isel::+gf-size+ :element-type 'u32 :initial-element 0))
         (banks (make-array 4096 :element-type 'u32 :initial-element 0)))
    (dotimes (i 512) (setf (aref mem i) #xA5A5A5A5))
    ;; Parameter block header at offset 0 (words 0..6)
    (setf (aref mem 0) npix
          (aref mem 1) d-off
          (aref mem 2) o-off
          (aref mem 3) s-off
          (aref mem 4) mode
          (aref mem 5) depth-float
          (aref mem 6) invrow)
    ;; Populate depth[0..69] and packed stencil bytes[0..69]
    (dotimes (i 20) (setf (aref mem (+ s-off i)) 0))
    (dotimes (i npix)
      (let* ((d (if (= depth-float 1)
                    (aref *dp-float-cases* (mod i 12))
                    (aref *dp-int-cases* (mod i 12))))
             (sb (logand (+ (* i 37) #x13) #xFF))
             (sw-idx (+ s-off (ash i -2)))
             (sh (* (logand i 3) 8)))
        (setf (aref mem (+ d-off i)) d
              (aref mem sw-idx) (logior (aref mem sw-idx) (ash sb sh)))))
    ;; Populate grvrun param slots: param 0 = base byte offset (0), params 1..7 = header words 0..6
    (setf (aref frame (+ isel::+gf-param+ 0)) 0)
    (dotimes (k 7)
      (setf (aref frame (+ isel::+gf-param+ 1 k)) (aref mem k)))
    (isel::grvrun-prepare)
    ;; Run 2 workgroups x 8 waves of 8 lanes = 128 invocations (lanes 70..127 must not touch mem)
    (dotimes (gx groups)
      (dotimes (wave 8)
        (setf (aref frame isel::+gf-ctl+) 255)
        (let ((why (isel::grvrun-wave frame banks gx 0 0 (* wave 8))))
          (dp-check (format nil "mode=~D flt=~D gx=~D w=~D why=0" mode depth-float gx wave) why 0))))
    ;; Verify every pixel bit-exact against CPU reference
    (let ((mismatches 0))
      (dotimes (i npix)
        (let* ((d (aref mem (+ d-off i)))
               (sb (logand (+ (* i 37) #x13) #xFF)))
          (multiple-value-bind (w0 w1) (depthpack-ref-pack d sb mode depth-float)
            (if (= mode +depthpack-z32f-s8+)
                (let ((g0 (aref mem (+ o-off (* i 2))))
                      (g1 (aref mem (+ o-off (* i 2) 1))))
                  (when (or (/= g0 w0) (/= g1 w1))
                    (setq mismatches (+ mismatches 1))
                    (when (<= mismatches 4)
                      (format t "MISMATCH mode=~D flt=~D px=~D: got (~8,'0X ~8,'0X) want (~8,'0X ~8,'0X)~%"
                              mode depth-float i g0 g1 w0 w1))))
                (let ((g0 (aref mem (+ o-off i))))
                  (when (/= g0 w0)
                    (setq mismatches (+ mismatches 1))
                    (when (<= mismatches 4)
                      (format t "MISMATCH mode=~D flt=~D px=~D: got ~8,'0X want ~8,'0X (d=~8,'0X s=~2,'0X)~%"
                              mode depth-float i g0 w0 d sb))))))))
      (dp-check (format nil "mode=~D flt=~D bit-exact" mode depth-float) mismatches 0))
    ;; Tail guard: sentinel words right after npix output must remain #xA5A5A5A5
    (let ((tail-start (+ o-off (if (= mode +depthpack-z32f-s8+) (* npix 2) npix))))
      (dp-check (format nil "mode=~D flt=~D tail-guard-0" mode depth-float) (aref mem tail-start) #xA5A5A5A5)
      (dp-check (format nil "mode=~D flt=~D tail-guard-1" mode depth-float) (aref mem (+ tail-start 1)) #xA5A5A5A5))))

(defun run-depthpack-grv-test ()
  (let ((dump-dir (and (fboundp '%setting) (%setting "depthpack-dump-dir"))))
    ;; 0. Mode/bpp mapping checks
    (dp-check "zcode #x19 -> z32f-s8" (depthpack-mode-of-zcode #x19) +depthpack-z32f-s8+)
    (dp-check "zcode #x14 -> s8-z24"  (depthpack-mode-of-zcode #x14) +depthpack-s8-z24+)
    (dp-check "zcode #x16 -> z24-s8"  (depthpack-mode-of-zcode #x16) +depthpack-z24-s8+)
    (dp-check "zcode #x15 -> z24-x8"  (depthpack-mode-of-zcode #x15) +depthpack-z24-x8+)
    (dp-check "zcode #x0A -> none"    (depthpack-mode-of-zcode #x0A) #xFFFFFFFF)
    (dp-check "bpp z32f-s8" (depthpack-bpp +depthpack-z32f-s8+) 8)
    (dp-check "bpp s8-z24"  (depthpack-bpp +depthpack-s8-z24+) 4)

    ;; 1. Build single shared core:grv graph and run bit-exact grvrun-wave across all 4 modes x 2 depth-float flags
    (dp-check "depthpack-body=1" (depthpack-body) 1)
    (dotimes (mode 4)
      (dp-run-wave-case mode 0)
      (dp-run-wave-case mode 1))

    ;; 2. Compile same grv graph through grvspv (Vulkan SPIR-V)
    (when (fboundp 'isel:grvspv-compile-stage)
      (dp-check "depthpack-body spv=1" (depthpack-body) 1)
      (setq isel:*gs-sb-flat* 1 isel:*gs-sb-set* 1 isel:*gs-sb-base* 2 isel:*gs-sb-readonly* 0
            isel:*gs-local-x* 64 isel:*gs-local-y* 1 isel:*gs-local-z* 1
            isel:*gs-nan-preserve* 0 isel:*gs-denorm-preserve* 0 isel:*gs-use-iface* 0 isel:*gs-harness* 0
            isel:*gs-const-pool-words* 0 isel:*gs-priv-words* 0 isel:*gs-raster-mem-bits* 0)
      (let ((n (isel:grvspv-compile-stage (gfx-code shade-stage compute))))
        (dp-check "grvspv why=0" isel:*grvspv-why* 0)
        (dp-check "grvspv words>0" (> n 0) t)
        (format t "depthpack grvspv: ~D words (why=~D)~%" n isel:*grvspv-why*)
        (when (and dump-dir (> n 0))
          (dp-dump-u32s (format nil "~A/depthpack.spv" dump-dir) isel:*gs-words* n))))

    ;; 3. Compile same grv graph through grvdxil (DX12 DXIL cs_6_0)
    (when (fboundp 'isel:grvdxil-compile-stage)
      (dp-check "depthpack-body dxil=1" (depthpack-body) 1)
      (setq isel:*gd-local-x* 64 isel:*gd-local-y* 1 isel:*gd-local-z* 1)
      (let ((len (isel:grvdxil-compile-stage +dxil-stage-cs+)))
        (dp-check "grvdxil why=0" isel:*grvdxil-why* 0)
        (dp-check "grvdxil bytes>0" (> len 0) t)
        (format t "depthpack grvdxil cs_6_0: ~D bytes (why=~D)~%" len isel:*grvdxil-why*)
        (when (and dump-dir (> len 0))
          (dp-dump-bytes (format nil "~A/depthpack.dxo" dump-dir) (isa.dxil:dxm-out isel:*gd-m*) len)))))

  (if (= *dp-fail* 0)
      (format t "PASS: depthpack_grv (4 modes x 2 float flags bit-exact + grvspv + grvdxil, 0 failures)~%")
      (error "depthpack_grv failed with ~D errors" *dp-fail*)))

(run-depthpack-grv-test)
