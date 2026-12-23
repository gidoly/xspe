;;;; dx12_disk_cache.lisp - unit & round-trip test for persistent on-disk DXIL shader cache in dx12gfx.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *test-translate-count* 0)
(defparameter *test-dxil-hash* 0)
(defparameter *test-dxil-len* 0)

(defun test-hash-bytes (buf len)
  (declare (type (simple-array (unsigned-byte 8) (1048576)) buf) (type u32 len))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i len h)
      (setq h (logand (* (logxor h (aref buf i)) #x100000001B3) #xFFFFFFFFFFFFFFFF)))))

(defun build-test-dx12-vs ()
  "Build a minimal passthrough grv vertex shader (TEXCOORD0 pos -> SV_Position)."
  (isel:grv-reset)
  (let* ((s  (isel:grv "state0" :imm 0))
         (p0 (isel:grv "input" :imm 0))
         (p1 (isel:grv "input" :imm 1))
         (p2 (isel:grv "input" :imm 2))
         (p3 (isel:grv "input" :imm 3)))
    (declare (type u32 s p0 p1 p2 p3))
    (setq s (isel:grv "output" s p0 :imm 0))
    (setq s (isel:grv "output" s p1 :imm 1))
    (setq s (isel:grv "output" s p2 :imm 2))
    (setq s (isel:grv "output" s p3 :imm 3))
    (isel:grv-root s)))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun dx12-disk-cache-main ()
  (setq *test-translate-count* 0 *test-dxil-hash* 0 *test-dxil-len* 0)
  (progs-reset)
  (present-dx12gfx-reset)
  (present-dx12-trace-reset t)
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (check "present-open" rc 0))

  ;; 1. Backend tag & limits hash determinism / sensitivity
  (let* ((be (present-dx12gfx-disk-backend))
         (l1 (present-dx12gfx-disk-limits 1 0 0))
         (l2 (present-dx12gfx-disk-limits 1 0 0))
         (l-path (present-dx12gfx-disk-limits 2 0 0))
         (l-rel (present-dx12gfx-disk-limits 1 1 0))
         (l-cb (present-dx12gfx-disk-limits 1 0 #x100)))
    (check "backend tag nonzero" (/= be 0) t)
    (check "limits deterministic" (= l1 l2) t)
    (check "limits varies with path-tag" (/= l1 l-path) t)
    (check "limits varies with relaxed" (/= l1 l-rel) t)
    (check "limits varies with cbank-range" (/= l1 l-cb) t))

  ;; 2. DXBC/DXIL payload pack/unpack validation
  (let ((src (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0))
        (dst (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref src 0) #x44 (aref src 1) #x58 (aref src 2) #x42 (aref src 3) #x43)
    (dotimes (i 60) (setf (aref src (+ i 4)) (logand (+ (* i 13) 5) #xFF)))
    (check "dxil-to-payload valid" (present-dx12gfx-dxil-to-payload src 64) 64)
    (check "payload-to-dxil valid" (present-dx12gfx-payload-to-dxil dst 64) 64)
    (check "dxil round-trip hash" (= (test-hash-bytes src 64) (test-hash-bytes dst 64)) t)
    (check "dxil-to-payload rejects short" (present-dx12gfx-dxil-to-payload src 31) 0)
    (setf (aref src 0) #x00)
    (check "dxil-to-payload rejects bad magic" (present-dx12gfx-dxil-to-payload src 64) 0))

  ;; 3. Cold compile via present-dx12gfx-progs-module (ref-evaluator defhost returns 0 miss/no-op)
  (let* ((cold-s1
           (present-dx12gfx-progs-module
            (#x10000 0 0 #x11 #xCAFEBABE12345678 128
             (dxm-out isel:*gd-m*)
             (progn
               (incf *test-translate-count*)
               (build-test-dx12-vs)
               (let ((len (isel:grvdxil-compile-stage +dxil-stage-vs+)))
                 (setq *test-dxil-len* len
                       *test-dxil-hash* (test-hash-bytes (dxm-out isel:*gd-m*) len))
                 len))
             :path-tag 1 :relaxed 0 :cbank-range 0 :bank-mask-form #x3 :extra-form #xAA)))
         (cold-slot (- cold-s1 1))
         (cold-handle (progs-handle cold-slot))
         (cold-misses (pdk-misses *progs-disk-meta*)))
    (check "cold compile succeeded" (> cold-s1 0) t)
    (check "cold handle nonzero" (/= cold-handle 0) t)
    (check "cold ran translate once" *test-translate-count* 1)
    (check "cold missed disk once" cold-misses 1)
    (check "cold compiled valid dxil" (> *test-dxil-len* 32) t)

    ;; 4. Second call hits in-memory *progs* cache without translating or hitting disk
    (let* ((mem-s1
             (present-dx12gfx-progs-module
              (#x10000 0 0 #x11 #xCAFEBABE12345678 128
               (dxm-out isel:*gd-m*)
               (progn
                 (incf *test-translate-count*)
                 (build-test-dx12-vs)
                 (isel:grvdxil-compile-stage +dxil-stage-vs+))
               :path-tag 1 :relaxed 0 :cbank-range 0 :bank-mask-form #x3 :extra-form #xAA))))
      (check "mem hit same slot" mem-s1 cold-s1)
      (check "mem hit bypassed translate" *test-translate-count* 1))

    ;; 5. Full pack -> reset -> unpack -> recreate shader handle round-trip on the real DXIL container
    (let* ((plen (present-dx12gfx-dxil-to-payload (dxm-out isel:*gd-m*) *test-dxil-len*))
           (m *progs-disk-meta*)
           (packed (progs-disk-pack *progs-disk-buf* (+progs-disk-cap+)
                                    (progs-mask cold-slot) (progs-extra cold-slot) #x5A
                                    0 (pdk-units m) (pdk-unit-bindless m)
                                    *progs-disk-payload* plen)))
      (declare (type u32 plen packed))
      (check "real dxil payload packed" plen *test-dxil-len*)
      (check "disk pack total length" packed (+ (+progs-disk-hdr-bytes+) plen))
      (progs-reset)
      (progs-disk-reset)
      (let* ((unpacked (progs-disk-unpack *progs-disk-buf* packed *progs-disk-payload* (+progs-disk-payload-cap+)))
             (warm-h (if (= unpacked 0) 0 (present-dx12gfx-make-shader *progs-disk-payload* unpacked)))
             (warm-slot (present-dx12gfx-store-prog #x10000 0 0 #x11 #xCAFEBABE12345678 warm-h
                                                   (ldb (byte 32 0) (pdk-mask *progs-disk-meta*))
                                                   (pdk-extra *progs-disk-meta*))))
        (declare (type u32 unpacked warm-slot) (type u64 warm-h))
        (progs-disk-apply-meta warm-slot)
        (check "real dxil unpacked length" unpacked *test-dxil-len*)
        (check "real dxil round-trip hash"
               (= (test-hash-bytes *progs-disk-payload* unpacked) *test-dxil-hash*)
               t)
        (check "warm handle nonzero" (/= warm-h 0) t)
        (check "warm restored bank-mask" (progs-mask warm-slot) #x3)
        (check "warm restored extra" (progs-extra warm-slot) #xAA)
        (check "warm restored corner" (progs-corner warm-slot) #x5A)))

    ;; 6. Ref-evaluator disk-load miss on cold cache after reset
    (check "disk-load-dxil ref miss" (present-dx12gfx-disk-load-dxil 1 2) 0))

  (present-close))

(dx12-disk-cache-main)
