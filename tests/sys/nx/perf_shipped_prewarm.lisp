;;;; perf_shipped_prewarm.lisp - regression & perf test (nx_perf_shipped_prewarm):
;;;; O(1) shipped-shader container dedup under 1024-program load + bounded pre-translation pass.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx)

(defparameter *psp-fail* 0)

(defun psp-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *psp-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun psp-put32 (buf off v)
  (declare (type (unsigned-byte 32) off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)
        (aref buf (+ off 2)) (logand (ash v -16) #xFF)
        (aref buf (+ off 3)) (logand (ash v -24) #xFF)))

(defun psp-sph-word (sph-type shader)
  (logior sph-type (ash 3 5) (ash shader 10)))

(defun psp-main ()
  ;; Build a synthetic BNSH container with 512 unique + 512 duplicate wrapped shaders:
  ;;   0..255:   256 unique VS
  ;;   256..495: 240 unique FS
  ;;   496..511:  16 unique VertexA (skipped by prewarm)
  ;;   512..1023: exact duplicates of 0..511 (deduplicated in O(1) during scan)
  ;; Stride = 0x100 bytes per entry -> 1024 * 0x100 + 0x100 = 262400 bytes.
  (let* ((stride #x100)
         (total (+ #x100 (* 1024 stride)))
         (buf (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
         (scan (make-nx-shipped-scan))
         (stats (make-nx-shipped-prewarm-stats))
         (known (make-hash-table :test #'eql)))
    (psp-put32 buf 0 #x48534E42) ; "BNSH"
    (dotimes (i 1024)
      (let* ((id (logand i 511))
             (off (+ #x100 (* i stride)))
             (sph (cond ((< id 256) (psp-sph-word 1 1))  ; VS
                        ((< id 496) (psp-sph-word 2 5))  ; FS
                        (t          (psp-sph-word 1 0))))) ; VertexA
        (psp-put32 buf off +nx-shipped-nvn-wrap+)
        (psp-put32 buf (+ off +nx-shipped-wrap-bytes+) sph)
        (psp-put32 buf (+ off +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+) (+ #x10000 id))
        (psp-put32 buf (+ off +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+ 4) #xE3000000)))

    ;; 1. Scan container: 512 unique kept, 512 exact duplicates dropped in O(1).
    (let ((cnt (nx-shipped-scan-container scan buf total)))
      (psp-check "scan unique count" cnt 512)
      (psp-check "scan O(1) dedup hits" (nx-shipped-dedup-hits scan) 512)
      (psp-check "scan overflow == 0" (nx-shipped-overflow-p scan) 0))

    ;; 2. Stage mapping sanity check.
    (psp-check "VS maps to gfx vertex" (nx-shipped-stage->gfx-stage +nx-shipped-stage-vs+)
               (gfx-code shade-stage vertex))
    (psp-check "FS maps to gfx fragment" (nx-shipped-stage->gfx-stage +nx-shipped-stage-fs+)
               (gfx-code shade-stage fragment))
    (psp-check "CS maps to gfx compute" (nx-shipped-stage->gfx-stage +nx-shipped-stage-cs+)
               (gfx-code shade-stage compute))
    (psp-check "VertexA skipped (#xFF)" (nx-shipped-stage->gfx-stage +nx-shipped-stage-vertex-a+) #xFF)

    ;; 3. Pass 1: bounded prewarm with budget = 200 -> translates 200 and stops cleanly.
    (flet ((known-p (gs h)
             (if (gethash (logxor h (ash gs 56)) known) 1 0))
           (xlat (idx gs so co cb h)
             (declare (ignore idx so co cb))
             (setf (gethash (logxor h (ash gs 56)) known) 1)
             1))
      (let ((n1 (nx-shipped-prewarm scan stats 200 known-p xlat)))
        (psp-check "pass 1 translated == 200" n1 200)
        (psp-check "pass 1 budget-stopped == 1" (nx-spw-budget-stopped stats) 1)
        (psp-check "pass 1 already-known == 0" (nx-spw-already-known stats) 0))

      ;; 4. Pass 2: unlimited budget -> 200 already-known, 296 newly translated, 16 VertexA skipped.
      (let ((n2 (nx-shipped-prewarm scan stats 0 known-p xlat)))
        (psp-check "pass 2 translated == 296" n2 296)
        (psp-check "pass 2 already-known == 200" (nx-spw-already-known stats) 200)
        (psp-check "pass 2 skipped VertexA == 16" (nx-spw-skipped stats) 16)
        (psp-check "pass 2 budget-stopped == 0" (nx-spw-budget-stopped stats) 0)
        (psp-check "pass 2 failed == 0" (nx-spw-failed stats) 0))

      ;; 5. Pass 3: full cache warm -> 0 translated, 496 already-known, 16 skipped.
      (let ((n3 (nx-shipped-prewarm scan stats 0 known-p xlat)))
        (psp-check "pass 3 translated == 0" n3 0)
        (psp-check "pass 3 already-known == 496" (nx-spw-already-known stats) 496)
        (psp-check "pass 3 skipped == 16" (nx-spw-skipped stats) 16)))

    ;; 6. 4097-unique-shader overflow regression: second finalize on slot 4095 must be a no-op
    ;;    (count == 4096, dedup-hits == 0, overflow == 1).
    (let* ((ov-n 4097)
           (ov-total (+ #x100 (* ov-n stride)))
           (ov-buf (make-array ov-total :element-type '(unsigned-byte 8) :initial-element 0))
           (ov-scan (make-nx-shipped-scan)))
      (psp-put32 ov-buf 0 #x48534E42)
      (dotimes (i ov-n)
        (let ((off (+ #x100 (* i stride))))
          (psp-put32 ov-buf off +nx-shipped-nvn-wrap+)
          (psp-put32 ov-buf (+ off +nx-shipped-wrap-bytes+) (psp-sph-word 1 1))
          (psp-put32 ov-buf (+ off +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+) (+ #x50000 i))
          (psp-put32 ov-buf (+ off +nx-shipped-wrap-bytes+ +nx-shipped-sph-bytes+ 4) #xE3000000)))
      (let ((ov-cnt (nx-shipped-scan-container ov-scan ov-buf ov-total)))
        (psp-check "overflow 4097 unique: count == 4096" ov-cnt 4096)
        (psp-check "overflow 4097 unique: dedup-hits == 0" (nx-shipped-dedup-hits ov-scan) 0)
        (psp-check "overflow 4097 unique: overflow == 1" (nx-shipped-overflow-p ov-scan) 1)))

    (format t "perf: nx_shipped_prewarm scanned=1024 unique=512 dedup=512 prewarmed=496 skipped=16~%")
    (when (> *psp-fail* 0)
      (error "perf_shipped_prewarm: ~D failure(s)" *psp-fail*))))

(psp-main)
