;;;; dx12_so_vrepack_indirect.lisp - verify DX12 GPU-resident stream-out vrepack/vpad and indirect SO VB clamping.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defvar *test-so-calls* nil)
(defvar *test-guest-reads* 0)

(defun present-dx12-gpu-idxrepack-so (p mode lanes out-bytes so-gpu-va so-off src-bytes flags const-a aux)
  (declare (ignore p))
  (push (list mode lanes out-bytes so-gpu-va so-off src-bytes flags const-a aux) *test-so-calls*)
  #x200)

(defun present-guest-get (address bytes)
  (declare (ignore address bytes))
  (incf *test-guest-reads*)
  0)

(defun setup-so-slot (va size hi stride host-va &optional (dirty 1))
  (gfx-so-reset)
  (let ((slot (gfx-so-alloc va size)))
    (setf (aref *gfx-so-host-buf* slot) host-va
          (aref *gfx-so-host-sz* slot) size
          (aref *gfx-so-hi* slot) hi
          (aref *gfx-so-stride* slot) stride
          (aref *gfx-so-dirty* slot) dirty)
    slot))

(defun make-vb-gfx (fmt offset stride vb-addr vb-sz &key (indirect nil) (count 4))
  (let ((g (make-gfx)))
    (setf (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g draw kind) (if indirect (gfx-code draw-kind indirect) (gfx-code draw-kind direct))
          (gfx-ref g draw count) count
          (gfx-ref g draw instances) 1
          (gfx-ref g vertex-binding count) 1
          (gfx-ref g vertex-binding 0 stride) stride
          (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gfx-ref g vertex-buffer 0 address) vb-addr
          (gfx-ref g vertex-buffer 0 size) vb-sz
          (gfx-ref g vertex-attribute 0 enable) 1
          (gfx-ref g vertex-attribute 0 binding) 0
          (gfx-ref g vertex-attribute 0 format) fmt
          (gfx-ref g vertex-attribute 0 offset) offset)
    g))

(defun run-dx12-so-vrepack-indirect-test ()
  ;; 1. Verify format classification macros
  (check "f16x3 zero-pad repack" (dx12-format-zero-pad-repack-p #x1F102 :vertex) 1)
  (check "u8x4 uscaled gpu-vrepack-kind = 1" (dx12-format-gpu-vrepack-kind #x1F103 :vertex) 1)
  (check "s16x2 sscaled gpu-vrepack-kind = 4" (dx12-format-gpu-vrepack-kind #x1F104 :vertex) 4)
  (check "r10g10b10a2_snorm gpu-vrepack-kind = 5" (dx12-format-gpu-vrepack-kind #x1F105 :vertex) 5)

  (present-dx12-trace-reset t)
  (present-open 64 64 2)
  (let ((p *present*))
    (present-frame p)
    ;; Fail any accidental guest RAM readback during SO tests
    (setq *test-guest-reads* 0)

    ;; 2. Direct SO VB with indirect draw: vsz > rem clamps to rem instead of refusing
    (let* ((slot (setup-so-slot #x100000 256 256 16 #x70000000 1))
           (g (make-vb-gfx #x1F101 0 16 #x100040 4096 :indirect t :count 0)))
      (check "indirect direct SO VB clamps vsz > rem" (present-stage-inputs p g) 1)
      (check "indirect direct SO VB address" (gfx-ref g vertex-buffer 0 address) #x70000040)
      (check "indirect direct SO VB size clamped to rem=192" (gfx-ref g vertex-buffer 0 size) 192)
      (check "indirect direct SO VB marks dirty=2" (aref *gfx-so-dirty* slot) 2)
      (check "indirect direct SO VB zero guest reads" *test-guest-reads* 0))

    ;; 3. Direct SO VB with indirect draw: 0 < vsz < rem keeps vsz
    (let* ((slot (setup-so-slot #x100000 256 256 16 #x70000000 1))
           (g (make-vb-gfx #x1F101 0 16 #x100040 96 :indirect t :count 0)))
      (declare (ignore slot))
      (check "indirect direct SO VB preserves vsz < rem" (present-stage-inputs p g) 1)
      (check "indirect direct SO VB size = 96" (gfx-ref g vertex-buffer 0 size) 96))

    ;; 4. Stride-padded SO VB (stride 10 -> 12) on indirect draw with vsz > rem
    (setq *test-so-calls* nil)
    (let* ((slot (setup-so-slot #x200000 100 100 10 #x71000000 1))
           (g (make-vb-gfx #x1F101 0 10 #x200000 65536 :indirect t :count 0)))
      (check "indirect SO vpad succeeds" (present-stage-inputs p g) 1)
      (check "indirect SO vpad dispatched GPU idxrepack-so" (length *test-so-calls*) 1)
      (let ((c (first *test-so-calls*)))
        (check "indirect SO vpad mode=restride" (nth 0 c) +idxrepack-restride+)
        (check "indirect SO vpad out-bytes=120 (10*12)" (nth 2 c) 120)
        (check "indirect SO vpad host va" (nth 3 c) #x71000000)
        (check "indirect SO vpad so-off=0" (nth 4 c) 0)
        (check "indirect SO vpad src-bytes=100" (nth 5 c) 100))
      (check "indirect SO vpad VB va" (gfx-ref g vertex-buffer 0 address) (present-upload-gpu-va #x200))
      (check "indirect SO vpad VB size" (gfx-ref g vertex-buffer 0 size) 120)
      (check "indirect SO vpad marks dirty=2" (aref *gfx-so-dirty* slot) 2)
      (check "indirect SO vpad zero guest reads" *test-guest-reads* 0))

    ;; 5. Misaligned-offset SO VB (offset 2 on R32G32_FLOAT, stride 16)
    (setq *test-so-calls* nil)
    (let* ((slot (setup-so-slot #x300000 128 128 16 #x72000000 1))
           (g (make-vb-gfx #x1F101 2 16 #x300010 4096 :indirect t :count 0)))
      (declare (ignore slot))
      (check "indirect SO misaligned vrepack succeeds" (present-stage-inputs p g) 1)
      (check "indirect SO misaligned dispatched GPU idxrepack-so" (length *test-so-calls*) 1)
      (let ((c (first *test-so-calls*)))
        (check "misaligned mode=restride" (nth 0 c) +idxrepack-restride+)
        (check "misaligned so-off = #x10 + 2 = 18" (nth 4 c) 18))
      (check "misaligned zero guest reads" *test-guest-reads* 0))

    ;; 6. 3-component R16G16B16_SFLOAT SO VB (zero-pad repack)
    (setq *test-so-calls* nil)
    (let* ((slot (setup-so-slot #x400000 96 96 12 #x73000000 1))
           (g (make-vb-gfx #x1F102 0 12 #x400000 96 :indirect nil :count 4)))
      (declare (ignore slot))
      (check "SO f16x3 vrepack succeeds" (present-stage-inputs p g) 1)
      (let ((c (first *test-so-calls*)))
        (check "SO f16x3 mode=restride" (nth 0 c) +idxrepack-restride+)
        (check "SO f16x3 out-bytes=32 (4*8)" (nth 2 c) 32))
      (check "SO f16x3 zero guest reads" *test-guest-reads* 0))

    ;; 7. Non-zero-pad USCALED / SSCALED / R10G10B10A2_SNORM SO VBs via Mode 6 (+idxrepack-vrepack+)
    (dolist (spec (list (list "u8x4_uscaled" #x1F103 16 1)
                        (list "s16x2_sscaled" #x1F104 8 4)
                        (list "r10g10b10a2_snorm" #x1F105
                              (dx12-format-host-bytes #x1F105 :vertex)
                              (dx12-format-gpu-vrepack-kind #x1F105 :vertex))))
      (setq *test-so-calls* nil)
      (let* ((label (first spec))
             (fmt (second spec))
             (hbytes (third spec))
             (subk (fourth spec))
             (g (make-vb-gfx fmt 0 16 #x500000 1024 :indirect t :count 0)))
        (setup-so-slot #x500000 64 64 16 #x74000000 1)
        (check (format nil "indirect SO ~A vrepack succeeds" label) (present-stage-inputs p g) 1)
        (let ((c (first *test-so-calls*)))
          (check (format nil "SO ~A mode=+idxrepack-vrepack+" label) (nth 0 c) +idxrepack-vrepack+)
          (check (format nil "SO ~A aux subkind" label) (ash (nth 8 c) -16) subk)
          (check (format nil "SO ~A out-bytes" label) (nth 2 c) (* 4 hbytes)))
        (check (format nil "SO ~A zero guest reads" label) *test-guest-reads* 0)))

    ;; 8. Indirect non-SO VB with vsz=0 needing vrepack cleanly refuses
    (gfx-so-reset)
    (let ((g (make-vb-gfx #x1F102 0 12 #x600000 0 :indirect t :count 0)))
      (check "indirect non-SO vrepack with vsz=0 refuses" (present-stage-inputs p g) 0))

    ;; 9. Over-cap indirect SO VBs in vpad and vrepack refuse instead of silently truncating
    (let* ((cap (present-vb-cap p 1))
           (over-pad (+ cap 1000))
           (g-pad (make-vb-gfx #x1F101 0 10 #x700000 over-pad :indirect t :count 0)))
      (setup-so-slot #x700000 over-pad over-pad 10 #x75000000 1)
      (check "indirect over-cap SO vpad refuses" (present-stage-inputs p g-pad) 0))
    (let* ((cap (present-vb-cap p 1))
           (over-rep (+ (* 2 cap) 1024))
           (g-rep (make-vb-gfx #x1F103 0 4 #x800000 over-rep :indirect t :count 0)))
      (setup-so-slot #x800000 over-rep over-rep 4 #x76000000 1)
      (check "indirect over-cap SO vrepack refuses" (present-stage-inputs p g-rep) 0))

    (present-close)))

(run-dx12-so-vrepack-indirect-test)
