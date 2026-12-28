;;;; dx12_refusal.lisp - verify Direct3D 12 texture and render-target format refusal accounting.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun make-refusal-gfx (cfmt dfmt)
  (let ((g (make-gfx)))
    (setf (gfx-ref g pass width) 64
          (gfx-ref g pass height) 64
          (gfx-color-target-count g) (if (/= cfmt 0) 1 0)
          (gfx-ref g color-target 0 format) cfmt
          (gfx-ref g attachment 0 address) (if (/= cfmt 0) #x10000 0)
          (gfx-ref g blend 0 write-enable) 1
          (gfx-ref g blend 0 write-mask) #xF
          (gfx-ref g depth test) (if (/= dfmt 0) 1 0)
          (gfx-ref g depth-target format) dfmt
          (gfx-ref g depth-attachment address) (if (/= dfmt 0) #x20000 0))
    g))

(defun run-dx12-refusal-test ()
  ;; 1. Texture refusals and decoded formats on dgx-refusal
  (let ((dx *dx12gfx*))
    (present-dx12gfx-reset dx)
    (present-dx12gfx-texture-no-format dx #x1F2A0 0)
    (present-dx12gfx-texture-no-format dx #x1F2A0 0)
    (check "tex no-format said once, counted twice"
           (list (present-replay-no-format) (texrefusal-said (dgx-refusal dx)))
           '(2 1))
    (present-dx12gfx-texture-decoded dx #x1F2A1)
    (present-dx12gfx-texture-decoded dx #x1F2A1)
    (check "tex decoded said once, counted twice"
           (list (present-replay-tex-decoded) (present-replay-no-format)
                 (texrefusal-said (dgx-refusal dx)))
           '(2 2 2))
    ;; Fill remaining 6 slots (codes #x20001..#x20006) plus a 9th distinct code (#x20007)
    (dotimes (i 7)
      (present-dx12gfx-texture-no-format dx (+ #x20001 i) 0))
    (check "8-entry cap caps said at 8 while counting every refusal"
           (list (present-replay-no-format) (texrefusal-said (dgx-refusal dx)))
           '(9 8))
    (present-dx12gfx-reset dx)
    (check "dx12gfx reset clears refusal count, said, and decoded"
           (list (present-replay-no-format) (present-replay-tex-decoded)
                 (texrefusal-said (dgx-refusal dx)))
           '(0 0 0))
    (present-dx12gfx-texture-no-format dx #x1F2A0 0)
    (check "after reset, same format is reported again"
           (list (present-replay-no-format) (texrefusal-said (dgx-refusal dx)))
           '(1 1)))

  ;; 2. Render-target format refusals via present-pass-targets, present-target-of, and present-close
  (present-dx12-trace-reset t)
  (present-open 64 64 2)
  (let ((p *present*))
    (present-frame p)
    (let ((g-col1 (make-refusal-gfx #x1F2B0 0))
          (g-col2 (make-refusal-gfx #x1F2B0 0))
          (g-dep (make-refusal-gfx 0 #x1F2A0)))
      (multiple-value-bind (why1 img1) (present-pass-targets p g-col1)
        (check "first refused colour target returns why=2" (list why1 img1) '(2 0)))
      (multiple-value-bind (why2 img2) (present-pass-targets p g-col2)
        (check "repeat refused colour target returns why=2" (list why2 img2) '(2 0)))
      (multiple-value-bind (why3 img3) (present-pass-targets p g-dep)
        (check "refused depth target returns why=2" (list why3 img3) '(2 0)))
      (check "present-target-of refuses unsupported clear format"
             (present-target-of p #x30000 64 64 #x1F2C0 0 0 256 0 1)
             0)
      (check "pr-refusal counts 4 refusals and says 3 distinct formats"
             (list (texrefusal-count (pr-refusal p)) (texrefusal-said (pr-refusal p)))
             '(4 3)))
    ;; 3. Depth-only no-PS pipeline key separation & write-mask save/restore
    (let ((g-nofs (make-gfx)))
      (setf (gfx-color-target-count g-nofs) 1
            (gfx-ref g-nofs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
            (gfx-ref g-nofs blend 0 write-enable) 1
            (gfx-ref g-nofs blend 0 write-mask) #xF
            (gfx-ref g-nofs depth-target format) (dx12-value "DXGI_FORMAT_D32_FLOAT")
            (gfx-ref g-nofs depth test) 1
            (gfx-ref g-nofs depth write) 1
            (gfx-primitive-topology g-nofs) (gfx-code topology triangle-list))
      (present-dx12-ensure-shaders p)
      (let* ((vs-custom (+ (pr-vs-ptr p) 64))
             (ps-custom (+ (pr-ps-ptr p) 64))
             (sc (pr-shader-count p)))
        (setf (aref (pr-shader-ptr p) sc) vs-custom
              (aref (pr-shader-len p) sc) (pr-vs-len p)
              (aref (pr-shader-ptr p) (+ sc 1)) ps-custom
              (aref (pr-shader-len p) (+ sc 1)) (pr-ps-len p)
              (pr-shader-count p) (+ sc 2))
        (setf (gfx-ref g-nofs program 0 identity) vs-custom
              (gfx-ref g-nofs program 1 identity) ps-custom)
        (let ((k-norm (dx12-pipeline-key g-nofs)))
          (setf (gfx-ref g-nofs program 1 identity) 0
                (gfx-ref g-nofs stream-out enable) 0
                (gfx-ref g-nofs raster discard) 0)
          (let ((k-depth (dx12-pipeline-key g-nofs))
                (pso-depth (present-pipeline g-nofs)))
            (check "depth-only no-PS PSO created and write-mask restored"
                   (list (if (/= pso-depth 0) 1 0)
                         (gfx-ref g-nofs program 1 identity)
                         (gfx-ref g-nofs blend 0 write-mask)
                         (gfx-ref g-nofs depth write))
                   '(1 0 15 1))
            (setf (gfx-ref g-nofs stream-out enable) 1
                  (gfx-ref g-nofs raster discard) 1)
            (let ((k-so (dx12-pipeline-key g-nofs)))
              (check "DX12 pipeline keys distinct for normal/depth-no-ps/so-no-ps"
                     (if (and (/= k-norm k-depth) (/= k-depth k-so) (/= k-norm k-so)) 1 0)
                     1))))))
    (present-close)
    (present-reset p)
    (check "present-reset clears pr-refusal"
           (list (texrefusal-count (pr-refusal p)) (texrefusal-said (pr-refusal p)))
           '(0 0))))

(run-dx12-refusal-test)
