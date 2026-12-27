;; Regression checks for SM53 TSC reduction filter, DRAW_TEXTURE (0x42B), and semaphore flush hooks.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)
(maxwell-reset)
(defconstant +guest+ #x1000000000)
(gmmu-map 0 +guest+ #x10000 0)

(defvar *ev-kinds* nil)
(defvar *flushes* 0)
(defun mx-event (ch kind)
  (declare (ignore ch))
  (push kind *ev-kinds*)
  nil)
(defun mx-flush-targets ()
  (setq *flushes* (+ *flushes* 1))
  nil)

;; 1. TSC reduction filter -> (gs sampler u reduction) without reduction warning (bit 54)
(let ((gfx (make-gfx))
      (tsc (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
  (dolist (rf '(0 1 2 3))
    (setf (aref tsc 1) (ash rf 10))
    (mx-tsc-sampler gfx 0 tsc)
    (format t "tsc red ~D -> ~D warned=~D~%"
            rf (gs sampler 0 reduction) (if (logbitp 54 *mx-said*) 1 0))))

;; 2. DRAW_TEXTURE_SRC_Y0 (0x42B): implemented (unrun 0), event +mx-event-draw-texture+, render-enable honored
(defconstant +ch+ 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-dst-x0) #x1000 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-dst-y0) #x2000 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-dst-width) #x4000 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-dst-height) #x4000 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-src-y0) 0 1)
(mx-3d-method +ch+ (mxr :3d set-render-enable-override) (mxv :3d set-render-enable-override mode never-render) 0)
(mx-3d-method +ch+ (mxr :3d draw-texture-src-y0) 0 1)
(format t "draw-tex: unrun=~D draws=~D render-off=~D events=~S~%"
        *mx-unrun* *mx-draws* *mx-render-off* (reverse *ev-kinds*))

;; 3. Report release & puller semaphore release call mx-flush-targets
(mx-3d-method +ch+ (mxr :3d set-report-semaphore-a) 0 0)
(mx-3d-method +ch+ (mxr :3d set-report-semaphore-b) #x4000 0)
(mx-3d-method +ch+ (mxr :3d set-report-semaphore-c) #x77 0)
(mx-3d-method +ch+ (mxr :3d set-report-semaphore-d) (mxv :3d set-report-semaphore-d operation release) 1)
(mx-puller-method +ch+ 0 +p-semaphore-a+ 0 0)
(mx-puller-method +ch+ 0 +p-semaphore-b+ #x4010 0)
(mx-puller-method +ch+ 0 +p-semaphore-c+ #x88 0)
(mx-puller-method +ch+ 0 +p-semaphore-d+ +sem-release+ 0)
(format t "flushes=~D sem3d=~X semp=~X~%"
        *flushes* (mx-read32 #x4000) (mx-read32 #x4010))

;; Neither form of a constant false predicate may enter draw setup.
(dolist (override (list (mxv :3d set-render-enable-override mode never-render)
                        (mxv :3d set-render-enable-override mode use-render-enable)))
  (mx-3d-method +ch+ (mxr :3d set-render-enable-override) override 0)
  (mx-3d-method +ch+ (mxr :3d set-render-enable-c) (mxv :3d set-render-enable-c mode false) 0)
  (let ((off *mx-render-off*) (dirty *mx-3d-dyn-dirty*) (events *ev-kinds*))
    (setf (aref *mx-draw-instances* +ch+) 1)
    (mx-3d-draw +ch+ 0 0 0 3 0)
    (unless (and (= *mx-render-off* (+ off 1)) (= dirty *mx-3d-dyn-dirty*) (eq events *ev-kinds*))
      (error "disabled draw changed state"))))

;; Header word 10 contains the two ID input bits in a Maxwell vertex shader.
(mx-write32 #x5000 #x20461)
(dolist (bits '(0 #x40000000 #x80000000))
  (mx-write32 (+ #x5000 (* 10 4)) bits)
  (unless (eq (not (mx-vs-reads-ids-p #x5000)) (= bits 0))
    (error "unexpected indirect ID guard for SPH word 10 = ~X" bits)))
