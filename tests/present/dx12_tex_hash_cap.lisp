;;;; dx12_tex_hash_cap.lisp - verify DX12 texcache 4 MiB content-hash cap, cached hash-form on miss, and 16 MiB wmem-watch arming.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *test-next-img* 100)
(defparameter *test-upload-calls* 0)
(defparameter *test-hash-calls* 0)
(defparameter *test-hash-val* #x1111222233334444)
(defparameter *test-wmem-prepare-calls* 0)
(defparameter *test-wmem-recheck-calls* 0)
(defparameter *test-wmem-recheck-rc* 0)

(defun test-hash ()
  (setq *test-hash-calls* (+ *test-hash-calls* 1))
  *test-hash-val*)

(defun test-refuse (why)
  (declare (type (unsigned-byte 8) why))
  (error "unexpected texture upload refusal: ~D" why))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(defun run-dx12-tex-hash-cap-test ()
  (let ((orig-upload (symbol-function 'present-texture-upload))
        (orig-prep (symbol-function 'texcache-wmem-prepare-upload))
        (orig-recheck (symbol-function 'texcache-wmem-recheck)))
    (unwind-protect
        (progn
          (setf (symbol-function 'present-texture-upload)
                (lambda (p i width height depth layers levels format dim-kind stencil)
                  (declare (ignore p width height depth layers levels format dim-kind stencil))
                  (setq *test-upload-calls* (+ *test-upload-calls* 1))
                  (when (= (texcache-image i) 0)
                    (texcache-set-image i *test-next-img*)
                    (setq *test-next-img* (+ *test-next-img* 1)))
                  (texcache-uploaded i)
                  (values 1 0)))
          (setf (symbol-function 'texcache-wmem-prepare-upload)
                (lambda (i gva total-bytes partial-p)
                  (declare (ignore i gva partial-p))
                  (setq *test-wmem-prepare-calls* (+ *test-wmem-prepare-calls* 1))
                  (if (<= total-bytes +texcache-recheck-max-bytes+)
                      #xCAFE0001
                      0)))
          (setf (symbol-function 'texcache-wmem-recheck)
                (lambda (i gva total-bytes gen)
                  (declare (ignore gva total-bytes))
                  (setq *test-wmem-recheck-calls* (+ *test-wmem-recheck-calls* 1))
                  (cond
                    ((= *test-wmem-recheck-rc* 1)
                     (texcache-note-clean i gen)
                     1)
                    ((= *test-wmem-recheck-rc* 3)
                     (texcache-mark-dirty i 0 #xFFFFFFFFFFFFFFFF)
                     (texcache-invalidate i)
                     (texcache-reset-clean i gen)
                     3)
                    (t 0))))
          (present-dx12-trace-reset t)
          (present-open 64 64 2)
          (let ((p *present*)
                (small-gva #x10000000)
                (small-sz (* 2 1024 1024))
                (big-gva #x20000000)
                (big-sz (* 8 1024 1024)))
            (present-frame p)
            (texcache-reset)

            ;; 1. Small texture (2 MiB <= 4 MiB): initial upload hashes once and stores hash
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-prepare-calls* 0
                  *test-wmem-recheck-calls* 0 *test-wmem-recheck-rc* 0 *test-hash-val* #x1111222233334444)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p small-gva 1 512 512 1 1 1 0 1 2048 small-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 1 0)
              (let ((slot (texcache-find small-gva 1 512 512 1 1 0 1 2048 small-sz)))
                (check "small initial upload hashes once and records hash + watch"
                       (list (/= img 0) made *test-upload-calls* *test-hash-calls*
                             (texcache-hash slot) (texcache-watch-seen slot))
                       (list t 1 1 1 #x1111222233334444 #xCAFE0001))))

            ;; 2. Small texture invalidation-hit (hash unchanged): hashes once, skips upload
            (let ((slot (texcache-find small-gva 1 512 512 1 1 0 1 2048 small-sz)))
              (texcache-wrote small-gva small-sz)
              (texcache-clear-dirty slot))
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p small-gva 1 512 512 1 1 1 0 1 2048 small-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 2 0)
              (check "small invalidation-hit hashes once and skips upload"
                     (list (/= img 0) made *test-upload-calls* *test-hash-calls* *test-wmem-recheck-calls*)
                     '(t 0 0 1 0)))

            ;; 3. Small texture invalidation-miss (hash changed): hashes AT MOST ONCE (cached in th) and updates stored hash
            (let ((slot (texcache-find small-gva 1 512 512 1 1 0 1 2048 small-sz)))
              (texcache-wrote small-gva small-sz)
              (texcache-clear-dirty slot))
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0 *test-hash-val* #x5555666677778888)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p small-gva 1 512 512 1 1 1 0 1 2048 small-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 3 0)
              (let ((slot (texcache-find small-gva 1 512 512 1 1 0 1 2048 small-sz)))
                (check "small invalidation-miss hashes once (cached th) and updates hash"
                       (list (/= img 0) made *test-upload-calls* *test-hash-calls*
                             *test-wmem-recheck-calls* (texcache-hash slot))
                       (list t 1 1 1 0 #x5555666677778888))))

            ;; 4. Small texture recheck-miss (wmem-watch inactive, hash changed): hashes AT MOST ONCE and updates stored hash
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0
                  *test-wmem-recheck-rc* 0 *test-hash-val* #x9999AAAABBBBCCCC)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p small-gva 1 512 512 1 1 1 0 1 2048 small-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 99 0)
              (let ((slot (texcache-find small-gva 1 512 512 1 1 0 1 2048 small-sz)))
                (check "small recheck-miss hashes once (cached th) and updates hash"
                       (list (/= img 0) made *test-upload-calls* *test-hash-calls*
                             *test-wmem-recheck-calls* (texcache-hash slot))
                       (list t 1 1 1 1 #x9999AAAABBBBCCCC))))

            ;; 5. Large texture (8 MiB > 4 MiB, <= 16 MiB): skips content-hash, keeps wmem-watch armed
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-prepare-calls* 0
                  *test-wmem-recheck-calls* 0 *test-wmem-recheck-rc* 0)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p big-gva 1 2048 1024 1 1 1 0 1 8192 big-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 100 0)
              (let ((slot (texcache-find big-gva 1 2048 1024 1 1 0 1 8192 big-sz)))
                (check "8 MiB initial upload skips hash and arms wmem-watch"
                       (list (/= img 0) made *test-upload-calls* *test-hash-calls*
                             *test-wmem-prepare-calls* (texcache-hash slot) (texcache-watch-seen slot))
                       (list t 1 1 0 1 0 #xCAFE0001))))

            ;; 6. Large texture recheck (wmem-watch inactive): queries wmem-watch, skips content-hash and upload
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0 *test-wmem-recheck-rc* 0)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p big-gva 1 2048 1024 1 1 1 0 1 8192 big-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 200 0)
              (check "8 MiB recheck queries wmem-watch and skips hash"
                     (list (/= img 0) made *test-upload-calls* *test-hash-calls* *test-wmem-recheck-calls*)
                     '(t 0 0 0 1)))

            ;; 7. Large texture recheck with wmem-watch dirty: re-uploads without content-hash
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0 *test-wmem-recheck-rc* 3)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p big-gva 1 2048 1024 1 1 1 0 1 8192 big-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 300 0)
              (let ((slot (texcache-find big-gva 1 2048 1024 1 1 0 1 8192 big-sz)))
                (check "8 MiB wmem-watch dirty re-uploads with zero hashes and re-arms watch"
                       (list (/= img 0) made *test-upload-calls* *test-hash-calls*
                             *test-wmem-recheck-calls* (texcache-hash slot) (texcache-watch-seen slot))
                       (list t 1 1 0 1 0 #xCAFE0001))))

            ;; 8. Large texture external invalidation (dlo >= dhi): skips content-hash and upload
            (let ((slot (texcache-find big-gva 1 2048 1024 1 1 0 1 8192 big-sz)))
              (texcache-wrote big-gva big-sz)
              (texcache-clear-dirty slot))
            (setq *test-upload-calls* 0 *test-hash-calls* 0 *test-wmem-recheck-calls* 0 *test-wmem-recheck-rc* 0)
            (multiple-value-bind (img made)
                (present-dx12gfx-tex-cache-upload
                 p big-gva 1 2048 1024 1 1 1 0 1 8192 big-sz 1 28 0 0
                 (test-hash) nil test-refuse *dx12gfx* 400 0)
              (check "8 MiB external invalidation skips hash and upload"
                     (list (/= img 0) made *test-upload-calls* *test-hash-calls* *test-wmem-recheck-calls*)
                     '(t 0 0 0 0))))
          (present-close))
      (setf (symbol-function 'present-texture-upload) orig-upload
            (symbol-function 'texcache-wmem-prepare-upload) orig-prep
            (symbol-function 'texcache-wmem-recheck) orig-recheck))))

(run-dx12-tex-hash-cap-test)
