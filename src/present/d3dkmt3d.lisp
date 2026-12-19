;;;; d3dkmt3d.lisp - RTX 4090 (SM89) 3D fragment shader compilation & offload hooks for swraster on d3dkmt_nv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(declaim (type (simple-array u64 (64)) *nv3d-fp-hash*)
         (type (simple-array u32 (64)) *nv3d-fp-bytes* *nv3d-fp-gprs*)
         (type u32 *nv3d-fp-compiled* *nv3d-fp-refused* *nv3d-draws-seen* *nv3d-fp-next*))
(defvar *nv3d-fp-hash* (make-array 64 :element-type 'u64 :initial-element 0))
(defvar *nv3d-fp-bytes* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *nv3d-fp-gprs* (make-array 64 :element-type 'u32 :initial-element 0))
(defparameter *nv3d-fp-compiled* 0)
(defparameter *nv3d-fp-refused* 0)
(defparameter *nv3d-draws-seen* 0)
(defparameter *nv3d-fp-next* 0)

(defun nv3d-fp-find (hash)
  "Find cached fragment program slot for HASH -> slot index 0..63, or 64 if absent."
  (declare (type u64 hash))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 64) do
      (when (= (aref *nv3d-fp-hash* i) hash)
        (return-from nv3d-fp-find i))
      (setq i (+ i 1))))
  64)

(defun present-sw-gpu-draw (gfx)
  "Compile and cache active fragment program as SM89 SASS on RTX 4090; return 0 for swraster rasterization."
  (declare (type gfx gfx) (ignore gfx))
  (setq *nv3d-draws-seen* (wrap 32 (+ *nv3d-draws-seen* 1)))
  (when (= (present-nv-gpu) 1)
    (let ((hash (present-grv-fp-hash)))
      (declare (type u64 hash))
      (when (/= hash 0)
        (let ((slot (nv3d-fp-find hash)))
          (declare (type u32 slot))
          (when (= slot 64)
            (let ((dst (logand *nv3d-fp-next* 63))
                  (bytes 0)
                  (gprs 0))
              (declare (type u32 dst bytes gprs))
              (setq *nv3d-fp-next* (wrap 32 (+ *nv3d-fp-next* 1)))
              (when (= (present-grv-fp-graph) 1)
                (setq bytes (present-nv-compile-grv))
                (when (> bytes 0)
                  (setq gprs (present-nv-grv-gprs))))
              (setf (aref *nv3d-fp-hash* dst) hash
                    (aref *nv3d-fp-bytes* dst) bytes
                    (aref *nv3d-fp-gprs* dst) gprs)
              (if (> bytes 0)
                  (setq *nv3d-fp-compiled* (wrap 32 (+ *nv3d-fp-compiled* 1)))
                  (setq *nv3d-fp-refused* (wrap 32 (+ *nv3d-fp-refused* 1))))))))))
  0)

(defun present-sw-gpu-summary ()
  "Print nv3d SM89 fragment shader compile stats at presenter close."
  (host-write-string " nv3d: fp-compiled ") (host-write-udec *nv3d-fp-compiled*)
  (host-write-string " fp-refused ") (host-write-udec *nv3d-fp-refused*)
  (host-write-string " draws ") (host-write-udec *nv3d-draws-seen*)
  nil)
