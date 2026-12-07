;;;; rsxdx12vx.lisp - RSX vertex arrays, constants, and immediate vertices lowered to DX12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rsxdx12)

(define-dx12-present-convert present-convert-vertex :vertex)

(defconstant +present-array-slots+ 64)
(declaim (type (simple-array (unsigned-byte 32) (64)) *pa-address* *pa-count* *pa-stride* *pa-format* *pa-offset*
               *pa-size* *pa-run* *pa-writes* *pa-uploads*))
(defvar *pa-address* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-count* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-stride* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-format* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-offset* (make-array 64 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
(defvar *pa-size* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-run* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-writes* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *pa-uploads* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defun present-vertex-cache-reset ()
  (dotimes (i +present-array-slots+)
    (setf (aref *pa-offset* i) #xFFFFFFFF))
  nil)

(defun present-array-writes (rsx)
  (declare (type rsx rsx))
  (wrap 32 (+ (rsx-transfers rsx) (rsx-blits rsx))))

(defun present-array-slot (address count)
  (declare (type u32 address count))
  (logand (logxor (ash address -4) (ash address -12) count) (- +present-array-slots+ 1)))

(defun present-vertex-element (g i v)
  (declare (type gfx g) (type u8 i) (type u32 v))
  (let ((f (gfx-ref g vertex-buffer i frequency)))
    (cond ((<= f 1) v)
          ((= (gfx-ref g vertex-buffer i modulo) 1) (mod v f))
          (t (floor v f)))))

(defun present-upload-vertices (p rsx g i last)
  "Upload vertices 0..LAST of array I; returns 1 ok (setting *present-vertex-offsets*/*sizes*), 0 failure."
  (declare (type present p) (type rsx rsx) (type gfx g) (type u8 i) (type u32 last))
  (let* ((code (gfx-ref g vertex-attribute i format))
         (stride (gfx-ref g vertex-binding i stride))
         (address (wrap 32 (gfx-ref g vertex-buffer i address)))
         (gbytes (rsx-format-bytes code))
         (hbytes (dx12-format-host-bytes code :vertex))
         (count (if (= stride 0) 1 (+ last 1)))
         (format (logior code (ash (gfx-ref g vertex-buffer i frequency) 8)
                         (ash (gfx-ref g vertex-buffer i modulo) 31)))
         (slot (present-array-slot address count))
         (bytes (* count hbytes)))
    (declare (type u32 count format slot bytes))
    (when (and (= (aref *pa-address* slot) address)
               (= (aref *pa-count* slot) count)
               (= (aref *pa-stride* slot) stride)
               (= (aref *pa-format* slot) format)
               (= (aref *pa-run* slot) (rsx-runs rsx))
               (= (aref *pa-writes* slot) (present-array-writes rsx))
               (= (aref *pa-uploads* slot) (wrap 32 (pr-frames p)))
               (/= (aref *pa-offset* slot) #xFFFFFFFF))
      (setf (aref *present-vertex-offsets* i) (aref *pa-offset* slot)
            (aref *present-vertex-sizes* i) (aref *pa-size* slot))
      (return-from present-upload-vertices 1))
    (let ((at (present-upload bytes 16)))
      (declare (type u32 at))
      (cond
        ((and (= stride gbytes)
              (<= (gfx-ref g vertex-buffer i frequency) 1)
              (/= (dx12-format-transform code :vertex) 1))
         (present-convert-vertex code address at count gbytes hbytes))
        ((and (> stride gbytes)
              (<= (gfx-ref g vertex-buffer i frequency) 1)
              (/= (dx12-format-transform code :vertex) 1))
         (rsxdx12-put-guest-strided at address count stride gbytes hbytes (dx12-format-transform code :vertex)))
        (t
         (dotimes (v count)
           (present-convert-vertex code (wrap 32 (+ address (* stride (present-vertex-element g i v))))
                                   (wrap 32 (+ at (* v hbytes))) 1 gbytes hbytes))))
      (setf (aref *pa-address* slot) address
            (aref *pa-count* slot) count
            (aref *pa-stride* slot) stride
            (aref *pa-format* slot) format
            (aref *pa-offset* slot) at
            (aref *pa-size* slot) bytes
            (aref *pa-run* slot) (rsx-runs rsx)
            (aref *pa-writes* slot) (present-array-writes rsx)
            (aref *pa-uploads* slot) (wrap 32 (pr-frames p))
            (aref *present-vertex-offsets* i) at
            (aref *present-vertex-sizes* i) bytes))
    1))

(defun present-upload-immediate (rsx i count)
  (declare (type rsx rsx) (type u8 i) (type u32 count))
  (let* ((bytes (* count 16))
         (at (present-upload bytes 16)))
    (declare (type u32 bytes at))
    (dotimes (v count)
      (dotimes (k 4)
        (present-put32 (wrap 32 (+ at (* 16 v) (* 4 k)))
                       (aref (rsx-immediate rsx) (+ (* 64 v) (* 4 i) k)))))
    (setf (aref *present-vertex-offsets* i) at
          (aref *present-vertex-sizes* i) bytes))
  1)

(defun present-vertex-constant (rsx i)
  (declare (type rsx rsx) (type u8 i))
  (let ((at (present-upload 16 16))
        (zero 1))
    (declare (type u32 at) (type u1 zero))
    (dotimes (k 4)
      (unless (= (aref (rsx-regs rsx) (+ (ash #x1C00 -2) (* 4 i) k)) 0)
        (setq zero 0)))
    (dotimes (k 4)
      (present-put32 (wrap 32 (+ at (* 4 k)))
                     (if (and (= i 3) (= zero 1))
                         #x3F800000
                         (aref (rsx-regs rsx) (+ (ash #x1C00 -2) (* 4 i) k)))))
    (setf (aref *present-vertex-offsets* i) at
          (aref *present-vertex-sizes* i) 16))
  1)

(defun present-vertex-input (p rsx pg last)
  (declare (type present p) (type rsx rsx) (type gfx pg) (type u32 last))
  (let ((g (rsx-gfx rsx))
        (immediate (rsx-immediate-count rsx))
        (flt4 (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")))
    (dotimes (i 16)
      (let* ((code (gfx-ref g vertex-attribute i format))
             (dfmt (dx12-format-of code :vertex))
             (on (and (= immediate 0) (= (gfx-ref g vertex-attribute i enable) 1) (/= code 0))))
        (when (and on (= dfmt 0))
          (return-from present-vertex-input 1))
        (let ((ok (cond ((/= immediate 0) (present-upload-immediate rsx i immediate))
                        (on (present-upload-vertices p rsx g i last))
                        (t (present-vertex-constant rsx i)))))
          (when (= ok 0)
            (return-from present-vertex-input 1))
          (setf (gfx-ref pg vertex-attribute i enable) 1
                (gfx-ref pg vertex-attribute i binding) i
                (gfx-ref pg vertex-attribute i offset) 0
                (gfx-ref pg vertex-attribute i format) (if on dfmt flt4)
                (gfx-ref pg vertex-binding i stride) (cond ((/= immediate 0) 16)
                                                           ((and on (/= (gfx-ref g vertex-binding i stride) 0))
                                                            (dx12-format-host-bytes code :vertex))
                                                           (t 0))
                (gfx-ref pg vertex-binding i input-rate) (gfx-code input-rate vertex)
                (gfx-ref pg vertex-binding i divisor) 1
                (gfx-ref pg vertex-buffer i address) (present-upload-gpu-va (aref *present-vertex-offsets* i))
                (gfx-ref pg vertex-buffer i size) (aref *present-vertex-sizes* i)
                (gfx-ref pg vertex-buffer i offset) 0))))
    (setf (gfx-ref pg vertex-binding count) 16)
    0))
