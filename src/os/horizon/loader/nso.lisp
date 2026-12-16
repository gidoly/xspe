;;;; nso.lisp - the module table, and an NSO placed in the wide space.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A module is a row of the module table: where it is (base, size, its
;;;; segments' offsets and sizes, BSS), what MOD0 says (mod0.lisp) and its
;;;; dynamic tables. Modules go one after another from +CODE-BASE+, each on a
;;;; page boundary (*MOD-NEXT*), their size the end of the last segment and
;;;; the BSS rounded up to a page (ScarletNX's loader.c, set_size).
;;;;
;;;; An NSO (Switchbrew "NSO"): the header (0x100 bytes) "NSO0", the flags at
;;;; 0x0C (bits 0-2: text, ro, data compressed with LZ4 or ZBIC; bits 3-5:
;;;; hashed), for each segment at 0x10 + 0x10 i its file offset, memory
;;;; offset and size, the BSS size at 0x3C, the module id at 0x40, the
;;;; compressed sizes at 0x60 + 4 i, the SHA-256 of each at 0xA0 + 0x20 i.
;;;; The hashes are not checked: lib has no SHA-256 check wired here yet.
;;;; Compressed segments starting with "ZBIC" use ZBIC (lib's
;;;; zbic-frame-wide, ScarletNX's zbic.c), otherwise LZ4.

(in-package :os.horizon)

(defconstant +mod-nso+ 0)
(defconstant +mod-nro+ 1)
(defconstant +page+ #x1000)

(defmacro define-module-table (&rest names)
  `(progn
     (declaim (type (simple-array u64 (,+max-modules+)) ,@names))
     ,@(mapcar (lambda (n) `(defparameter ,n (make-array ,+max-modules+ :element-type 'u64 :initial-element 0)))
               names)
     ;; (module-clear m): every column of row M zero
     (defun module-clear (m)
       (declare (type u32 m))
       (setq *mod-gen* (+ *mod-gen* 1))
       (setf ,@(loop for n in names append `((aref ,n m) 0))))))

(declaim (type u64 *mod-gen*))
(defparameter *mod-gen* 0)

;; *MOD-NAME*: the module's name staged in the flat space, *MOD-NAMELEN* bytes
(define-module-table
  *mod-base* *mod-size* *mod-kind* *mod-text* *mod-text-size* *mod-ro* *mod-ro-size* *mod-data*
  *mod-data-size* *mod-bss* *mod-mod0* *mod-dynamic* *mod-bss-start* *mod-bss-end* *mod-eh-start*
  *mod-eh-end* *mod-symtab* *mod-strtab* *mod-strsz* *mod-nsyms* *mod-name* *mod-namelen*
  *mod-rela* *mod-relasz* *mod-rel* *mod-relsz* *mod-relr* *mod-relrsz* *mod-jmprel* *mod-pltrelsz*
  *mod-pltrel* *mod-init* *mod-fini* *mod-init-array* *mod-init-arraysz* *mod-fini-array* *mod-fini-arraysz*
  *mod-build-id-0* *mod-build-id-1* *mod-build-id-2* *mod-build-id-3*)

(defun mod-f64 (f off)
  (declare (type u32 f off))
  (logior (f32 f off) (ash (f32 f (+ off 4)) 32)))

(declaim (type u32 *mod-count*) (type u64 *mod-next*))
(defparameter *mod-count* 0)
(defparameter *mod-next* +code-base+)

(defun module-reset ()
  (setq *mod-count* 0 *mod-next* +code-base+ *mod-gen* (+ *mod-gen* 1)))

(defun page-up (x)
  (declare (type u64 x))
  (logand (+ x (- +page+ 1)) (lognot (- +page+ 1))))

(defun module-add (kind name namelen image bss)
  "a new row: KIND at *MOD-NEXT*, its image IMAGE bytes and BSS more -> its
   index, or -1 when the table or the code region is full"
  (declare (type u64 kind name namelen image bss))
  (let ((m *mod-count*) (size (page-up (+ image bss))))
    (if (or (>= m +max-modules+) (> (+ *mod-next* size) +code-end+))
        -1
        (progn
          (module-clear m)
          (setf (aref *mod-base* m) *mod-next* (aref *mod-size* m) size (aref *mod-kind* m) kind
                (aref *mod-name* m) name (aref *mod-namelen* m) namelen (aref *mod-bss* m) bss)
          (setq *mod-count* (+ m 1) *mod-next* (+ *mod-next* size))
          m))))

(defun module-place (kind name namelen base size)
  "a row for a module that a service maps at BASE, SIZE bytes (ldr:ro's NRO): the first row that an unload
   emptied (its size 0), else a new one; *MOD-NEXT* stays -> its index, or -1 when the table is full"
  (declare (type u64 kind name namelen base size))
  (let ((m *mod-count*))
    (dotimes (i *mod-count*)
      (when (and (= m *mod-count*) (= (aref *mod-size* i) 0)) (setq m i)))
    (if (>= m +max-modules+)
        -1
        (progn
          (module-clear m)
          (setf (aref *mod-base* m) base (aref *mod-size* m) size (aref *mod-kind* m) kind
                (aref *mod-name* m) name (aref *mod-namelen* m) namelen)
          (when (= m *mod-count*) (setq *mod-count* (+ m 1)))
          m))))

;; the little-endian u32 at offset OFF of the staged file F
(defmacro f32 (f off) `(bswap 32 (mem-read 32 (+ ,f ,off))))

(defun nso-load (f size name namelen)
  "place the NSO of SIZE bytes staged at F as the next module -> its index, or
   a negative FMT-E- code"
  (declare (type u32 f size) (type u64 name namelen))
  (if (or (< size #x100) (not (bytes= f "NSO0")))
      fmt-e-format
      (let ((flags (f32 f #x0C)) (image 0) (bad 0))
        (declare (type u64 image) (type (signed-byte 32) bad))
        ;; the segments: inside the file, non-overlapping, under 4 GiB, the image their end
        (dotimes (i 3)
          (let* ((foff (f32 f (+ #x10 (* i #x10))))
                 (moff (f32 f (+ #x14 (* i #x10))))
                 (n (f32 f (+ #x18 (* i #x10))))
                 (stored (if (logbitp i flags) (f32 f (+ #x60 (* i 4))) n)))
            (when (> (+ foff stored) size) (setq bad fmt-e-format))
            (setq image (max image (+ moff n)))))
        (when (> image #xFFFFFFFF) (setq bad fmt-e-format))
        (dotimes (i 3)
          (let ((mi (f32 f (+ #x14 (* i #x10)))) (ni (f32 f (+ #x18 (* i #x10)))))
            (dotimes (j 3)
              (when (< i j)
                (let ((mj (f32 f (+ #x14 (* j #x10)))) (nj (f32 f (+ #x18 (* j #x10)))))
                  (when (and (/= ni 0) (/= nj 0) (< mi (+ mj nj)) (< mj (+ mi ni)))
                    (setq bad fmt-e-format)))))))
        (if (/= bad 0)
            bad
            (let ((m (module-add +mod-nso+ name namelen image (f32 f #x3C))))
              (if (< m 0)
                  fmt-e-space
                  (let ((base (aref *mod-base* m)))
                    (dotimes (i 3)
                      (let* ((foff (f32 f (+ #x10 (* i #x10))))
                             (moff (f32 f (+ #x14 (* i #x10))))
                             (n (f32 f (+ #x18 (* i #x10))))
                             (dst (+ base moff)))
                        (if (logbitp i flags)
                            (let ((stored (f32 f (+ #x60 (* i 4)))))
                              (when (and (/= n 0)
                                         (/= (if (and (>= stored 4) (bytes= (+ f foff) "ZBIC"))
                                                 (zbic-frame-wide (+ f foff) stored dst n)
                                                 (lz4-decode (+ f foff) stored dst n))
                                             n))
                                (setq bad fmt-e-format)))
                            (dotimes (k n) (ww8 (+ dst k) (mem-read 8 (+ f foff k)))))))
                    (setf (aref *mod-text* m) (f32 f #x14) (aref *mod-text-size* m) (f32 f #x18)
                          (aref *mod-ro* m) (f32 f #x24) (aref *mod-ro-size* m) (f32 f #x28)
                          (aref *mod-data* m) (f32 f #x34) (aref *mod-data-size* m) (f32 f #x38)
                          (aref *mod-build-id-0* m) (mod-f64 f #x40) (aref *mod-build-id-1* m) (mod-f64 f #x48)
                          (aref *mod-build-id-2* m) (mod-f64 f #x50) (aref *mod-build-id-3* m) (mod-f64 f #x58))
                    (if (/= bad 0) bad m))))))))
