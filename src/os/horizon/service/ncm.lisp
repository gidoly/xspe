;;;; ncm.lisp - Horizon ncm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ncm promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant rc-ncm-buffer-too-small #x405)      ; 5-2 BufferTooSmall (UNVERIFIED)
(defconstant rc-ncm-placeholder-not-found #x805) ; 5-4 PlaceHolderNotFound (UNVERIFIED)
(defconstant rc-ncm-content-not-found #xA05)     ; 5-5 ContentNotFound (UNVERIFIED)
(defconstant rc-ncm-meta-not-found #xC05)        ; 5-6 ContentMetaNotFound (UNVERIFIED)
(defconstant rc-ncm-invalid-storage #xE05)       ; 5-7 InvalidStorage (UNVERIFIED)

(defconstant ncm-slots 16)
(defconstant ncm-meta-blob-max 256)

(declaim (type (unsigned-byte 32) *ncm-storage-active* *ncm-ph-seq*)
         (type (simple-array (unsigned-byte 8) (16)) *ncm-ph-used* *ncm-cnt-used* *ncm-meta-used*)
         (type (simple-array (unsigned-byte 8) (256)) *ncm-ph-id* *ncm-ph-cid* *ncm-cnt-id* *ncm-meta-key*)
         (type (simple-array (unsigned-byte 64) (16)) *ncm-ph-size* *ncm-ph-written* *ncm-cnt-size* *ncm-cnt-prog*)
         (type (simple-array (unsigned-byte 32) (16)) *ncm-meta-blob-sz* *ncm-meta-sysver* *ncm-meta-appver*)
         (type (simple-array (unsigned-byte 8) (16)) *ncm-meta-attr*)
         (type (simple-array (unsigned-byte 8) (4096)) *ncm-meta-blob*))
(defparameter *ncm-storage-active* #xFF)
(defparameter *ncm-ph-seq* 1)
(defparameter *ncm-ph-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-ph-id* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-ph-cid* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-ph-size* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ncm-ph-written* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ncm-cnt-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-cnt-id* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-cnt-size* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ncm-cnt-prog* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ncm-meta-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-meta-key* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-meta-blob-sz* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ncm-meta-sysver* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ncm-meta-appver* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ncm-meta-attr* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ncm-meta-blob* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

(defun ncm-reset ()
  "reset ncm content storage and meta database state at boot (services-reset, hooks.lisp)"
  (setq *ncm-storage-active* #xFF *ncm-ph-seq* 1)
  (dotimes (i ncm-slots)
    (setf (aref *ncm-ph-used* i) 0 (aref *ncm-ph-size* i) 0 (aref *ncm-ph-written* i) 0
          (aref *ncm-cnt-used* i) 0 (aref *ncm-cnt-size* i) 0 (aref *ncm-cnt-prog* i) 0
          (aref *ncm-meta-used* i) 0 (aref *ncm-meta-blob-sz* i) 0
          (aref *ncm-meta-sysver* i) 0 (aref *ncm-meta-appver* i) 0 (aref *ncm-meta-attr* i) 0))
  (dotimes (i 256)
    (setf (aref *ncm-ph-id* i) 0 (aref *ncm-ph-cid* i) 0 (aref *ncm-cnt-id* i) 0 (aref *ncm-meta-key* i) 0))
  (dotimes (i 4096) (setf (aref *ncm-meta-blob* i) 0))
  nil)

(defun ncm-id-match-guest (arr slot guest)
  (declare (type (simple-array (unsigned-byte 8) (256)) arr) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) guest))
  (let ((base (* slot 16)))
    (dotimes (i 16 t)
      (unless (= (aref arr (+ base i)) (wr8 (+ guest i))) (return nil)))))

(defun ncm-id-load-guest (arr slot guest)
  (declare (type (simple-array (unsigned-byte 8) (256)) arr) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) guest))
  (let ((base (* slot 16)))
    (dotimes (i 16) (setf (aref arr (+ base i)) (wr8 (+ guest i)))))
  nil)

(defun ncm-id-store-guest (arr slot guest)
  (declare (type (simple-array (unsigned-byte 8) (256)) arr) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) guest))
  (let ((base (* slot 16)))
    (dotimes (i 16) (ww8 (+ guest i) (aref arr (+ base i)))))
  nil)

(defun ncm-id-copy (dst dst-slot src src-slot)
  (declare (type (simple-array (unsigned-byte 8) (256)) dst src) (type (unsigned-byte 32) dst-slot src-slot))
  (let ((db (* dst-slot 16)) (sb (* src-slot 16)))
    (dotimes (i 16) (setf (aref dst (+ db i)) (aref src (+ sb i)))))
  nil)

(defun ncm-find-slot (used arr guest)
  (declare (type (simple-array (unsigned-byte 8) (16)) used)
           (type (simple-array (unsigned-byte 8) (256)) arr)
           (type (unsigned-byte 64) guest))
  (dotimes (i ncm-slots ncm-slots)
    (when (and (= (aref used i) 1) (ncm-id-match-guest arr i guest)) (return i))))

(defun ncm-alloc-slot (used arr guest)
  (declare (type (simple-array (unsigned-byte 8) (16)) used)
           (type (simple-array (unsigned-byte 8) (256)) arr)
           (type (unsigned-byte 64) guest))
  (let ((existing (ncm-find-slot used arr guest)))
    (if (< existing ncm-slots)
        existing
        (dotimes (i ncm-slots ncm-slots)
          (when (= (aref used i) 0)
            (setf (aref used i) 1)
            (ncm-id-load-guest arr i guest)
            (return i))))))

(defun ncm-count-used (used)
  (declare (type (simple-array (unsigned-byte 8) (16)) used))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i ncm-slots n) (when (= (aref used i) 1) (setq n (+ n 1))))))

(defun ncm-emit-byte (buf bsz pos ch)
  "write single ASCII byte CH into guest BUF if room remains before NUL"
  (declare (type (unsigned-byte 64) buf bsz) (type (unsigned-byte 32) pos) (type (unsigned-byte 8) ch))
  (if (< (+ pos 1) bsz)
      (progn (ww8 (+ buf pos) ch) (+ pos 1))
      pos))

(defun ncm-hex-byte (nib)
  "convert 4-bit NIB to lowercase ASCII hex byte"
  (declare (type (unsigned-byte 8) nib))
  (if (< nib 10) (+ 48 nib) (+ 87 nib)))

(defun ncm-write-id-path (placehld-p arr slot buf buf-size)
  "write NCM content or placeholder path string into guest BUF"
  (declare (type boolean placehld-p) (type (simple-array (unsigned-byte 8) (256)) arr) (type (unsigned-byte 32) slot) (type (unsigned-byte 64) buf buf-size))
  (when (and (/= buf 0) (> buf-size 0))
    (let ((base (* slot 16))
          (pos 0))
      (declare (type (unsigned-byte 32) base pos))
      (sysmisc-zero-buf buf buf-size)
      ;; "@User:/Contents/"
      (setq pos (ncm-emit-byte buf buf-size pos 64))
      (setq pos (ncm-emit-byte buf buf-size pos 85))
      (setq pos (ncm-emit-byte buf buf-size pos 115))
      (setq pos (ncm-emit-byte buf buf-size pos 101))
      (setq pos (ncm-emit-byte buf buf-size pos 114))
      (setq pos (ncm-emit-byte buf buf-size pos 58))
      (setq pos (ncm-emit-byte buf buf-size pos 47))
      (setq pos (ncm-emit-byte buf buf-size pos 67))
      (setq pos (ncm-emit-byte buf buf-size pos 111))
      (setq pos (ncm-emit-byte buf buf-size pos 110))
      (setq pos (ncm-emit-byte buf buf-size pos 116))
      (setq pos (ncm-emit-byte buf buf-size pos 101))
      (setq pos (ncm-emit-byte buf buf-size pos 110))
      (setq pos (ncm-emit-byte buf buf-size pos 116))
      (setq pos (ncm-emit-byte buf buf-size pos 115))
      (setq pos (ncm-emit-byte buf buf-size pos 47))
      (if placehld-p
          ;; "placehld/"
          (progn
            (setq pos (ncm-emit-byte buf buf-size pos 112))
            (setq pos (ncm-emit-byte buf buf-size pos 108))
            (setq pos (ncm-emit-byte buf buf-size pos 97))
            (setq pos (ncm-emit-byte buf buf-size pos 99))
            (setq pos (ncm-emit-byte buf buf-size pos 101))
            (setq pos (ncm-emit-byte buf buf-size pos 104))
            (setq pos (ncm-emit-byte buf buf-size pos 108))
            (setq pos (ncm-emit-byte buf buf-size pos 100))
            (setq pos (ncm-emit-byte buf buf-size pos 47)))
          ;; "registered/"
          (progn
            (setq pos (ncm-emit-byte buf buf-size pos 114))
            (setq pos (ncm-emit-byte buf buf-size pos 101))
            (setq pos (ncm-emit-byte buf buf-size pos 103))
            (setq pos (ncm-emit-byte buf buf-size pos 105))
            (setq pos (ncm-emit-byte buf buf-size pos 115))
            (setq pos (ncm-emit-byte buf buf-size pos 116))
            (setq pos (ncm-emit-byte buf buf-size pos 101))
            (setq pos (ncm-emit-byte buf buf-size pos 114))
            (setq pos (ncm-emit-byte buf buf-size pos 101))
            (setq pos (ncm-emit-byte buf buf-size pos 100))
            (setq pos (ncm-emit-byte buf buf-size pos 47))))
      (dotimes (i 16)
        (let ((b (aref arr (+ base i))))
          (setq pos (ncm-emit-byte buf buf-size pos (ncm-hex-byte (ash b -4))))
          (setq pos (ncm-emit-byte buf buf-size pos (ncm-hex-byte (logand b #xF))))))
      ;; ".nca"
      (setq pos (ncm-emit-byte buf buf-size pos 46))
      (setq pos (ncm-emit-byte buf buf-size pos 110))
      (setq pos (ncm-emit-byte buf buf-size pos 99))
      (setq pos (ncm-emit-byte buf buf-size pos 97))
      (ww8 (+ buf pos) 0)))
  nil)

(defipc-command "nn::ncm::IContentManager" 0 "CreateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logior *ncm-storage-active* (ash 1 sid))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 1 "CreateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logior *ncm-storage-active* (ash 1 sid))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 2 "VerifyContentStorage"
  :args ((in-raw (bytes #x1 1)))
  (if (logbitp (logand (wr8 in-raw) #x1F) *ncm-storage-active*) rc-ok rc-ncm-invalid-storage))

(defipc-command "nn::ncm::IContentManager" 3 "VerifyContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  (if (logbitp (logand (wr8 in-raw) #x1F) *ncm-storage-active*) rc-ok rc-ncm-invalid-storage))

(defipc-command "nn::ncm::IContentManager" 8 "CleanupContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 9 "ActivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logior *ncm-storage-active* (ash 1 sid))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 10 "InactivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logand *ncm-storage-active* (wrap 32 (lognot (ash 1 sid))))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 11 "ActivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logior *ncm-storage-active* (ash 1 sid))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 12 "InactivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (setq *ncm-storage-active* (logand *ncm-storage-active* (wrap 32 (lognot (ash 1 sid))))))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 13 "InvalidateRightsIdCache"
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 14 "GetMemoryReport"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128)
  (out-put out-raw 8 (* (ncm-count-used *ncm-cnt-used*) #x1000))
  (out-put (+ out-raw 8) 8 (* (ncm-count-used *ncm-meta-used*) #x100))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 15 "ActivateFsContentStorage"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 0 "Set"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  (let ((slot (ncm-alloc-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot ncm-slots)
        rc-out-of-resource
        (let ((n (if (= buf0 0) 0 (min buf0-size ncm-meta-blob-max)))
              (base (* slot ncm-meta-blob-max)))
          (declare (type (unsigned-byte 32) n base))
          (setf (aref *ncm-meta-blob-sz* slot) n)
          (dotimes (i n) (setf (aref *ncm-meta-blob* (+ base i)) (wr8 (+ buf0 i))))
          (when (>= n 16)
            (setf (aref *ncm-meta-sysver* slot) (wr32 (+ buf0 8))
                  (aref *ncm-meta-appver* slot) (wr32 (+ buf0 12))
                  (aref *ncm-meta-attr* slot) (wr8 (+ buf0 15))))
          rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 1 "Get"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot ncm-slots)
        (progn (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ncm-meta-not-found)
        (let ((n (aref *ncm-meta-blob-sz* slot))
              (base (* slot ncm-meta-blob-max)))
          (declare (type (unsigned-byte 32) n base))
          (if (or (< buf0-size n) (and (> n 0) (= buf0 0)))
              (progn (out-put out-raw 8 n) rc-ncm-buffer-too-small)
              (progn
                (sysmisc-zero-buf buf0 buf0-size)
                (dotimes (i n) (ww8 (+ buf0 i) (aref *ncm-meta-blob* (+ base i))))
                (out-put out-raw 8 n)
                rc-ok))))))

(defipc-command "nn::ncm::IContentMetaDatabase" 2 "Remove"
  :args ((in-raw (bytes #x10 8)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot ncm-slots)
        rc-ncm-meta-not-found
        (progn (setf (aref *ncm-meta-used* slot) 0 (aref *ncm-meta-blob-sz* slot) 0) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 3 "GetContentIdByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16)
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots) rc-ncm-meta-not-found rc-ok)))

(defipc-command "nn::ncm::IContentMetaDatabase" 4 "ListContentInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 5 "List"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let* ((total (ncm-count-used *ncm-meta-used*))
         (cap (if (= buf0 0) 0 (min ncm-slots (floor buf0-size 16))))
         (written 0))
    (declare (type (unsigned-byte 32) total cap written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i ncm-slots)
      (when (and (= (aref *ncm-meta-used* i) 1) (< written cap))
        (ncm-id-store-guest *ncm-meta-key* i (+ buf0 (* written 16)))
        (setq written (+ written 1))))
    (out-put out-raw 4 total)
    (out-put (+ out-raw 4) 4 written)
    rc-ok))

(defipc-command "nn::ncm::IContentMetaDatabase" 6 "GetLatestContentMetaKey"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16)
  (let ((tid (wr64 in-raw)) (best ncm-slots) (best-ver 0))
    (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 32) best best-ver))
    (dotimes (i ncm-slots)
      (when (= (aref *ncm-meta-used* i) 1)
        (let* ((base (* i 16))
               (ktid (logior (aref *ncm-meta-key* base)
                             (ash (aref *ncm-meta-key* (+ base 1)) 8)
                             (ash (aref *ncm-meta-key* (+ base 2)) 16)
                             (ash (aref *ncm-meta-key* (+ base 3)) 24)
                             (ash (aref *ncm-meta-key* (+ base 4)) 32)
                             (ash (aref *ncm-meta-key* (+ base 5)) 40)
                             (ash (aref *ncm-meta-key* (+ base 6)) 48)
                             (ash (aref *ncm-meta-key* (+ base 7)) 56)))
               (ver (logior (aref *ncm-meta-key* (+ base 8))
                            (ash (aref *ncm-meta-key* (+ base 9)) 8)
                            (ash (aref *ncm-meta-key* (+ base 10)) 16)
                            (ash (aref *ncm-meta-key* (+ base 11)) 24))))
          (when (and (= ktid tid) (or (= best ncm-slots) (>= ver best-ver)))
            (setq best i best-ver ver)))))
    (if (= best ncm-slots)
        rc-ncm-meta-not-found
        (progn
          (let ((base (* best 16)))
            (dotimes (j 16) (out-put (+ out-raw j) 1 (aref *ncm-meta-key* (+ base j)))))
          rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 7 "ListApplication"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 8 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (< (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw) ncm-slots) 1 0))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 9 "HasAll"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (let ((n (if (= buf0 0) 0 (min #xFFFFFFFF (floor buf0-size 16))))
        (ok (if (and (= buf0 0) (>= buf0-size 16)) 0 1)))
    (declare (type (unsigned-byte 32) n ok))
    (dotimes (i n)
      (when (= (ncm-find-slot *ncm-meta-used* *ncm-meta-key* (+ buf0 (* i 16))) ncm-slots)
        (setq ok 0) (return)))
    (out-put out-raw 1 ok))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 10 "GetSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 8 0) rc-ncm-meta-not-found)
        (progn (out-put out-raw 8 (aref *ncm-meta-blob-sz* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 11 "GetRequiredSystemVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 4 0) rc-ncm-meta-not-found)
        (progn (out-put out-raw 4 (aref *ncm-meta-sysver* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 12 "GetPatchId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 13 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 14 "LookupOrphanContent"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 15 "Commit"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 16 "HasContent"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (< (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* (+ in-raw 16)) ncm-slots) 1 0))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 17 "ListContentMetaInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 18 "GetAttributes"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 1 0) rc-ncm-meta-not-found)
        (progn (out-put out-raw 1 (aref *ncm-meta-attr* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 19 "GetRequiredApplicationVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 4 0) rc-ncm-meta-not-found)
        (progn (out-put out-raw 4 (aref *ncm-meta-appver* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 20 "GetContentIdByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 21 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (ncm-count-used *ncm-meta-used*)) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 22 "GetOwnerApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-meta-used* *ncm-meta-key* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 8 0) rc-ncm-meta-not-found)
        (progn (out-put out-raw 8 (wr64 in-raw)) rc-ok))))

(defipc-command "nn::ncm::IContentMetaDatabase" 23 "GetContentAccessibilities"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 24 "GetContentInfoByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 25 "GetContentInfoByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 26 "GetPlatform"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 27 "Cmd27"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 0 "GeneratePlaceHolderId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16)
  (out-put out-raw 4 *ncm-ph-seq*)
  (setq *ncm-ph-seq* (wrap 32 (+ *ncm-ph-seq* 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 1 "CreatePlaceHolder"
  :args ((in-raw (bytes #x28 8)))
  (let ((slot (ncm-alloc-slot *ncm-ph-used* *ncm-ph-id* (+ in-raw 16))))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot ncm-slots)
        rc-out-of-resource
        (progn
          (ncm-id-load-guest *ncm-ph-cid* slot in-raw)
          (setf (aref *ncm-ph-size* slot) (wr64 (+ in-raw 32))
                (aref *ncm-ph-written* slot) 0)
          rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 2 "DeletePlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  (let ((slot (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw)))
    (if (= slot ncm-slots)
        rc-ncm-placeholder-not-found
        (progn (setf (aref *ncm-ph-used* slot) 0 (aref *ncm-ph-size* slot) 0 (aref *ncm-ph-written* slot) 0) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 3 "HasPlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (< (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw) ncm-slots) 1 0))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 4 "WritePlaceHolder"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  (let ((slot (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw)))
    (if (= slot ncm-slots)
        rc-ncm-placeholder-not-found
        (let ((end (+ (wr64 (+ in-raw 16)) buf0-size)))
          (when (> end (aref *ncm-ph-written* slot))
            (setf (aref *ncm-ph-written* slot) end))
          (when (> end (aref *ncm-ph-size* slot))
            (setf (aref *ncm-ph-size* slot) end))
          rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 5 "Register"
  :args ((in-raw (bytes #x20 8)))
  (let ((ph (ncm-find-slot *ncm-ph-used* *ncm-ph-id* (+ in-raw 16))))
    (if (= ph ncm-slots)
        rc-ncm-placeholder-not-found
        (let ((cnt (ncm-alloc-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
          (if (= cnt ncm-slots)
              rc-out-of-resource
              (progn
                (setf (aref *ncm-cnt-size* cnt) (aref *ncm-ph-size* ph)
                      (aref *ncm-ph-used* ph) 0
                      (aref *ncm-ph-size* ph) 0
                      (aref *ncm-ph-written* ph) 0)
                rc-ok))))))

(defipc-command "nn::ncm::IContentStorage" 6 "Delete"
  :args ((in-raw (bytes #x10 8)))
  (let ((slot (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
    (if (= slot ncm-slots)
        rc-ncm-content-not-found
        (progn (setf (aref *ncm-cnt-used* slot) 0 (aref *ncm-cnt-size* slot) 0) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 7 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (< (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* in-raw) ncm-slots) 1 0))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 8 "GetPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (let ((slot (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
    (if (= slot ncm-slots)
        (progn (sysmisc-zero-buf buf0 buf0-size) rc-ncm-content-not-found)
        (progn (ncm-write-id-path nil *ncm-cnt-id* slot buf0 buf0-size) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 9 "GetPlaceHolderPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (let ((slot (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw)))
    (if (= slot ncm-slots)
        (progn (sysmisc-zero-buf buf0 buf0-size) rc-ncm-placeholder-not-found)
        (progn (ncm-write-id-path t *ncm-ph-id* slot buf0 buf0-size) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 10 "CleanupAllPlaceHolder"
  (dotimes (i ncm-slots)
    (setf (aref *ncm-ph-used* i) 0 (aref *ncm-ph-size* i) 0 (aref *ncm-ph-written* i) 0))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 11 "ListPlaceHolder"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((cap (if (= buf0 0) 0 (min ncm-slots (floor buf0-size 16)))) (written 0))
    (declare (type (unsigned-byte 32) cap written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i ncm-slots)
      (when (and (= (aref *ncm-ph-used* i) 1) (< written cap))
        (ncm-id-store-guest *ncm-ph-id* i (+ buf0 (* written 16)))
        (setq written (+ written 1))))
    (out-put out-raw 4 written)
    rc-ok))

(defipc-command "nn::ncm::IContentStorage" 12 "GetContentCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (ncm-count-used *ncm-cnt-used*)) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 13 "ListContentId"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (let ((start (wr32 in-raw)) (cap (if (= buf0 0) 0 (min ncm-slots (floor buf0-size 16)))) (seen 0) (written 0))
    (declare (type (unsigned-byte 32) start cap seen written))
    (sysmisc-zero-buf buf0 buf0-size)
    (dotimes (i ncm-slots)
      (when (= (aref *ncm-cnt-used* i) 1)
        (when (and (>= seen start) (< written cap))
          (ncm-id-store-guest *ncm-cnt-id* i (+ buf0 (* written 16)))
          (setq written (+ written 1)))
        (setq seen (+ seen 1))))
    (out-put out-raw 4 written)
    rc-ok))

(defipc-command "nn::ncm::IContentStorage" 14 "GetSizeFromContentId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 8 0) rc-ncm-content-not-found)
        (progn (out-put out-raw 8 (aref *ncm-cnt-size* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 15 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 16 "RevertToPlaceHolder"
  :args ((in-raw (bytes #x30 8)))
  (let ((cnt (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* (+ in-raw 32))))
    (if (= cnt ncm-slots)
        rc-ncm-content-not-found
        (let ((ph (ncm-alloc-slot *ncm-ph-used* *ncm-ph-id* (+ in-raw 16))))
          (if (= ph ncm-slots)
              rc-out-of-resource
              (progn
                (ncm-id-load-guest *ncm-ph-cid* ph in-raw)
                (setf (aref *ncm-ph-size* ph) (aref *ncm-cnt-size* cnt)
                      (aref *ncm-cnt-used* cnt) 0
                      (aref *ncm-cnt-size* cnt) 0)
                rc-ok))))))

(defipc-command "nn::ncm::IContentStorage" 17 "SetPlaceHolderSize"
  :args ((in-raw (bytes #x18 8)))
  (let ((slot (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw)))
    (if (= slot ncm-slots)
        rc-ncm-placeholder-not-found
        (progn (setf (aref *ncm-ph-size* slot) (wr64 (+ in-raw 16))) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 18 "ReadContentIdFile"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 19 "GetRightsIdFromPlaceHolderId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 20 "GetRightsIdFromContentId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 21 "WriteContentForDebug"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 22 "GetFreeSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x400000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 23 "GetTotalSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x800000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 24 "FlushPlaceHolder"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 25 "GetSizeFromPlaceHolderId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-ph-used* *ncm-ph-id* in-raw)))
    (if (= slot ncm-slots)
        (progn (out-put out-raw 8 0) rc-ncm-placeholder-not-found)
        (progn (out-put out-raw 8 (aref *ncm-ph-size* slot)) rc-ok))))

(defipc-command "nn::ncm::IContentStorage" 26 "RepairInvalidFileAttribute"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 27 "GetRightsIdFromPlaceHolderIdWithCache"
  :args ((in-raw (bytes #x21 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 28 "RegisterPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  (let ((slot (ncm-alloc-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
    (if (= slot ncm-slots) rc-out-of-resource rc-ok)))

(defipc-command "nn::ncm::IContentStorage" 29 "ClearRegisteredPath"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 30 "GetProgramId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((slot (ncm-find-slot *ncm-cnt-used* *ncm-cnt-id* in-raw)))
    (out-put out-raw 8 (if (< slot ncm-slots) (aref *ncm-cnt-prog* slot) 0)))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::ncm::IContentManager" 4 "OpenContentStorage"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentStorage"))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (if (not (logbitp sid *ncm-storage-active*))
        rc-ncm-invalid-storage
        (let ((r (misc-give out-obj0 "nn::ncm::IContentStorage")))
          (when (= r rc-ok) (setf (aref *obj-data* (- out-obj0 1)) sid))
          r))))

(defipc-command "nn::ncm::IContentManager" 5 "OpenContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::ncm::IContentMetaDatabase"))
  (let ((sid (logand (wr8 in-raw) #x1F)))
    (if (not (logbitp sid *ncm-storage-active*))
        rc-ncm-invalid-storage
        (let ((r (misc-give out-obj0 "nn::ncm::IContentMetaDatabase")))
          (when (= r rc-ok) (setf (aref *obj-data* (- out-obj0 1)) sid))
          r))))
