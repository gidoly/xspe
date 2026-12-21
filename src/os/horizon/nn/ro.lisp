;;;; ro.lisp - nn::ro: module symbol lookup, RELRO, NRR registration and NRO loading (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/nn/ro.c and src/nx/nn/ro.hook ([SCARLETNX]).
;;;; Marked UNVERIFIED until tested against a live NRO-loading run.

(in-package :os.horizon.nn)

(defconstant +ro-out-of-address-space+ #x416)    ; 22-2
(defconstant +ro-not-nro+              #x816)    ; 22-4
(defconstant +ro-not-found+            #xA16)    ; 22-5
(defconstant +ro-not-nrr+              #xC16)    ; 22-6
(defconstant +ro-too-many-nro+         #xE16)    ; 22-7
(defconstant +ro-max-registration+     #x1016)   ; 22-8
(defconstant +ro-invalid-address+      #x80216)  ; 22-1025
(defconstant +ro-invalid-size+         #x80416)  ; 22-1026
(defconstant +ro-not-loaded+           #x80816)  ; 22-1028
(defconstant +ro-not-registered+       #x80A16)  ; 22-1029

(defconstant +ro-nrr-max+ 64)
(defconstant +ro-nro-max+ 64)
(defconstant +ro-nro-magic+ #x304F524E)          ; "NRO0"
(defconstant +ro-nrr-magic+ #x3052524E)          ; "NRR0"
(defconstant +ro-mod0-magic+ #x30444F4D)         ; "MOD0"

;; NRO header offsets
(defconstant +ro-nro-magic-off+ #x10)
(defconstant +ro-nro-size+  #x18)
(defconstant +ro-nro-text+  #x24)
(defconstant +ro-nro-ro+    #x2C)
(defconstant +ro-nro-data+  #x34)
(defconstant +ro-nro-bss+   #x38)

;; Guest nn::ro::Module and nn::ro::RegistrationInfo offsets
(defconstant +ro-mod-object+ 0)
(defconstant +ro-mod-state+  #x8)
(defconstant +ro-mod-image+  #x10)
(defconstant +ro-mod-buffer+ #x18)
(defconstant +ro-info-state+ 0)
(defconstant +ro-info-nrr+   #x8)
(defconstant +ro-info-node+  #x10)

(defmacro def-nnro-state ()
  `(progn
     (declaim (type (unsigned-byte 8) *nnro-kind*)
              (type (simple-array (unsigned-byte 64) (,+ro-nrr-max+)) *nnro-nrr-src* *nnro-nrr-size*)
              (type (simple-array (unsigned-byte 64) (,+ro-nro-max+))
                    *nnro-nro-base* *nnro-nro-src* *nnro-nro-size* *nnro-nro-bss* *nnro-nro-bss-size* *nnro-nro-obj*)
              (type (simple-array (unsigned-byte 32) (,+ro-nro-max+)) *nnro-nro-row*))
     (defparameter *nnro-kind* 0)
     (defparameter *nnro-nrr-src* (make-array ,+ro-nrr-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nrr-size* (make-array ,+ro-nrr-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-base* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-src* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-size* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-bss* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-bss-size* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-obj* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 64) :initial-element 0))
     (defparameter *nnro-nro-row* (make-array ,+ro-nro-max+ :element-type '(unsigned-byte 32) :initial-element 0))))
(def-nnro-state)

(defun nnro-reset ()
  "clear nn::ro hook state on install"
  (setq *nnro-kind* 0)
  (dotimes (i +ro-nrr-max+)
    (setf (aref *nnro-nrr-src* i) 0 (aref *nnro-nrr-size* i) 0))
  (dotimes (i +ro-nro-max+)
    (setf (aref *nnro-nro-base* i) 0 (aref *nnro-nro-src* i) 0 (aref *nnro-nro-size* i) 0
          (aref *nnro-nro-bss* i) 0 (aref *nnro-nro-bss-size* i) 0 (aref *nnro-nro-obj* i) 0
          (aref *nnro-nro-row* i) 0))
  nil)

(defun nnro-register-impl (info nrr)
  "validate NRR magic/size, reserve a slot, and initialize guest RegistrationInfo -> result"
  (declare (type (unsigned-byte 64) info nrr))
  (cond ((or (= info 0) (= nrr 0) (/= (logand nrr #xFFF) 0)) +ro-invalid-address+)
        ((/= (wr32 nrr) +ro-nrr-magic+) +ro-not-nrr+)
        (t
         (let ((size (wr32 (+ nrr +nrr-size-at+)))
               (slot (dotimes (i +ro-nrr-max+ +ro-nrr-max+)
                       (when (= (aref *nnro-nrr-src* i) 0) (return i)))))
           (declare (type (unsigned-byte 64) size) (type (unsigned-byte 32) slot))
           (cond ((or (= size 0) (/= (logand size #xFFF) 0)) +ro-invalid-size+)
                 ((= slot +ro-nrr-max+) +ro-max-registration+)
                 (t
                  (setf (aref *nnro-nrr-src* slot) nrr
                        (aref *nnro-nrr-size* slot) size)
                  (ww32 (+ info +ro-info-state+) 1)
                  (ww64 (+ info +ro-info-nrr+) nrr)
                  (ww64 (+ info +ro-info-node+) (+ info +ro-info-node+))
                  (ww64 (+ info (+ +ro-info-node+ 8)) (+ info +ro-info-node+))
                  0))))))

(defun nnro-unmap-views (base src size bss bss-size)
  "unmap NRO image and BSS code views, restoring source permissions -> result"
  (declare (type (unsigned-byte 64) base src size bss bss-size))
  (let ((r (if (/= bss-size 0) (cm-unmap-code (+ base size) bss bss-size) rc-ok))
        (r2 (cm-unmap-code base src size)))
    (declare (type (unsigned-byte 32) r r2))
    (if (/= r rc-ok) r r2)))

(defun nnro-load-impl (module image buffer size)
  "validate NRO at IMAGE, map image+BUFFER as code views, populate Module, register + relocate -> result"
  (declare (type (unsigned-byte 64) module image buffer size))
  (cond ((or (= module 0) (= image 0) (/= (logand image #xFFF) 0)) +ro-invalid-address+)
        ((/= (logand size #xFFF) 0) +ro-invalid-size+)
        ((and (/= size 0) (or (= buffer 0) (/= (logand buffer #xFFF) 0))) +ro-invalid-address+)
        ((/= (wr32 (+ image +ro-nro-magic-off+)) +ro-nro-magic+) +ro-not-nro+)
        (t
         (let ((nro-size (wr32 (+ image +ro-nro-size+)))
               (slot (dotimes (i +ro-nro-max+ +ro-nro-max+)
                       (when (= (aref *nnro-nro-base* i) 0) (return i)))))
           (declare (type (unsigned-byte 64) nro-size) (type (unsigned-byte 32) slot))
           (cond ((or (= nro-size 0) (/= (logand nro-size #xFFF) 0)
                      (> size (wrap 64 (lognot nro-size))))
                  +ro-invalid-size+)
                 ((= slot +ro-nro-max+) +ro-too-many-nro+)
                 (t
                  (let ((v (cm-find-free (+ nro-size size))))
                    (declare (type (unsigned-byte 64) v))
                    (cond ((= v 0) +ro-out-of-address-space+)
                          ((/= (cm-map-code v image nro-size) rc-ok) +ro-out-of-address-space+)
                          ((and (/= size 0) (/= (cm-map-code (+ v nro-size) buffer size) rc-ok))
                           (cm-unmap-code v image nro-size)
                           +ro-out-of-address-space+)
                          (t
                           (let* ((text (wr32 (+ v +ro-nro-text+)))
                                  (ro (wr32 (+ v +ro-nro-ro+)))
                                  (data (wr32 (+ v +ro-nro-data+)))
                                  (c (if (> text 0) (cm-set-code-perm v text perm-rx) rc-ok)))
                             (declare (type (unsigned-byte 64) text ro data) (type (unsigned-byte 32) c))
                             (when (and (= c rc-ok) (> ro 0))
                               (setq c (cm-set-code-perm (+ v text) ro perm-r)))
                             (when (and (= c rc-ok) (> (+ nro-size size) (+ text ro)))
                               (setq c (cm-set-code-perm (+ v text ro) (- (+ nro-size size) (+ text ro)) perm-rw)))
                             (if (/= c rc-ok)
                                 (progn (nnro-unmap-views v image nro-size buffer size) c)
                                 (let* ((row (module-place +mod-nro+ 0 0 v (+ nro-size size)))
                                        (mod0-off (wr32 (+ v 4)))
                                        (mod0 (+ v mod0-off))
                                        (obj (if (and (<= (+ mod0-off #x1C) nro-size)
                                                      (= (wr32 mod0) +ro-mod0-magic+))
                                                 (+ mod0 (wr32 (+ mod0 #x18)))
                                                 v)))
                                   (declare (type (signed-byte 32) row)
                                            (type (unsigned-byte 64) mod0-off mod0 obj))
                                   (when (>= row 0)
                                     (setf (aref *mod-text* row) 0
                                           (aref *mod-text-size* row) text
                                           (aref *mod-ro* row) text
                                           (aref *mod-ro-size* row) ro
                                           (aref *mod-data* row) (+ text ro)
                                           (aref *mod-data-size* row) data
                                           (aref *mod-bss* row) size)
                                     (mod0-read row)
                                     (relocate-module row))
                                   (setf (aref *nnro-nro-base* slot) v
                                         (aref *nnro-nro-src* slot) image
                                         (aref *nnro-nro-size* slot) nro-size
                                         (aref *nnro-nro-bss* slot) buffer
                                         (aref *nnro-nro-bss-size* slot) size
                                         (aref *nnro-nro-obj* slot) obj
                                         (aref *nnro-nro-row* slot) (if (< row 0) 0 (wrap 32 (+ row 1))))
                                   (ww64 (+ module +ro-mod-object+) obj)
                                   (ww32 (+ module +ro-mod-state+) 1)
                                   (ww64 (+ module +ro-mod-image+) image)
                                   (ww64 (+ module +ro-mod-buffer+) buffer)
                                   0))))))))))))

;;; ---- defhook declarations (16 hooks of ro.hook) ---------------------------------------------------

(defhook nnro-initialize "_ZN2nn2ro10InitializeEv"
  :family nn-ro :ret :void :args ()
  nil)

(defhook nnro-initialize-for-runtime "_ZN2nn2ro20InitializeForRuntimeEv"
  :family nn-ro :ret :void :args ()
  nil)

(defhook nnro-initialize-with-port-name "_ZN2nn2ro22InitializeWithPortNameEPKc"
  :family nn-ro :ret :void :args ((port :addr))
  (setq *nnro-kind*
        (if (and (= (wr8 port) 114) (= (wr8 (+ port 1)) 111) (= (wr8 (+ port 2)) 58)
                 (= (wr8 (+ port 3)) 49) (= (wr8 (+ port 4)) 0))
            1
            0))
  nil)

(defhook nnro-finalize "_ZN2nn2ro8FinalizeEv"
  :family nn-ro :ret :void :args ()
  nil)

(defhook nnro-get-buffer-size "_ZN2nn2ro13GetBufferSizeEPmPKv"
  :family nn-ro :ret :u32 :args ((size :addr) (nro :addr))
  (ww64 size (wr32 (+ nro +ro-nro-bss+)))
  0)

(defhook nnro-lookup-symbol "_ZN2nn2ro12LookupSymbolEPmPKc"
  :family nn-ro :ret :u32 :args ((address :addr) (name :addr))
  (let ((found (symbol-find name)))
    (declare (type (unsigned-byte 64) found))
    (if (= found 0)
        +ro-not-found+
        (progn (ww64 address found) 0))))

(defhook nnro-lookup-next-symbol "_ZN2nn2ro16LookupNextSymbolEPmPKc"
  :family nn-ro :ret :u32 :args ((address :addr) (name :addr))
  (let ((found (symbol-find-after (aref (a64-x cpu) 30) name)))
    (declare (type (unsigned-byte 64) found))
    (if (= found 0)
        +ro-not-found+
        (progn (ww64 address found) 0))))

(defhook nnro-protect-full-relro-for-all-modules "_ZN2nn2ro29ProtectFullRelroForAllModulesEv"
  :family nn-ro :ret :void :args ()
  nil)

(defhook nnro-protect-relro "_ZN2nn2ro12ProtectRelroEPKvS2_S2_S2_S2_"
  :family nn-ro :ret :void :args ((first :addr) (second :addr) (third :addr) (fourth :addr) (fifth :addr))
  (declare (ignore first second third fourth fifth))
  nil)

(defhook nnro-lookup-module-symbol "_ZN2nn2ro18LookupModuleSymbolEPmPKNS0_6ModuleEPKc"
  :family nn-ro :ret :u32 :args ((address :addr) (module :addr) (name :addr))
  (let* ((obj (wr64 (+ module +ro-mod-object+)))
         (slot (if (= obj 0)
                   +ro-nro-max+
                   (dotimes (i +ro-nro-max+ +ro-nro-max+)
                     (when (and (/= (aref *nnro-nro-base* i) 0) (= (aref *nnro-nro-obj* i) obj))
                       (return i))))))
    (declare (type (unsigned-byte 64) obj) (type (unsigned-byte 32) slot))
    (if (or (= slot +ro-nro-max+) (= (aref *nnro-nro-row* slot) 0))
        +ro-not-found+
        (let ((found (symbol-find-in (- (aref *nnro-nro-row* slot) 1) name)))
          (declare (type (unsigned-byte 64) found))
          (if (= found 0)
              +ro-not-found+
              (progn (ww64 address found) 0))))))

(defhook nnro-register-module-info "_ZN2nn2ro18RegisterModuleInfoEPNS0_16RegistrationInfoEPKv"
  :family nn-ro :ret :u32 :args ((info :addr) (nrr :addr))
  (nnro-register-impl info nrr))

(defhook nnro-register-module-info-process "_ZN2nn2ro18RegisterModuleInfoEPNS0_16RegistrationInfoEPKvj"
  :family nn-ro :ret :u32 :args ((info :addr) (nrr :addr) (process :u32))
  (declare (ignore process))
  (nnro-register-impl info nrr))

(defhook nnro-unregister-module-info "_ZN2nn2ro20UnregisterModuleInfoEPNS0_16RegistrationInfoE"
  :family nn-ro :ret :void :args ((info :addr))
  (let ((nrr (wr64 (+ info +ro-info-nrr+))))
    (declare (type (unsigned-byte 64) nrr))
    (dotimes (i +ro-nrr-max+)
      (when (= (aref *nnro-nrr-src* i) nrr)
        (setf (aref *nnro-nrr-src* i) 0 (aref *nnro-nrr-size* i) 0)
        (return)))
    (ww32 (+ info +ro-info-state+) 0))
  nil)

(defhook nnro-load-module "_ZN2nn2ro10LoadModuleEPNS0_6ModuleEPKvPvmi"
  :family nn-ro :ret :u32 :args ((module :addr) (image :addr) (buffer :addr) (size :u64) (flag :i32))
  (declare (ignore flag))
  (nnro-load-impl module image buffer size))

(defhook nnro-load-module-check "_ZN2nn2ro10LoadModuleEPNS0_6ModuleEPKvPvmib"
  :family nn-ro :ret :u32 :args ((module :addr) (image :addr) (buffer :addr) (size :u64) (flag :i32) (check :bool))
  (declare (ignore flag check))
  (nnro-load-impl module image buffer size))

(defhook nnro-unload-module "_ZN2nn2ro12UnloadModuleEPNS0_6ModuleE"
  :family nn-ro :ret :void :args ((module :addr))
  (let* ((obj (wr64 (+ module +ro-mod-object+)))
         (slot (if (= obj 0)
                   +ro-nro-max+
                   (dotimes (i +ro-nro-max+ +ro-nro-max+)
                     (when (and (/= (aref *nnro-nro-base* i) 0) (= (aref *nnro-nro-obj* i) obj))
                       (return i))))))
    (declare (type (unsigned-byte 64) obj) (type (unsigned-byte 32) slot))
    (when (< slot +ro-nro-max+)
      (let ((base (aref *nnro-nro-base* slot))
            (size (aref *nnro-nro-size* slot))
            (bss-size (aref *nnro-nro-bss-size* slot)))
        (declare (type (unsigned-byte 64) base size bss-size))
        (nnro-unmap-views base (aref *nnro-nro-src* slot) size (aref *nnro-nro-bss* slot) bss-size)
        (os-code-gone base (+ size bss-size))
        (when (/= (aref *nnro-nro-row* slot) 0)
          (module-clear (- (aref *nnro-nro-row* slot) 1)))
        (setf (aref *nnro-nro-base* slot) 0 (aref *nnro-nro-src* slot) 0 (aref *nnro-nro-size* slot) 0
              (aref *nnro-nro-bss* slot) 0 (aref *nnro-nro-bss-size* slot) 0 (aref *nnro-nro-obj* slot) 0
              (aref *nnro-nro-row* slot) 0)))
    (ww32 (+ module +ro-mod-state+) 0))
  nil)
