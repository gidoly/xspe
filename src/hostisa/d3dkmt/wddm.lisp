;;;; wddm.lisp - shared Windows WDDM D3DKMT interface (hostisa.d3dkmt): layouts, thunks and adapter steps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generic across Windows WDDM GPU vendors (NVIDIA d3dkmt_nv, and future AMD, Intel, Matrox backends).
;;;; Struct layouts follow Win64 LLP64 and WDK <d3dkmthk.h> / [NVDRIVER-WIN] (src/common/abi/src/wddm.rs &
;;;; tools/live_wire_probe/src/main.rs). The C resolute is tools/ctil/resolute/d3dkmt.

(in-package :hostisa.d3dkmt)

;;; ---- WDDM user-mode thunk structs (Win64 LLP64 via core's DEFKMD-STRUCT) ----------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *d3dkmt-structs* nil "ordered list of (kmd-name wdk-c-name) for generic WDDM structs"))

(defmacro defwddm-struct (name wdk-c-name &rest fields)
  "Declare a generic WDDM wire struct via core DEFKMD-STRUCT and record its optional WDK C name."
  `(progn
     (defkmd-struct ,name ,@fields)
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (let ((kname (string-downcase (symbol-name ',name))))
         (setq *d3dkmt-structs*
               (append (remove kname *d3dkmt-structs* :key #'first :test #'string=)
                       (list (list kname ,wdk-c-name))))))))

(defwddm-struct d3dkmt_adapterinfo "D3DKMT_ADAPTERINFO"
  (hadapter :u32) (luid_low :u32) (luid_high :s32) (num_of_sources :u32) (precise_present :u32))
(defwddm-struct d3dkmt_enumadapters2 "D3DKMT_ENUMADAPTERS2"
  (num_adapters :u32) (_pad :u32) (p_adapters :ptr))
(defwddm-struct d3dkmt_openadapterfromluid "D3DKMT_OPENADAPTERFROMLUID"
  (luid_low :u32) (luid_high :s32) (hadapter :u32))
(defwddm-struct d3dkmt_closeadapter "D3DKMT_CLOSEADAPTER"
  (hadapter :u32))
(defwddm-struct d3dkmt_queryadapterinfo "D3DKMT_QUERYADAPTERINFO"
  (hadapter :u32) (type :u32) (p_private_driver_data :u64) (private_driver_data_size :u32) (_pad :u32))
(defwddm-struct d3dkmt_escape "D3DKMT_ESCAPE"
  (hadapter :u32) (hdevice :u32) (type :u32) (flags :u32)
  (p_private_driver_data :u64) (private_driver_data_size :u32) (hcontext :u32))
(defwddm-struct d3dkmt_createdevice "D3DKMT_CREATEDEVICE"
  (hadapter :u64) (flags :u32) (hdevice :u32)
  (p_command_buffer :u64) (command_buffer_size :u32) (_pad1 :u32)
  (p_allocation_list :u64) (allocation_list_size :u32) (_pad2 :u32)
  (p_patch_location_list :u64) (patch_location_list_size :u32) (_pad3 :u32))
(defwddm-struct d3dkmt_destroydevice "D3DKMT_DESTROYDEVICE"
  (hdevice :u32))
(defwddm-struct d3dkmt_query_device_ids "D3DKMT_QUERY_DEVICE_IDS"
  (physical_adapter_index :u32) (vendor_id :u32) (device_id :u32) (sub_vendor_id :u32)
  (sub_system_id :u32) (revision_id :u32) (bus_type :u32))

;;; ---- Generic WDDM Constants ([NVDRIVER-WIN] wddm.rs & WDK d3dkmthk.h) ------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *d3dkmt-constants*
    '(;; WDDM interface version constants accepted by displib!DxgkInitialize
      ("DXGKDDI_INTERFACE_VERSION_WDDM2_0" #x5023)
      ("DXGKDDI_INTERFACE_VERSION_WDDM2_4" #x9006)
      ("DXGKDDI_INTERFACE_VERSION_WDDM2_5" #xA00B)
      ("DXGKDDI_INTERFACE_VERSION_WDDM2_6" #xB004)
      ("DXGKDDI_INTERFACE_VERSION_WDDM2_7" #xB004)
      ("DXGKDDI_INTERFACE_VERSION_WDDM3_0" #xE003)
      ("DXGKDDI_INTERFACE_VERSION_WDDM3_1" #xF003)
      ("DXGKDDI_INTERFACE_VERSION_WDDM3_2" #x10004)
      ("DXGKDDI_INTERFACE_VERSION_WDDM3_3" #x11007)
      ("DRIVER_INITIALIZATION_DATA_SIZE_WDDM3_3" #x0608)
      ("IOCTL_DXGK_INITIALIZE_V1" #x0023003F)
      ("IOCTL_DXGK_INITIALIZE_V2" #x00230047)
      ;; User-mode D3DKMTQueryAdapterInfo KMTQUERYADAPTERINFOTYPE values (d3dkmthk.h)
      ("KMTQAITYPE_UMDRIVERPRIVATE" 0)
      ("KMTQAITYPE_UMDRIVERNAME" 1)
      ("KMTQAITYPE_ADAPTERREGISTRYINFO" 8)
      ("KMTQAITYPE_DRIVERVERSION" 13)
      ("KMTQAITYPE_PHYSICALADAPTERDEVICEIDS" 31)
      ("KMTQAITYPE_QUERY_GPUMMU_CAPS" 34)
      ("KMTQAITYPE_KMD_DRIVER_VERSION" 49)
      ;; Kernel-mode DXGK_QUERYADAPTERINFOTYPE values (wddm.rs QueryAdapterInfoType)
      ("DXGKQAITYPE_UMDRIVERPRIVATE" 0)
      ("DXGKQAITYPE_DRIVERCAPS" 1)
      ("DXGKQAITYPE_QUERYSEGMENT" 2)
      ("DXGKQAITYPE_QUERYSEGMENT2" 4)
      ("DXGKQAITYPE_QUERYSEGMENT3" 5)
      ("DXGKQAITYPE_NUMPOWERCOMPONENTS" 6)
      ("DXGKQAITYPE_QUERYSEGMENT4" 11)
      ("DXGKQAITYPE_SEGMENTMEMORYSTATE" 12)
      ("DXGKQAITYPE_GPUMMUCAPS" 13)
      ("DXGKQAITYPE_PAGETABLELEVELDESC" 14)
      ("DXGKQAITYPE_PHYSICALADAPTERCAPS" 15)
      ("DXGKQAITYPE_DISPLAYDRIVERCAPSEXT" 16)
      ("DXGKQAITYPE_QUERYCOLORIMETRYOVERRIDES" 19)
      ("DXGKQAITYPE_NODEPERFDATA" 24)
      ("DXGKQAITYPE_ADAPTERPERFDATA" 25)
      ("DXGKQAITYPE_ADAPTERPERFDATACAPS" 26)
      ("DXGKQAITYPE_GPUVERSION" 27)
      ("DXGKQAITYPE_DEVICETYPECAPS" 28)
      ("DXGKQAITYPE_WDDMDEVICECAPS" 29)
      ("D3DKMT_ESCAPE_DRIVERPRIVATE" 0)
      ;; PCI vendor IDs for WDDM adapter enumeration
      ("PCI_VENDOR_ANY" 0)
      ("PCI_VENDOR_NVIDIA" #x10DE)
      ("PCI_VENDOR_AMD" #x1002)
      ("PCI_VENDOR_INTEL" #x8086)
      ("PCI_VENDOR_MATROX" #x102B)
      ;; Common NTSTATUS codes
      ("NT_STATUS_SUCCESS" 0)
      ("NT_STATUS_INVALID_PARAMETER" #xC000000D)
      ("NT_STATUS_NO_SUCH_DEVICE" #xC000000E)
      ("NT_STATUS_NOT_SUPPORTED" #xC00000BB)))

  (defun d3dkmt-const-value (name)
    (let ((c (assoc name *d3dkmt-constants* :test #'string=)))
      (unless c (error "d3dkmt: no constant ~A" name))
      (second c))))

(defmacro d3dkmt-const (name) (d3dkmt-const-value name))
(defmacro d3dkmt-sizeof (struct) (second (kmd-struct struct)))
(defmacro d3dkmt-off (struct field) (first (kmd-field struct field)))

;;; ---- Generic WDDM defhosts & reference simulator (tools/ctil/resolute/d3dkmt) -----------------------

(defvar *d3dkmt-ref-mode* :none "evaluated reference mode: :none, :mock, or a vendor keyword (:nv, ...)")
(defvar *d3dkmt-ref-vendor* #x10DE)
(defvar *d3dkmt-ref-device* #x2684)
(defvar *d3dkmt-ref-subsys* 0)
(defvar *d3dkmt-ref-rev* #xA1)
(defvar *d3dkmt-ref-qai-fn* nil "optional evaluated callback (hadapter qai-type off size) -> NTSTATUS")
(defvar *d3dkmt-ref-escape-fn* nil "optional evaluated callback (hadapter hdevice hcontext esc-type flags off size) -> NTSTATUS")
(defvar *d3dkmt-ref-arg* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *d3dkmt-ref-status* 0)
(defvar *d3dkmt-ref-err* 0)
(defvar *d3dkmt-ref-bytes* 0)
(defvar *d3dkmt-ref-ns* 1000000000)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun d3dkmt-ref-get (off bytes)
    (let ((v 0))
      (dotimes (i bytes v) (setq v (logior v (ash (aref *d3dkmt-ref-arg* (+ off i)) (* 8 i)))))))
  (defun d3dkmt-ref-set (off bytes v)
    (dotimes (i bytes) (setf (aref *d3dkmt-ref-arg* (+ off i)) (ldb (byte 8 (* 8 i)) v))))
  (defun d3dkmt-ref-set-ascii (off text)
    (dotimes (i (length text)) (setf (aref *d3dkmt-ref-arg* (+ off i)) (char-code (char text i))))))

(defun d3dkmt-ref-open (vendor-id)
  (if (and (not (eq *d3dkmt-ref-mode* :none))
           (or (= vendor-id 0) (= vendor-id *d3dkmt-ref-vendor*)))
      (progn (setq *d3dkmt-ref-status* 0) #x40000001)
      (progn (setq *d3dkmt-ref-status* (if (eq *d3dkmt-ref-mode* :none) #xC00000BB #xC000000E)) 0)))

(defun d3dkmt-ref-query-adapter-info (hadapter qai-type off size)
  (when (eq *d3dkmt-ref-mode* :none)
    (setq *d3dkmt-ref-status* #xC00000BB)
    (return-from d3dkmt-ref-query-adapter-info (sext 32 #xC00000BB)))
  (when (= qai-type 31)
    (d3dkmt-ref-set (+ off 4) 4 *d3dkmt-ref-vendor*)
    (d3dkmt-ref-set (+ off 8) 4 *d3dkmt-ref-device*)
    (d3dkmt-ref-set (+ off 16) 4 *d3dkmt-ref-subsys*)
    (d3dkmt-ref-set (+ off 20) 4 *d3dkmt-ref-rev*)
    (d3dkmt-ref-set (+ off 24) 4 1)
    (setq *d3dkmt-ref-status* 0)
    (return-from d3dkmt-ref-query-adapter-info 0))
  (if *d3dkmt-ref-qai-fn*
      (funcall *d3dkmt-ref-qai-fn* hadapter qai-type off size)
      (progn (setq *d3dkmt-ref-status* #xC00000BB) (sext 32 #xC00000BB))))

(defun d3dkmt-ref-escape (hadapter hdevice hcontext esc-type flags off size)
  (when (eq *d3dkmt-ref-mode* :none)
    (setq *d3dkmt-ref-status* #xC00000BB)
    (return-from d3dkmt-ref-escape (sext 32 #xC00000BB)))
  (if *d3dkmt-ref-escape-fn*
      (funcall *d3dkmt-ref-escape-fn* hadapter hdevice hcontext esc-type flags off size)
      (progn (setq *d3dkmt-ref-status* #xC00000BB) (sext 32 #xC00000BB))))

(defhost host-d3dkmt-arg-clear () nil (fill *d3dkmt-ref-arg* 0) nil)
(defhost host-d3dkmt-arg-set8 ((off u32) (v u8)) nil (d3dkmt-ref-set off 1 v) nil)
(defhost host-d3dkmt-arg-set16 ((off u32) (v u16)) nil (d3dkmt-ref-set off 2 v) nil)
(defhost host-d3dkmt-arg-set32 ((off u32) (v u32)) nil (d3dkmt-ref-set off 4 v) nil)
(defhost host-d3dkmt-arg-set64 ((off u32) (v u64)) nil (d3dkmt-ref-set off 8 v) nil)
(defhost host-d3dkmt-arg-get8 ((off u32)) u8 (d3dkmt-ref-get off 1))
(defhost host-d3dkmt-arg-get16 ((off u32)) u16 (d3dkmt-ref-get off 2))
(defhost host-d3dkmt-arg-get32 ((off u32)) u32 (d3dkmt-ref-get off 4))
(defhost host-d3dkmt-arg-get64 ((off u32)) u64 (d3dkmt-ref-get off 8))
(defhost host-d3dkmt-arg-addr ((off u32)) u64 (+ #x7E0000000000 off))
(defhost host-d3dkmt-arg-is ((off u32) (text string)) u32
  (if (and (loop for k below (length text) always (= (char-code (char text k)) (aref *d3dkmt-ref-arg* (+ off k))))
           (= (aref *d3dkmt-ref-arg* (+ off (length text))) 0))
      1 0))
(defhost host-d3dkmt-say-arg ((off u32) (max-bytes u32)) nil
  (dotimes (i max-bytes)
    (let ((b (aref *d3dkmt-ref-arg* (+ off i))))
      (when (= b 0) (return))
      (write-char (code-char b))))
  nil)

(defhost host-d3dkmt-open ((vendor-id u32)) u32 (d3dkmt-ref-open vendor-id))
(defhost host-d3dkmt-close ((hadapter u32)) nil (declare (ignore hadapter)) nil)
(defhost host-d3dkmt-adapter-luid-lo () u32 (if (not (eq *d3dkmt-ref-mode* :none)) #x1001 0))
(defhost host-d3dkmt-adapter-luid-hi () s32 0)
(defhost host-d3dkmt-adapter-vendor () u32 (if (not (eq *d3dkmt-ref-mode* :none)) *d3dkmt-ref-vendor* 0))
(defhost host-d3dkmt-adapter-device () u32 (if (not (eq *d3dkmt-ref-mode* :none)) *d3dkmt-ref-device* 0))
(defhost host-d3dkmt-adapter-subsys () u32 (if (not (eq *d3dkmt-ref-mode* :none)) *d3dkmt-ref-subsys* 0))
(defhost host-d3dkmt-adapter-rev () u32 (if (not (eq *d3dkmt-ref-mode* :none)) *d3dkmt-ref-rev* 0))
(defhost host-d3dkmt-adapter-bustype () u32 (if (not (eq *d3dkmt-ref-mode* :none)) 1 0))
(defhost host-d3dkmt-query-adapter-info ((hadapter u32) (qai-type u32) (off u32) (size u32)) s32
  (d3dkmt-ref-query-adapter-info hadapter qai-type off size))
(defhost host-d3dkmt-create-device ((hadapter u32)) u32
  (declare (ignore hadapter))
  (if (not (eq *d3dkmt-ref-mode* :none)) #x40000002 0))
(defhost host-d3dkmt-destroy-device ((hdevice u32)) s32
  (declare (ignore hdevice))
  (if (not (eq *d3dkmt-ref-mode* :none)) 0 (sext 32 #xC00000BB)))
(defhost host-d3dkmt-escape ((hadapter u32) (hdevice u32) (hcontext u32) (esc-type u32) (flags u32)
                             (off u32) (size u32)) s32
  (d3dkmt-ref-escape hadapter hdevice hcontext esc-type flags off size))
(defhost host-d3dkmt-last-status () s32 (sext 32 *d3dkmt-ref-status*))
(defhost host-d3dkmt-last-error () u32 *d3dkmt-ref-err*)
(defhost host-d3dkmt-last-bytes () u32 *d3dkmt-ref-bytes*)
(defhost host-d3dkmt-now-ns () u64 (incf *d3dkmt-ref-ns* 1000000))

;;; ---- Field accessors & shared WDDM adapter helpers ---------------------------------------------------

(defmacro d3dkmt-put (base struct field value)
  (destructuring-bind (off bytes) (kmd-field struct field)
    (ecase bytes
      (1 `(host-d3dkmt-arg-set8 (+ ,base ,off) ,value))
      (2 `(host-d3dkmt-arg-set16 (+ ,base ,off) ,value))
      (4 `(host-d3dkmt-arg-set32 (+ ,base ,off) ,value))
      (8 `(host-d3dkmt-arg-set64 (+ ,base ,off) ,value)))))

(defmacro d3dkmt-get (base struct field)
  (destructuring-bind (off bytes) (kmd-field struct field)
    (ecase bytes
      (1 `(host-d3dkmt-arg-get8 (+ ,base ,off)))
      (2 `(host-d3dkmt-arg-get16 (+ ,base ,off)))
      (4 `(host-d3dkmt-arg-get32 (+ ,base ,off)))
      (8 `(host-d3dkmt-arg-get64 (+ ,base ,off))))))

(defstruct (d3dkmt-adapter (:conc-name d3da-))
  (hadapter 0 :type u32)
  (hdevice 0 :type u32)
  (vendor 0 :type u32)
  (device 0 :type u32)
  (subsys 0 :type u32)
  (rev 0 :type u32)
  (bustype 0 :type u32)
  (luid-lo 0 :type u32)
  (luid-hi 0 :type s32))

(defun d3dkmt-open-vendor (a vendor-id)
  "Open a WDDM adapter matching VENDOR-ID (0 = any) and create a D3DKMT device handle -> 1, or 0."
  (declare (type d3dkmt-adapter a) (type u32 vendor-id))
  (let ((ha (host-d3dkmt-open vendor-id)))
    (declare (type u32 ha))
    (when (= ha 0)
      (return-from d3dkmt-open-vendor 0))
    (let ((hd (host-d3dkmt-create-device ha)))
      (declare (type u32 hd))
      (when (= hd 0)
        (host-d3dkmt-close ha)
        (return-from d3dkmt-open-vendor 0))
      (setf (d3da-hadapter a) ha
            (d3da-hdevice a) hd
            (d3da-vendor a) (host-d3dkmt-adapter-vendor)
            (d3da-device a) (host-d3dkmt-adapter-device)
            (d3da-subsys a) (host-d3dkmt-adapter-subsys)
            (d3da-rev a) (host-d3dkmt-adapter-rev)
            (d3da-bustype a) (host-d3dkmt-adapter-bustype)
            (d3da-luid-lo a) (host-d3dkmt-adapter-luid-lo)
            (d3da-luid-hi a) (host-d3dkmt-adapter-luid-hi))
      1)))

(defun d3dkmt-close (a)
  "Destroy the D3DKMT device and close the WDDM adapter handle."
  (declare (type d3dkmt-adapter a))
  (when (/= (d3da-hdevice a) 0)
    (host-d3dkmt-destroy-device (d3da-hdevice a))
    (setf (d3da-hdevice a) 0))
  (when (/= (d3da-hadapter a) 0)
    (host-d3dkmt-close (d3da-hadapter a))
    (setf (d3da-hadapter a) 0))
  nil)

(defun d3dkmt-query-adapter-info (a qai-type off size)
  "Invoke D3DKMTQueryAdapterInfo on adapter A at packet offset OFF -> NTSTATUS."
  (declare (type d3dkmt-adapter a) (type u32 qai-type off size))
  (host-d3dkmt-query-adapter-info (d3da-hadapter a) qai-type off size))

(defun d3dkmt-escape-on (a hdevice hcontext esc-type flags off size)
  "Invoke D3DKMTEscape with explicit HDEVICE and ESC-TYPE on packet at OFF -> NTSTATUS."
  (declare (type d3dkmt-adapter a) (type u32 hdevice hcontext esc-type flags off size))
  (host-d3dkmt-escape (d3da-hadapter a) hdevice hcontext esc-type flags off size))

(defun d3dkmt-escape (a esc-type flags off size)
  "Invoke D3DKMTEscape using A's D3DKMT hDevice handle on packet at OFF -> NTSTATUS."
  (declare (type d3dkmt-adapter a) (type u32 esc-type flags off size))
  (d3dkmt-escape-on a (d3da-hdevice a) 0 esc-type flags off size))
