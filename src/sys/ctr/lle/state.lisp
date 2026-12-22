;;; src/sys/ctr/lle/state.lisp -- LLE global state and memory constants

(in-package :sys.ctr.lle)

;;;; 1. Disjoint flat memory region constants

(defconstant +dsp-code+      #x00000000) ; CEVA XpertTeak IMEM, 512 KiB
(defconstant +arm9-itcm+     #x01000000) ; ARM9 ITCM, 32 KiB
(defconstant +arm9-dtcm+     #x01010000) ; ARM9 DTCM, 16 KiB
(defconstant +boot9+         #x01020000) ; Boot9 ROM, 64 KiB
(defconstant +boot11+        #x01030000) ; Boot11 ROM, 64 KiB
(defconstant +otp+           #x01040000) ; OTP fuse memory, 256 B
(defconstant +dsp-data+      #x01050000) ; DSP shared DRAM, 256 KiB
(defconstant +crypto-buf+    #x01090000) ; Crypto scratch buffer, 4 KiB
(defconstant +tmio-buf+      #x01091000) ; TMIO sector scratch buffer, 4 KiB
(defconstant +arm9-wram+     #x08000000) ; ARM9 WRAM, 1 MiB + 512 KiB New3DS ext (#x08000000..#x0817FFFF)
(defconstant +axi-wram+      #x1FF80000) ; AXI bus WRAM, 512 KiB

;;;; 2. Declaimed global state variables

;; --- arm cores ---
(declaim (type arm *arm11-0* *arm11-1* *arm11-2* *arm11-3* *arm9*))
(defparameter *arm11-0* (make-arm))
(defparameter *arm11-1* (make-arm))
(defparameter *arm11-2* (make-arm))
(defparameter *arm11-3* (make-arm))
(defparameter *arm9*    (make-arm))

;; --- CEVA DSP ---
(declaim (type ceva *dsp*))
(defparameter *dsp* (make-ceva))

;; --- u8 flags ---
;; *bus-master* encoding: 0=ARM11 Core 0, 1=ARM11 Core 1, 2=ARM9, 3=ARM11 Core 2 (N3DS), 4=ARM11 Core 3 (N3DS).
(declaim (type u8 *bus-master* *arm11-1-awake* *arm11-2-awake* *arm11-3-awake* *lle-stop* *lle-fault* *lle-cpu-bus*))
(defparameter *bus-master*    0)
(defparameter *arm11-1-awake* 0)
(defparameter *arm11-2-awake* 0)
(defparameter *arm11-3-awake* 0)
(defparameter *lle-stop*      0)
(defparameter *lle-fault*     0)
(defparameter *lle-cpu-bus*   0)

(defun arm11-core-index ()
  "Map *BUS-MASTER* (0, 1, 3, 4) to ARM11 MPCore CPU index (0..3)."
  (case *bus-master*
    (1 1)
    (3 2)
    (4 3)
    (t 0)))

(defun arm11-core-cpu (core)
  "Return the ARM CPU struct for ARM11 MPCore index CORE (0..3)."
  (declare (type u32 core))
  (case core
    (1 *arm11-1*)
    (2 *arm11-2*)
    (3 *arm11-3*)
    (t *arm11-0*)))

(defun arm11-core-master (core)
  "Return the *BUS-MASTER* code for ARM11 MPCore index CORE (0..3)."
  (declare (type u32 core))
  (case core
    (1 1)
    (2 3)
    (3 4)
    (t 0)))

;; --- u64 counters ---
(declaim (type u64 *lle-insns* *lle-arm9-insns* *lle-dsp-insns*
                   *lle-ticks* *lle-next-vblank* *lle-unmapped*))
(defparameter *lle-insns*       0)
(defparameter *lle-arm9-insns*  0)
(defparameter *lle-dsp-insns*   0)
(defparameter *lle-ticks*       0)
(defparameter *lle-next-vblank* 0)
(defparameter *lle-unmapped*    0)

;; --- u32 misc ---
(declaim (type u32 *lle-frames* *firm-arm11-entry* *firm-arm9-entry* *firm-ok*))
(defparameter *lle-frames*        0)
(defparameter *firm-arm11-entry*  0)
(defparameter *firm-arm9-entry*   0)
(defparameter *firm-ok*           0)

;; --- gic ---
(declaim (type gic *gic*))
(defparameter *gic* (make-gic))

;; --- i2c buses ---
(declaim (type i2c-bus *i2c0* *i2c1* *i2c2*))
(defparameter *i2c0* (make-i2c-bus))
(defparameter *i2c1* (make-i2c-bus))
(defparameter *i2c2* (make-i2c-bus))

;; --- sdhci ---
(declaim (type sdhci *sdmmc*))
(defparameter *sdmmc* (make-sdhci))

;; --- rtc ---
(declaim (type rtc *rtc*))
(defparameter *rtc* (make-rtc))

;;;; 3. Zero-fill helper

(defun lle-zero-range (base bytes)
  "Zero out a range of physical memory in 4-byte aligned steps."
  (declare (type u32 base bytes))
  (let ((n (ash bytes -2)))
    (declare (type u32 n))
    (dotimes (i n)
      (mem-write 32 (+ base (* i 4)) 0 :le)))
  nil)
