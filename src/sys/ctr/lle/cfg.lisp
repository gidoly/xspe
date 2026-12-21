;;;; src/sys/ctr/lle/cfg.lisp

(in-package :sys.ctr.lle)

;; --- Globals ---

(declaim (type u8 *cfg9-sysprot9* *cfg9-sysprot11*))
(defparameter *cfg9-sysprot9* 0)
(defparameter *cfg9-sysprot11* 0)

(declaim (type u16 *cfg9-cardpower* *cfg11-socinfo*))
(defparameter *cfg9-cardpower* 0)
(defparameter *cfg11-socinfo* 7)

(declaim (type u32 *cfg9-extmemcnt9* *cfg9-bootenv* *cfg9-unitinfo*
                   *cfg11-mp-clkcnt* *cfg11-mp-cnt* *cfg11-gpu-cnt*
                   *cfg11-br-ovl-cnt* *cfg11-br-ovl-val* *prng-state*))
(defparameter *cfg9-extmemcnt9* 0)
(defparameter *cfg9-bootenv* 1)
(defparameter *cfg9-unitinfo* 0)
(defparameter *cfg11-mp-clkcnt* 0)
(defparameter *cfg11-mp-cnt* 0)
(defparameter *cfg11-gpu-cnt* 0)
(defparameter *cfg11-br-ovl-cnt* 0)
(defparameter *cfg11-br-ovl-val* 0)
(defparameter *prng-state* #x12345678)

(declaim (type (simple-array u8 (4)) *cfg11-mp-bootcnt*))
(defparameter *cfg11-mp-bootcnt* (make-array 4 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u8 (8)) *cfg11-wram-code* *cfg11-wram-data*))
(defparameter *cfg11-wram-code* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *cfg11-wram-data* (make-array 8 :element-type 'u8 :initial-element 0))

;; --- Functions ---

(defun cfg-reset ()
  "Reset all CFG registers to defaults."
  (setf *cfg9-sysprot9* 0)
  (setf *cfg9-sysprot11* 0)
  (setf *cfg9-cardpower* 0)
  (setf *cfg11-socinfo* 7)
  (setf *cfg9-extmemcnt9* 0)
  (setf *cfg9-bootenv* 1)
  (setf *cfg9-unitinfo* 0)
  (setf *cfg11-mp-clkcnt* 0)
  (setf *cfg11-mp-cnt* 0)
  (setf *cfg11-gpu-cnt* 0)
  (setf *cfg11-br-ovl-cnt* 0)
  (setf *cfg11-br-ovl-val* 0)
  (setf *prng-state* #x12345678)
  ;; WRAM code banks: slot N = bank N
  (dotimes (i 8)
    (setf (aref *cfg11-wram-code* i) (logand i 7)))
  ;; WRAM data banks: slot N = bank N
  (dotimes (i 8)
    (setf (aref *cfg11-wram-data* i) (logand i 7)))
  ;; MP boot count
  (dotimes (i 4)
    (setf (aref *cfg11-mp-bootcnt* i) 0))
  nil)

(defun prng-next ()
  "Xorshift32 PRNG, returns u32."
  (let ((x *prng-state*))
    (declare (type u32 x))
    (setf x (logand (logxor x (ash x 13)) #xFFFFFFFF))
    (setf x (logand (logxor x (ash x -17)) #xFFFFFFFF))
    (setf x (logand (logxor x (ash x 5)) #xFFFFFFFF))
    (setf *prng-state* x)
    x))

(defun cfg11-wram-byte-read (idx)
  (declare (type u32 idx))
  (cond
    ((< idx 8) (aref *cfg11-wram-code* idx))
    ((< idx 16) (aref *cfg11-wram-data* (- idx 8)))
    (t 0)))

(defun cfg11-wram-byte-write (idx b)
  (declare (type u32 idx) (type u8 b))
  (cond
    ((< idx 8) (setf (aref *cfg11-wram-code* idx) b))
    ((< idx 16) (setf (aref *cfg11-wram-data* (- idx 8)) b)))
  nil)

(defun cfg-read (arm9-p addr width)
  "Read a CFG register. Returns u32."
  (declare (type u8 arm9-p)
           (type u32 addr)
           (type u8 width))
  (let ((val 0))
    (declare (type u32 val))
    (cond
      ;; ARM9 CFG/IO registers
      ((and (= arm9-p 1) (= addr #x10000000))
       (setf val (logand *cfg9-sysprot9* #xFF)))
      ((and (= arm9-p 1) (= addr #x10000001))
       (setf val (logand *cfg9-sysprot11* #xFF)))
      ((and (= arm9-p 1) (= addr #x10000010))
       (setf val (logand *cfg9-cardpower* #xFFFF)))
      ((and (= arm9-p 1) (= addr #x10000200))
       (setf val *cfg9-extmemcnt9*))
      ;; ARM11 CFG/IO registers
      ((and (= arm9-p 0) (= addr #x10000FFC))
       (setf val (logand *cfg11-socinfo* #xFF)))
      ((and (= arm9-p 1) (= addr #x10010000))
       (setf val *cfg9-bootenv*))
      ((and (= arm9-p 1) (= addr #x10010010))
       (setf val *cfg9-unitinfo*))
      ;; PRNG: #x10011000 .. #x1001100C
      ((and (= arm9-p 1) (= (logand addr #xFFFFFFF0) #x10011000))
       (setf val (prng-next)))
      ;; Shared WRAM 32K bank cfg: #x10140000 .. #x10140007 (code), #x10140008 .. #x1014000F (data)
      ((and (= arm9-p 0) (>= addr #x10140000) (< addr #x10140010))
       (let ((base (- addr #x10140000))
             (n (if (= width 4) 4 (if (= width 2) 2 1)))
             (acc 0))
         (declare (type u32 base n acc))
         (dotimes (i n)
           (setf acc (logior acc (ash (cfg11-wram-byte-read (+ base i)) (* i 8)))))
         (setf val acc)))
      ;; BRK overlay: #x10140420 / #x10140424
      ((and (= arm9-p 0) (= addr #x10140420))
       (setf val *cfg11-br-ovl-cnt*))
      ((and (= arm9-p 0) (= addr #x10140424))
       (setf val *cfg11-br-ovl-val*))
      ;; SOCINFO mirror: #x10140FFC
      ((and (= arm9-p 0) (= addr #x10140FFC))
       (setf val (logand *cfg11-socinfo* #xFF)))
      ;; GPU CNT: #x10141200
      ((and (= arm9-p 0) (= addr #x10141200))
       (setf val *cfg11-gpu-cnt*))
      ;; MP CLKCNT: #x10141300
      ((and (= arm9-p 0) (= addr #x10141300))
       (setf val *cfg11-mp-clkcnt*))
      ;; MP CNT: #x10141304
      ((and (= arm9-p 0) (= addr #x10141304))
       (setf val *cfg11-mp-cnt*))
      ;; MP BOOTCNT: #x10141310 .. #x10141313
      ((and (= arm9-p 0) (>= addr #x10141310) (< addr #x10141314))
       (setf val (aref *cfg11-mp-bootcnt* (- addr #x10141310))))
      (t
       (setf val 0)))
    ;; Mask to requested width
    (case width
      (1 (logand val #xFF))
      (2 (logand val #xFFFF))
      (4 val)
      (otherwise val))))

(defun cfg-write (arm9-p addr val width)
  "Write a CFG register. Returns nil."
  (declare (type u8 arm9-p width)
           (type u32 addr val)
           (ignorable width))
  (cond
    ;; ARM9 writes
    ((and (= arm9-p 1) (= addr #x10000000))
     (setf *cfg9-sysprot9* (logand (logior *cfg9-sysprot9* val) #xFF))
     (when (>= width 2)
       (setf *cfg9-sysprot11* (logand (logior *cfg9-sysprot11* (ldb (byte 8 8) val)) #xFF))))
    ((and (= arm9-p 1) (= addr #x10000001))
     (setf *cfg9-sysprot11* (logand (logior *cfg9-sysprot11* val) #xFF)))
    ((and (= arm9-p 1) (= addr #x10000010))
     (setf *cfg9-cardpower* (logand val #xFFFF)))
    ((and (= arm9-p 1) (= addr #x10000200))
     (setf *cfg9-extmemcnt9* (logand val #xFF)))
    ;; ARM11 writes
    ((and (= arm9-p 0) (= addr #x10000FFC))
     (setf *cfg11-socinfo* (logand val #xFF)))
    ((and (= arm9-p 1) (= addr #x10010000))
     (setf *cfg9-bootenv* val))
    ((and (= arm9-p 1) (= addr #x10010010))
     (setf *cfg9-unitinfo* val))
    ;; Shared WRAM 32K bank cfg: #x10140000 .. #x10140007 (code), #x10140008 .. #x1014000F (data)
    ((and (= arm9-p 0) (>= addr #x10140000) (< addr #x10140010))
     (let ((base (- addr #x10140000))
           (n (if (= width 4) 4 (if (= width 2) 2 1))))
       (declare (type u32 base n))
       (dotimes (i n)
         (cfg11-wram-byte-write (+ base i)
                                (logand (ash val (- (* i 8))) #xFF)))))
    ;; BRK overlay
    ((and (= arm9-p 0) (= addr #x10140420))
     (setf *cfg11-br-ovl-cnt* (logand val #xFF)))
    ((and (= arm9-p 0) (= addr #x10140424))
     (setf *cfg11-br-ovl-val* val))
    ;; SOCINFO mirror
    ((and (= arm9-p 0) (= addr #x10140FFC))
     (setf *cfg11-socinfo* (logand val #xFF)))
    ;; GPU CNT
    ((and (= arm9-p 0) (= addr #x10141200))
     (setf *cfg11-gpu-cnt* val))
    ;; MP CLKCNT
    ((and (= arm9-p 0) (= addr #x10141300))
     (setf *cfg11-mp-clkcnt* val))
    ;; MP CNT
    ((and (= arm9-p 0) (= addr #x10141304))
     (setf *cfg11-mp-cnt* val))
    ;; MP BOOTCNT
    ((and (= arm9-p 0) (>= addr #x10141310) (< addr #x10141314))
     (setf (aref *cfg11-mp-bootcnt* (- addr #x10141310)) (logand val #xFF))))
  nil)
