;;;; ios_es.lisp - Wii IOS /dev/es ETicket Services HLE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after ios_fs.lisp and before hollywood.lisp (package :sys.gc).
;;;; Provides:
;;;;   - Active Title ID, Device ID (#x04000001) and synthetic 520-byte TMD
;;;;   - 16-slot content handle table (ES_OPENCONTENT / READ / SEEK / CLOSE)
;;;;   - ES_GETVIEWCNT, ES_GETVIEWS (216-byte tikview), ES_GETTITLEDIR,
;;;;     ES_GETTITLEID, ES_GETSTOREDTMDSIZE, ES_GETSTOREDTMD,
;;;;     ES_GETSHAREDCONTENTCNT, ES_GETSHAREDCONTENTS
;;;;   - Extended IOCTLV stubs (UNVERIFIED against live commercial titles):
;;;;     ES_LAUNCHTITLE, ES_GETTITLESCNT/ES_GETTITLES,
;;;;     ES_GETTITLECONTENTSCNT/ES_GETTITLECONTENTS,
;;;;     ES_GETOWNEDTITLESCNT/ES_GETOWNEDTITLES, ES_GETCONSUMPTION,
;;;;     ES_GETDEVICE_CERT

(in-package :sys.gc)

(defconstant +es-max-contents+ 16)
(defconstant +es-max-titles+ 8)
(defconstant +es-max-shared+ 8)
(defconstant +es-shared-hash-size+ 20)
(defconstant +es-tmd-size+ 520)
(defconstant +es-tmd-min-size+ #x1E4)
(defconstant +es-tik-size+ 676)
(defconstant +es-tmd-view-size+ 108)
(defconstant +es-tikview-size+ 216)
(defconstant +es-content-size+ 256)
(defconstant +es-cert-size+ 384)
(defconstant +es-sig-size+ 60)

(declaim (notinline ios-aes-run))

(declaim (type u32 *es-device-id* *es-title-id-hi* *es-title-id-lo*
               *es-ios-version* *es-launch-count*
               *es-add-slot* *es-add-tid-hi* *es-add-tid-lo*
               *es-add-tmd-len* *es-add-cfd* *es-add-cid* *es-add-cpos*)
         (type u8 *es-add-active* *es-add-cid-active*)
         (type (simple-array u8 (520)) *es-tmd* *es-add-tmd*)
         (type (simple-array u8 (256)) *es-content-data* *es-add-cbuf*)
         (type (simple-array u8 (16)) *es-cfd-open*)
         (type (simple-array u32 (16)) *es-cfd-pos* *es-cfd-size* *es-cfd-idx* *es-cfd-title*)
         (type (simple-array u8 (8)) *es-title-used* *es-title-has-tik*)
         (type (simple-array u32 (8)) *es-title-hi* *es-title-lo* *es-title-tmd-len*
               *es-title-content-id* *es-title-content-len*)
         (type (simple-array u8 (4160)) *es-title-tmd*)
         (type (simple-array u8 (2048)) *es-title-content*)
         (type (simple-array u8 (8)) *es-shared-used*)
         (type (simple-array u8 (160)) *es-shared-hash*))

(defparameter *es-device-id* #x04000001)
(defparameter *es-title-id-hi* #x00010000)
(defparameter *es-title-id-lo* #x00000000)
(defparameter *es-ios-version* #x0000003A) ; active IOS version (default IOS58)
(defparameter *es-launch-count* 0)         ; count of ES_LAUNCHTITLE calls
(defparameter *es-tmd* (make-array 520 :element-type 'u8 :initial-element 0))
(defparameter *es-content-data* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *es-cfd-open* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *es-cfd-pos* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *es-cfd-size* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *es-cfd-idx* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *es-cfd-title* (make-array 16 :element-type 'u32 :initial-element #xFFFFFFFF))
(defparameter *es-title-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *es-title-has-tik* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *es-title-hi* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *es-title-lo* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *es-title-tmd-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *es-title-content-id* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *es-title-content-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *es-title-tmd* (make-array 4160 :element-type 'u8 :initial-element 0))
(defparameter *es-title-content* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *es-shared-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *es-shared-hash* (make-array 160 :element-type 'u8 :initial-element 0))
(defparameter *es-add-active* 0)
(defparameter *es-add-slot* #xFFFFFFFF)
(defparameter *es-add-tid-hi* 0)
(defparameter *es-add-tid-lo* 0)
(defparameter *es-add-tmd* (make-array 520 :element-type 'u8 :initial-element 0))
(defparameter *es-add-tmd-len* 0)
(defparameter *es-add-cid-active* 0)
(defparameter *es-add-cfd* #xFFFFFFFF)
(defparameter *es-add-cid* 0)
(defparameter *es-add-cpos* 0)
(defparameter *es-add-cbuf* (make-array 256 :element-type 'u8 :initial-element 0))

(defun es-tmd-put16 (off v)
  (declare (type u32 off) (type u16 v))
  (setf (aref *es-tmd* off) (logand (ash v -8) #xFF)
        (aref *es-tmd* (+ off 1)) (logand v #xFF))
  nil)

(defun es-tmd-put32 (off v)
  (declare (type u32 off v))
  (setf (aref *es-tmd* off) (logand (ash v -24) #xFF)
        (aref *es-tmd* (+ off 1)) (logand (ash v -16) #xFF)
        (aref *es-tmd* (+ off 2)) (logand (ash v -8) #xFF)
        (aref *es-tmd* (+ off 3)) (logand v #xFF))
  nil)

(defun es-read-be16-arr (arr off)
  (declare (type (simple-array u8 (*)) arr) (type u32 off))
  (logior (ash (the u32 (aref arr off)) 8)
          (the u32 (aref arr (+ off 1)))))

(defun es-read-be32-arr (arr off)
  (declare (type (simple-array u8 (*)) arr) (type u32 off))
  (logior (ash (the u32 (aref arr off)) 24)
          (ash (the u32 (aref arr (+ off 1))) 16)
          (ash (the u32 (aref arr (+ off 2))) 8)
          (the u32 (aref arr (+ off 3)))))

(defun es-shared-count ()
  "return number of registered shared content SHA-1 hashes"
  (let ((cnt 0))
    (declare (type u32 cnt))
    (dotimes (i +es-max-shared+)
      (when (/= (aref *es-shared-used* i) 0)
        (setq cnt (+ cnt 1))))
    cnt))

(defun es-find-shared-hash (hash-pa)
  "return shared content slot 0..7 matching 20-byte SHA-1 hash at HASH-PA, or FFFFFFFFh"
  (declare (type u32 hash-pa))
  (let ((found #xFFFFFFFF))
    (declare (type u32 found))
    (dotimes (i +es-max-shared+)
      (when (and (= found #xFFFFFFFF)
                 (/= (aref *es-shared-used* i) 0))
        (let ((base (* i +es-shared-hash-size+))
              (eq 1))
          (declare (type u32 base) (type u8 eq))
          (dotimes (j +es-shared-hash-size+)
            (when (/= (aref *es-shared-hash* (+ base j))
                      (gc-read8 (wrap 32 (+ hash-pa j))))
              (setq eq 0)))
          (when (= eq 1)
            (setq found i)))))
    found))

(defun ios-es-register-shared-hash (hash-pa)
  "register a 20-byte SHA-1 shared content hash from HASH-PA; returns slot or FFFFFFFFh if full"
  (declare (type u32 hash-pa))
  (if (not (ipc-ram-range-ok hash-pa +es-shared-hash-size+))
      #xFFFFFFFF
      (let ((existing (es-find-shared-hash hash-pa)))
        (declare (type u32 existing))
        (if (/= existing #xFFFFFFFF)
            existing
            (let ((slot #xFFFFFFFF))
              (declare (type u32 slot))
              (dotimes (i +es-max-shared+)
                (when (and (= slot #xFFFFFFFF) (= (aref *es-shared-used* i) 0))
                  (setq slot i)))
              (when (/= slot #xFFFFFFFF)
                (let ((base (* slot +es-shared-hash-size+)))
                  (declare (type u32 base))
                  (dotimes (j +es-shared-hash-size+)
                    (setf (aref *es-shared-hash* (+ base j))
                          (gc-read8 (wrap 32 (+ hash-pa j)))))
                  (setf (aref *es-shared-used* slot) 1)))
              slot)))))

(defun ios-es-build-tmd ()
  "populate synthetic 520-byte big-endian Wii TMD for the active Title ID"
  (dotimes (i +es-tmd-size+) (setf (aref *es-tmd* i) 0))
  (es-tmd-put32 #x000 #x00010001)       ; RSA-2048 signature type
  (es-tmd-put32 #x184 #x00000001)       ; IOS title ID hi
  (es-tmd-put32 #x188 *es-ios-version*) ; active IOS version (default IOS58)
  (es-tmd-put32 #x18C *es-title-id-hi*) ; Title ID hi
  (es-tmd-put32 #x190 *es-title-id-lo*) ; Title ID lo
  (es-tmd-put32 #x194 #x00000001)       ; Title type
  (es-tmd-put16 #x198 #x3031)           ; Group ID "01"
  (es-tmd-put16 #x1DE 1)                ; num_contents = 1
  (es-tmd-put16 #x1E0 0)                ; boot_index = 0
  ;; Content record 0 at #x1E4 (36 bytes -> ends at 520)
  (es-tmd-put32 #x1E4 0)                ; content ID = 0
  (es-tmd-put16 #x1E8 0)                ; index = 0
  (es-tmd-put16 #x1EA 1)                ; type = normal
  (es-tmd-put32 #x1EC 0)                ; size hi = 0
  (es-tmd-put32 #x1F0 +es-content-size+) ; size lo = 256
  nil)

(defun ios-es-sync-disc-title ()
  "sync active /dev/es Title ID and synthetic TMD from the active Wii disc Title ID when non-zero"
  (when (and (or (/= *wii-title-id-hi* 0) (/= *wii-title-id-lo* 0))
             (or (/= *es-title-id-hi* *wii-title-id-hi*)
                 (/= *es-title-id-lo* *wii-title-id-lo*)))
    (setq *es-title-id-hi* *wii-title-id-hi*
          *es-title-id-lo* *wii-title-id-lo*)
    (ios-es-build-tmd)
    (ios-fs-ensure-title-dirs *es-title-id-hi* *es-title-id-lo*))
  nil)

(defun ios-es-reset ()
  "reset /dev/es state, active Title ID, TMD, title install store and content handle table"
  (setq *es-device-id* #x04000001
        *es-title-id-hi* #x00010000
        *es-title-id-lo* #x00000000
        *es-ios-version* #x0000003A
        *es-launch-count* 0
        *es-add-active* 0
        *es-add-slot* #xFFFFFFFF
        *es-add-tid-hi* 0
        *es-add-tid-lo* 0
        *es-add-tmd-len* 0
        *es-add-cid-active* 0
        *es-add-cfd* #xFFFFFFFF
        *es-add-cid* 0
        *es-add-cpos* 0)
  (ios-es-build-tmd)
  (dotimes (i +es-content-size+)
    (setf (aref *es-content-data* i) (logand (+ #x40 i) #xFF)
          (aref *es-add-cbuf* i) 0))
  (dotimes (i +es-tmd-size+)
    (setf (aref *es-add-tmd* i) 0))
  (dotimes (i +es-max-contents+)
    (setf (aref *es-cfd-open* i) 0
          (aref *es-cfd-pos* i) 0
          (aref *es-cfd-size* i) 0
          (aref *es-cfd-idx* i) 0
          (aref *es-cfd-title* i) #xFFFFFFFF))
  (dotimes (i +es-max-titles+)
    (setf (aref *es-title-used* i) 0
          (aref *es-title-has-tik* i) 0
          (aref *es-title-hi* i) 0
          (aref *es-title-lo* i) 0
          (aref *es-title-tmd-len* i) 0
          (aref *es-title-content-id* i) 0
          (aref *es-title-content-len* i) 0))
  (dotimes (i 4160) (setf (aref *es-title-tmd* i) 0))
  (dotimes (i 2048) (setf (aref *es-title-content* i) 0))
  (dotimes (i +es-max-shared+) (setf (aref *es-shared-used* i) 0))
  (dotimes (i 160) (setf (aref *es-shared-hash* i) 0))
  nil)

(defun es-find-title (tid-hi tid-lo)
  "return installed title slot 0..7 for (TID-HI, TID-LO), or FFFFFFFFh if absent"
  (declare (type u32 tid-hi tid-lo))
  (let ((found #xFFFFFFFF))
    (declare (type u32 found))
    (dotimes (i +es-max-titles+)
      (when (and (= found #xFFFFFFFF)
                 (/= (aref *es-title-used* i) 0)
                 (= (aref *es-title-hi* i) tid-hi)
                 (= (aref *es-title-lo* i) tid-lo))
        (setq found i)))
    found))

(defun es-find-ticket (tid-hi tid-lo)
  "return slot 0..7 holding a ticket for (TID-HI, TID-LO), or FFFFFFFFh if absent"
  (declare (type u32 tid-hi tid-lo))
  (let ((found #xFFFFFFFF))
    (declare (type u32 found))
    (dotimes (i +es-max-titles+)
      (when (and (= found #xFFFFFFFF)
                 (/= (aref *es-title-has-tik* i) 0)
                 (= (aref *es-title-hi* i) tid-hi)
                 (= (aref *es-title-lo* i) tid-lo))
        (setq found i)))
    found))

(defun es-alloc-title (tid-hi tid-lo)
  "find existing slot (installed or ticket-only) for (TID-HI, TID-LO), else first free slot"
  (declare (type u32 tid-hi tid-lo))
  (let ((found #xFFFFFFFF))
    (declare (type u32 found))
    (dotimes (i +es-max-titles+)
      (when (and (= found #xFFFFFFFF)
                 (or (/= (aref *es-title-used* i) 0)
                     (/= (aref *es-title-has-tik* i) 0))
                 (= (aref *es-title-hi* i) tid-hi)
                 (= (aref *es-title-lo* i) tid-lo))
        (setq found i)))
    (when (= found #xFFFFFFFF)
      (dotimes (i +es-max-titles+)
        (when (and (= found #xFFFFFFFF)
                   (= (aref *es-title-used* i) 0)
                   (= (aref *es-title-has-tik* i) 0))
          (setq found i))))
    found))

(defun es-installed-title-count ()
  "return count of committed installed titles"
  (let ((cnt 0))
    (declare (type u32 cnt))
    (dotimes (i +es-max-titles+)
      (when (/= (aref *es-title-used* i) 0)
        (setq cnt (+ cnt 1))))
    cnt))

(defun es-clear-add-state ()
  "reset in-flight title install staging state and buffers"
  (setq *es-add-active* 0
        *es-add-slot* #xFFFFFFFF
        *es-add-tid-hi* 0
        *es-add-tid-lo* 0
        *es-add-tmd-len* 0
        *es-add-cid-active* 0
        *es-add-cfd* #xFFFFFFFF
        *es-add-cid* 0
        *es-add-cpos* 0)
  (dotimes (i +es-tmd-size+)
    (setf (aref *es-add-tmd* i) 0))
  (dotimes (i +es-content-size+)
    (setf (aref *es-add-cbuf* i) 0))
  nil)

(defun es-close-title-cfds (slot)
  "close any open content handles bound to installed title SLOT"
  (declare (type u32 slot))
  (dotimes (i +es-max-contents+)
    (when (and (/= (aref *es-cfd-open* i) 0)
               (= (aref *es-cfd-title* i) slot))
      (setf (aref *es-cfd-open* i) 0
            (aref *es-cfd-pos* i) 0
            (aref *es-cfd-size* i) 0
            (aref *es-cfd-idx* i) 0
            (aref *es-cfd-title* i) #xFFFFFFFF)))
  nil)

(defun es-hex-digit (nib)
  (declare (type u8 nib))
  (if (< nib 10) (+ 48 nib) (+ 87 nib)))

(defun es-write-hex8 (pa v)
  "write 8 lowercase hex ASCII characters for V into guest RAM at PA"
  (declare (type u32 pa v))
  (dotimes (i 8)
    (let ((sh (* (- 7 i) 4)))
      (declare (type u32 sh))
      (gc-write8 (+ pa i) (es-hex-digit (logand (ash v (- 0 sh)) #xF)))))
  nil)

(defmacro es-write-ascii (pa s)
  (let ((a (gensym "PA")))
    `(let ((,a ,pa))
       (declare (type u32 ,a))
       ,@(loop for i from 0 below (length s)
               collect `(gc-write8 (+ ,a ,i) ,(char-code (char s i)))))))

(defun es-seek-content (cfd where whence)
  (declare (type u32 cfd where whence))
  (if (or (>= cfd +es-max-contents+) (= (aref *es-cfd-open* cfd) 0))
      +ipc-einval+
      (let ((pos (aref *es-cfd-pos* cfd))
            (sz (aref *es-cfd-size* cfd))
            (base 0)
            (valid 1))
        (declare (type u32 pos sz base) (type u8 valid))
        (cond ((= whence 0) (setq base 0))
              ((= whence 1) (setq base pos))
              ((= whence 2) (setq base sz))
              (t (setq valid 0)))
        (if (= valid 0)
            +ipc-einval+
            (let ((new-pos (logand (+ base where) #xFFFFFFFF)))
              (declare (type u32 new-pos))
              (cond ((and (>= where #x80000000) (> new-pos base)) +ipc-einval+)
                    ((and (< where #x80000000) (< new-pos base)) +ipc-einval+)
                    ((> new-pos sz) +ipc-einval+)
                    (t (setf (aref *es-cfd-pos* cfd) new-pos) new-pos)))))))

(defun es-open-content (idx)
  (declare (type u32 idx))
  (let ((found #xFFFFFFFF))
    (declare (type u32 found))
    (dotimes (i +es-max-contents+)
      (when (and (= found #xFFFFFFFF) (= (aref *es-cfd-open* i) 0))
        (setf (aref *es-cfd-open* i) 1
              (aref *es-cfd-pos* i) 0
              (aref *es-cfd-size* i) +es-content-size+
              (aref *es-cfd-idx* i) idx
              (aref *es-cfd-title* i) #xFFFFFFFF)
        (setq found i)))
    (if (= found #xFFFFFFFF) +ipc-einval+ found)))

(defun es-open-title-content (tslot idx)
  "open content IDX bound to installed title slot TSLOT (or FFFFFFFFh for default synthetic)"
  (declare (type u32 tslot idx))
  (if (= tslot #xFFFFFFFF)
      (es-open-content idx)
      (let ((found #xFFFFFFFF))
        (declare (type u32 found))
        (dotimes (i +es-max-contents+)
          (when (and (= found #xFFFFFFFF) (= (aref *es-cfd-open* i) 0))
            (setf (aref *es-cfd-open* i) 1
                  (aref *es-cfd-pos* i) 0
                  (aref *es-cfd-size* i) (aref *es-title-content-len* tslot)
                  (aref *es-cfd-idx* i) idx
                  (aref *es-cfd-title* i) tslot)
            (setq found i)))
        (if (= found #xFFFFFFFF) +ipc-einval+ found))))

(defun es-write-tikview (out-pa tid-hi tid-lo)
  (declare (type u32 out-pa tid-hi tid-lo))
  (dotimes (i +es-tikview-size+) (gc-write8 (+ out-pa i) 0))
  (gc-write32 (+ out-pa #x10) tid-hi)
  (gc-write32 (+ out-pa #x14) tid-lo)
  (gc-write32 (+ out-pa #xD4) #x0000FFFF)
  nil)

(defun es-load-key (keynum)
  "populate *IOS-AES-KEY* deterministically from *ES-DEVICE-ID* and KEYNUM"
  (declare (type u32 keynum))
  (let ((seed (logxor *es-device-id* (wrap 32 (* (logxor keynum #xA55AA55A) #x9E3779B1)))))
    (declare (type u32 seed))
    (dotimes (i 16)
      (setq seed (wrap 32 (+ (wrap 32 (* seed 1664525)) 1013904223)))
      (setf (aref *ios-aes-key* i) (logand (ash seed -16) #xFF))))
  nil)

(defun es-sig-hash (data-pa data-len seed)
  "deterministic FNV-1a-style 32-bit digest for synthetic ES_SIGN/ES_VERIFY_SIGN"
  (declare (type u32 data-pa data-len seed))
  (let ((h (logxor seed #x811C9DC5)))
    (declare (type u32 h))
    (dotimes (i data-len)
      (setq h (logxor h (gc-read8 (wrap 32 (+ data-pa i)))))
      (setq h (wrap 32 (* h #x01000193))))
    h))

(defun es-crypt-ioctlv (encrypt-p in-cnt out-cnt vec-pa)
  "handle ES_ENCRYPT (#x28) and ES_DECRYPT (#x29) via /dev/aes AES-128-CBC (UNVERIFIED)"
  (declare (type u32 encrypt-p in-cnt out-cnt vec-pa))
  (if (or (< in-cnt 3) (< out-cnt 2))
      +ipc-einval+
      (let* ((k-pa (ipc-vec-ptr vec-pa 0))
             (k-len (ipc-vec-len vec-pa 0))
             (iv-in-pa (ipc-vec-ptr vec-pa 1))
             (iv-in-len (ipc-vec-len vec-pa 1))
             (src-pa (ipc-vec-ptr vec-pa 2))
             (src-len (ipc-vec-len vec-pa 2))
             (iv-out-pa (ipc-vec-ptr vec-pa in-cnt))
             (iv-out-len (ipc-vec-len vec-pa in-cnt))
             (dst-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
             (dst-len (ipc-vec-len vec-pa (+ in-cnt 1))))
        (declare (type u32 k-pa k-len iv-in-pa iv-in-len src-pa src-len
                       iv-out-pa iv-out-len dst-pa dst-len))
        (if (or (< k-len 4) (not (ipc-ram-range-ok k-pa 4))
                (< iv-in-len 16) (not (ipc-ram-range-ok iv-in-pa 16))
                (= src-len 0) (/= (logand src-len #x0F) 0)
                (not (ipc-ram-range-ok src-pa src-len))
                (< iv-out-len 16) (not (ipc-ram-range-ok iv-out-pa 16))
                (< dst-len src-len) (not (ipc-ram-range-ok dst-pa src-len)))
            +ipc-einval+
            (progn
              (es-load-key (gc-read32 k-pa))
              (dotimes (i 16)
                (setf (aref *ios-aes-iv* i) (gc-read8 (wrap 32 (+ iv-in-pa i)))))
              (ios-aes-run encrypt-p src-pa dst-pa src-len)
              (dotimes (i 16)
                (gc-write8 (wrap 32 (+ iv-out-pa i)) (aref *ios-aes-iv* i)))
              0)))))

(defun ios-es-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "handle IOS_Ioctlv on /dev/es"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (if (or (> in-cnt 32)
          (> out-cnt 32)
          (and (> (+ in-cnt out-cnt) 0)
               (not (ipc-ram-range-ok vec-pa (* (+ in-cnt out-cnt) 8)))))
      +ipc-einval+
      (let* ((out0-pa (if (> out-cnt 0) (ipc-vec-ptr vec-pa in-cnt) 0))
             (out0-len (if (> out-cnt 0) (ipc-vec-len vec-pa in-cnt) 0)))
        (declare (type u32 out0-pa out0-len))
        (cond
          ((= ioctl #x01)               ; ES_ADDTICKET (UNVERIFIED)
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((tik-pa (ipc-vec-ptr vec-pa 0))
                     (tik-len (ipc-vec-len vec-pa 0)))
                 (declare (type u32 tik-pa tik-len))
                 (if (or (< tik-len +es-tik-size+) (not (ipc-ram-range-ok tik-pa tik-len)))
                     +ipc-einval+
                     (let* ((tid-hi (gc-read32 (wrap 32 (+ tik-pa #x1DC))))
                            (tid-lo (gc-read32 (wrap 32 (+ tik-pa #x1E0))))
                            (slot (es-alloc-title tid-hi tid-lo)))
                       (declare (type u32 tid-hi tid-lo slot))
                       (if (= slot #xFFFFFFFF)
                           +ipc-einval+
                           (progn
                             (setf (aref *es-title-has-tik* slot) 1
                                   (aref *es-title-hi* slot) tid-hi
                                   (aref *es-title-lo* slot) tid-lo)
                             0)))))))
          ((= ioctl #x02)               ; ES_ADDTITLESTART (UNVERIFIED)
           (if (or (/= *es-add-active* 0) (< in-cnt 1))
               +ipc-einval+
               (let ((tmd-pa (ipc-vec-ptr vec-pa 0))
                     (tmd-len (ipc-vec-len vec-pa 0)))
                 (declare (type u32 tmd-pa tmd-len))
                 (if (or (< tmd-len +es-tmd-min-size+)
                         (> tmd-len +es-tmd-size+)
                         (not (ipc-ram-range-ok tmd-pa tmd-len)))
                     +ipc-einval+
                     (let ((tid-hi (gc-read32 (wrap 32 (+ tmd-pa #x18C))))
                           (tid-lo (gc-read32 (wrap 32 (+ tmd-pa #x190)))))
                       (declare (type u32 tid-hi tid-lo))
                       (dotimes (i +es-tmd-size+) (setf (aref *es-add-tmd* i) 0))
                       (dotimes (i tmd-len) (setf (aref *es-add-tmd* i) (gc-read8 (+ tmd-pa i))))
                       (setq *es-add-active* 1
                             *es-add-tid-hi* tid-hi
                             *es-add-tid-lo* tid-lo
                             *es-add-tmd-len* tmd-len
                             *es-add-cid-active* 0
                             *es-add-cfd* #xFFFFFFFF
                             *es-add-cid* 0
                             *es-add-cpos* 0)
                       0)))))
          ((= ioctl #x03)               ; ES_ADDCONTENTSTART (UNVERIFIED)
           (if (or (= *es-add-active* 0) (/= *es-add-cid-active* 0) (< in-cnt 2))
               +ipc-einval+
               (let ((tpa (ipc-vec-ptr vec-pa 0))
                     (tlen (ipc-vec-len vec-pa 0))
                     (cpa (ipc-vec-ptr vec-pa 1))
                     (clen (ipc-vec-len vec-pa 1)))
                 (declare (type u32 tpa tlen cpa clen))
                 (if (or (< tlen 8) (not (ipc-ram-range-ok tpa 8))
                         (< clen 4) (not (ipc-ram-range-ok cpa 4)))
                     +ipc-einval+
                     (let ((tid-hi (gc-read32 tpa))
                           (tid-lo (gc-read32 (wrap 32 (+ tpa 4))))
                           (cid (gc-read32 cpa)))
                       (declare (type u32 tid-hi tid-lo cid))
                       (if (or (/= tid-hi *es-add-tid-hi*)
                               (/= tid-lo *es-add-tid-lo*))
                           +ipc-einval+
                           (progn
                             (dotimes (i +es-content-size+) (setf (aref *es-add-cbuf* i) 0))
                             (setq *es-add-cid-active* 1
                                   *es-add-cfd* 0
                                   *es-add-cid* cid
                                   *es-add-cpos* 0)
                             0)))))))
          ((= ioctl #x04)               ; ES_ADDCONTENTDATA (UNVERIFIED)
           (if (or (= *es-add-active* 0) (= *es-add-cid-active* 0) (< in-cnt 2))
               +ipc-einval+
               (let ((fpa (ipc-vec-ptr vec-pa 0))
                     (flen (ipc-vec-len vec-pa 0))
                     (dpa (ipc-vec-ptr vec-pa 1))
                     (dlen (ipc-vec-len vec-pa 1)))
                 (declare (type u32 fpa flen dpa dlen))
                 (if (or (< flen 4) (not (ipc-ram-range-ok fpa 4))
                         (and (> dlen 0) (not (ipc-ram-range-ok dpa dlen))))
                     +ipc-einval+
                     (let ((cfd (gc-read32 fpa)))
                       (declare (type u32 cfd))
                       (if (or (/= cfd *es-add-cfd*)
                               (> dlen +es-content-size+)
                               (> (+ *es-add-cpos* dlen) +es-content-size+))
                           +ipc-einval+
                           (progn
                             (dotimes (i dlen)
                               (setf (aref *es-add-cbuf* (+ *es-add-cpos* i))
                                     (gc-read8 (+ dpa i))))
                             (setq *es-add-cpos* (+ *es-add-cpos* dlen))
                             0)))))))
          ((= ioctl #x05)               ; ES_ADDCONTENTFINISH (UNVERIFIED)
           (if (or (= *es-add-active* 0) (= *es-add-cid-active* 0) (< in-cnt 1))
               +ipc-einval+
               (let ((fpa (ipc-vec-ptr vec-pa 0))
                     (flen (ipc-vec-len vec-pa 0)))
                 (declare (type u32 fpa flen))
                 (if (or (< flen 4) (not (ipc-ram-range-ok fpa 4))
                         (/= (gc-read32 fpa) *es-add-cfd*))
                     +ipc-einval+
                     (progn
                       (setq *es-add-cid-active* 0
                             *es-add-cfd* #xFFFFFFFF)
                       0)))))
          ((= ioctl #x06)               ; ES_ADDTITLEFINISH (UNVERIFIED)
           (if (or (= *es-add-active* 0) (/= *es-add-cid-active* 0))
               +ipc-einval+
               (let ((slot (es-alloc-title *es-add-tid-hi* *es-add-tid-lo*)))
                 (declare (type u32 slot))
                 (if (= slot #xFFFFFFFF)
                     +ipc-einval+
                     (let ((tmd-base (* slot +es-tmd-size+))
                           (c-base (* slot +es-content-size+)))
                       (declare (type u32 tmd-base c-base))
                       (es-close-title-cfds slot)
                       (dotimes (i +es-tmd-size+)
                         (setf (aref *es-title-tmd* (+ tmd-base i)) (aref *es-add-tmd* i)))
                       (dotimes (i +es-content-size+)
                         (setf (aref *es-title-content* (+ c-base i)) (aref *es-add-cbuf* i)))
                       (setf (aref *es-title-used* slot) 1
                             (aref *es-title-hi* slot) *es-add-tid-hi*
                             (aref *es-title-lo* slot) *es-add-tid-lo*
                             (aref *es-title-tmd-len* slot) *es-add-tmd-len*
                             (aref *es-title-content-id* slot) *es-add-cid*
                             (aref *es-title-content-len* slot) *es-add-cpos*)
                       (ios-fs-ensure-title-dirs *es-add-tid-hi* *es-add-tid-lo*)
                       (es-clear-add-state)
                       0)))))
          ((= ioctl #x07)               ; ES_GETDEVICEID
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa *es-device-id*) 0)
               +ipc-einval+))
          ((= ioctl #x08)               ; ES_LAUNCHTITLE (UNVERIFIED)
           (if (and (> in-cnt 0)
                    (>= (ipc-vec-len vec-pa 0) 8)
                    (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8))
               (let* ((in0-pa (ipc-vec-ptr vec-pa 0))
                      (tid-hi (gc-read32 in0-pa))
                      (tid-lo (gc-read32 (wrap 32 (+ in0-pa 4))))
                      (tslot (es-find-title tid-hi tid-lo)))
                 (declare (type u32 in0-pa tid-hi tid-lo tslot))
                 (setq *es-title-id-hi* tid-hi
                       *es-title-id-lo* tid-lo
                       *es-launch-count* (+ *es-launch-count* 1))
                 (cond ((and (= tid-hi #x00000001) (>= tid-lo 3) (<= tid-lo 255))
                        (setq *es-ios-version* tid-lo))
                       ((and (/= tslot #xFFFFFFFF)
                             (>= (aref *es-title-tmd-len* tslot) #x18C))
                        (let* ((base (* tslot +es-tmd-size+))
                               (iosv (logior (ash (the u32 (aref *es-title-tmd* (+ base #x188))) 24)
                                             (ash (the u32 (aref *es-title-tmd* (+ base #x189))) 16)
                                             (ash (the u32 (aref *es-title-tmd* (+ base #x18A))) 8)
                                             (the u32 (aref *es-title-tmd* (+ base #x18B))))))
                          (declare (type u32 base iosv))
                          (when (and (>= iosv 3) (<= iosv 255))
                            (setq *es-ios-version* iosv)))))
                 (ios-es-build-tmd)
                 0)
               +ipc-einval+))
          ((= ioctl #x09)               ; ES_OPENTITLECONTENT
           (if (< in-cnt 1)
               +ipc-einval+
               (let* ((has-tid (and (>= in-cnt 3)
                                    (>= (ipc-vec-len vec-pa 0) 8)
                                    (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8)))
                      (vidx (if (>= in-cnt 3) 2 0))
                      (cpa (ipc-vec-ptr vec-pa vidx))
                      (clen (ipc-vec-len vec-pa vidx)))
                 (declare (type u32 vidx cpa clen))
                 (if (or (< clen 4) (not (ipc-ram-range-ok cpa 4)))
                     +ipc-einval+
                     (let ((tslot (if has-tid
                                      (es-find-title (gc-read32 (ipc-vec-ptr vec-pa 0))
                                                     (gc-read32 (wrap 32 (+ (ipc-vec-ptr vec-pa 0) 4))))
                                      #xFFFFFFFF)))
                       (declare (type u32 tslot))
                       (es-open-title-content tslot (gc-read32 cpa)))))))
          ((= ioctl #x0A)               ; ES_READCONTENT
           (if (or (< in-cnt 1) (< out-cnt 1) (not (ipc-ram-range-ok out0-pa out0-len)))
               +ipc-einval+
               (let ((in0-pa (ipc-vec-ptr vec-pa 0))
                     (in0-len (ipc-vec-len vec-pa 0)))
                 (declare (type u32 in0-pa in0-len))
                 (if (or (< in0-len 4) (not (ipc-ram-range-ok in0-pa 4)))
                     +ipc-einval+
                     (let ((cfd (gc-read32 in0-pa)))
                       (declare (type u32 cfd))
                       (if (or (>= cfd +es-max-contents+) (= (aref *es-cfd-open* cfd) 0))
                           +ipc-einval+
                           (let* ((pos (aref *es-cfd-pos* cfd))
                                  (sz (aref *es-cfd-size* cfd))
                                  (tslot (aref *es-cfd-title* cfd))
                                  (avail (if (< pos sz) (- sz pos) 0))
                                  (n (if (< out0-len avail) out0-len avail)))
                             (declare (type u32 pos sz tslot avail n))
                             (if (= tslot #xFFFFFFFF)
                                 (dotimes (i n)
                                   (gc-write8 (+ out0-pa i) (aref *es-content-data* (+ pos i))))
                                 (let ((c-base (* tslot +es-content-size+)))
                                   (declare (type u32 c-base))
                                   (dotimes (i n)
                                     (gc-write8 (+ out0-pa i) (aref *es-title-content* (+ c-base pos i))))))
                             (setf (aref *es-cfd-pos* cfd) (+ pos n))
                             n)))))))
          ((= ioctl #x0B)               ; ES_CLOSECONTENT
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((in0-pa (ipc-vec-ptr vec-pa 0))
                     (in0-len (ipc-vec-len vec-pa 0)))
                 (declare (type u32 in0-pa in0-len))
                 (if (or (< in0-len 4) (not (ipc-ram-range-ok in0-pa 4)))
                     +ipc-einval+
                     (let ((cfd (gc-read32 in0-pa)))
                       (declare (type u32 cfd))
                       (if (and (< cfd +es-max-contents+) (/= (aref *es-cfd-open* cfd) 0))
                           (progn
                             (setf (aref *es-cfd-open* cfd) 0
                                   (aref *es-cfd-pos* cfd) 0
                                   (aref *es-cfd-size* cfd) 0
                                   (aref *es-cfd-idx* cfd) 0
                                   (aref *es-cfd-title* cfd) #xFFFFFFFF)
                             0)
                           +ipc-einval+))))))
          ((= ioctl #x0E)               ; ES_GETTITLESCNT (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (let ((cnt (es-installed-title-count)))
                 (declare (type u32 cnt))
                 (gc-write32 out0-pa (if (> cnt 0) cnt 1))
                 0)
               +ipc-einval+))
          ((= ioctl #x0F)               ; ES_GETTITLES (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 8) (ipc-ram-range-ok out0-pa 8))
               (let ((cnt (es-installed-title-count)))
                 (declare (type u32 cnt))
                 (if (= cnt 0)
                     (progn
                       (ios-es-sync-disc-title)
                       (gc-write32 out0-pa *es-title-id-hi*)
                       (gc-write32 (+ out0-pa 4) *es-title-id-lo*)
                       0)
                     (let ((max-out (ash out0-len -3))
                           (w 0))
                       (declare (type u32 max-out w))
                       (dotimes (i +es-max-titles+)
                         (when (and (/= (aref *es-title-used* i) 0) (< w max-out))
                           (gc-write32 (+ out0-pa (ash w 3)) (aref *es-title-hi* i))
                           (gc-write32 (+ out0-pa (ash w 3) 4) (aref *es-title-lo* i))
                           (setq w (+ w 1))))
                       0)))
               +ipc-einval+))
          ((= ioctl #x10)               ; ES_GETTITLECONTENTSCNT
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (if (and (> in-cnt 0)
                        (>= (ipc-vec-len vec-pa 0) 8)
                        (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8))
                   (let* ((tid-hi (gc-read32 (ipc-vec-ptr vec-pa 0)))
                          (tid-lo (gc-read32 (wrap 32 (+ (ipc-vec-ptr vec-pa 0) 4))))
                          (slot (es-find-title tid-hi tid-lo)))
                     (declare (type u32 tid-hi tid-lo slot))
                     (if (/= slot #xFFFFFFFF)
                         (let* ((tlen (aref *es-title-tmd-len* slot))
                                (tbase (* slot +es-tmd-size+))
                                (ncnt (if (>= tlen +es-tmd-min-size+)
                                          (es-read-be16-arr *es-title-tmd* (+ tbase #x1DE))
                                          1)))
                           (declare (type u32 tlen tbase ncnt))
                           (gc-write32 out0-pa (if (> ncnt 0) ncnt 1))
                           0)
                         (if (and (> (es-installed-title-count) 0)
                                  (or (/= tid-hi *es-title-id-hi*)
                                      (/= tid-lo *es-title-id-lo*)))
                             +ipc-enoent+
                             (progn
                               (ios-es-sync-disc-title)
                               (let ((ncnt (es-read-be16-arr *es-tmd* #x1DE)))
                                 (declare (type u32 ncnt))
                                 (gc-write32 out0-pa (if (> ncnt 0) ncnt 1))
                                 0)))))
                   (progn
                     (ios-es-sync-disc-title)
                     (let ((ncnt (es-read-be16-arr *es-tmd* #x1DE)))
                       (declare (type u32 ncnt))
                       (gc-write32 out0-pa (if (> ncnt 0) ncnt 1))
                       0)))
               +ipc-einval+))
          ((= ioctl #x11)               ; ES_GETTITLECONTENTS
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa out0-len))
               (let* ((has-tid (and (> in-cnt 0)
                                    (>= (ipc-vec-len vec-pa 0) 8)
                                    (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8)))
                      (tid-hi (if has-tid (gc-read32 (ipc-vec-ptr vec-pa 0)) *es-title-id-hi*))
                      (tid-lo (if has-tid (gc-read32 (wrap 32 (+ (ipc-vec-ptr vec-pa 0) 4))) *es-title-id-lo*))
                      (slot (if has-tid (es-find-title tid-hi tid-lo) #xFFFFFFFF))
                      (max-out (ash out0-len -2)))
                 (declare (type u32 tid-hi tid-lo slot max-out))
                 (if (/= slot #xFFFFFFFF)
                     (let* ((tlen (aref *es-title-tmd-len* slot))
                            (tbase (* slot +es-tmd-size+))
                            (ncnt (if (>= tlen +es-tmd-min-size+)
                                      (es-read-be16-arr *es-title-tmd* (+ tbase #x1DE))
                                      0)))
                       (declare (type u32 tlen tbase ncnt))
                       (if (= ncnt 0)
                           (progn
                             (gc-write32 out0-pa (aref *es-title-content-id* slot))
                             0)
                           (let ((limit (if (< ncnt max-out) ncnt max-out)))
                             (declare (type u32 limit))
                             (dotimes (i limit)
                               (let ((rec-off (+ #x1E4 (* i 36))))
                                 (declare (type u32 rec-off))
                                 (gc-write32 (wrap 32 (+ out0-pa (ash i 2)))
                                             (if (<= (+ rec-off 4) tlen)
                                                 (es-read-be32-arr *es-title-tmd* (+ tbase rec-off))
                                                 (if (= i 0) (aref *es-title-content-id* slot) 0)))))
                             0)))
                     (if (and has-tid
                              (> (es-installed-title-count) 0)
                              (or (/= tid-hi *es-title-id-hi*)
                                  (/= tid-lo *es-title-id-lo*)))
                         +ipc-enoent+
                         (progn
                           (ios-es-sync-disc-title)
                           (let* ((ncnt (es-read-be16-arr *es-tmd* #x1DE))
                                  (limit (if (< ncnt max-out) ncnt max-out)))
                             (declare (type u32 ncnt limit))
                             (if (= limit 0)
                                 (gc-write32 out0-pa 0)
                                 (dotimes (i limit)
                                   (let ((rec-off (+ #x1E4 (* i 36))))
                                     (declare (type u32 rec-off))
                                     (gc-write32 (wrap 32 (+ out0-pa (ash i 2)))
                                                 (if (<= (+ rec-off 4) +es-tmd-size+)
                                                     (es-read-be32-arr *es-tmd* rec-off)
                                                     0)))))
                             0)))))
               +ipc-einval+))
          ((= ioctl #x12)               ; ES_GETVIEWCNT
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa 1) 0)
               +ipc-einval+))
          ((= ioctl #x13)               ; ES_GETVIEWS (216-byte tikview)
           (if (and (> out-cnt 0) (>= out0-len +es-tikview-size+) (ipc-ram-range-ok out0-pa +es-tikview-size+))
               (progn
                 (ios-es-sync-disc-title)
                 (let* ((has-tid (and (> in-cnt 0)
                                      (>= (ipc-vec-len vec-pa 0) 8)
                                      (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8)))
                        (tid-hi (if has-tid (gc-read32 (ipc-vec-ptr vec-pa 0)) *es-title-id-hi*))
                        (tid-lo (if has-tid (gc-read32 (+ (ipc-vec-ptr vec-pa 0) 4)) *es-title-id-lo*)))
                   (declare (type u32 tid-hi tid-lo))
                   (es-write-tikview out0-pa tid-hi tid-lo)
                   0))
               +ipc-einval+))
          ((= ioctl #x14)               ; ES_GETOWNEDTITLESCNT (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa 1) 0)
               +ipc-einval+))
          ((= ioctl #x15)               ; ES_GETOWNEDTITLES (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 8) (ipc-ram-range-ok out0-pa 8))
               (progn
                 (ios-es-sync-disc-title)
                 (gc-write32 out0-pa *es-title-id-hi*)
                 (gc-write32 (+ out0-pa 4) *es-title-id-lo*)
                 0)
               +ipc-einval+))
          ((= ioctl #x16)               ; ES_OPENCONTENT
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((in0-pa (ipc-vec-ptr vec-pa 0))
                     (in0-len (ipc-vec-len vec-pa 0)))
                 (declare (type u32 in0-pa in0-len))
                 (if (or (< in0-len 4) (not (ipc-ram-range-ok in0-pa 4)))
                     +ipc-einval+
                     (es-open-content (gc-read32 in0-pa))))))
          ((= ioctl #x17)               ; ES_ADDTITLECANCEL (UNVERIFIED)
           (if (= *es-add-active* 0)
               +ipc-einval+
               (progn
                 (es-clear-add-state)
                 0)))
          ((= ioctl #x18)               ; ES_GETCONSUMPTION (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa 0) 0)
               +ipc-einval+))
          ((= ioctl #x19)               ; ES_GETTMDVIEWSIZE (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn
                 (ios-es-sync-disc-title)
                 (gc-write32 out0-pa +es-tmd-view-size+)
                 0)
               +ipc-einval+))
          ((= ioctl #x1A)               ; ES_GETTMDVIEWS (UNVERIFIED)
           (if (and (> out-cnt 0) (ipc-ram-range-ok out0-pa (min out0-len +es-tmd-view-size+)))
               (progn
                 (ios-es-sync-disc-title)
                 (let* ((has-tid (and (> in-cnt 0)
                                      (>= (ipc-vec-len vec-pa 0) 8)
                                      (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8)))
                        (tid-hi (if has-tid (gc-read32 (ipc-vec-ptr vec-pa 0)) *es-title-id-hi*))
                        (tid-lo (if has-tid (gc-read32 (+ (ipc-vec-ptr vec-pa 0) 4)) *es-title-id-lo*))
                        (n (if (< out0-len +es-tmd-view-size+) out0-len +es-tmd-view-size+)))
                   (declare (type u32 tid-hi tid-lo n))
                   (dotimes (i n) (gc-write8 (+ out0-pa i) 0))
                   (when (>= out0-len #x5C)
                     (gc-write32 (+ out0-pa #x04) #x00000001)
                     (gc-write32 (+ out0-pa #x08) *es-ios-version*)
                     (gc-write32 (+ out0-pa #x0C) tid-hi)
                     (gc-write32 (+ out0-pa #x10) tid-lo)
                     (gc-write32 (+ out0-pa #x14) #x00000001)
                     (gc-write16 (+ out0-pa #x18) #x3031)
                     (gc-write16 (+ out0-pa #x58) 1))
                   (when (>= out0-len +es-tmd-view-size+)
                     (let* ((slot (if has-tid (es-find-title tid-hi tid-lo) #xFFFFFFFF))
                            (cid (if (/= slot #xFFFFFFFF) (aref *es-title-content-id* slot) 0))
                            (clen (if (and (/= slot #xFFFFFFFF) (> (aref *es-title-content-len* slot) 0))
                                      (aref *es-title-content-len* slot)
                                      +es-content-size+)))
                       (declare (type u32 slot cid clen))
                       (gc-write32 (+ out0-pa #x5C) cid)
                       (gc-write32 (+ out0-pa #x60) #x00000001)
                       (gc-write32 (+ out0-pa #x64) 0)
                       (gc-write32 (+ out0-pa #x68) clen)))
                   0))
               +ipc-einval+))
          ((= ioctl #x1B)               ; ES_DIGETTICKETVIEW (UNVERIFIED)
           (if (and (> out-cnt 0) (>= out0-len +es-tikview-size+) (ipc-ram-range-ok out0-pa +es-tikview-size+))
               (progn
                 (ios-es-sync-disc-title)
                 (es-write-tikview out0-pa *es-title-id-hi* *es-title-id-lo*)
                 0)
               +ipc-einval+))
          ((= ioctl #x1C)               ; ES_GETBOOT2VERSION
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa 4) 0)
               +ipc-einval+))
          ((= ioctl #x1D)               ; ES_GETTITLEDIR -> "/title/HHHHHHHH/LLLLLLLL/data"
           (if (and (> out-cnt 0) (>= out0-len 30) (ipc-ram-range-ok out0-pa 30))
               (progn
                 (ios-es-sync-disc-title)
                 (let* ((has-tid (and (> in-cnt 0)
                                      (>= (ipc-vec-len vec-pa 0) 8)
                                      (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8)))
                        (tid-hi (if has-tid (gc-read32 (ipc-vec-ptr vec-pa 0)) *es-title-id-hi*))
                        (tid-lo (if has-tid (gc-read32 (+ (ipc-vec-ptr vec-pa 0) 4)) *es-title-id-lo*)))
                   (declare (type u32 tid-hi tid-lo))
                   (es-write-ascii out0-pa "/title/")
                   (es-write-hex8 (+ out0-pa 7) tid-hi)
                   (gc-write8 (+ out0-pa 15) 47) ; '/'
                   (es-write-hex8 (+ out0-pa 16) tid-lo)
                   (es-write-ascii (+ out0-pa 24) "/data")
                   (gc-write8 (+ out0-pa 29) 0)
                   0))
               +ipc-einval+))
          ((= ioctl #x1E)               ; ES_GETDEVICE_CERT (UNVERIFIED)
           (if (and (> out-cnt 0) (ipc-ram-range-ok out0-pa (min out0-len +es-cert-size+)))
               (if (>= out0-len +es-cert-size+)
                   (progn
                     (dotimes (i +es-cert-size+) (gc-write8 (+ out0-pa i) 0))
                     (gc-write32 out0-pa #x00010001)
                     (es-write-ascii (+ out0-pa #x104) "Root-CA00000001-MS00000002")
                     0)
                   (progn
                     (dotimes (i out0-len) (gc-write8 (+ out0-pa i) 0))
                     0))
               +ipc-einval+))
          ((= ioctl #x1F)               ; ES_DIVERIFY (UNVERIFIED)
           (if (= in-cnt 0)
               0
               (if (< in-cnt 2)
                   +ipc-einval+
                   (let ((cpa (ipc-vec-ptr vec-pa 0))
                         (clen (ipc-vec-len vec-pa 0))
                         (tmd-pa (ipc-vec-ptr vec-pa 1))
                         (tmd-len (ipc-vec-len vec-pa 1)))
                     (declare (type u32 cpa clen tmd-pa tmd-len))
                     (if (or (and (> clen 0) (not (ipc-ram-range-ok cpa clen)))
                             (< tmd-len +es-tmd-min-size+)
                             (> tmd-len +es-tmd-size+)
                             (not (ipc-ram-range-ok tmd-pa tmd-len)))
                         +ipc-einval+
                         (let ((tid-hi (gc-read32 (wrap 32 (+ tmd-pa #x18C))))
                               (tid-lo (gc-read32 (wrap 32 (+ tmd-pa #x190)))))
                           (declare (type u32 tid-hi tid-lo))
                           (setq *es-title-id-hi* tid-hi
                                 *es-title-id-lo* tid-lo)
                           (dotimes (i +es-tmd-size+) (setf (aref *es-tmd* i) 0))
                           (dotimes (i tmd-len) (setf (aref *es-tmd* i) (gc-read8 (+ tmd-pa i))))
                           (ios-fs-ensure-title-dirs tid-hi tid-lo)
                           0))))))
          ((= ioctl #x20)               ; ES_GETTITLEID
           (if (and (> out-cnt 0) (>= out0-len 8) (ipc-ram-range-ok out0-pa 8))
               (progn
                 (ios-es-sync-disc-title)
                 (gc-write32 out0-pa (if (= *wii-part-open* 1) *wii-title-id-hi* *es-title-id-hi*))
                 (gc-write32 (wrap 32 (+ out0-pa 4)) (if (= *wii-part-open* 1) *wii-title-id-lo* *es-title-id-lo*))
                 0)
               +ipc-einval+))
          ((= ioctl #x21)               ; ES_SETUID (UNVERIFIED)
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((upa (ipc-vec-ptr vec-pa 0))
                     (ulen (ipc-vec-len vec-pa 0)))
                 (declare (type u32 upa ulen))
                 (if (or (< ulen 8) (not (ipc-ram-range-ok upa 8)))
                     +ipc-einval+
                     (let ((tid-hi (gc-read32 upa))
                           (tid-lo (gc-read32 (wrap 32 (+ upa 4)))))
                       (declare (type u32 tid-hi tid-lo))
                       (setq *es-title-id-hi* tid-hi
                             *es-title-id-lo* tid-lo)
                       (ios-fs-ensure-title-dirs tid-hi tid-lo)
                       0)))))
          ((= ioctl #x22)               ; ES_DELETETITLE (UNVERIFIED)
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((tpa (ipc-vec-ptr vec-pa 0))
                     (tlen (ipc-vec-len vec-pa 0)))
                 (declare (type u32 tpa tlen))
                 (if (or (< tlen 8) (not (ipc-ram-range-ok tpa 8)))
                     +ipc-einval+
                     (let ((slot (es-find-title (gc-read32 tpa)
                                                (gc-read32 (wrap 32 (+ tpa 4))))))
                       (declare (type u32 slot))
                       (if (= slot #xFFFFFFFF)
                           +ipc-enoent+
                           (let ((tmd-base (* slot +es-tmd-size+))
                                 (c-base (* slot +es-content-size+)))
                             (declare (type u32 tmd-base c-base))
                             (es-close-title-cfds slot)
                             (dotimes (i +es-tmd-size+)
                               (setf (aref *es-title-tmd* (+ tmd-base i)) 0))
                             (dotimes (i +es-content-size+)
                               (setf (aref *es-title-content* (+ c-base i)) 0))
                             (setf (aref *es-title-used* slot) 0
                                   (aref *es-title-has-tik* slot) 0
                                   (aref *es-title-hi* slot) 0
                                   (aref *es-title-lo* slot) 0
                                   (aref *es-title-tmd-len* slot) 0
                                   (aref *es-title-content-id* slot) 0
                                   (aref *es-title-content-len* slot) 0)
                             0)))))))
          ((= ioctl #x23)               ; ES_SEEKCONTENT
           (if (< in-cnt 3)
               +ipc-einval+
               (let ((p0 (ipc-vec-ptr vec-pa 0))
                     (l0 (ipc-vec-len vec-pa 0))
                     (p1 (ipc-vec-ptr vec-pa 1))
                     (l1 (ipc-vec-len vec-pa 1))
                     (p2 (ipc-vec-ptr vec-pa 2))
                     (l2 (ipc-vec-len vec-pa 2)))
                 (declare (type u32 p0 l0 p1 l1 p2 l2))
                 (if (or (< l0 4) (not (ipc-ram-range-ok p0 4))
                         (< l1 4) (not (ipc-ram-range-ok p1 4))
                         (< l2 4) (not (ipc-ram-range-ok p2 4)))
                     +ipc-einval+
                     (es-seek-content (gc-read32 p0) (gc-read32 p1) (gc-read32 p2))))))
          ((= ioctl #x24)               ; ES_DELETETITLECONTENT (UNVERIFIED)
           (if (< in-cnt 1)
               +ipc-einval+
               (let ((tpa (ipc-vec-ptr vec-pa 0))
                     (tlen (ipc-vec-len vec-pa 0)))
                 (declare (type u32 tpa tlen))
                 (if (or (< tlen 8) (not (ipc-ram-range-ok tpa 8)))
                     +ipc-einval+
                     (let ((slot (es-find-title (gc-read32 tpa)
                                                (gc-read32 (wrap 32 (+ tpa 4))))))
                       (declare (type u32 slot))
                       (if (= slot #xFFFFFFFF)
                           +ipc-enoent+
                           (let ((c-base (* slot +es-content-size+)))
                             (declare (type u32 c-base))
                             (es-close-title-cfds slot)
                             (dotimes (i +es-content-size+)
                               (setf (aref *es-title-content* (+ c-base i)) 0))
                             (setf (aref *es-title-content-len* slot) 0)
                             0)))))))
          ((= ioctl #x28)               ; ES_ENCRYPT (UNVERIFIED)
           (es-crypt-ioctlv 1 in-cnt out-cnt vec-pa))
          ((= ioctl #x29)               ; ES_DECRYPT (UNVERIFIED)
           (es-crypt-ioctlv 0 in-cnt out-cnt vec-pa))
          ((= ioctl #x2B)               ; ES_IDENTIFY (UNVERIFIED; #x20 kept for ES_GETTITLEID)
           (if (< in-cnt 2)
               +ipc-einval+
               (let ((cpa (ipc-vec-ptr vec-pa 0))
                     (clen (ipc-vec-len vec-pa 0))
                     (tmd-pa (ipc-vec-ptr vec-pa 1))
                     (tmd-len (ipc-vec-len vec-pa 1)))
                 (declare (type u32 cpa clen tmd-pa tmd-len))
                 (if (or (and (> clen 0) (not (ipc-ram-range-ok cpa clen)))
                         (< tmd-len +es-tmd-min-size+)
                         (> tmd-len +es-tmd-size+)
                         (not (ipc-ram-range-ok tmd-pa tmd-len)))
                     +ipc-einval+
                     (let ((tid-hi (gc-read32 (wrap 32 (+ tmd-pa #x18C))))
                           (tid-lo (gc-read32 (wrap 32 (+ tmd-pa #x190)))))
                       (declare (type u32 tid-hi tid-lo))
                       (setq *es-title-id-hi* tid-hi
                             *es-title-id-lo* tid-lo)
                       (dotimes (i +es-tmd-size+) (setf (aref *es-tmd* i) 0))
                       (dotimes (i tmd-len) (setf (aref *es-tmd* i) (gc-read8 (+ tmd-pa i))))
                       (ios-fs-ensure-title-dirs tid-hi tid-lo)
                       0)))))
          ((= ioctl #x2C)               ; ES_GETSTOREDTMDSIZE
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (if (and (> in-cnt 0)
                        (>= (ipc-vec-len vec-pa 0) 8)
                        (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8))
                   (let* ((tid-hi (gc-read32 (ipc-vec-ptr vec-pa 0)))
                          (tid-lo (gc-read32 (wrap 32 (+ (ipc-vec-ptr vec-pa 0) 4))))
                          (slot (es-find-title tid-hi tid-lo)))
                     (declare (type u32 tid-hi tid-lo slot))
                     (if (= slot #xFFFFFFFF)
                         (if (or (> (es-installed-title-count) 0)
                                 (/= (es-find-ticket tid-hi tid-lo) #xFFFFFFFF))
                             +ipc-enoent+
                             (progn
                               (ios-es-sync-disc-title)
                               (gc-write32 out0-pa +es-tmd-size+)
                               0))
                         (if (= (aref *es-title-tmd-len* slot) 0)
                             +ipc-enoent+
                             (progn
                               (gc-write32 out0-pa (aref *es-title-tmd-len* slot))
                               0))))
                   (progn
                     (ios-es-sync-disc-title)
                     (gc-write32 out0-pa +es-tmd-size+)
                     0))
               +ipc-einval+))
          ((= ioctl #x2D)               ; ES_GETSTOREDTMD
           (if (and (> out-cnt 0) (ipc-ram-range-ok out0-pa out0-len))
               (if (and (> in-cnt 0)
                        (>= (ipc-vec-len vec-pa 0) 8)
                        (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) 8))
                   (let* ((tid-hi (gc-read32 (ipc-vec-ptr vec-pa 0)))
                          (tid-lo (gc-read32 (wrap 32 (+ (ipc-vec-ptr vec-pa 0) 4))))
                          (slot (es-find-title tid-hi tid-lo)))
                     (declare (type u32 tid-hi tid-lo slot))
                     (if (= slot #xFFFFFFFF)
                         (if (or (> (es-installed-title-count) 0)
                                 (/= (es-find-ticket tid-hi tid-lo) #xFFFFFFFF))
                             +ipc-enoent+
                             (if (>= out0-len +es-tmd-size+)
                                 (progn
                                   (ios-es-sync-disc-title)
                                   (dotimes (i +es-tmd-size+)
                                     (gc-write8 (+ out0-pa i) (aref *es-tmd* i)))
                                   0)
                                 +ipc-einval+))
                         (let ((tlen (aref *es-title-tmd-len* slot))
                               (tbase (* slot +es-tmd-size+)))
                           (declare (type u32 tlen tbase))
                           (cond ((= tlen 0) +ipc-enoent+)
                                 ((< out0-len tlen) +ipc-einval+)
                                 (t
                                  (dotimes (i tlen)
                                    (gc-write8 (+ out0-pa i) (aref *es-title-tmd* (+ tbase i))))
                                  0)))))
                   (if (>= out0-len +es-tmd-size+)
                       (progn
                         (ios-es-sync-disc-title)
                         (dotimes (i +es-tmd-size+)
                           (gc-write8 (+ out0-pa i) (aref *es-tmd* i)))
                         0)
                       +ipc-einval+))
               +ipc-einval+))
          ((= ioctl #x2E)               ; ES_GETSHAREDCONTENTCNT
           (if (and (> out-cnt 0) (>= out0-len 4) (ipc-ram-range-ok out0-pa 4))
               (progn (gc-write32 out0-pa (es-shared-count)) 0)
               +ipc-einval+))
          ((= ioctl #x2F)               ; ES_GETSHAREDCONTENTS
           (if (and (> out-cnt 0) (ipc-ram-range-ok out0-pa out0-len))
               (let ((w 0)
                     (cap (truncate out0-len +es-shared-hash-size+)))
                 (declare (type u32 w cap))
                 (dotimes (i +es-max-shared+)
                   (when (and (/= (aref *es-shared-used* i) 0) (< w cap))
                     (let ((src-base (* i +es-shared-hash-size+))
                           (dst-base (wrap 32 (+ out0-pa (* w +es-shared-hash-size+)))))
                       (declare (type u32 src-base dst-base))
                       (dotimes (j +es-shared-hash-size+)
                         (gc-write8 (wrap 32 (+ dst-base j))
                                    (aref *es-shared-hash* (+ src-base j))))
                       (setq w (+ w 1)))))
                 0)
               +ipc-einval+))
          ((= ioctl #x30)               ; ES_SIGN (UNVERIFIED)
           (if (or (< in-cnt 1) (< out-cnt 2))
               +ipc-einval+
               (let* ((d-pa (ipc-vec-ptr vec-pa 0))
                      (d-len (ipc-vec-len vec-pa 0))
                      (sig-pa (ipc-vec-ptr vec-pa in-cnt))
                      (sig-len (ipc-vec-len vec-pa in-cnt))
                      (cert-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                      (cert-len (ipc-vec-len vec-pa (+ in-cnt 1))))
                 (declare (type u32 d-pa d-len sig-pa sig-len cert-pa cert-len))
                 (if (or (and (> d-len 0) (not (ipc-ram-range-ok d-pa d-len)))
                         (< sig-len +es-sig-size+) (not (ipc-ram-range-ok sig-pa +es-sig-size+))
                         (< cert-len +es-cert-size+) (not (ipc-ram-range-ok cert-pa +es-cert-size+)))
                     +ipc-einval+
                     (let ((h0 (es-sig-hash d-pa d-len *es-device-id*))
                           (h1 (es-sig-hash d-pa d-len (logxor *es-device-id* #x5A3C96E1))))
                       (declare (type u32 h0 h1))
                       (dotimes (i +es-sig-size+) (gc-write8 (wrap 32 (+ sig-pa i)) 0))
                       (gc-write32 sig-pa h0)
                       (gc-write32 (wrap 32 (+ sig-pa 4)) h1)
                       (gc-write32 (wrap 32 (+ sig-pa 8)) d-len)
                       (gc-write32 (wrap 32 (+ sig-pa 12)) *es-device-id*)
                       (dotimes (i +es-cert-size+) (gc-write8 (wrap 32 (+ cert-pa i)) 0))
                       (gc-write32 cert-pa #x00010002)
                       (es-write-ascii (wrap 32 (+ cert-pa #x104)) "Root-CA00000001-MS00000002")
                       0)))))
          ((= ioctl #x31)               ; ES_VERIFY_SIGN (UNVERIFIED)
           (if (< in-cnt 3)
               +ipc-einval+
               (let ((d-pa (ipc-vec-ptr vec-pa 0))
                     (d-len (ipc-vec-len vec-pa 0))
                     (sig-pa (ipc-vec-ptr vec-pa 1))
                     (sig-len (ipc-vec-len vec-pa 1))
                     (cert-pa (ipc-vec-ptr vec-pa 2))
                     (cert-len (ipc-vec-len vec-pa 2)))
                 (declare (type u32 d-pa d-len sig-pa sig-len cert-pa cert-len))
                 (if (or (and (> d-len 0) (not (ipc-ram-range-ok d-pa d-len)))
                         (< sig-len +es-sig-size+) (not (ipc-ram-range-ok sig-pa +es-sig-size+))
                         (< cert-len +es-cert-size+) (not (ipc-ram-range-ok cert-pa +es-cert-size+)))
                     +ipc-einval+
                     (let ((h0 (es-sig-hash d-pa d-len *es-device-id*))
                           (h1 (es-sig-hash d-pa d-len (logxor *es-device-id* #x5A3C96E1))))
                       (declare (type u32 h0 h1))
                       (if (and (= (gc-read32 sig-pa) h0)
                                (= (gc-read32 (wrap 32 (+ sig-pa 4))) h1)
                                (= (gc-read32 (wrap 32 (+ sig-pa 8))) d-len)
                                (= (gc-read32 (wrap 32 (+ sig-pa 12))) *es-device-id*))
                           0
                           +ipc-einval+))))))
          ((= ioctl #x34)               ; ES_CHECKHASSHAREDCONTENT (UNVERIFIED)
           (if (or (< in-cnt 1)
                   (< (ipc-vec-len vec-pa 0) +es-shared-hash-size+)
                   (not (ipc-ram-range-ok (ipc-vec-ptr vec-pa 0) +es-shared-hash-size+)))
               +ipc-einval+
               (if (/= (es-find-shared-hash (ipc-vec-ptr vec-pa 0)) #xFFFFFFFF) 1 0)))
          (t +ipc-einval+)))))
