;; Multi-threaded concurrent :sparse L1 software TLB tear-freedom test (src/core/pt.lisp).
;; Four host threads concurrently probe two 64-page ranges that collide on every TLB slot:
;;   set A: VA 0x000000000 + p*4K -> PA 0x01000000 + p*4K, kind 11
;;   set B: VA 0x204000000 + p*4K -> PA 0x02000000 + p*4K, kind 22
;; Because key #x204000 has hi=#x81 and (#x81 ^ (#x81<<7) ^ (#x81>>7)) & #x3FFF == 0,
;; every page p in 0..63 maps to the exact same slot in the packed 16384-entry XOR-shift TLB
;; auto-derived for 40-bit VA formats.
;; With a 2-word (TLB-KEY + TLB-VAL) TLB this fails with hundreds of thousands of torn reads;
;; with the single-word packed atomic TLB, torn reads must be 0.
(in-package :core)

(defhost host-pt-mt-run ((n u32)) nil
  (dotimes (i n) (pt-mt-worker i))
  nil)

(defptentry mt-pde
  (ps 0 0 :present :page :small) (pb 1 1 :present :page :big)
  (nb 31 8 :next :page :big :shift 4) (ns 63 40 :next :page :small :shift 4))
(defptentry mt-pte
  (v 0 0 :present) (kind 15 8 :attr) (addr 43 16 :target :shift 12))
(defptfmt mt-gmmu
  :va-bits 40 :entry-bytes 8 :page-sizes ((:small 12) (:big 16))
  :levels ((:pd :entry mt-pde :index (39 26))
           (:pt :entry mt-pte :index ((:small 25 12) (:big 25 16))))
  :sparse-attrs (kind))

(defun mt-miss (va access)
  (declare (type u64 va) (type u8 access) (ignore va access))
  #xDEAD)

(defpt mtt :format mt-gmmu :storage (:arena) :bounds (:cover #x4000000 :leaf-bits 12) :form :sparse
  :miss mt-miss :target (:wide 39))

(declaim (type (simple-array u64 (8)) *mt-errs*))
(defparameter *mt-errs* (make-array 8 :element-type 'u64 :initial-element 0))

(define-entry pt-mt-worker "pt_mt_worker" (tid)
  (declare (type u32 tid))
  (let ((errs 0)
        (base-va (if (= (logand tid 1) 0) #x000000000 #x204000000))
        (base-pa (if (= (logand tid 1) 0) #x01000000 #x02000000))
        (want-kind (if (= (logand tid 1) 0) 11 22)))
    (declare (type u64 errs base-va base-pa) (type u32 want-kind))
    (dotimes (i 500000)
      (let* ((p (logand i 63))
             (va (logior (+ base-va (ash p 12)) #x123))
             (want-pa (logior (+ base-pa (ash p 12)) #x123))
             (got (pt-translate mtt va +pt-read+))
             (sp (pt-span mtt va 1 +pt-read+))
             (gk (pt-field mtt (pt-entry mtt va) 'kind)))
        (declare (type u64 p va want-pa got) (type u128 sp) (type u32 gk))
        (when (/= got want-pa)
          (setq errs (+ errs 1)))
        (when (or (/= (ldb (byte 64 0) sp) want-pa) (/= (ldb (byte 64 64) sp) 1))
          (setq errs (+ errs 1)))
        (when (/= gk want-kind)
          (setq errs (+ errs 1)))))
    (setf (aref *mt-errs* tid) errs))
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (pt-reset mtt)
  (pt-map mtt #x000000000 #x01000000 #x40000 :attrs ((kind 11)))
  (pt-map mtt #x204000000 #x02000000 #x40000 :attrs ((kind 22)))
  (host-pt-mt-run 4)
  (let ((tot (+ (aref *mt-errs* 0) (aref *mt-errs* 1) (aref *mt-errs* 2) (aref *mt-errs* 3))))
    (declare (type u64 tot))
    (host-write-string (if (= tot 0) "ok " "FAIL "))
    (host-write-string "mt torn reads: ")
    (host-write-udec tot)
    (host-newline)))

#-ctil (main)
