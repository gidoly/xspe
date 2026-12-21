;; Sparse page table inline 64-entry direct-mapped L1 software TLB coherence test (src/core/pt.lisp).
;; Covers TLB miss/fill/hit, direct-mapped slot collision, single-page PUT/DROP, range MAP/PROTECT/UNMAP,
;; RESET, and bus-backed single-page and full INVALIDATE.
(in-package :core)

(defptentry tlb-pde
  (ps 0 0 :present :page :small) (pb 1 1 :present :page :big)
  (nb 31 8 :next :page :big :shift 4) (ns 63 40 :next :page :small :shift 4))
(defptentry tlb-pte
  (v 0 0 :present) (kind 15 8 :attr) (addr 47 16 :target :shift 12))
(defptfmt tlb-toy
  :va-bits 24 :entry-bytes 8 :page-sizes ((:small 12) (:big 16))
  :levels ((:pd :entry tlb-pde :index (23 20)) (:pt :entry tlb-pte :index ((:small 19 12) (:big 19 16))))
  :sparse-attrs (kind))

(defptentry tlb-bpde
  (p 0 0 :present) (frame 31 12 :next :shift 12))
(defptentry tlb-bpte
  (p 0 0 :present) (frame 31 12 :target :shift 12))
(defptfmt tlb-bus
  :va-bits 32 :entry-bytes 4 :page-sizes ((:small 12)) :faults :recoverable
  :levels ((:pd :entry tlb-bpde :index (31 22)) (:pt :entry tlb-bpte :index (21 12))))

(defun tlb-miss (va access)
  (declare (type u64 va) (type u8 access) (ignore va access))
  #xBEEF)
(defun tlb-fault (va access level reason)
  (declare (type u64 va) (type u8 access level reason) (ignore va access level reason))
  0)
(defun tlbp-read32 (a) (declare (type u32 a)) (mem-read 32 a :le))
(defun tlbp-write32 (a v) (declare (type u32 a v)) (mem-write 32 a v :le))

(defpt tlbs :format tlb-toy :storage (:arena) :bounds (:cover #x200000 :leaf-bits 4) :form :sparse
  :miss tlb-miss :target (:wide 39))
(defpt tlbb :format tlb-bus :storage (:bus tlbp 32) :root #x10000 :form :sparse
  :bounds (:cover #x1000000 :leaf-bits 8) :fault tlb-fault :target (:flat))

(defun chk (what got want)
  (declare (type u64 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-hex got 8)
  (unless (= got want) (host-write-string " want ") (host-write-hex want 8))
  (host-newline))

(defun tlb-count-nonempty-s ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i 64)
      (when (/= (aref *tlbs-pt-tlb-key* i) 0) (setq n (+ n 1))))
    n))

(defun tlb-count-nonempty-b ()
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i 64)
      (when (/= (aref *tlbb-pt-tlb-key* i) 0) (setq n (+ n 1))))
    n))

(defun build-bus-tables ()
  (dotimes (i 2048) (mem-write 32 (+ #x10000 (* i 4)) 0 :le))
  (mem-write 32 #x10000 #x11001 :le)
  (mem-write 32 (+ #x11000 (* 4 #x20)) #x80001 :le)
  (mem-write 32 (+ #x11000 (* 4 #x21)) #x81001 :le)
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (pt-reset tlbs)
  (chk "initial tlb empty" (tlb-count-nonempty-s) 0)
  ;; miss -> populate -> hit
  (chk "map page" (pt-map tlbs #x100000 #x2000000 #x1000 :attrs ((kind 7))) 1)
  (chk "tlb empty before lookup" (aref *tlbs-pt-tlb-key* 0) 0)
  (chk "miss populates tlb" (pt-translate tlbs #x100123 +pt-read+) #x2000123)
  (chk "tlb key populated" (aref *tlbs-pt-tlb-key* 0) #x101)
  (chk "tlb hit same page" (pt-translate tlbs #x100456 +pt-read+) #x2000456)
  (chk "tlb hit kind" (pt-field tlbs (pt-entry tlbs #x100789) 'kind) 7)
  ;; direct-mapped collision on slot 0 (keys 0x100 and 0x140 both hash to 0)
  (chk "map colliding page" (pt-map tlbs #x140000 #x3000000 #x1000 :attrs ((kind 9))) 1)
  (chk "map flushed tlb" (tlb-count-nonempty-s) 0)
  (chk "lookup page A" (pt-translate tlbs #x100010 +pt-read+) #x2000010)
  (chk "lookup colliding page B" (pt-translate tlbs #x140020 +pt-read+) #x3000020)
  (chk "slot 0 holds B" (aref *tlbs-pt-tlb-key* 0) #x141)
  (chk "refill page A" (pt-translate tlbs #x100030 +pt-read+) #x2000030)
  (chk "slot 0 holds A" (aref *tlbs-pt-tlb-key* 0) #x101)
  ;; single-page PUT and DROP coherence
  (let ((c (tlbs-pt-chunk #x100 0)))
    (declare (type u32 c))
    (tlbs-pt-put c #x100 (logior 1 #x4000000 (ash 5 56)))
    (chk "put cleared slot 0" (aref *tlbs-pt-tlb-key* 0) 0)
    (chk "after put translate" (pt-translate tlbs #x100040 +pt-read+) #x4000040)
    (chk "after put kind" (pt-field tlbs (pt-entry tlbs #x100040) 'kind) 5)
    (tlbs-pt-drop c #x100)
    (chk "drop cleared slot 0" (aref *tlbs-pt-tlb-key* 0) 0)
    (chk "after drop miss" (pt-translate tlbs #x100040 +pt-read+) #xBEEF))
  ;; PROTECT and UNMAP coherence
  (chk "remap page" (pt-map tlbs #x100000 #x5000000 #x1000 :attrs ((kind 2))) 1)
  (chk "warm before protect" (pt-field tlbs (pt-entry tlbs #x100000) 'kind) 2)
  (pt-protect tlbs #x100000 #x1000 :attrs ((kind 11)))
  (chk "protect flushed tlb" (tlb-count-nonempty-s) 0)
  (chk "after protect kind" (pt-field tlbs (pt-entry tlbs #x100000) 'kind) 11)
  (pt-unmap tlbs #x100000 #x1000)
  (chk "unmap flushed tlb" (tlb-count-nonempty-s) 0)
  (chk "after unmap miss" (pt-translate tlbs #x100000 +pt-read+) #xBEEF)
  ;; RESET coherence
  (chk "map 2 pages" (pt-map tlbs #x101000 #x6000000 #x2000) 1)
  (chk "warm page 1" (pt-translate tlbs #x101000 +pt-read+) #x6000000)
  (chk "warm page 2" (pt-translate tlbs #x102000 +pt-read+) #x6001000)
  (chk "tlb has 2 entries" (tlb-count-nonempty-s) 2)
  (pt-reset tlbs)
  (chk "reset flushed tlb" (tlb-count-nonempty-s) 0)
  (chk "after reset miss" (pt-translate tlbs #x101000 +pt-read+) #xBEEF)
  ;; bus-backed sparse table INVALIDATE (single-page and full)
  (build-bus-tables)
  (chk "bus fill page 0x20" (pt-translate tlbb #x20010 +pt-read+) #x80010)
  (chk "bus warm tlb 0x20" (pt-translate tlbb #x20020 +pt-read+) #x80020)
  (chk "bus tlb slot 32" (aref *tlbb-pt-tlb-key* 32) #x21)
  (mem-write 32 (+ #x11000 (* 4 #x20)) #x90001 :le)
  (chk "bus cached before inv" (pt-translate tlbb #x20030 +pt-read+) #x80030)
  (pt-invalidate tlbb #x20000)
  (chk "bus single inv cleared slot" (aref *tlbb-pt-tlb-key* 32) 0)
  (chk "bus after single inv" (pt-translate tlbb #x20030 +pt-read+) #x90030)
  (chk "bus fill page 0x21" (pt-translate tlbb #x21000 +pt-read+) #x81000)
  (chk "bus warm tlb 0x21" (pt-translate tlbb #x21004 +pt-read+) #x81004)
  (chk "bus tlb slot 33" (aref *tlbb-pt-tlb-key* 33) #x22)
  (mem-write 32 (+ #x11000 (* 4 #x21)) #x91001 :le)
  (pt-invalidate tlbb)
  (chk "bus full inv flushed tlb" (tlb-count-nonempty-b) 0)
  (chk "bus after full inv" (pt-translate tlbb #x21004 +pt-read+) #x91004))

#-ctil (main)
