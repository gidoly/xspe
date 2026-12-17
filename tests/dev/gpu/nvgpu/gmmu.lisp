;; The GPU's page tables (src/dev/gpu/nvgpu/mmu.lisp on src/core/pt.lisp), in the build's form: maxwell_gmmu has no
;; build model (the fine form, as mle), maxwell_gmmu_hle loads hlebuild.lisp (the sparse form, as hle). In the fine
;; form the PDE and PTE words are checked against the words nouveau writes for the same map ([NOUVEAU-VMM]:
;; gf100_vmm_valid and gf100_vmm_pgt_pte write a PTE as (addr >> 8) | 1 | priv << 1 | ro << 2 | vol << 32 |
;; aper << 33 | kind << 36, gf100_vmm_aper gives 3 for memory not coherent; gf100_vmm_pgd_pde writes a PDE's big
;; table as aper | addr >> 8 and its small table as aper << 32 | addr << 24), not against the kit's own output.

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)
(defun check (what got want)
  (format t "~A ~A: ~A~@[ (want ~A)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))
(defparameter *fine* (eq (pt-form gmmu) :fine))
(format t "the form: ~A~%" (pt-form gmmu))

(defun nouveau-pte (addr kind) (logior (ash addr -8) 1 (ash 3 33) (ash kind 36)))
(defun nouveau-pde-small (addr) (logior (ash 3 32) (ash addr 24)))
(defun nouveau-pde-big (addr) (logior 3 (ash addr -8)))
(defun root (i) (aref *gmmu-pt-root* i))

(maxwell-reset)
(check "the layout after a reset: 64 KiB big pages" (pt-layout gmmu) 0)
(check "ALLOC_AS_EX with 128 KiB, nothing mapped" (list (gmmu-set-big-page 17) (pt-layout gmmu)) '(1 1))

;;; small pages: three at 0x100000 (the first PDE, its small table the arena's first), one at 0x8000000 (the second
;;; PDE of 128 MiB, the arena's second small table, at 256 KiB)
(gmmu-map #x100000 #x2000000 #x3000 #xFE)
(gmmu-map #x8000000 #x2400000 #x1000 0)
(check "translations" (list (gmmu-translate #x101234) (gmmu-translate #x8000FFC)) '(#x2001234 #x2400FFC))
(check "the kinds" (list (gmmu-kind #x102000) (gmmu-kind #x8000000) (gmmu-kind #x103000)) '(#xFE 0 0))
(when *fine*
  (check "the PTE of 0x101000, as nouveau writes it" (pt-entry gmmu #x101000) (nouveau-pte #x2001000 #xFE))
  (check "the PDEs: small tables at 0 and 256 KiB" (list (root 0) (root 1))
         (list (nouveau-pde-small 0) (nouveau-pde-small #x40000))))

;;; a big page of 128 KiB in the first PDE: its big table beside the small one
(pt-map gmmu #x200000 #x3000000 #x20000 :page :big :attrs ((kind #xDB)))
(check "in the big page" (list (gmmu-translate #x21FFFC) (gmmu-kind #x210000)) '(#x301FFFC #xDB))
(when *fine*
  (check "its PTE, as nouveau writes it" (pt-entry gmmu #x200000) (nouveau-pte #x3000000 #xDB))
  (check "the first PDE: both tables" (root 0) (logior (nouveau-pde-small 0) (nouveau-pde-big 0))))

;;; a read-only page: the fine form refuses the write (counted, said once), the sparse form takes it
(wmem-write 32 #x2000010 #x11111111)
(pt-protect gmmu #x100000 #x1000 :perms ((read-only 1)))
(mx-write32 #x100010 #x22222222)
(check "a write to a read-only page" (list (wmem-read 32 #x2000010) *mx-unmapped*)
       (if *fine* '(#x11111111 1) '(#x22222222 0)))
(check "a read of it" (mx-read32 #x100010) (if *fine* #x11111111 #x22222222))
(check "a read where nothing is mapped" (list (mx-read32 #x500000000) *mx-unmapped*) (list 0 (if *fine* 2 1)))

;;; a span: the three contiguous pages, then the break at 0x103000
(check "the span from 0x100800" (list (ldb (byte 64 64) (pt-span gmmu #x100800 #x100000 +pt-read+))
                                      (ldb (byte 64 0) (pt-span gmmu #x100800 #x100000 +pt-read+)))
       '(#x2800 #x2000800))
(check "a span in the big page" (ldb (byte 64 64) (pt-span gmmu #x210000 #x100000 +pt-read+)) #x10000)

;;; ALLOC_AS_EX with 64 KiB: refused while pages are mapped; on an empty table the PDE covers 64 MiB
(check "a big page size while mapped" (list (gmmu-set-big-page 16) (pt-layout gmmu)) '(0 1))
(gmmu-reset)
(check "the layout after a reset" (pt-layout gmmu) 0)
(gmmu-map #x4000000 #x2800000 #x1000 0)
(pt-map gmmu #x4010000 #x2900000 #x10000 :page :big)
(check "64 KiB layout translations" (list (gmmu-translate #x4000004) (gmmu-translate #x401FFFC)) '(#x2800004 #x290FFFC))
(when *fine*
  (check "0x4000000 is in the second PDE of 64 MiB" (list (root 0) (root 1))
         (list 0 (logior (nouveau-pde-small 0) (nouveau-pde-big 0))))
  (check "its big PTE" (pt-entry gmmu #x4010000) (nouveau-pte #x2900000 0)))

;;; the bounds (params.lisp): 24 GiB mapped at one time, so 192 small tables of 128 MiB (the fine form, 128 KiB
;;; pages) or 1536 chunks of 16 MiB (the sparse form); a map past them is refused, counted, said once; unmapping
;;; returns those tables/chunks for fresh addresses.
(gmmu-reset)
(gmmu-set-big-page 17)
(defparameter *gmmu-chunks* (ash +gmmu-cover+ -24))
(defparameter *gmmu-fine-slots* (ash +gmmu-cover+ -27))
(defparameter *mapped* (loop for i below (+ *gmmu-chunks* 88) count (= (gmmu-map (* i #x8000000) (* i #x1000) #x1000 0) 1)))
(check "maps of one page 128 MiB apart" (list *mapped* (pt-full-count gmmu))
       (if *fine* (list *gmmu-fine-slots* (- (+ *gmmu-chunks* 88) *gmmu-fine-slots*)) (list *gmmu-chunks* 88)))
(loop for i below *mapped* do (gmmu-unmap (* i #x8000000) #x1000 0 0))
(defparameter *remapped*
  (loop for i from *mapped* below (* 2 *mapped*) count (= (gmmu-map (* i #x8000000) (* i #x1000) #x1000 0) 1)))
(check "reclaim after unmap at fresh addresses" (list *remapped* (pt-full-count gmmu))
       (list *mapped* (if *fine* (- (+ *gmmu-chunks* 88) *gmmu-fine-slots*) 88)))
(gmmu-reset)
(check "after a reset" (list (gmmu-translate 0) (pt-full-count gmmu)) '(0 0))
