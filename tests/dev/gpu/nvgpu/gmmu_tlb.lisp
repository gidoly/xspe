;;;; gmmu_tlb.lisp - verify GMMU 4 KiB direct-mapped TLB caching, invalidation on mutators, and gen wrap.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defun assert-eq (what got want)
  (unless (equal got want)
    (error "gmmu_tlb FAIL ~A: got ~S want ~S" what got want)))

(maxwell-reset)

;; 1. Map -> translate (miss fills TLB) -> same-page translate (hit)
(assert-eq "map initial" (gmmu-map #x100000 #x2000000 #x2000 0) 1)
(assert-eq "translate miss page 0" (gmmu-translate #x100123) #x2000123)
(let ((idx (logand (ash #x100000 -12) +gmmu-tlb-mask+)))
  (assert-eq "tlb gen filled" (aref *gmmu-tlb-gen* idx) *gmmu-tlb-cur-gen*)
  (assert-eq "tlb vpn filled" (aref *gmmu-tlb-vpn* idx) #x100)
  (assert-eq "tlb pfn filled" (aref *gmmu-tlb-pfn* idx) #x2000000))
(assert-eq "translate hit same page" (gmmu-translate #x100456) #x2000456)
(assert-eq "translate second page" (gmmu-translate #x101ABC) #x2001ABC)

;; 2. Unmapped address must NOT be cached
(assert-eq "unmapped translate" (gmmu-translate #x300020) 0)
(let ((idx (logand (ash #x300000 -12) +gmmu-tlb-mask+)))
  (assert-eq "unmapped not cached"
             (and (= (aref *gmmu-tlb-gen* idx) *gmmu-tlb-cur-gen*)
                  (= (aref *gmmu-tlb-vpn* idx) #x300))
             nil))
(assert-eq "map previously unmapped" (gmmu-map #x300000 #x4000000 #x1000 0) 1)
(assert-eq "translate newly mapped" (gmmu-translate #x300020) #x4000020)

;; 3. Remap invalidates TLB and returns new physical address
(let ((gen0 *gmmu-tlb-cur-gen*))
  (assert-eq "remap page 0" (gmmu-map #x100000 #x5000000 #x1000 0) 1)
  (assert-eq "remap bumped gen" (/= *gmmu-tlb-cur-gen* gen0) t)
  (assert-eq "translate after remap" (gmmu-translate #x100123) #x5000123))

;; 4. Unmap invalidates TLB (both own=0 and own=1)
(let ((gen0 *gmmu-tlb-cur-gen*))
  (gmmu-unmap #x100000 #x1000 0 0)
  (assert-eq "unmap bumped gen" (/= *gmmu-tlb-cur-gen* gen0) t)
  (assert-eq "translate after unmap" (gmmu-translate #x100123) 0))

(assert-eq "remap for own=1 unmap" (gmmu-map #x100000 #x6000000 #x1000 0) 1)
(assert-eq "translate before own=1 unmap" (gmmu-translate #x100008) #x6000008)
(gmmu-unmap #x100000 #x1000 1 #x6000000)
(assert-eq "translate after own=1 unmap" (gmmu-translate #x100008) 0)

;; 5. Direct-mapped index collision (same slot, different VPNs)
(let ((gva-a #x200000)
      (gva-b (+ #x200000 (* +gmmu-tlb-size+ #x1000))))
  (assert-eq "map collision A" (gmmu-map gva-a #x7000000 #x1000 0) 1)
  (assert-eq "map collision B" (gmmu-map gva-b #x8000000 #x1000 0) 1)
  (assert-eq "translate A" (gmmu-translate (+ gva-a #x004)) #x7000004)
  (assert-eq "translate B evicts A" (gmmu-translate (+ gva-b #x004)) #x8000004)
  (assert-eq "translate A refills" (gmmu-translate (+ gva-a #x008)) #x7000008))

;; 6. Mutators gmmu-set-kind, gmmu-reset, gmmu-set-big-page invalidate TLB
(let ((gen0 *gmmu-tlb-cur-gen*))
  (gmmu-set-kind #x200000 #x1000 #xFE)
  (assert-eq "set-kind bumped gen" (/= *gmmu-tlb-cur-gen* gen0) t))
(let ((gen0 *gmmu-tlb-cur-gen*))
  (gmmu-reset)
  (assert-eq "reset bumped gen" (/= *gmmu-tlb-cur-gen* gen0) t)
  (assert-eq "translate after reset" (gmmu-translate #x200004) 0))
(let ((gen0 *gmmu-tlb-cur-gen*))
  (assert-eq "set-big-page 17" (gmmu-set-big-page 17) 1)
  (assert-eq "set-big-page bumped gen" (/= *gmmu-tlb-cur-gen* gen0) t))

;; 7. 32-bit generation wrap-around clears array and resets cur-gen to 1
(assert-eq "map for wrap test" (gmmu-map #x100000 #x9000000 #x1000 0) 1)
(assert-eq "translate before wrap" (gmmu-translate #x100000) #x9000000)
(let ((idx (logand (ash #x100000 -12) +gmmu-tlb-mask+)))
  (setq *gmmu-tlb-cur-gen* #xFFFFFFFF)
  (gmmu-tlb-invalidate)
  (assert-eq "cur-gen after wrap" *gmmu-tlb-cur-gen* 1)
  (assert-eq "slot gen cleared on wrap" (aref *gmmu-tlb-gen* idx) 0)
  (assert-eq "translate after wrap" (gmmu-translate #x100004) #x9000004))

(format t "gmmu_tlb: PASS (~A)~%" (pt-form gmmu))
