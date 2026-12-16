;;;; apbdma_wrap.lisp - Tegra APBDMA AHB_SEQ.AHB_ADDR_WRAP tests (TRM 21.4.2, UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defparameter *wrap-fails* 0)
(defconstant +all+ #xFFFFFFFF)

(defun wrap-check (label got want)
  (let ((ok (equal got want)))
    (format t "~:[FAIL~;ok~] ~A~:[ (got ~S, want ~S)~;~2*~]~%" ok label ok got want)
    (unless ok (incf *wrap-fails*))))

(let ((d (make-tegra-apbdma)))
  ;; 1. WRAP=0 (linear): base=#x80001000, move 128 -> #x80001080, dev-refused = 0
  (tapb-reset d)
  (tapb-write d #x1010 #x80001000 +all+)
  (tapb-write d #x1014 0 +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (tapb-moved d 0 128)
  (wrap-check "wrap=0 linear 128B" (list (tapb-ahb d 0) (dev-refused d)) '(#x80001080 0))

  ;; 2. WRAP=1 (128B window): base=#x80001000, move 124 -> #x8000107C, +4 -> #x80001000, +4 -> #x80001004
  (tapb-reset d)
  (tapb-write d #x1010 #x80001000 +all+)
  (tapb-write d #x1014 (ash 1 16) +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (tapb-moved d 0 124)
  (let ((p0 (tapb-ahb d 0)))
    (tapb-moved d 0 4)
    (let ((p1 (tapb-ahb d 0)))
      (tapb-moved d 0 4)
      (wrap-check "wrap=1 (128B) aligned sequence" (list p0 p1 (tapb-ahb d 0) (dev-refused d))
                  '(#x8000107C #x80001000 #x80001004 0))))

  ;; 3. WRAP=1 (128B) unaligned base=#x80001040, move 64 -> #x80001000, +4 -> #x80001004
  (tapb-reset d)
  (tapb-write d #x1010 #x80001040 +all+)
  (tapb-write d #x1014 (ash 1 16) +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (tapb-moved d 0 64)
  (let ((p0 (tapb-ahb d 0)))
    (tapb-moved d 0 4)
    (wrap-check "wrap=1 (128B) unaligned base" (list p0 (tapb-ahb d 0) (dev-refused d))
                '(#x80001000 #x80001004 0)))

  ;; 4. WRAP=2 (256B window): base=#x80002000, move 252 -> #x800020FC, +4 -> #x80002000
  (tapb-reset d)
  (tapb-write d #x1010 #x80002000 +all+)
  (tapb-write d #x1014 (ash 2 16) +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (tapb-moved d 0 252)
  (let ((p0 (tapb-ahb d 0)))
    (tapb-moved d 0 4)
    (wrap-check "wrap=2 (256B) sequence" (list p0 (tapb-ahb d 0) (dev-refused d))
                '(#x800020FC #x80002000 0)))

  ;; 5. WRAP=7 (8192B window): base=#x80004000, move 8192 -> #x80004000
  (tapb-reset d)
  (tapb-write d #x1010 #x80004000 +all+)
  (tapb-write d #x1014 (ash 7 16) +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (tapb-moved d 0 8192)
  (wrap-check "wrap=7 (8192B) boundary" (list (tapb-ahb d 0) (dev-refused d)) '(#x80004000 0))

  ;; 6. CSR.HOLD + WRAP=1: base=#x80001040, move 64 -> stays #x80001040
  (tapb-reset d)
  (tapb-write d #x1010 #x80001040 +all+)
  (tapb-write d #x1014 (ash 1 16) +all+)
  (tapb-write d #x1020 #x3FFC +all+)
  (tapb-write d #x1000 #xA0000000 +all+)
  (tapb-moved d 0 64)
  (wrap-check "CSR.HOLD + wrap=1 holds base" (list (tapb-ahb d 0) (dev-refused d)) '(#x80001040 0))

  ;; 7. DATA_SWAP (AHB_SEQ bit 27 / APB_SEQ bit 27) XOR byte-swap + no refusal
  (tapb-reset d)
  (tapb-write d #x1014 (ash 1 27) +all+)
  (tapb-write d #x1000 #x80000000 +all+)
  (let ((s-ahb (tapb-swap32 d 0 #x12345678)))
    (tapb-write d #x1014 0 +all+)
    (tapb-write d #x101C (ash 1 27) +all+)
    (let ((s-apb (tapb-swap32 d 0 #x12345678)))
      (tapb-write d #x1014 (ash 1 27) +all+)
      (let ((s-both (tapb-swap32 d 0 #x12345678)))
        (tapb-write d #x1014 0 +all+)
        (tapb-write d #x101C 0 +all+)
        (wrap-check "DATA_SWAP AHB/APB XOR and no refusal"
                    (list s-ahb s-apb s-both (tapb-swap32 d 0 #x12345678) (dev-refused d))
                    '(#x78563412 #x78563412 #x12345678 #x12345678 0))))))

(when (/= *wrap-fails* 0)
  (error "apbdma_wrap failed: ~D checks failed" *wrap-fails*))
