;;;; enc.lisp - CRX decode, variable instruction length (2/4/6), cst4, and PSR condition tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

;; Model & decode checks
(check-true "model-crx" (crx-cpu-p (make-crx-cpu)))

;; CST4 map check
(check-eq "cst4-0"  (crx-cst4 0)  0)
(check-eq "cst4-5"  (crx-cst4 5)  #xFFFFFFFC)
(check-eq "cst4-6"  (crx-cst4 6)  #xFFFFFFFF)
(check-eq "cst4-9"  (crx-cst4 9)  16)
(check-eq "cst4-10" (crx-cst4 10) 32)
(check-eq "cst4-11" (crx-cst4 11) 20)
(check-eq "cst4-12" (crx-cst4 12) 12)
(check-eq "cst4-13" (crx-cst4 13) 48)

;; Variable instruction lengths (w0 << 16 | w1)
(check-eq "len-nop"       (crx-insn-length #x30020000) 2)
(check-eq "len-addd-cst4" (crx-insn-length #x21320000) 2)
(check-eq "len-addd-i16"  (crx-insn-length #x21E20010) 4)
(check-eq "len-addd-i32"  (crx-insn-length #x21F21234) 6)
(check-eq "len-addb-reg"  (crx-insn-length #x41120000) 2)
(check-eq "len-br-short"  (crx-insn-length #x7E040000) 2)
(check-eq "len-br-17"     (crx-insn-length #x7E7E0010) 4)
(check-eq "len-br-32"     (crx-insn-length #x7E7F0001) 6)
(check-eq "len-loadd-d4"  (crx-insn-length #xA2340000) 2)
(check-eq "len-loadd-d16" (crx-insn-length #xA23E0008) 4)
(check-eq "len-loadd-d32" (crx-insn-length #xA23F0001) 6)
(check-eq "len-loadd-a16" (crx-insn-length #x32218000) 4)
(check-eq "len-loadd-a32" (crx-insn-length #x33211000) 6)
(check-eq "len-push-1"    (crx-insn-length #xFFB10000) 2)
(check-eq "len-push-m"    (crx-insn-length #x346F000F) 4)
(check-eq "len-macsd"     (crx-insn-length #x30086012) 4)
(check-eq "len-cmpb-s"    (crx-insn-length #x30A12004) 4)
(check-eq "len-cmpb-l"    (crx-insn-length #x31A12004) 6)
(check-eq "len-cmpb-esc"  (crx-insn-length #x30EE2004) 6)

;; Decoder name spot checks
(defun dec-name (w)
  (let ((idx (crx-decode w)))
    (if (< idx 0) nil (insn-name (nth idx (isa-insn-list 'crx))))))

(check-eq "dec-nop"     (dec-name #x30020000) 'nop)
(check-eq "dec-addd"    (dec-name #x21320000) 'crx-dadd-imm)
(check-eq "dec-bcond"   (dec-name #x70040000) 'bcond)
(check-eq "dec-loadd"   (dec-name #xA1200000) 'loadd-base)
(check-eq "dec-macsd"   (dec-name #x30086012) 'macsd)
(check-eq "dec-scond"   (dec-name #xBB010000) 'scond)
(check-eq "dec-cmov"    (dec-name #x30087012) 'cmovcond)
(check-eq "dec-illegal" (crx-decode #xFFE00000) -1)

;; Condition evaluation checks
(check-eq "cond-eq-t" (crx-cond-p 0 (ash 1 +psr-z+)) t)
(check-eq "cond-eq-f" (crx-cond-p 0 0) nil)
(check-eq "cond-lo-t" (crx-cond-p 10 0) t)
(check-eq "cond-hs-t" (crx-cond-p 11 (ash 1 +psr-l+)) t)
(check-eq "cond-gt-t" (crx-cond-p 6 (ash 1 +psr-n+)) t)
(check-eq "cond-lt-t" (crx-cond-p 12 0) t)
(check-eq "cond-br-t" (crx-cond-p 14 0) t)

(finish-suite "crx_enc")
