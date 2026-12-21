;;;; pool_costs.lisp - unit tests for thread-count-aware pool-costs lookup (#2923).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(let ((fails 0))
  (flet ((chk (name cond)
           (unless cond
             (format t "FAIL: ~A~%" name)
             (incf fails))))
    ;; 1. Backward-compatible 1-arg lookup against committed *pool-costs*
    (let ((skl (pool-costs "SKL"))
          (z1 (pool-costs 'znver1))
          (z2 (pool-costs 'znver2))
          (z4 (pool-costs "znver4"))
          (none (pool-costs "UNKNOWN-UARCH")))
      (chk "1-arg SKL found" (and skl (= (getf skl :threads) 6)))
      (chk "1-arg ZNVER1 symbol found" (and z1 (= (getf z1 :threads) 8)))
      (chk "1-arg ZNVER2 symbol found" (and z2 (= (getf z2 :threads) 16)))
      (chk "1-arg znver4 lowercase found" (and z4 (= (getf z4 :threads) 12)))
      (chk "1-arg unknown returns nil" (null none))
      (let ((z1-8 (pool-costs "ZNVER1" 8))
            (z1-4 (pool-costs "ZNVER1" 4)))
        (chk "2-arg committed ZNVER1 8T exact"
             (and z1-8
                  (= (getf z1-8 :threads) 8)
                  (= (getf z1-8 :start) 69296)
                  (= (getf z1-8 :item) 55)
                  (= (getf z1-8 :call) 6)))
        (chk "2-arg committed ZNVER1 4T falls back to 8T"
             (and z1-4 (= (getf z1-4 :threads) 8))))
      (let ((z2-12 (pool-costs "ZNVER2" 12))
            (z2-16 (pool-costs "ZNVER2" 16))
            (z2-14 (pool-costs "ZNVER2" 14)))
        (chk "2-arg committed ZNVER2 12T exact"
             (and z2-12
                  (= (getf z2-12 :threads) 12)
                  (= (getf z2-12 :start) 107860)
                  (= (getf z2-12 :item) 30)
                  (= (getf z2-12 :call) 5)))
        (chk "2-arg committed ZNVER2 16T exact"
             (and z2-16
                  (= (getf z2-16 :threads) 16)
                  (= (getf z2-16 :start) 78808)))
        (chk "2-arg committed ZNVER2 14T tie prefers fewer (12T)"
             (and z2-14 (= (getf z2-14 :threads) 12))))
      (let ((g0 (pool-costs "GENERIC-CPU"))
            (g8 (pool-costs "GENERIC-CPU" 8))
            (gs (pool-costs 'generic-cpu 16)))
        (chk "1-arg GENERIC-CPU found"
             (and g0
                  (= (getf g0 :threads) 12)
                  (= (getf g0 :start) 69296)
                  (= (getf g0 :item) 44)
                  (= (getf g0 :call) 5)))
        (chk "2-arg GENERIC-CPU 8T valid"
             (and g8
                  (> (getf g8 :threads) 0)
                  (> (getf g8 :start) 0)
                  (> (getf g8 :item) 0)
                  (> (getf g8 :call) 0)))
        (chk "2-arg generic-cpu symbol valid"
             (and gs (= (getf gs :start) 69296)))))

    ;; 2. Multi-SKU (model, threads) lookup: exact match, nearest match, conservative tie-break
    (let ((*pool-costs*
            '(("ZNVER2" :threads 16 :start 78808 :item 29 :call 5 :machine "Ryzen 7 3700X")
              ("ZNVER2" :threads 8  :start 42000 :item 24 :call 5 :machine "4C/8T Zen 2")
              ("SKL"    :threads 6  :start 22400 :item 72 :call 6 :machine "i5-9400"))))
      (chk "1-arg returns first entry" (= (getf (pool-costs "ZNVER2") :threads) 16))
      (chk "2-arg exact 16T" (= (getf (pool-costs "ZNVER2" 16) :start) 78808))
      (chk "2-arg exact 8T" (= (getf (pool-costs "ZNVER2" 8) :start) 42000))
      (chk "2-arg nearest 10T -> 8T" (= (getf (pool-costs "ZNVER2" 10) :threads) 8))
      (chk "2-arg nearest 14T -> 16T" (= (getf (pool-costs "ZNVER2" 14) :threads) 16))
      (chk "2-arg tie 12T prefers fewer threads (8T)" (= (getf (pool-costs "ZNVER2" 12) :threads) 8))
      (chk "2-arg single-entry model fallback" (= (getf (pool-costs "SKL" 12) :threads) 6))
      (chk "2-arg nil/0 threads falls back to first"
           (and (= (getf (pool-costs "ZNVER2" nil) :threads) 16)
                (= (getf (pool-costs "ZNVER2" 0) :threads) 16)))
      (chk "2-arg unknown model returns nil" (null (pool-costs "NOPE" 8)))))

  (when (> fails 0)
    (error "core_pool_costs: ~D failure(s)" fails))
  (format t "core_pool_costs: all checks passed~%"))
