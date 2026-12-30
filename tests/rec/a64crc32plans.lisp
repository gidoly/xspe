;;;; a64crc32plans.lisp - rec_a64_x86_crc32's plans: A64 CRC32 and CRC32C instructions on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("CRC32-32" "CRC32-64" "CRC32C-32" "CRC32C-64")))
        (what "a64 -> x86-64, rec_a64_x86_crc32's instructions"))
    (run-sharded-plans
     (list (list :key "a64x86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
