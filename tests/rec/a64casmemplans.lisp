;;;; a64casmemplans.lisp - rec_a64_x86_casmem's plans: A64 LDXR/LDAXR/STXR/STLXR with :a64-cas on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("ADD-ADDSUB-IMM-64" "ADD-ADDSUB-SHIFT-64"
                         "LDXRB" "LDXRH" "LDXR-32" "LDXR-64"
                         "LDAXRB" "LDAXRH" "LDAXR-32" "LDAXR-64"
                         "STXRB" "STXRH" "STXR-32" "STXR-64"
                         "STLXRB" "STLXRH" "STLXR-32" "STLXR-64")))
        (what "a64 -> x86-64, rec_a64_x86_casmem's instructions"))
    (run-sharded-plans
     (list (list :key "a64x86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
