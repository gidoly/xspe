;;;; a64lsermwplans.lisp - rec_a64_x86_lsermw's plans: all 40 single-word A64 FEAT_LSE atomics on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("ADD-ADDSUB-IMM-64" "ADD-ADDSUB-SHIFT-64"
                         "SUB-ADDSUB-IMM-64" "CBNZ-64"
                         "LDADDB" "LDADDH" "LDADD-32" "LDADD-64"
                         "LDCLRB" "LDCLRH" "LDCLR-32" "LDCLR-64"
                         "LDEORB" "LDEORH" "LDEOR-32" "LDEOR-64"
                         "LDSETB" "LDSETH" "LDSET-32" "LDSET-64"
                         "LDSMAXB" "LDSMAXH" "LDSMAX-32" "LDSMAX-64"
                         "LDSMINB" "LDSMINH" "LDSMIN-32" "LDSMIN-64"
                         "LDUMAXB" "LDUMAXH" "LDUMAX-32" "LDUMAX-64"
                         "LDUMINB" "LDUMINH" "LDUMIN-32" "LDUMIN-64"
                         "SWPB" "SWPH" "SWP-32" "SWP-64"
                         "CASB" "CASH" "CAS-32" "CAS-64")))
        (what "a64 (a78c) -> x86-64, rec_a64_x86_lsermw's instructions"))
    (run-sharded-plans
     (list (list :key "a64x86" :what what :isa 'isa.a64::a64 :parts 1 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
