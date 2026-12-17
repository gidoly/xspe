;; SPDX-License-Identifier: GPL-3.0-or-later
;; Tests DocumentSASS SIDL instruction tables when -DXSPE_DOCUMENTSASS_DIR=<dir> is supplied
;; (skipped cleanly otherwise). Covers all 9 base architectures (SM75..SM121f) and SM86
;; decode/field extraction cross-checked against sm86-assemble.
(in-package :isa.nvsass)

(let ((fails 0) (checks 0)
      (expected-counts
        '((:sm75 . 898) (:sm80 . 962) (:sm86 . 999) (:sm89 . 1049)
          (:sm90 . 1168) (:sm100 . 975) (:sm103 . 971) (:sm110 . 901) (:sm120 . 1012))))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label)))
           (dec (w)
             (nvsass-sidl-decode (ldb (byte 64 0) w) (ldb (byte 64 64) w) :sm86))
           (fld (entry name w)
             (nvsass-sidl-field entry name (ldb (byte 64 0) w) (ldb (byte 64 64) w))))

    (if (= (nvsass-sidl-count :sm86) 0)
        (progn
          (chk "empty-arch-sm86" (eq (nvsass-sidl-arch) :sm86))
          (chk "empty-entries-nil" (null (nvsass-sidl-entries :sm86)))
          (chk "empty-decode-nil" (null (nvsass-sidl-decode 0 0 :sm86)))
          (chk "empty-field-nil" (null (nvsass-sidl-field nil 'rd 0 0)))
          (chk "empty-extract-nil" (null (nvsass-sidl-extract nil 0 0)))
          (if (= fails 0)
              (format t "skipped: no DocumentSASS dir~%")
              (format t "FAIL empty-table-checks (~D/~D)~%" (- checks fails) checks)))
        (progn
          ;; 1. Active model & exact class counts across all 9 DocumentSASS tables
          (chk "active-arch-sm86" (eq (nvsass-sidl-arch) :sm86))
          (chk "active-count-999" (= (nvsass-sidl-count) 999))
          (dolist (pair expected-counts)
            (let* ((arch (car pair))
                   (want (cdr pair))
                   (got (nvsass-sidl-count arch)))
              (chk (format nil "~(~A~)-count" arch) (= got want))
              (chk (format nil "~(~A~)-iadd3" arch) (not (null (nvsass-sidl-by-mnemonic "IADD3" arch))))
              (chk (format nil "~(~A~)-ffma" arch) (not (null (nvsass-sidl-by-mnemonic "FFMA" arch))))
              (format t "~(~A~): ~D classes (iadd3=~D)~%" arch got (length (nvsass-sidl-by-mnemonic "IADD3" arch)))))

          ;; 2. Architecture-specific instruction classes
          (chk "sm89-qmma" (not (null (nvsass-sidl-by-mnemonic "QMMA" :sm89))))
          (chk "sm90-wgmma" (or (not (null (nvsass-sidl-by-mnemonic "WGMMA" :sm90)))
                                (not (null (nvsass-sidl-by-mnemonic "UTMALDG" :sm90)))))
          (chk "sm100-tcgen05" (or (not (null (nvsass-sidl-by-mnemonic "UTMALDG" :sm100)))
                                   (not (null (nvsass-sidl-by-mnemonic "UTCQMMA" :sm100)))
                                   (not (null (nvsass-sidl-by-mnemonic "HMMA" :sm100)))))

          ;; 3. Cross-check SM86 hardware decode & field extraction against sm86-assemble
          (let* ((w-iadd3 (sm86-assemble 'iadd3-rr :rd 1 :ra 2 :rb 3 :rc 4 :pred 5 :pred-not 1))
                 (e-iadd3 (dec w-iadd3)))
            (chk "dec-iadd3-rr" (and e-iadd3 (string= (sidl-mnemonic e-iadd3) "IADD3")))
            (chk "fld-iadd3-rd" (eql (fld e-iadd3 'rd w-iadd3) 1))
            (chk "fld-iadd3-ra" (eql (fld e-iadd3 'ra w-iadd3) 2))
            (chk "fld-iadd3-rb" (eql (fld e-iadd3 'rb w-iadd3) 3))
            (chk "fld-iadd3-rc" (eql (fld e-iadd3 'rc w-iadd3) 4))
            (chk "fld-iadd3-pg" (eql (fld e-iadd3 'pg w-iadd3) 5))
            (chk "fld-iadd3-pg-not" (eql (fld e-iadd3 'pg-not w-iadd3) 1))
            (format t "decode iadd3-rr -> ~A rd=~D ra=~D rb=~D rc=~D pg=~D~%"
                    (sidl-mnemonic e-iadd3)
                    (fld e-iadd3 'rd w-iadd3) (fld e-iadd3 'ra w-iadd3)
                    (fld e-iadd3 'rb w-iadd3) (fld e-iadd3 'rc w-iadd3)
                    (fld e-iadd3 'pg w-iadd3)))

          (let* ((w-uiadd3 (sm86-assemble 'uiadd3-ir :rd 7 :ra 8 :rc 12 :imm #x1234))
                 (e-uiadd3 (dec w-uiadd3)))
            (chk "dec-uiadd3-ir" (and e-uiadd3 (string= (sidl-mnemonic e-uiadd3) "UIADD3")))
            (chk "fld-uiadd3-urd" (eql (fld e-uiadd3 'urd w-uiadd3) 7))
            (chk "fld-uiadd3-ura" (eql (fld e-uiadd3 'ura w-uiadd3) 8))
            (chk "fld-uiadd3-urc" (eql (fld e-uiadd3 'urc w-uiadd3) 12))
            (chk "fld-uiadd3-sb" (eql (fld e-uiadd3 'sb w-uiadd3) #x1234)))

          (let* ((w-mov (sm86-assemble 'mov-ir :rd 9 :imm #xCAFE))
                 (e-mov (dec w-mov)))
            (chk "dec-mov-ir" (and e-mov (string= (sidl-mnemonic e-mov) "MOV")))
            (chk "fld-mov-rd" (eql (fld e-mov 'rd w-mov) 9)))

          (let* ((w-fadd (sm86-assemble 'fadd-rr :rd 10 :ra 11 :rb 12))
                 (e-fadd (dec w-fadd)))
            (chk "dec-fadd-rr" (and e-fadd (string= (sidl-mnemonic e-fadd) "FADD")))
            (chk "fld-fadd-rd" (eql (fld e-fadd 'rd w-fadd) 10)))

          (let* ((w-fmul (sm86-assemble 'fmul-rr :rd 13 :ra 14 :rb 15))
                 (e-fmul (dec w-fmul)))
            (chk "dec-fmul-rr" (and e-fmul (string= (sidl-mnemonic e-fmul) "FMUL")))
            (chk "fld-fmul-rd" (eql (fld e-fmul 'rd w-fmul) 13)))

          (let* ((w-ffma (sm86-assemble 'ffma-rr :rd 16 :ra 17 :rb 18 :rc 19))
                 (e-ffma (dec w-ffma)))
            (chk "dec-ffma-rr" (and e-ffma (string= (sidl-mnemonic e-ffma) "FFMA")))
            (chk "fld-ffma-rd" (eql (fld e-ffma 'rd w-ffma) 16)))

          (let* ((w-s2r (sm86-assemble 's2r :rd 3 :sr #x21))
                 (e-s2r (dec w-s2r)))
            (chk "dec-s2r" (and e-s2r (string= (sidl-mnemonic e-s2r) "S2R")))
            (chk "fld-s2r-rd" (eql (fld e-s2r 'rd w-s2r) 3)))

          (let* ((w-nop (sm86-assemble 'nop))
                 (e-nop (dec w-nop)))
            (chk "dec-nop" (and e-nop (string= (sidl-mnemonic e-nop) "NOP"))))

          (format t "nvsass_sidl: ~D/~D passed~%" (- checks fails) checks)
          (format t "~:[FAIL~;PASS~]~%" (= fails 0))))))
