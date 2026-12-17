;; SPDX-License-Identifier: GPL-3.0-or-later
;; Tests the unified 128-bit SIDL definsn, control-word, encode & disassemble bridge
;; (src/isa/nvsass/sidl-isa.lisp) across SM75..SM120 DocumentSASS tables.
(in-package :isa.nvsass)

(let ((fails 0) (checks 0)
      (all-arches '(:sm75 :sm80 :sm86 :sm89 :sm90 :sm100 :sm103 :sm110 :sm120)))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label))))

    ;; 1. Load-time auto-registration on active 128-bit model (:sm86) & core:isa-encode
    (chk "isa-sm86-count" (= (length (core:isa-insn-list 'nvsass-sidl)) 999))
    (chk "isa-sm90-count" (= (define-nvsass-sidl-isa :sm90 'nvsass-sidl-sm90) 1168))
    (let* ((sym (nvsass-sidl-insn-symbol "iadd3_imm__RsIR_RIR" :sm86))
           (info (core:find-insn 'nvsass-sidl sym))
           (w (core:isa-encode 'nvsass-sidl sym :pg 7 :rd 3 :ra 4 :sb #x1234 :rc 5)))
      (chk "core-find-insn" (not (null info)))
      (chk "core-isa-encode-match" (= (logand w (core:insn-mask info)) (core:insn-match info)))
      (chk "core-isa-encode-rd" (= (nvsass-sidl-field (nvsass-sidl-by-class "iadd3_imm__RsIR_RIR" :sm86)
                                                      'rd (ldb (byte 64 0) w) (ldb (byte 64 64) w))
                                   3)))

    ;; 2. Every SIDL class across all 9 base arches converts to a valid 128-bit parse-encoding bitstring
    ;;    whose mask and match equal the exact SIDL mask/val words.
    (let ((parsed-total 0) (mismatch 0))
      (dolist (arch all-arches)
        (dolist (e (nvsass-sidl-entries arch))
          (incf parsed-total)
          (let ((want-mask (logior (sidl-mask-lo e) (ash (sidl-mask-hi e) 64)))
                (want-val (logior (sidl-val-lo e) (ash (sidl-val-hi e) 64))))
            (multiple-value-bind (m v) (core:parse-encoding (nvsass-sidl-bitstring e) 128)
              (unless (and (= m want-mask) (= v want-val))
                (incf mismatch))))))
      (chk "all-8935-bitstrings-parsed" (= parsed-total 8935))
      (chk "all-8935-masks-match-exact" (= mismatch 0))
      (format t "bitstrings verified: ~D (mismatch=~D)~%" parsed-total mismatch))

    ;; 3. Control-word pack / set / unpack (bits 105..125)
    (let* ((w0 (logior #x210 (ash #x55 16)))
           (w1 (nvsass-set-ctrl w0 :stall 5 :yield 1 :wr-bar 2 :rd-bar 3 :wait-mask #x15 :reuse 9))
           (c (nvsass-ctrl-unpack w1)))
      (chk "ctrl-low-preserved" (= (ldb (byte 105 0) w1) w0))
      (chk "ctrl-stall" (= (getf c :stall) 5))
      (chk "ctrl-yield" (= (getf c :yield) 1))
      (chk "ctrl-wr-bar" (= (getf c :wr-bar) 2))
      (chk "ctrl-rd-bar" (= (getf c :rd-bar) 3))
      (chk "ctrl-wait-mask" (= (getf c :wait-mask) #x15))
      (chk "ctrl-reuse" (= (getf c :reuse) 9)))

    ;; 4. Unified nvsass-encode -> nvsass-sidl-decode -> nvsass-disassemble across arches & split fields
    (dolist (arch '(:sm75 :sm80 :sm86 :sm89 :sm90 :sm100 :sm120))
      (multiple-value-bind (w lo hi)
          (nvsass-encode "iadd3_imm__RsIR_RIR"
                         '((pg . 7) (rd . 2) (ra . 4) (sb . #x12345678) (rc . 6))
                         :arch arch
                         :ctrl '(:stall 3 :yield 1 :wr-bar 1 :rd-bar 4 :wait-mask 5 :reuse 2))
        (declare (ignore w))
        (multiple-value-bind (txt entry flds ctrl) (nvsass-disassemble lo hi :arch arch)
          (chk (format nil "~(~A~)-iadd3-class" arch)
               (and entry (string= (sidl-class-name entry) "iadd3_imm__RsIR_RIR")))
          (chk (format nil "~(~A~)-iadd3-rd" arch) (eql (cdr (assoc 'rd flds)) 2))
          (chk (format nil "~(~A~)-iadd3-sb" arch) (eql (cdr (assoc 'sb flds)) #x12345678))
          (chk (format nil "~(~A~)-iadd3-ctrl" arch) (and (= (getf ctrl :stall) 3) (= (getf ctrl :reuse) 2)))
          (chk (format nil "~(~A~)-iadd3-text" arch) (and (stringp txt) (search "IADD3" txt)))
          (when (eq arch :sm86)
            (format t "sm86 disasm: ~A~%" txt)))))

    ;; Split multi-range field round-trip: ffma__RCR_RCR fmz=(80 80 76 76) = 3, plus @!P2 guard
    (multiple-value-bind (w lo hi)
        (nvsass-encode "ffma__RCR_RCR" '(:pg 2 :pg-not 1 :fmz 3 :rnd 2 :sat 1 :rd 9 :ra 10 :rc 11) :arch :sm86)
      (declare (ignore w))
      (multiple-value-bind (txt entry flds ctrl) (nvsass-disassemble lo hi :arch :sm86)
        (declare (ignore ctrl))
        (chk "ffma-split-class" (and entry (string= (sidl-class-name entry) "ffma__RCR_RCR")))
        (chk "ffma-split-fmz-3" (eql (cdr (assoc 'fmz flds)) 3))
        (chk "ffma-disasm-pred" (and (stringp txt) (search "@!P2 FFMA" txt)))
        (format t "ffma disasm: ~A~%" txt)))

    ;; Ada SM89 QMMA round-trip & cross-check existing sm86-assemble output with nvsass-disassemble
    (multiple-value-bind (w lo hi)
        (nvsass-encode "qmma_" '((pg . 7) (rd . 8) (ra . 12) (rb . 16) (rc . 20) (op . 1)) :arch :sm89)
      (declare (ignore w))
      (multiple-value-bind (txt entry flds ctrl) (nvsass-disassemble lo hi :arch :sm89)
        (declare (ignore ctrl))
        (chk "sm89-qmma-class" (and entry (string= (sidl-mnemonic entry) "QMMA")))
        (chk "sm89-qmma-rc" (eql (cdr (assoc 'rc flds)) 20))
        (chk "sm89-qmma-text" (and (stringp txt) (search "QMMA" txt)))))

    (let* ((wa (sm86-assemble 'iadd3-rr :rd 1 :ra 2 :rb 3 :rc 4 :pred 7 :pred-not 0))
           (txt (nvsass-disassemble (ldb (byte 64 0) wa) (ldb (byte 64 64) wa) :arch :sm86)))
      (chk "sm86-asm-cross" (and (stringp txt) (search "IADD3" txt)))))

  (format t "nvsass_sidl_isa: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))
