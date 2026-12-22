;;;; package.lisp - the ISA.MALI package: Arm's Mali GPUs (Bifrost v7, Valhall v9 to v11, 5th gen v12 on): descriptors, jobs, command streams, the Valhall ISA, kbase.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mali
  (:use :cl :core)
  (:export
    ;; the model (model/<name>.lisp)
    #:mali-model #:mali-arch #:mali-frontend
    ;; genxml: enums, structs, aggregates (defxml.lisp, gen/genxml.lisp)
    #:defmali-enum #:defmali-struct #:defmali-aggregate #:*mali-enums* #:*mali-structs* #:*mali-aggregates*
    #:mali-forms-on #:mali-spec #:mali-enum-spec #:mali-struct-spec #:mali-aggregate-spec #:mali-spec-fields
    #:mali-field-spec #:mali-struct-words #:mali-enum-value-of #:mali-enum-name-of #:mali-pack #:mali-unpack
    #:mali-words-bits #:mali-enum-value #:mali-word #:mali-field
    ;; the Valhall ISA (defva.lisp, gen/valhall.lisp, valhall.lisp)
    #:defva-enum #:defva-ins #:*va-enums* #:*va-all-ins* #:va-arch #:va-instructions #:va-aliases #:va-ins
    #:va-ins-name #:va-ins-fixed #:va-ins-match #:va-ins-fields #:va-field-of #:va-enum-value-of #:va-enum-name-of
    #:va-encode-ct #:va-fields-ct #:va-decode-ct #:va-names-of #:va-restricted
    #:va-model-p #:va-decode #:va-say-op #:va-encode #:va-field #:mali-valhall
    ;; the Bifrost ISA (defbi.lisp, gen/bifrost.lisp, bifrost.lisp)
    #:defbi-ins #:*bi-all-ins* #:bi-model-p #:bi-arch #:bi-states #:bi-state #:bi-ins-states #:bi-state-p
    #:bs-name #:bs-ins #:bs-unit #:bs-mask #:bs-exact #:bs-index #:bs-mods #:bs-srcs #:bs-imms #:bs-derived
    #:bi-decode-ct #:bi-fields-ct #:bi-encode-ct #:bi-disasm-ct #:bi-decode-fma #:bi-decode-add #:bi-say-fma
    #:bi-say-add #:bi-encode #:bi-mod #:mali-bifrost-fma #:mali-bifrost-add #:*bi-clause-formats* #:bi-header-ct #:bi-header-fields-ct #:bi-regs-ct
    #:bi-regs-fields-ct #:bi-tuple-ct #:bi-tuple-parts-ct #:bi-pack-sync-ct #:bi-pack-format-ct
    #:bi-pack-constants-ct #:bi-pack-clause-ct #:bi-unpack-clause-ct
    ;; resolved reference shader operations
    #:make-mali-barrier #:mali-ready-p #:ms-events #:ms-segments
    #:mali-shader #:make-mali-shader #:mali-step #:mali-read #:mali-write #:make-mali-resource
    #:ms-pc #:ms-live #:ms-memory #:ms-resources #:ms-coverage #:ms-lane #:ms-left #:ms-right #:ms-active #:ms-participants
    ;; the ALU semantics, Valhall's and Bifrost's (alu.lisp)
    #:defmalisem #:mali-sem #:msem-name #:msem-lanes #:msem-srcs #:msem-mods #:msem-fact #:msem-body
    #:find-mali-sem #:mali-sem-list #:mali-sem-form #:mali-alu-encoding #:mali-alu-on-model #:mali-alu-check
    #:*mali-alu-encodings* #:mali-s #:mali-mod #:mali-ftz #:mali-w #:mali-fmt
    #:mali-csf-p #:mali-cs-forms #:mali-cs-struct-of #:mali-cs-read #:mali-cs #:mali-cs-decode #:mali-cs-say #:mali-csf
    #:mali-jm-chain #:mali-jm-header))
