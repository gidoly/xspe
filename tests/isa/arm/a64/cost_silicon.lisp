;; Hardware-calibrated A64 silicon cost models (Amberlith soccost on SM6115 & SM8750):
;; verify all four models register without clobbering *COST-CPU*, price A64 instructions
;; cleanly across ALU/MUL/DIV/NEON/permute/load kinds, and preserve real silicon orderings.
(in-package :isa.a64)

(let* ((*print-pretty* nil)
       (models '(a64-a53 a64-a73 a64-oryon-perf a64-oryon-prime)))
  ;; *cost-cpu* must stay untouched (generic-cpu in standalone eval tests)
  (format t "host-cpu-untouched: ~A~%" (eq *cost-cpu* 'generic-cpu))
  (dolist (m models)
    (dolist (cls '(:bitmanip :vperm :vload :vstore))
      (unless (eq (cost-src (cost-class-entry m cls)) :amberlith)
        (error "FAILED: ~A ~S provenance got ~S, want :amberlith"
               m cls (cost-src (cost-class-entry m cls)))))
    (let* ((cm (find-cost-model m))
           (props (costm-props cm))
           (c-alu (cost-units (cost-class-entry m :alu)))
           (c-mul (cost-units (cost-class-entry m :mul)))
           (c-div (cost-units (cost-class-entry m :div64)))
           (c-tbl (cost-units (cost-class-entry m :vperm)))
           (c-smulh (a64-insn-cost-units 'smulh m))
           (c-rev (a64-insn-cost-units 'rev-64 m))
           (c-zip (a64-insn-cost-units 'zip1-advsimd m)))
      (format t "~A: soc=~A mhz=~D alu<mul<div=~A smulh=~A rev=~A zip=~A tbl-lt-div=~A~%"
              m (getf props :soc) (getf props :clock-mhz)
              (and (< c-alu c-mul) (< c-mul c-div))
              (and (numberp c-smulh) (> c-smulh 0))
              (and (numberp c-rev) (> c-rev 0))
              (and (numberp c-zip) (> c-zip 0))
              (< c-tbl c-div))))
  ;; Real-silicon architectural ordering: Oryon Prime permute/ALU/RAM beats A73
  (format t "oryon-vperm-cheaper-than-a73: ~A~%"
          (< (cost-units (cost-class-entry 'a64-oryon-prime :vperm))
             (cost-units (cost-class-entry 'a64-a73 :vperm))))
  (format t "oryon-ram-faster-than-a73: ~A~%"
          (> (getf (costm-props (find-cost-model 'a64-oryon-prime)) :ram-copy-mbps)
             (getf (costm-props (find-cost-model 'a64-a73)) :ram-copy-mbps)))
  (format t "oryon-bounce-faster-than-a73: ~A~%"
          (< (getf (costm-props (find-cost-model 'a64-oryon-prime)) :intra-cluster-bounce-ns)
             (getf (costm-props (find-cost-model 'a64-a73)) :intra-cluster-bounce-ns))))
