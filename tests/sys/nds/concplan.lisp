;;;; concplan.lisp - eval CORE:CONCPLAN verification for NDS :STREAM units (nds-gx, nds-spu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nds)

(defun nc-assert (cond msg &rest args)
  (unless cond
    (error "nds_concplan failed: ~?" msg args)))

;; 1. Declared stream units & solver metadata
(nc-assert (equal (units-stream) '(nds-gx nds-spu)) "units-stream order: ~S" (units-stream))
(nc-assert (= (unit-role-code 'nds-gx) +cc-role-compute+) "nds-gx role code")
(nc-assert (= (unit-role-code 'nds-spu) +cc-role-io-wait+) "nds-spu role code")
(nc-assert (eq (unit-get 'nds-gx :pass-op) :gfx-raster) "nds-gx pass-op")
(nc-assert (= (sched:os-unit-role 0) +cc-role-compute+) "os-unit-role 0")
(nc-assert (= (sched:os-unit-role 1) +cc-role-io-wait+) "os-unit-role 1")

;; 2. concplan-solve + concplan-verify across desktop, 2-core, 1-core, DOS, LV2, and deterministic
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :nds-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :nds-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :nds-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :nds-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :nds-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :nds-desktop tasks syncs))
       (p-2c   (concplan-solve :nds-2core tasks syncs))
       (p-1c   (concplan-solve :nds-1core tasks syncs))
       (p-dos  (concplan-solve :nds-dos tasks syncs))
       (p-lv2  (concplan-solve :nds-lv2 tasks syncs))
       (p-det  (concplan-solve :nds-desktop tasks syncs :deterministic-p t)))
  (nc-assert (= (length tasks) 3) "1 main + 2 NDS stream units")
  (nc-assert (= (length syncs) 2) "2 NDS syncpoints")
  (nc-assert (eq (car (concplan-verify :nds-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (nc-assert (eq (car (concplan-verify :nds-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (nc-assert (eq (car (concplan-verify :nds-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (nc-assert (eq (car (concplan-verify :nds-dos tasks syncs p-dos)) :ok) "verify dos")
  (nc-assert (eq (car (concplan-verify :nds-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (nc-assert (eq (car (concplan-verify :nds-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (nc-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs off-thread")
  (nc-assert (and (eq (getf p-2c :execution) :hybrid) (<= (getf p-2c :workers) 2)) "2-core picks hybrid <=2w")
  (nc-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (nc-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (nc-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (nc-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "nds concplan: desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
