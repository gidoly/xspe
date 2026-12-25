;;;; concplan.lisp - eval CORE:CONCPLAN verification for GBA :STREAM unit (gba-apu).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gba)

(defun gc-assert (cond msg &rest args)
  (unless cond
    (error "gba_concplan failed: ~?" msg args)))

;; 1. Declared stream unit & solver metadata
(gc-assert (equal (units-stream) '(gba-apu)) "units-stream order: ~S" (units-stream))
(gc-assert (= (unit-role-code 'gba-apu) +cc-role-io-wait+) "gba-apu role code")
(gc-assert (= (sched:os-unit-role 0) +cc-role-io-wait+) "os-unit-role 0")

;; 2. concplan-solve + concplan-verify across desktop, 2-core, 1-core, DOS, LV2, and deterministic
(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :gba-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :gba-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :gba-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :gba-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :gba-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :gba-desktop tasks syncs))
       (p-2c   (concplan-solve :gba-2core tasks syncs))
       (p-1c   (concplan-solve :gba-1core tasks syncs))
       (p-dos  (concplan-solve :gba-dos tasks syncs))
       (p-lv2  (concplan-solve :gba-lv2 tasks syncs))
       (p-det  (concplan-solve :gba-desktop tasks syncs :deterministic-p t)))
  (gc-assert (= (length tasks) 2) "1 main + 1 GBA stream unit")
  (gc-assert (= (length syncs) 1) "1 GBA syncpoint")
  (gc-assert (eq (car (concplan-verify :gba-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (gc-assert (eq (car (concplan-verify :gba-2core tasks syncs p-2c)) :ok) "verify 2-core")
  (gc-assert (eq (car (concplan-verify :gba-1core tasks syncs p-1c)) :ok) "verify 1-core")
  (gc-assert (eq (car (concplan-verify :gba-dos tasks syncs p-dos)) :ok) "verify dos")
  (gc-assert (eq (car (concplan-verify :gba-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (gc-assert (eq (car (concplan-verify :gba-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (gc-assert (not (eq (getf p-desk :execution) :fiber)) "desktop runs off-thread")
  (gc-assert (not (eq (getf p-2c :execution) :fiber)) "2-core runs off-thread")
  (gc-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1-core forces fiber+none")
  (gc-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos forces fiber+none")
  (gc-assert (eq (getf p-lv2 :execution) :fiber) "lv2 stays fiber under CTIL_ONE_THREAD")
  (gc-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det forces fiber+none")
  (format t "gba concplan: desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S~%"
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
