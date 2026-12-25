;;;; concplan.lisp - verify CTR's declared :STREAM unit (CTR-GX) through CORE:CONCPLAN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun ctr-cp-assert (cond msg &rest args)
  (unless cond
    (error "ctr_concplan failed: ~?" msg args)))

(ctr-cp-assert (equal (units-stream) '(sys.ctr::ctr-gx))
               "expected (ctr-gx), got ~S" (units-stream))
(ctr-cp-assert (eq (unit-kind 'sys.ctr::ctr-gx) :stream) "ctr-gx kind")
(ctr-cp-assert (= (unit-role-code 'sys.ctr::ctr-gx) +cc-role-compute+) "ctr-gx role")
(ctr-cp-assert (eq (unit-get 'sys.ctr::ctr-gx :pass-op) :gfx-raster) "ctr-gx pass-op")

(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :ctr-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :ctr-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :ctr-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ctr-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :ctr-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :ctr-desktop tasks syncs))
       (p-2c   (concplan-solve :ctr-2core tasks syncs))
       (p-1c   (concplan-solve :ctr-1core tasks syncs))
       (p-dos  (concplan-solve :ctr-dos tasks syncs))
       (p-lv2  (concplan-solve :ctr-lv2 tasks syncs))
       (p-det  (concplan-solve :ctr-desktop tasks syncs :deterministic-p t)))
  (ctr-cp-assert (= (length tasks) 2) "1 main + 1 CTR stream task")
  (ctr-cp-assert (= (length syncs) 1) "1 declared CTR syncpoint (gx-sync)")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-2core tasks syncs p-2c)) :ok) "verify 2core")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-1core tasks syncs p-1c)) :ok) "verify 1core")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-dos tasks syncs p-dos)) :ok) "verify dos")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (ctr-cp-assert (eq (car (concplan-verify :ctr-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (ctr-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop off-thread")
  (ctr-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2core off-thread")
  (ctr-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1core fiber+none")
  (ctr-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos fiber+none")
  (ctr-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 fiber")
  (ctr-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det fiber+none")
  (format t "ctr_concplan: units=~D syncs=~D desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S PASS~%"
          (length (units-stream)) (length syncs)
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
