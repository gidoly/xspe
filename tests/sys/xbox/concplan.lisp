;;;; concplan.lisp - verify Xbox's declared :STREAM unit (XBOX-NV2A) through CORE:CONCPLAN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun xbox-cp-assert (cond msg &rest args)
  (unless cond
    (error "xbox_concplan failed: ~?" msg args)))

(xbox-cp-assert (equal (units-stream) '(sys.xbox::xbox-nv2a))
                "expected (xbox-nv2a), got ~S" (units-stream))
(xbox-cp-assert (eq (unit-kind 'sys.xbox::xbox-nv2a) :stream) "xbox-nv2a kind")
(xbox-cp-assert (= (unit-role-code 'sys.xbox::xbox-nv2a) +cc-role-compute+) "xbox-nv2a role")
(xbox-cp-assert (eq (unit-get 'sys.xbox::xbox-nv2a :pass-op) :gfx-raster) "xbox-nv2a pass-op")

(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :xbox-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :xbox-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :xbox-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :xbox-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :xbox-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :xbox-desktop tasks syncs))
       (p-2c   (concplan-solve :xbox-2core tasks syncs))
       (p-1c   (concplan-solve :xbox-1core tasks syncs))
       (p-dos  (concplan-solve :xbox-dos tasks syncs))
       (p-lv2  (concplan-solve :xbox-lv2 tasks syncs))
       (p-det  (concplan-solve :xbox-desktop tasks syncs :deterministic-p t)))
  (xbox-cp-assert (= (length tasks) 2) "1 main + 1 Xbox stream task")
  (xbox-cp-assert (= (length syncs) 1) "1 declared Xbox syncpoint (nv2a-sync)")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-2core tasks syncs p-2c)) :ok) "verify 2core")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-1core tasks syncs p-1c)) :ok) "verify 1core")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-dos tasks syncs p-dos)) :ok) "verify dos")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (xbox-cp-assert (eq (car (concplan-verify :xbox-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (xbox-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop off-thread")
  (xbox-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2core off-thread")
  (xbox-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1core fiber+none")
  (xbox-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos fiber+none")
  (xbox-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 fiber")
  (xbox-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det fiber+none")
  (format t "xbox_concplan: units=~D syncs=~D desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S PASS~%"
          (length (units-stream)) (length syncs)
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
