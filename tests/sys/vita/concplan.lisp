;;;; concplan.lisp - verify Vita's declared :STREAM unit (VITA-GXM) through CORE:CONCPLAN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun vita-cp-assert (cond msg &rest args)
  (unless cond
    (error "vita_concplan failed: ~?" msg args)))

(vita-cp-assert (equal (units-stream) '(sys.vita::vita-gxm))
                "expected (vita-gxm), got ~S" (units-stream))
(vita-cp-assert (eq (unit-kind 'sys.vita::vita-gxm) :stream) "vita-gxm kind")
(vita-cp-assert (= (unit-role-code 'sys.vita::vita-gxm) +cc-role-compute+) "vita-gxm role")
(vita-cp-assert (eq (unit-get 'sys.vita::vita-gxm :pass-op) :gfx-raster) "vita-gxm pass-op")

(let ((desktop-clusters '((0 :cores 4 :smt 2 :clock-mhz 4000 :l3-kib 16384 :capacity 1024)))
      (two-core-clusters '((0 :cores 2 :smt 1 :clock-mhz 3200 :l3-kib 4096 :capacity 1024)))
      (one-core-clusters '((0 :cores 1 :smt 1 :clock-mhz 3200 :l3-kib 512 :capacity 1024))))
  (isel::hostisa-register-conc-host :vita-desktop 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters desktop-clusters :affinity t)
  (isel::hostisa-register-conc-host :vita-2core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters two-core-clusters :affinity t)
  (isel::hostisa-register-conc-host :vita-1core 'isel::unix
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :vita-dos 'isel::dos
                                    :host-cpu 'isel::x86-64 :clusters one-core-clusters :affinity nil)
  (isel::hostisa-register-conc-host :vita-lv2 'isel::lv2 :host-cpu 'isel::ppc64))

(let* ((tasks (unit-conc-tasks))
       (syncs (unit-conc-syncs))
       (p-desk (concplan-solve :vita-desktop tasks syncs))
       (p-2c   (concplan-solve :vita-2core tasks syncs))
       (p-1c   (concplan-solve :vita-1core tasks syncs))
       (p-dos  (concplan-solve :vita-dos tasks syncs))
       (p-lv2  (concplan-solve :vita-lv2 tasks syncs))
       (p-det  (concplan-solve :vita-desktop tasks syncs :deterministic-p t)))
  (vita-cp-assert (= (length tasks) 2) "1 main + 1 Vita stream task")
  (vita-cp-assert (= (length syncs) 1) "1 declared Vita syncpoint (gpu-fence)")
  (vita-cp-assert (eq (car (concplan-verify :vita-desktop tasks syncs p-desk)) :ok) "verify desktop")
  (vita-cp-assert (eq (car (concplan-verify :vita-2core tasks syncs p-2c)) :ok) "verify 2core")
  (vita-cp-assert (eq (car (concplan-verify :vita-1core tasks syncs p-1c)) :ok) "verify 1core")
  (vita-cp-assert (eq (car (concplan-verify :vita-dos tasks syncs p-dos)) :ok) "verify dos")
  (vita-cp-assert (eq (car (concplan-verify :vita-lv2 tasks syncs p-lv2)) :ok) "verify lv2")
  (vita-cp-assert (eq (car (concplan-verify :vita-desktop tasks syncs p-det :deterministic-p t)) :ok) "verify det")
  (vita-cp-assert (not (eq (getf p-desk :execution) :fiber)) "desktop off-thread")
  (vita-cp-assert (not (eq (getf p-2c :execution) :fiber)) "2core off-thread")
  (vita-cp-assert (and (eq (getf p-1c :execution) :fiber) (eq (getf p-1c :lock) :none)) "1core fiber+none")
  (vita-cp-assert (and (eq (getf p-dos :execution) :fiber) (eq (getf p-dos :lock) :none)) "dos fiber+none")
  (vita-cp-assert (eq (getf p-lv2 :execution) :fiber) "lv2 fiber")
  (vita-cp-assert (and (eq (getf p-det :execution) :fiber) (eq (getf p-det :lock) :none)) "det fiber+none")
  (format t "vita_concplan: units=~D syncs=~D desktop=~S 2core=~S(~Dw) 1core=~S dos=~S lv2=~S det=~S PASS~%"
          (length (units-stream)) (length syncs)
          (getf p-desk :execution) (getf p-2c :execution) (getf p-2c :workers)
          (getf p-1c :execution) (getf p-dos :execution) (getf p-lv2 :execution) (getf p-det :execution)))
