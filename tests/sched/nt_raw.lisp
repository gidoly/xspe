;;;; nt_raw.lisp - eval test for Windows nt_raw sync/wait hostisa registration & concplan wiring (#3645).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun nr-check (ok label)
  (unless ok
    (princ "FAIL ")
    (princ label)
    (terpri)
    (error "sched_nt_raw check failed")))

;; 1. Verify sync-nt-raw and wait-nt-raw rows are registered in isel:*hostisas*
(let ((sync-entry (assoc 'isel::sync-nt-raw isel::*hostisas*))
      (wait-entry (assoc 'isel::wait-nt-raw isel::*hostisas*)))
  (nr-check (not (null sync-entry)) "101-sync-nt-raw-registered")
  (nr-check (not (null wait-entry)) "102-wait-nt-raw-registered")
  (nr-check (equal (getf (cdr sync-entry) :row) '("XSPE_SYNC_HOST" "nt_raw")) "103-sync-row")
  (nr-check (equal (getf (cdr wait-entry) :row) '("XSPE_WAIT_HOST" "nt_raw")) "104-wait-row")
  (princ "1-hostisa-rows: PASS") (terpri))

;; 2. Register win32 + wait-nt-raw + sync-nt-raw in core:concplan and verify inherited prices
(let ((win-clusters '((0 :cores 8 :smt 2 :clock-mhz 4700 :l3-kib 32768 :capacity 1024))))
  (isel::hostisa-register-conc-host :win-nt-raw 'isel::win32
                                    :wait-isa 'isel::wait-nt-raw
                                    :ntsync-isa 'isel::sync-nt-raw
                                    :host-cpu 'isel::x86-64
                                    :clusters win-clusters :affinity t
                                    :spin-turn-ns 12 :mwait-turn-ns 0)
  (let ((h (concplan-host :win-nt-raw)))
    (nr-check (= (getf h :ntsync-nosleep-ns) 600) "201-nosleep")
    (nr-check (= (getf h :ntsync-wait-ns) 2000) "202-wait-any")
    (nr-check (= (getf h :ntsync-p99-ns) 4000) "203-wait-p99")
    (nr-check (= (getf h :mux-late-ns) 314000) "204-mux-late")
    (nr-check (= (getf h :mux-p99-ns) 498200) "205-mux-p99"))
  (princ "2-concplan-host: PASS") (terpri))

;; 3. Verify static solver and runtime table pick +cc-sync-ntsync+ for multi-object waits on win-nt-raw
(let* ((tasks (list (make-conc-task :id 1 :role :latency :work-ns 100000 :switches 2 :label "main")
                    (make-conc-task :id 2 :role :compute :work-ns 100000 :switches 2 :label "worker")))
       (syncs (list (make-conc-sync :id 1 :wait-ns 500000 :wait-p99-ns 800000 :ready-fibers 0 :waiters 4 :late-weight 2 :fd-mux-p nil :label "multi-obj")))
       (plan (concplan-solve :win-nt-raw tasks syncs))
       (ver (concplan-verify :win-nt-raw tasks syncs plan))
       (tbl (concplan-make-rt-table :win-nt-raw)))
  (nr-check (eq (car ver) :ok) "301-plan-verify")
  (nr-check (= (ccrt-ntsync-nosleep-ns tbl) 600) "302-rt-nosleep")
  (nr-check (= (ccrt-ntsync-wait-ns tbl) 2000) "303-rt-wait")
  (nr-check (= (cc-rt-pick-sync tbl 500000 800000 0 4 1 0) +cc-sync-ntsync+) "304-rt-pick-multi")
  (nr-check (= (cc-rt-pick-sync tbl 150 200 0 1 10 0) +cc-sync-spin+) "305-rt-pick-spin")
  (nr-check (= (cc-rt-pick-sync tbl 2000000 4000000 0 200 1 1) +cc-sync-mux-wait+) "306-rt-pick-mux")
  (princ "3-concplan-solve: PASS") (terpri))

(princ "PASS sched_nt_raw") (terpri)
