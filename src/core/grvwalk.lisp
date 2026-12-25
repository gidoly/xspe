;;;; grvwalk.lisp - shared RVSDG region, gamma, and theta lowering walk for two-pass grv back ends.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared arch-neutral structured-control-flow walk for linear-order two-pass (walk 0 liveness,
;;;; walk 1 emission) grv back ends. DEFINE-GRV-WALK expands directly into static-subset functions
;;;; (<PREFIX>-REGION, <PREFIX>-ARM, <PREFIX>-OUTS-WRITE, <PREFIX>-GAMMA, <PREFIX>-THETA) with
;;;; zero run-time dispatch overhead:
;;;;   - region traversal of live, non-absorbed nodes in topological order (with optional batching
;;;;     of pure schedulable runs for targets with a local list scheduler);
;;;;   - gamma lowering (optional select-form fast path for small pure branches, plus structured
;;;;     then/else output materialization, pre-definition, arm walks, and post-use liveness);
;;;;   - theta lowering (carried-value initialization, loop body walk, continue-predicate clobber
;;;;     preservation, cycle-breaking parallel back-edge copy, and walk-0 liveness extension).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-grv-walk) :core))

(defmacro define-grv-walk (prefix &key mode pos pc tmps (tmps-cap 64) (max-carry 64)
                                       node use def refuse move
                                       sched-pure sched-run sched-in sched-out (sched-cap 512)
                                       gamma-sel-max gamma-sel gamma-vars gamma-then gamma-else gamma-end
                                       theta-vars theta-enter theta-body theta-pred-save
                                       theta-save theta-restore theta-branch theta-exit theta-extend-hook)
  "Define <PREFIX>-REGION, <PREFIX>-ARM, <PREFIX>-OUTS-WRITE, <PREFIX>-GAMMA, and <PREFIX>-THETA
   for a two-pass linear-order grv back end. Hooks with lambda lists take u32 arguments:
     (MOVE (o src) ...)                     emit register move O := SRC in walk 1
     (GAMMA-SEL (o p a b) ...)              emit select O := P ? A : B (when GAMMA-SEL-MAX is set)
     (GAMMA-THEN (p) ...)                   open structured gamma on predicate P
     (GAMMA-ELSE (p) ...)                   transition from then-arm to else-arm
     (GAMMA-END (p) ...)                    close structured gamma
     (THETA-ENTER () ...)                   before loop header PC capture
     (THETA-BODY () ...)                    after loop header PC capture, before body walk
     (THETA-PRED-SAVE (p) ...)              snapshot continue predicate P when back-edge clobbers it
     (THETA-SAVE (nx k) ...)                save cycle-breaking next value NX into (aref TMPS K)
     (THETA-RESTORE (o tr) ...)             move saved temp TR to O and release TR
     (THETA-BRANCH (p pred-clob top) ...)   emit conditional back-edge branch to TOP
     (THETA-EXIT () ...)                    after loop back-edge
     (THETA-EXTEND-HOOK (th) ...)           optional walk-0 hook before GRV-P-THETA-EXTEND"
  (labels ((sym (&rest parts) (intern (format nil "~{~A~}" parts) (symbol-package prefix)))
           (form (f &rest args)
             (cond ((null f) nil)
                   ((null (first f)) `(progn ,@(rest f)))
                   (t `(let ,(mapcar #'list (first f) args)
                         (declare (ignorable ,@(first f)) (type u32 ,@(first f)))
                         ,@(rest f))))))
    (let* ((region-fn (sym prefix "-REGION"))
           (arm-fn    (sym prefix "-ARM"))
           (outs-fn   (sym prefix "-OUTS-WRITE"))
           (gamma-fn  (sym prefix "-GAMMA"))
           (theta-fn  (sym prefix "-THETA"))
           (rv (gensym "R")) (firstv (gensym "FIRST")) (endv (gensym "END"))
           (xv (gensym "X")) (runv (gensym "RUN")) (iv (gensym "I"))
           (gv (gensym "G")) (kv (gensym "K")) (resv (gensym "RES")) (ov (gensym "O"))
           (thenv (gensym "THEN")) (elsev (gensym "ELSE")) (pv (gensym "P"))
           (nvv (gensym "NV")) (selv (gensym "SEL")) (av (gensym "A")) (bv (gensym "B"))
           (thv (gensym "TH")) (nv (gensym "N")) (startv (gensym "START")) (topv (gensym "TOP"))
           (initv (gensym "INIT")) (pclobv (gensym "PCLOB")) (tmpsv (gensym "TMPS"))
           (nxv (gensym "NX")) (mkv (gensym "MK"))
           (gvar-names (mapcar #'first gamma-vars))
           (tvar-names (mapcar #'first theta-vars))
           (gamma-branch-body
             `(let ,gamma-vars
                ,@(when gvar-names `((declare (type u32 ,@gvar-names))))
                (dotimes (,kv ,nvv)
                  (let ((,ov (grv-p-out ,gv ,kv)))
                    (declare (type u32 ,ov))
                    (when (and (/= (aref *grv-type* (grv-result ,thenv ,kv)) +grv-state+)
                               (= (grv-p-own-out-p ,gv ,ov) 1))
                      (,def ,ov))))
                ,(form gamma-then pv)
                (setq ,pos (+ ,pos 1))
                (,arm-fn ,thenv)
                (setq ,pos (+ ,pos 1))
                (,outs-fn ,gv ,thenv)
                ,(form gamma-else pv)
                (setq ,pos (+ ,pos 1))
                (,arm-fn ,elsev)
                (setq ,pos (+ ,pos 1))
                (,outs-fn ,gv ,elsev)
                (dotimes (,kv ,nvv)
                  (let ((,ov (grv-p-out ,gv ,kv)))
                    (declare (type u32 ,ov))
                    (when (and (/= (aref *grv-type* (grv-result ,thenv ,kv)) +grv-state+)
                               (= (grv-p-own-out-p ,gv ,ov) 1))
                      (,use ,ov))))
                ,(form gamma-end pv))))
      `(progn
         (defun ,region-fn (,rv ,firstv ,endv)
           (declare (type u32 ,rv ,firstv ,endv))
           ,(if sched-pure
                `(let ((,xv ,firstv) (,runv 0))
                   (declare (type u32 ,xv ,runv))
                   (loop
                     (when (>= ,xv ,endv) (return))
                     (when (and (= (aref *grv-region* ,xv) ,rv) (grv-live-p ,xv) (= (aref *grv-p-absorbed* ,xv) 0))
                       (if (= (,sched-pure ,xv) 1)
                           (progn
                             (when (>= ,runv ,sched-cap)
                               (,sched-run ,runv)
                               (dotimes (,iv ,runv) (,node (aref ,sched-out ,iv)))
                               (setq ,runv 0))
                             (setf (aref ,sched-in ,runv) ,xv)
                             (setq ,runv (+ ,runv 1)))
                           (progn
                             (when (> ,runv 0)
                               (,sched-run ,runv)
                               (dotimes (,iv ,runv) (,node (aref ,sched-out ,iv)))
                               (setq ,runv 0))
                             (,node ,xv))))
                     (setq ,xv (+ ,xv 1)))
                   (when (> ,runv 0)
                     (,sched-run ,runv)
                     (dotimes (,iv ,runv) (,node (aref ,sched-out ,iv)))))
                `(let ((,xv ,firstv))
                   (declare (type u32 ,xv))
                   (loop
                     (when (>= ,xv ,endv) (return))
                     (when (and (= (aref *grv-region* ,xv) ,rv) (grv-live-p ,xv) (= (aref *grv-p-absorbed* ,xv) 0))
                       (,node ,xv))
                     (setq ,xv (+ ,xv 1)))))
           nil)

         (defun ,arm-fn (,rv)
           (declare (type u32 ,rv))
           (,region-fn ,rv (aref *grv-rg-first* ,rv) (aref *grv-rg-end* ,rv)))

         (defun ,outs-fn (,gv ,rv)
           (declare (type u32 ,gv ,rv))
           (dotimes (,kv (aref *grv-rg-nres* ,rv))
             (let ((,resv (grv-result ,rv ,kv)) (,ov (grv-p-out ,gv ,kv)))
               (declare (type u32 ,resv ,ov))
               (when (and (/= (aref *grv-type* ,resv) +grv-state+) (= (grv-p-own-out-p ,gv ,ov) 1))
                 (,use ,resv)
                 (when (= ,mode 1) ,(form move ov resv)))))
           nil)

         (defun ,gamma-fn (,gv)
           (declare (type u32 ,gv))
           (let* ((,thenv (logand (aref *grv-imm* ,gv) #xFFFF))
                  (,elsev (logand (ash (aref *grv-imm* ,gv) -16) #xFFFF))
                  (,pv (grv-arg-of ,gv 0))
                  (,nvv (aref *grv-rg-nres* ,thenv))
                  ,@(when gamma-sel-max `((,selv (grv-p-gamma-sel-p ,gv ,gamma-sel-max)))))
             (declare (type u32 ,thenv ,elsev ,pv ,nvv ,@(when gamma-sel-max `(,selv))))
             (,use ,pv)
             ,(if gamma-sel-max
                  `(if (= ,selv 1)
                       (progn
                         (,arm-fn ,thenv)
                         (,arm-fn ,elsev)
                         (setq ,pos (+ ,pos 1))
                         (,use ,pv)
                         (dotimes (,kv ,nvv)
                           (let* ((,av (grv-result ,thenv ,kv)) (,bv (grv-result ,elsev ,kv)) (,ov (grv-p-out ,gv ,kv)))
                             (declare (type u32 ,av ,bv ,ov))
                             (when (and (/= (aref *grv-type* ,av) +grv-state+) (= (grv-p-own-out-p ,gv ,ov) 1))
                               (,use ,av)
                               (,use ,bv)
                               (,def ,ov)
                               ,(form gamma-sel ov pv av bv)))))
                       ,gamma-branch-body)
                  gamma-branch-body))
           nil)

         (defun ,theta-fn (,thv)
           (declare (type u32 ,thv))
           (let* ((,rv (wrap 32 (aref *grv-imm* ,thv)))
                  (,nv (aref *grv-nargs* ,thv))
                  (,startv 0)
                  (,topv 0))
             (declare (type u32 ,rv ,nv ,startv ,topv))
             (setq ,pos (+ ,pos 1) ,startv ,pos)
             (dotimes (,kv ,nv)
               (when (= (grv-p-theta-carry-p ,thv ,kv) 1)
                 (let ((,initv (grv-arg-of ,thv ,kv)) (,ov (grv-p-out ,thv ,kv)))
                   (declare (type u32 ,initv ,ov))
                   (,use ,initv)
                   (,def ,ov)
                   (when (= ,mode 1) ,(form move ov initv)))))
             ,(form theta-enter)
             (setq ,topv ,pc)
             ,(form theta-body)
             (setq ,pos (+ ,pos 1))
             (,arm-fn ,rv)
             (setq ,pos (+ ,pos 1))
             (let ((,pv (grv-result ,rv ,nv))
                   (,pclobv (grv-p-theta-pred-clobbered-p ,thv))
                   ,@theta-vars
                   (,tmpsv ,tmps))
               (declare (type u32 ,pv ,pclobv ,@tvar-names)
                        (type (simple-array (unsigned-byte 32) (,tmps-cap)) ,tmpsv))
               (,use ,pv)
               (when (= ,pclobv 1) ,(form theta-pred-save pv))
               (dotimes (,kv ,tmps-cap) (setf (aref ,tmpsv ,kv) +grv-none+))
               (dotimes (,kv (min ,nv ,max-carry))
                 (when (= (grv-p-theta-carry-p ,thv ,kv) 1)
                   (let ((,nxv (grv-result ,rv ,kv)))
                     (declare (type u32 ,nxv))
                     (,use ,nxv)
                     (when (and (= ,mode 1) (= (grv-p-theta-move-kind ,thv ,kv) 2))
                       ,(form theta-save nxv kv)))))
               (when (= ,mode 1)
                 (dotimes (,kv (min ,nv ,max-carry))
                   (let ((,mkv (grv-p-theta-move-kind ,thv ,kv)))
                     (declare (type u32 ,mkv))
                     (when (/= ,mkv 0)
                       (let ((,nxv (grv-result ,rv ,kv)) (,ov (grv-p-out ,thv ,kv)))
                         (declare (type u32 ,nxv ,ov))
                         (if (/= (aref ,tmpsv ,kv) +grv-none+)
                             ,(form theta-restore ov `(aref ,tmpsv ,kv))
                             ,(form move ov nxv)))))))
               (when (> ,nv ,max-carry) (,refuse 5))
               ,(form theta-branch pv pclobv topv))
             ,(form theta-exit)
             (when (= ,mode 0)
               ,@(when theta-extend-hook `(,(form theta-extend-hook thv)))
               (grv-p-theta-extend ,thv ,startv ,pos)))
           nil)))))
