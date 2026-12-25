;;;; worker.lisp - a map over a list in worker processes, for a long search at build time.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil's evaluator keeps its state in globals with no locks, so a search
;;;; runs on more cores in copies of ctil, not in threads
;;;; (tools/btil/src/worker.c). WORKER-MAP forks the workers after the setup
;;;; that the search needs. Each worker takes the next item that no worker
;;;; took yet, so a worker that ends a short item early takes the next one.
;;;; A worker prints the result of each item when the item ends, and sends
;;;; the printed results to ctil at its end. The printer labels what a result
;;;; holds more than once (*PRINT-CIRCLE*), so the result that ctil reads
;;;; back has the same structure, sharing included. Each result is printed
;;;; alone: it shares nothing with the result of another item, whichever
;;;; worker took the two. A result must read back (*PRINT-READABLY*): one
;;;; that holds a hash table, a struct or a function is its item's error.
;;;; What the function writes to *STANDARD-OUTPUT* comes back with
;;;; each item, and ctil writes it in item order. The tables of counts in
;;;; *WORKER-COUNTS* come back too: each worker counts its own items, and
;;;; ctil adds the counts to its tables. A worker that fails stops the
;;;; others, and the error names the item and the worker's own error. A
;;;; function that leaves the map (a THROW or a RETURN-FROM to a place outside
;;;; it) is such an error: only ctil itself goes on past the map.
;;;;
;;;; The results are the same with any count of workers only when FN gives
;;;; the same result for an item whatever items it did before (the cover's
;;;; memo table keeps only such results: tile.lisp, *COVER-SCRATCH*). A
;;;; global that FN sets keeps its new value in ctil with MAPCAR and not
;;;; in a worker, so FN binds one that the build keeps or kit.c reads (the x86
;;;; flag pairs' samples bind core's *UNDEFINED*: host-x86.lisp).
;;;;
;;;; ctil --workers gives the count (docs/ctil.md). With 1 worker without FAILED, in ECL
;;;; and where ctil has no fork (MS-DOS), WORKER-MAP is MAPCAR. It is MAPCAR
;;;; in a worker too: a map inside a map runs in the worker that meets it.

(in-package :core)

(defvar *workers* nil
  "the most workers a WORKER-MAP starts, or nil: as many as ctil --workers
   gives. 1 runs a map without FAILED as MAPCAR")

(defvar *worker-counts* nil
  "the symbols of the hash tables of counts (key -> integer) that a search
   adds to, so that the counts of the workers come back to ctil")

;;; ---- an effort budget ------------------------------------------------------------
;;; A search that may not end is cut at a count of its own steps, not at a time: each step calls
;;; EFFORT-CHECK, which counts it (isel: a form symexec runs, a SIMP it computes, a static split, a
;;; node the cover computes). The same search
;;; takes the same steps on any machine, at any load and in any worker, so what a budget cuts is the same
;;; in every build, and a search cut so can run again with a larger budget. The steps are the same only
;;; when the search's memo tables are its own (an earlier item's would spare it steps: GUEST-SEARCH
;;; gives each instruction its own). A count of objects made is not such a count: a global cache built
;;; on first use goes to whichever item uses it first in its worker.

(defvar *effort-used* 0 "the steps counted since the start (EFFORT-CHECK)")
(defvar *effort-limit* nil "nil, or the count of *EFFORT-USED* past which EFFORT-CHECK ends the work")
(defvar *effort-base* nil
  "nil, or *EFFORT-USED* when the outermost WITH-EFFORT began: *EFFORT-USED* less it is the effort the work under
   way (an instruction's search) has spent so far (EFFORT-SPENT)")

(defun effort-spent ()
  "the steps the outermost WITH-EFFORT's work has taken so far, or nil outside one"
  (and *effort-base* (- *effort-used* *effort-base*)))

(defun effort-check ()
  "count a step, and end the work under way (to WITH-EFFORT) when it is past *EFFORT-LIMIT*"
  (setq *effort-used* (+ *effort-used* 1))
  (when (and *effort-limit* (> *effort-used* *effort-limit*))
    (throw 'effort :past-budget))
  nil)

(defmacro with-effort ((budget) &body body)
  "BODY's values with at most BUDGET steps (EFFORT-CHECK's; nil: no budget) in it, or :PAST-BUDGET when it
   took more. A budget inside another keeps the smaller limit"
  (let ((b (gensym "BUDGET")))
    `(let* ((,b ,budget)
            (*effort-base* (or *effort-base* *effort-used*))
            (*effort-limit* (if ,b
                                (let ((mine (+ *effort-used* ,b)))
                                  (if *effort-limit* (min *effort-limit* mine) mine))
                                *effort-limit*)))
       (catch 'effort ,@body))))

(defun worker-count ()
  "the workers that a WORKER-MAP may start"
  (let ((n #+ctil (max 1 (%worker-count)) #-ctil 1))
    (if *workers* (min n *workers*) n)))

(defun worker-print (x)
  "X as a string that WORKER-READ gives back the same: every symbol with
   its package, and a label for what X holds more than once. An error when
   X holds an object that does not read back"
  (let ((*package* (find-package :keyword))
        (*print-circle* t)
        (*print-readably* t)
        (*print-pretty* nil))
    (prin1-to-string x)))

(defun worker-read (s)
  (let ((*package* (find-package :keyword)))
    (values (read-from-string s))))

#+ctil
(defun worker-run (fn items &optional limit)
  "in a worker: (((i result . output) ...) counts) for each item I that the
   worker takes: its result as WORKER-PRINT gives it, what FN writes to
   *STANDARD-OUTPUT*, and the counts of *WORKER-COUNTS* (an alist each)
   that its items made. A result is printed while its item is under way, so
   one that does not read back is that item's error. LIMIT: an item's
   seconds (WORKER-MAP's)"
  (dolist (s *worker-counts*)
    (clrhash (symbol-value s)))
  (list (loop for i = (if limit (%worker-next limit) (%worker-next))
              while i
              collect (let* ((result nil)
                             (output (with-output-to-string (*standard-output*)
                                       (setq result (funcall fn (nth i items))))))
                        (list* i (worker-print result) output)))
        (mapcar (lambda (s)
                  (let ((counts nil))
                    (maphash (lambda (k v) (push (cons k v) counts)) (symbol-value s))
                    counts))
                *worker-counts*)))

(defun worker-add-counts (counts)
  "add COUNTS (a worker's, as WORKER-RUN gives them) to the tables of
   *WORKER-COUNTS*"
  (loop for s in *worker-counts*
        for alist in counts
        do (loop for (k . v) in alist
                 do (incf (gethash k (symbol-value s) 0) v))))

(defun worker-failure (what names n status item text)
  "the error of a worker of N that failed: STATUS an exit status other than
   0 or minus a signal, ITEM the item it was on (or nil). Which worker took
   an item changes from run to run, so the error names the item"
  (error "~A: ~:[a worker of ~D~;~:*~(~A~), in one of ~D workers,~] failed: ~A"
         what (and item (nth item names)) n
         (cond ((minusp status)
                (format nil "signal ~D~:[~; (killed: where memory ran out, fewer workers help, ctil --workers N)~]"
                        (- status) (= status -9)))
               ((plusp (length text)) text)
               (t (format nil "exit status ~D" status)))))

(defun worker-map (fn items &key (what "worker-map") (name #'identity) limit failed)
  "(MAPCAR FN ITEMS), with the items in WORKER-COUNT workers at once. A
   result comes back as a printed form, so it holds only what prints and
   reads back (a hash table, a struct or a function in it is an error), and
   it shares nothing with another item's result. WHAT names the work in an
   error, and NAME gives the name of an item there.

   FAILED (a function of an item and a message): an item whose worker fails
   (an error in FN, a full container of ctil, LIMIT) has (FUNCALL FAILED
   item message) as its result, and the map goes on: the other workers go
   on with the items left, and the items the failed worker had done are
   done again (it sends its results at its end). A worker that a signal
   kills fails no item: its items are done again too, and a round that ends
   none is an error. An error in WITH-RUN-ERRORS is the map's all the same.
   LIMIT: the seconds an item
   may run by the clock (not on Win32: worker.c). In ECL, inside a worker
   and where ctil cannot start workers, an error in FN is still an error: only a
   worker isolates an item"
  #-ctil (mapcar fn items)
  #+ctil
  (cond ((and failed (plusp (%worker-count)))
         (worker-map-isolated fn items what name limit failed))
        ((<= (min (worker-count) (length items)) 1) (mapcar fn items))
        (t (worker-map-1 fn items what name limit))))

#+ctil
(defun worker-map-round (fn items limit keep)
  "one round of workers over ITEMS -> (results bad): RESULTS a vector of (result-text . output) by item,
   nil for an item no worker gave; BAD the failed workers' (status item . text)"
  (let ((n (min (worker-count) (length items))))
    (when (%worker-fork n (length items))
      ;; in a worker, which ends in %WORKER-DONE: a THROW or a RETURN-FROM
      ;; of FN to a place outside the map would run the rest of ctil's
      ;; program in the worker too
      (unwind-protect (%worker-done (worker-print (worker-run fn items limit)))
        (error "the function left the map with a throw or a return-from, which a worker cannot follow")))
    (let ((results (if keep (%worker-results t) (%worker-results)))
          (done (make-array (length items) :initial-element nil))
          (bad nil))
      (dolist (r results)
        (cond ((null (first r)))
              ((eql (first r) 0)
               (destructuring-bind (done-items counts) (worker-read (cddr r))
                 (worker-add-counts counts)
                 (dolist (d done-items)
                   (setf (aref done (car d)) (cdr d)))))
              (t (push r bad))))
      (list done (nreverse bad)))))

#+ctil
(defun worker-map-1 (fn items what name limit)
  "WORKER-MAP in workers: a worker that fails is the map's error"
  (destructuring-bind (done bad) (worker-map-round fn items limit nil)
    (when bad
      (destructuring-bind (status item . text) (first bad)
        (worker-failure what (mapcar name items) (min (worker-count) (length items)) status item text)))
    (loop for i from 0 below (length items)
          collect (let ((d (aref done i)))
                    (unless d
                      (error "~A: no worker gave item ~D (~(~A~))" what i (funcall name (nth i items))))
                    (write-string (cdr d))
                    (worker-read (car d))))))

#+ctil
(defun worker-map-isolated (fn items what name limit failed)
  "WORKER-MAP with FAILED: rounds of workers over the items not yet done, each failed item given FAILED's
   result. A round ends at least one item (done or failed), so the rounds end"
  (let* ((total (length items))
         (out (make-array total :initial-element nil))  ; (:done text . output) or (:failed . result)
         (todo (loop for i from 0 below total collect i)))
    (loop for round from 1
          while todo
          do (let ((sub (mapcar (lambda (i) (nth i items)) todo)))
               (destructuring-bind (done bad) (worker-map-round fn sub limit t)
                 (loop for i in todo for k from 0
                       when (aref done k) do (setf (aref out i) (cons :done (aref done k))))
                 (dolist (b bad)
                   (destructuring-bind (status item . text) b
                     (when (eql status 4)       ; the run's error, not the item's (WITH-RUN-ERRORS)
                       (worker-failure what (mapcar name sub) (min (worker-count) (length sub)) status item text))
                     (if item
                         (let ((i (nth item todo)))
                           (unless i
                             (error "~A: round ~D: worker item ~D is out of range for ~D remaining items"
                                    what round item (length todo)))
                           (setf (aref out i)
                                 (cons :failed (funcall failed (nth i items)
                                                        (if (plusp (length text)) text (format nil "exit status ~D" status))))))
                         ;; a worker that failed on no item (its end), or that a signal killed, which cannot say on
                         ;; which: the round's items are done again
                         (unless (some (lambda (i) (aref out i)) todo)
                           (worker-failure what (mapcar name sub) (min (worker-count) (length sub))
                                           status item text)))))
                 (setq todo (remove-if (lambda (i) (aref out i)) todo)))))
    (loop for i from 0 below total
          collect (let ((d (aref out i)))
                    (if (eq (car d) :failed)
                        (cdr d)
                        (progn (write-string (cddr d))
                               (worker-read (cadr d))))))))
