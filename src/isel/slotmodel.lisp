;;;; slotmodel.lisp - a host's vector slots as regclass.lisp's file model: where a value may live, and its prices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The placement of a block's vector values (guest registers and plan temporaries) is regclass.lisp's
;;;; problem (SOLVE-REGISTER-PLACEMENT): values with weighted uses and live ranges, homes in files of a
;;;; capacity, prices for a use in each file and for a move between files, and :spill (memory). This file
;;;; makes that model from the host's description, with nothing written by hand:
;;;;
;;;;   :vec   the units of the vector file every encoding names (src/core/regs.lisp, REGS-REACHED :every),
;;;;          less those of which the ABI keeps a bit across a call (ABI-CALLEE-SAVED-SLOTS): any form's
;;;;          operand there costs nothing more
;;;;   :wide  the units only the widest encoding names (x86-64's xmm16-xmm31 with AVX-512VL): an operand of
;;;;          a form of that encoding costs nothing more; any other form's moves it to :vec and back (the
;;;;          old bounce of a non-EVEX form, now a reach price)
;;;;   :park  the family's other places of the vector width (src/core/regs.lisp, REGS-LANES: e.g. x86-64's
;;;;          ymmh n, and zmmh n's two lanes with AVX-512), where a value waits while it is not read: a use
;;;;          moves it to :vec by the lane's get and back by its put (lanes.lisp, LANE-PRICE, proved and
;;;;          priced by the build's cost model); any lane no proved form reaches is dropped
;;;;
;;;; A value's uses are the roles :vec (any form's operand) and :vec-evex (an operand of a form of the
;;;; widest encoding only). The prices are the cost model's: MOVE, a vector register move, and SPILL, a
;;;; store and a load of the state, are the caller's (the recompiler's emitter knows which forms it writes).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun slot-names (file numbers)
    "the homes of FILE's registers NUMBERS as regclass names them: keywords, FILE and the number (:XMM5)"
    (mapcar (lambda (n) (intern (format nil "~A~D" (symbol-name file) n) :keyword)) numbers))

  (defun slot-lane-name (state width entry)
    "the home of a REGS-LANES entry (NAME N LANE) of WIDTH bits: :NAMEn when NAME's width equals WIDTH,
     else :NAMEn.LANE"
    (destructuring-bind (name n lane) entry
      (let* ((f (regs-file state name))
             (bits (let ((*isa-context* state)) (static-value (rf-width f) nil))))
        (intern (if (eql bits width)
                    (format nil "~A~@[~D~]" (symbol-name name) n)
                    (format nil "~A~@[~D~].~D" (symbol-name name) n lane))
                :keyword))))

  (defun slot-enclosing-lsb (state file w view-name n lane)
    "if register N of VIEW-NAME (of STATE) holds FILE's register N in its low W bits and LANE > 0, return
     LANE's bit offset; nil otherwise (FILE itself, or a separate storage half like ymmh/zmmh)"
    (when (> lane 0)
      (let* ((f-slots (regs-slots state file n))
             (v-slots (regs-slots state view-name n))
             (fs (first f-slots))
             (vs (first v-slots)))
        (when (and (= (length f-slots) 1) fs vs
                   (= (first fs) (first vs))
                   (= (second fs) (second vs))
                   (<= (third fs) (third vs)))
          (* lane w)))))

  (defun slot-park-places (state file w all kept host &optional (model nil model-p))
    "-> ((home get-cost put-cost) ...): the places of WIDTH W in FILE's family (REGS-LANES) outside FILE
     itself and KEPT, reachable via a register/view in ALL and proved by LANE-PRICE on HOST"
    (when host
      (let ((f-name (symbol-name file))
            (out nil))
        (dolist (place (regs-lanes state file w) (nreverse out))
          (let ((slots (first place))
                (entries (rest place)))
            (unless (or (some (lambda (s) (member (first s) kept)) slots)
                        (find-if (lambda (e)
                                   (and (string= (symbol-name (first e)) f-name) (= (third e) 0)))
                                 entries))
              (let ((best-get nil) (best-put nil) (best-sum nil))
                (dolist (e entries)
                  (destructuring-bind (vname vn vlane) e
                    (let ((lsb (and (member vn all)
                                    (slot-enclosing-lsb state file w vname vn vlane))))
                      (when lsb
                        (let ((uw (let ((*isa-context* state))
                                    (static-value (rf-width (regs-file state vname)) nil))))
                          (multiple-value-bind (get put)
                              (if model-p
                                  (lane-price host uw w lsb vn model)
                                  (lane-price host uw w lsb vn))
                            (when (and get put)
                              (let ((sum (+ (first get) (first put))))
                                (when (or (null best-sum) (< sum best-sum)
                                          (and (= sum best-sum) (< (first get) (first best-get))))
                                  (setq best-get get best-put put best-sum sum))))))))))
                (when best-sum
                  (push (list (slot-lane-name state w (first entries))
                              (first best-get) (first best-put))
                        out)))))))))

  (defun slot-park-groups (places)
    "group (HOME GET PUT) PLACES by (GET . PUT), sorted cheapest first"
    (let ((groups nil))
      (dolist (p places)
        (let* ((key (cons (second p) (third p)))
               (g (assoc key groups :test #'equal)))
          (if g (push (first p) (cdr g)) (push (list key (first p)) groups))))
      (sort (mapcar (lambda (g) (cons (car g) (nreverse (cdr g)))) groups)
            (lambda (a b)
              (let ((sa (+ (caar a) (cdar a)))
                    (sb (+ (caar b) (cdar b))))
                (or (< sa sb) (and (= sa sb) (< (caar a) (caar b)))))))))

  (defun slot-file-model (state file &key (model nil model-p) abi host (move 1) (spill 10) (name :slots))
    "-> regclass's model (MAKE-HOST-FILE-MODEL) of STATE's vector FILE for the host MODEL (a model's name, as
     REGS-REACHED takes it) and ABI (its :callee-saved-bits), the files :vec, :wide and :park (all lanes
     of FILE's family from REGS-LANES, proved and priced on HOST by LANE-PRICE); MOVE a register move's
     price, SPILL a store and a load's. MODEL given as nil: a model with no feature, so no encoding that
     needs one"
    (let* ((mk (if model-p (list :model model) nil))
           (kept (and abi (mapcar #'first (abi-callee-saved-slots abi state))))
           (free (lambda (ns) (remove-if (lambda (n) (member (regs-unit state file n) kept)) ns)))
           (all (funcall free (apply #'regs-reached state file mk)))
           (every (funcall free (apply #'regs-reached state file :every t mk)))
           (wide (remove-if (lambda (n) (member n every)) all))
           (w (rf-unit-bits state (regs-file state file)))
           (files (list (make-regfile-spec :name :vec :width w :regs (slot-names file every)
                                           :roles '((:vec . 0) (:vec-evex . 0)))))
           (moves nil))
      (when wide
        (setq files (append files (list (make-regfile-spec :name :wide :width w :regs (slot-names file wide)
                                                           :roles '((:vec-evex . 0))))))
        (setq moves (append moves (list (list :wide :vec move) (list :vec :wide move)))))
      (let ((groups (slot-park-groups (if model-p
                                          (slot-park-places state file w all kept host model)
                                          (slot-park-places state file w all kept host)))))
        (loop for ((get-cost . put-cost) . regs) in groups
              for i from 0
              for fname = (if (= i 0) :park (intern (format nil "PARK-~D" (1+ i)) :keyword))
              do (setq files (append files (list (make-regfile-spec :name fname :width w :regs regs :roles nil))))
                 (setq moves (append moves (list (list fname :vec get-cost) (list :vec fname put-cost))))))
      (make-host-file-model :name name :files files :moves moves :spill-cost spill))))
