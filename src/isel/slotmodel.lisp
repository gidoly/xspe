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
  (export '(slot-file-model slot-pair-ops)))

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

  (defun slot-park-entries (state file w all kept host &optional (model nil model-p))
    "-> ((slots home get-cost put-cost) ...): the places of WIDTH W in FILE's family (REGS-LANES) outside
     FILE itself and KEPT, reachable via a register/view in ALL and proved by LANE-PRICE on HOST"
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
                  (push (list slots
                              (slot-lane-name state w (first entries))
                              (first best-get) (first best-put))
                        out)))))))))

  (defun slot-park-places (state file w all kept host &optional (model nil model-p))
    "-> ((home get-cost put-cost) ...): SLOT-PARK-ENTRIES without their storage slots"
    (mapcar #'cdr (if model-p
                      (slot-park-entries state file w all kept host model)
                      (slot-park-entries state file w all kept host))))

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

  (defun slot-slice-places (slots w)
    "split SLOTS (total width a multiple of W) into consecutive W-bit slot lists"
    (let ((total (reduce #'+ slots :key #'third :initial-value 0))
          (out nil))
      (when (and (> total 0) (zerop (mod total w)))
        (dotimes (lane (floor total w) (nreverse out))
          (let ((lo (* lane w))
                (hi (* (1+ lane) w))
                (at 0)
                (where nil))
            (dolist (s slots)
              (destructuring-bind (u slsb sw) s
                (let ((a (max lo at))
                      (b (min hi (+ at sw))))
                  (when (< a b)
                    (push (list u (+ slsb (- a at)) (- b a)) where)))
                (incf at sw)))
            (push (nreverse where) out))))))

  (defun slot-wider-widths (state file w)
    "distinct widths > W (multiples of W) in FILE's family of STATE, ascending"
    (let ((ws nil))
      (dolist (name (regs-family state file))
        (let ((bits (let ((*isa-context* state))
                      (static-value (rf-width (regs-file state name)) nil))))
          (when (and (integerp bits) (> bits w) (zerop (mod bits w)))
            (pushnew bits ws))))
      (sort ws #'<)))

  (defun slot-wider-containers (state file w slot-home)
    "-> ((k . (((home . file) ...) ...)) ...): wider K-lane family containers (K > 1) whose lane 0 is
     in :vec/:wide and whose every W-bit lane maps to a home in SLOT-HOME"
    (let ((by-k nil))
      (dolist (uw (slot-wider-widths state file w) (nreverse by-k))
        (let ((k (floor uw w))
              (containers nil))
          (dolist (place (regs-lanes state file uw))
            (let* ((chunks (slot-slice-places (first place) w))
                   (resolved (and (= (length chunks) k)
                                  (mapcar (lambda (ch) (gethash ch slot-home)) chunks))))
              (when (and resolved
                         (every #'identity resolved)
                         (member (cdr (first resolved)) '(:vec :wide) :test #'eq))
                (push resolved containers))))
          (when containers
            (push (cons k (nreverse containers)) by-k))))))

  (defun slot-pair-costs (containers-by-k file-names moves spill)
    "derive :PAIR-COSTS from CONTAINERS-BY-K: 0 for pairs of distinct lanes sharing a wider family unit
     (:vec-pair for 2-lane :vec-rooted, :vec-evex-pair for any 2-lane, :vec-quad for any 4-lane), plus
     explicit :spill entries so spilling never undercuts keeping a value in a register"
    (let ((pairs nil)
          (zero-by-role (make-hash-table :test 'eq))
          (mmat (compute-move-matrix file-names moves)))
      (flet ((mv (from to)
               (if (eq from to) 0 (gethash (cons from to) mmat +rc-inf+)))
             (add-pair (role fa fb cost)
               (unless (find-if (lambda (e)
                                  (and (eq (first e) role) (eq (second e) fa) (eq (third e) fb)))
                                pairs)
                 (push (list role fa fb cost) pairs)
                 (when (= cost 0)
                   (push (cons fa fb) (gethash role zero-by-role))))))
        (dolist (kc containers-by-k)
          (let ((k (car kc))
                (cs (cdr kc)))
            (cond ((= k 2)
                   (dolist (c cs)
                     (let ((f0 (cdr (first c)))
                           (f1 (cdr (second c))))
                       (when (eq f0 :vec)
                         (add-pair :vec-pair f0 f1 0)
                         (add-pair :vec-pair f1 f0 0))
                       (add-pair :vec-evex-pair f0 f1 0)
                       (add-pair :vec-evex-pair f1 f0 0))))
                  (t
                   (let ((role (if (= k 4) :vec-quad (intern (format nil "VEC-PACK-~D" k) :keyword))))
                     (dolist (c cs)
                       (let ((fs (mapcar #'cdr c)))
                         (loop for x on fs
                               do (loop for y on (cdr x)
                                        do (add-pair role (car x) (car y) 0)
                                           (add-pair role (car y) (car x) 0))))))))))
        (maphash (lambda (role zps)
                   (dolist (f file-names)
                     (let ((best +rc-inf+))
                       (dolist (zp zps)
                         (let ((mf (mv f (car zp)))
                               (ms (mv :vec (cdr zp))))
                           (when (and (< mf +rc-inf+) (< ms +rc-inf+))
                             (setq best (min best (+ mf spill ms))))))
                       (when (< best +rc-inf+)
                         (add-pair role f :spill best)
                         (add-pair role :spill f best))))
                   (let ((best-both +rc-inf+))
                     (dolist (zp zps)
                       (let ((ma (mv :vec (car zp)))
                             (mb (mv :vec (cdr zp))))
                         (when (and (< ma +rc-inf+) (< mb +rc-inf+))
                           (setq best-both (min best-both (+ spill ma spill mb))))))
                     (when (< best-both +rc-inf+)
                       (add-pair role :spill :spill best-both))))
                 zero-by-role)
        (nreverse pairs))))

  (defun slot-home-groups (containers-by-k)
    "partition family-unit homes from CONTAINERS-BY-K (widest K first)"
    (let ((seen (make-hash-table :test 'eq))
          (groups nil))
      (dolist (kc (sort (copy-list containers-by-k) #'> :key #'car) (nreverse groups))
        (dolist (c (cdr kc))
          (let ((homes (mapcar #'car c)))
            (unless (some (lambda (h) (gethash h seen)) homes)
              (dolist (h homes) (setf (gethash h seen) t))
              (push homes groups)))))))

  (defun slot-pair-ops (groups &key (pair-role :vec-pair) (quad-role :vec-quad))
    "build regclass :PAIR-OPS from wider-form operand GROUPS, each (REGS WEIGHT) where REGS is 2 (ymm)
     or 4 (zmm) guest 128-bit vector names read together and WEIGHT is a finite non-negative integer
     (0 gives no preference). Duplicate pairs sum their weights."
    (let ((counts (make-hash-table :test 'equal))
          (order nil))
      (dolist (g groups)
        (destructuring-bind (regs weight) g
          (unless (and (integerp weight) (>= weight 0))
            (error "slot-pair-ops: weight ~S must be a finite non-negative integer" weight))
          (when (> weight 0)
            (let ((role (case (length regs)
                          (2 pair-role)
                          (4 quad-role)
                          (otherwise (error "slot-pair-ops: expected 2 or 4 registers, got ~S" regs)))))
              (loop for x on regs
                    do (dolist (r2 (cdr x))
                         (unless (eq (car x) r2)
                           (let ((key (list role (car x) r2)))
                             (unless (gethash key counts) (push key order))
                             (incf (gethash key counts 0) weight)))))))))
      (mapcar (lambda (k) (append k (list (gethash k counts)))) (nreverse order))))

  (defun slot-share-write-costs (state file w host model model-p containers home-reg home-groups)
    "derive :SHARE-WRITE-COSTS from CONTAINERS and HOST: when a W-bit write to FILE zeroes upper
     lanes of a UW-bit container (LANE-WRITE-ZEROES-UPPER-P), price lane-0 write preservation
     (LANE-PRESERVE-PRICE: VINSERT/VPBLENDD) per (upper-tier, lane0-file), with per-container slot
     counts and total container count"
    (when (and host containers home-groups)
      (let ((pcache (make-hash-table :test 'equal))
            (tier-costs (make-hash-table :test 'eq))
            (tier-slots (make-hash-table :test 'eq)))
        (dolist (kc containers)
          (let* ((k (car kc))
                 (cs (cdr kc))
                 (uw (* k w)))
            (when (if model-p
                      (lane-write-zeroes-upper-p host state file w uw model)
                      (lane-write-zeroes-upper-p host state file w uw))
              (dolist (c cs)
                (let* ((f0 (cdr (first c)))
                       (ckey (cons f0 uw))
                       (pcost (multiple-value-bind (hit found) (gethash ckey pcache)
                                (if found
                                    hit
                                    (let* ((reg (gethash (car (first c)) home-reg 0))
                                           (put (if model-p
                                                    (lane-preserve-price host uw w reg model)
                                                    (lane-preserve-price host uw w reg))))
                                      (setf (gethash ckey pcache) (if put (first put) +rc-inf+))))))
                       (counts (make-hash-table :test 'eq)))
                  (dolist (lane (rest c))
                    (let ((fj (cdr lane)))
                      (incf (gethash fj counts 0))
                      (let* ((fc (gethash fj tier-costs))
                             (old (assoc f0 fc)))
                        (if old
                            (when (< pcost (cdr old)) (setf (cdr old) pcost))
                            (setf (gethash fj tier-costs) (acons f0 pcost fc))))))
                  (maphash (lambda (fj cnt)
                             (when (> cnt (gethash fj tier-slots 0))
                               (setf (gethash fj tier-slots) cnt)))
                           counts))))))
        (let ((tiers nil))
          (maphash (lambda (fj fc)
                     (let ((pos (remove-if-not (lambda (e) (> (cdr e) 0)) fc)))
                       (when pos
                         (push (list fj (gethash fj tier-slots 1) (nreverse pos)) tiers))))
                   tier-costs)
          (when tiers
            (list :write-roles '(:vec-write :vec-evex-write)
                  :tiers (sort tiers #'string< :key (lambda (tr) (symbol-name (first tr))))
                  :units (length home-groups)))))))

  (defun slot-file-model (state file &key (model nil model-p) abi host (move 1) (spill 10) (name :slots))
    "-> regclass's model (MAKE-HOST-FILE-MODEL) of STATE's vector FILE for the host MODEL (a model's name, as
     REGS-REACHED takes it) and ABI (its :callee-saved-bits), the files :vec, :wide and :park (all lanes
     of FILE's family from REGS-LANES, proved and priced on HOST by LANE-PRICE), plus wider family
     :pair-costs, :home-groups, :spill-roles, and :share-write-costs; MOVE a register move's price, SPILL a
     store and a load's. MODEL given as nil: a model with no feature, so no encoding that needs one"
    (let* ((mk (if model-p (list :model model) nil))
           (kept (and abi (mapcar #'first (abi-callee-saved-slots abi state))))
           (free (lambda (ns) (remove-if (lambda (n) (member (regs-unit state file n) kept)) ns)))
           (all (funcall free (apply #'regs-reached state file mk)))
           (every (funcall free (apply #'regs-reached state file :every t mk)))
           (wide (remove-if (lambda (n) (member n every)) all))
           (w (rf-unit-bits state (regs-file state file)))
           (slot-home (make-hash-table :test 'equal))
           (home-reg (make-hash-table :test 'eq))
           (upper-clobber (and host (if model-p
                                        (lane-upper-clobber-p host model)
                                        (lane-upper-clobber-p host))))
           (files (list (make-regfile-spec :name :vec :width w :regs (slot-names file every)
                                           :roles `((:vec . 0) (:vec-write . 0) (:vec-evex . 0)
                                                    (:vec-evex-write . 0) (:call . ,spill)
                                                    (:vzeroupper . 0)))))
           (moves nil))
      (loop for n in every for h in (slot-names file every)
            do (setf (gethash (regs-slots state file n) slot-home) (cons h :vec)
                     (gethash h home-reg) n))
      (when wide
        (let ((whomes (slot-names file wide)))
          (setq files (append files (list (make-regfile-spec :name :wide :width w :regs whomes
                                                             :roles `((:vec-evex . 0) (:vec-evex-write . 0)
                                                                      (:call . ,spill) (:vzeroupper . 0))))))
          (setq moves (append moves (list (list :wide :vec move) (list :vec :wide move))))
          (loop for n in wide for h in whomes
                do (setf (gethash (regs-slots state file n) slot-home) (cons h :wide)
                         (gethash h home-reg) n))))
      (let* ((entries (if model-p
                          (slot-park-entries state file w all kept host model)
                          (slot-park-entries state file w all kept host)))
             (groups (slot-park-groups (mapcar #'cdr entries))))
        (loop for ((get-cost . put-cost) . regs) in groups
              for i from 0
              for fname = (if (= i 0) :park (intern (format nil "PARK-~D" (1+ i)) :keyword))
              for clob-cost = (+ get-cost spill put-cost)
              do (setq files (append files (list (make-regfile-spec
                                                  :name fname :width w :regs regs
                                                  :roles (list (cons :call clob-cost)
                                                               (cons :vzeroupper
                                                                     (if upper-clobber clob-cost 0)))))))
                 (setq moves (append moves (list (list fname :vec get-cost) (list :vec fname put-cost))))
                 (dolist (h regs)
                   (let ((e (find h entries :key #'second :test #'eq)))
                     (when e (setf (gethash (first e) slot-home) (cons h fname)))))))
      (let* ((fnames (mapcar (lambda (f) (getf f :name)) files))
             (containers (slot-wider-containers state file w slot-home))
             (pair-costs (slot-pair-costs containers fnames moves spill))
             (home-groups (slot-home-groups containers))
             (share-write (slot-share-write-costs state file w host model model-p
                                                  containers home-reg home-groups)))
        (make-host-file-model :name name :files files :moves moves :spill-cost spill
                              :pair-costs pair-costs :home-groups home-groups
                              :spill-roles '((:call . 0) (:vzeroupper . 0))
                              :share-write-costs share-write)))))
