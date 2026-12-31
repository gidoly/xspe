;;;; addrspace.lisp - what lies where in a system's address space, and the searched way from a guest's to its host's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One form for both sides. A guest's space says what must be reached, a host's what must be missed; Windows is
;;;; one or the other by where it stands. It is written by hand for a system that places things itself (an operating
;;;; system, a loader). A machine whose hardware places them says so once, in its bus map (DEFBUSMAP), and its space is
;;;; to be derived from that (#4415).
;;;;
;;;;   (defspace NAME (:bits 32           ; how wide an address is
;;;;                   :page 4096         ; what a mapping's place and size are multiples of
;;;;                   :sum 2 :disp t     ; a host: the registers one access adds for nothing, and whether a constant too
;;;;                   :twice t)          ; a host: one memory can be mapped at two places
;;;;     (LINE AT SIZE WHO option...) ...)
;;;;
;;;; WHO chose the line's place:
;;;;
;;;;   :fixed   the hardware or the program's file
;;;;   :told    the system, and the guest learns it from a call. It stays where the system puts it (:weakenable, #4415)
;;;;   :ours    the kit: the search places the line, at AT when it can (nil: anywhere)
;;;;   :asked   the guest, at run time, somewhere in the line: all of it counts
;;;;   :kept    the system's own, for nobody
;;;;
;;;; Options: :align BYTES; :least BYTES, the line may be as small as this, in steps of its :align; :is LINE, the
;;;; same memory as LINE (a mirror). What no line names is free on a host and never touched by a guest.
;;;;
;;;; SPACE-PLAN gives the cheapest map by the host's cost model, with a place for every :ours line of both sides:
;;;;
;;;;   (:base)          the host's addresses are wider: a base register over the guest's whole space
;;;;   (:same)          a: the guest's address is the host's
;;;;   (:add D)         a + D
;;;;   (:xor K D)       (a XOR K) + D
;;;;   (:and M D)       (a AND M) + D
;;;;   (:sign K D)      a + D, and K more where bit 31 is set
;;;;
;;;; all modulo 2^32. What holds for it, over the declared lines only: no two lines meet (a mirror and its line do, at
;;;; the same byte), none meets a line of the host, and a line stays in one piece, so that an access across any
;;;; address of it, and a host call with a length, see it whole. PLAN-FAULT is that check by intervals, on the
;;;; finished plan; tests/core/addrproof.lisp puts the same three sentences to the SAT solver.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defspace find-space space-top space-identity space-line-at space-line-size space-guest-va-bounds
            space-plan space-plan-or-why plan-map plan-places plan-at
            plan-size plan-host-at plan-price plan-fault map-value map-form
            build-plan build-identity-admissible-p build-line-at build-line-size))

  (defstruct (space-line (:conc-name sl-)) name at size who (align 1) least is)
  (defstruct (space (:conc-name space-)) name (bits 32) (page 4096) (sum 1) disp twice identity lines)
  (defstruct (plan (:conc-name plan-)) guest host map price places)   ; places: (line guest-at size host-at)

  (defparameter *spaces* nil)
  (defun space-top (s) (ash 1 (space-bits s)))

  (defun find-space (name)
    (or (cdr (assoc name *spaces* :test #'same-name-p)) (error "no address space ~S (defspace)" name)))

  (defun space-declared-p (name)
    (and (assoc name *spaces* :test #'same-name-p) t))

  (defun space-line (space name)
    (let ((s (if (space-p space) space (find-space space))))
      (or (find name (space-lines s) :key #'sl-name :test #'same-name-p)
          (error "the address space ~(~A~) has no line ~S" (space-name s) name))))

  (defun space-line-at (space name)
    (let ((l (space-line space name)))
      (or (sl-at l) (error "~(~A ~A~) has no place of its own: the plan has it (plan-at)" space name))))
  (defun space-line-size (space name) (sl-size (space-line space name)))

  (defun space-guest-va-bounds (space)
    "return (values lo hi): min guest at and max (+ at size) over all non-:kept guest lines.
     When given a PLAN, reads (plan-places plan) so :ours guest lines are included."
    (let ((lo nil) (hi nil))
      (if (plan-p space)
          (dolist (p (plan-places space) (values lo hi))
            (destructuring-bind (l at size h) p
              (declare (ignore l h))
              (when at
                (let ((e (+ at size)))
                  (setq lo (if lo (min lo at) at)
                        hi (if hi (max hi e) e))))))
          (let ((s (if (space-p space) space (find-space space))))
            (dolist (l (space-lines s) (values lo hi))
              (when (and (not (eq (sl-who l) :kept)) (sl-at l))
                (let ((a (sl-at l)) (e (+ (sl-at l) (sl-size l))))
                  (setq lo (if lo (min lo a) a)
                        hi (if hi (max hi e) e)))))))))

  (defun sl-end (l) (+ (sl-at l) (sl-size l)))
  (defun spans-meet-p (a a-end b b-end) (and (< a b-end) (< b a-end)))
  (defun up-to (n align) (* align (ceiling n align)))
  (defun down-to (n align) (* align (floor n align)))

  (defun space-slip (s)
    "what is wrong with the row S itself, or nil"
    (let ((lines (space-lines s)))
      (dolist (l lines nil)
        (flet ((bad (what &rest args)
                 (return-from space-slip
                   (format nil "address space ~(~A~), line ~(~A~): ~?" (space-name s) (sl-name l) what args))))
          (unless (member (sl-who l) '(:fixed :told :ours :asked :kept)) (bad "~S is not who chose a place" (sl-who l)))
          (unless (and (integerp (sl-size l)) (> (sl-size l) 0)) (bad "it has no size"))
          (unless (or (sl-at l) (eq (sl-who l) :ours)) (bad "only a line of :ours may have no place"))
          (when (and (sl-at l) (> (sl-end l) (ash 1 (space-bits s)))) (bad "it runs past the end of the space"))
          (unless (every (lambda (n) (or (null n) (= 0 (mod n (space-page s))))) (list (sl-at l) (sl-size l) (sl-least l)))
            (bad "it is not whole pages of ~D bytes" (space-page s)))
          (when (sl-is l)
            (let ((of (find (sl-is l) lines :key #'sl-name :test #'same-name-p)))
              (when (or (null of) (sl-is of) (> (sl-size l) (sl-size of)))
                (bad "a mirror of ~(~A~), which is no line at least as long" (sl-is l)))))
          (dolist (m (cdr (member l lines)))
            (when (same-name-p (sl-name l) (sl-name m)) (bad "named twice"))
            (when (and (sl-at l) (sl-at m) (spans-meet-p (sl-at l) (sl-end l) (sl-at m) (sl-end m))
                       (not (eq (sl-who l) :ours)) (not (eq (sl-who m) :ours)))
              (bad "it meets ~(~A~)" (sl-name m))))))))

  (defun read-space (name options lines)
    (apply #'make-space :name name
           :lines (mapcar (lambda (l)
                            (destructuring-bind (line at size who &key (align 1) least is) l
                              (make-space-line :name line :at at :size size :who who
                                               :align (max align (getf options :page 4096)) :least least :is is)))
                          lines)
           options))

  (defun add-space (name options lines)
    (let* ((s (read-space name options lines)) (slip (space-slip s)))
      (when slip (error "~A" slip))
      (setq *spaces* (acons name s (remove name *spaces* :key #'car :test #'same-name-p)))
      name)))

(defmacro defspace (name options &body lines)
  "the address space of the system NAME (this file's head)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (add-space ',name ',options ',lines)))

;;; ---- the maps --------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun map-form (map a)
    "the core expression of the host's address, before (wrap 32 ...), of the guest's address A; (:base) gives A,
     over the base register"
    (destructuring-bind (kind &optional (k 0) (d 0)) map
      (flet ((plus (x d) (if (eql d 0) x (list '+ x d))))
        (ecase kind
          (:base a)
          (:same a)
          (:add (plus a k))
          (:xor (plus (list 'logxor a k) d))
          (:and (plus (list 'logand a k) d))
          (:sign (plus (list '+ a (list 'logand (list 'ash (list 'sext 32 a) -31) k)) d))))))

  (defun map-value (map a)
    (destructuring-bind (kind &optional (k 0) (d 0)) map
      (ecase kind
        ((:base :same) a)
        (:add (mod (+ a k) (ash 1 32)))
        (:xor (mod (+ (logxor a k) d) (ash 1 32)))
        (:and (mod (+ (logand a k) d) (ash 1 32)))
        (:sign (mod (+ a d (if (logbitp 31 a) k 0)) (ash 1 32))))))

  (defun map-grain (map &optional (top (ash 1 32)))
    "between two multiples of this the map is one displacement"
    (flet ((low (n) (if (= n 0) (ash 1 32) (logand n (- n)))))
      (case (car map)
        (:xor (low (second map)))
        (:and (low (- (1- (ash 1 32)) (second map))))
        (:sign (ash 1 31))
        (t top))))

  (defun map-spans (map at end &optional (top (ash 1 32)))
    "where [AT, END) goes: ((host-at . host-end) ...) in the guest's order, neighbours joined"
    (if (member (car map) '(:base :same))
        (list (cons at end))
        (let ((grain (map-grain map top)) (out nil))
          (loop while (< at end)
                do (let* ((e (min end (* grain (1+ (floor at grain))))) (h (map-value map at)))
                     (if (and out (= (cdar out) h))
                         (incf (cdar out) (- e at))
                         (push (cons h (+ h (- e at))) out))
                     (setq at e)))
          (nreverse out))))

  (defun map-price (kind host model)
    "what a map of KIND adds to one access on HOST, in COST-UNITS' thousandths under MODEL: each operation, but the
     last sum when the host's addressing makes it (:sum registers, :disp)"
    (flet ((ops (&rest forms)
             (let ((n 0))
               (dolist (f forms n)
                 (incf n (or (cost-units (cost-sem-entry (list f) model))
                             (error "the cost model ~S has no price for ~S, so no map can be chosen" model f)))))))
      (+ (if (or (member kind '(:base :same)) (space-disp host)) 0 (ops '(+ a b)))
         (ecase kind
           ((:same :add) 0)
           (:base (if (space-identity host) 1 0))
           (:xor (ops '(logxor a b)))
           (:and (ops '(logand a b)))
           (:sign (+ (ops '(ash a -31) '(logand a b)) (if (>= (space-sum host) 2) 0 (ops '(+ a b)))))))))

;;; ---- the search --------------------------------------------------------------------------------

  (defun sizes-of (l sizes)
    "how long the line L is: what SIZES ((line . size) ...) says, or its least"
    (or (cdr (assoc l sizes)) (sl-least l) (sl-size l)))

  (defun space-holes (space &optional sizes)
    "what no line of SPACE but the kit's own takes: ((at . end) ...)"
    (let ((at 0) (out nil) (top (space-top space))
          (used (sort (loop for l in (space-lines space)
                            unless (eq (sl-who l) :ours) collect (cons (sl-at l) (+ (sl-at l) (sizes-of l sizes))))
                      #'< :key #'car)))
      (dolist (u used)
        (when (< at (car u)) (push (cons at (car u)) out))
        (setq at (max at (cdr u))))
      (when (< at top) (push (cons at top) out))
      (nreverse out)))

  (defun holes-less (holes at end)
    (loop for (a . e) in holes
          when (< a (min e at)) collect (cons a (min e at))
          when (< (max a end) e) collect (cons (max a end) e)))

  (defun holes-hold-p (holes at end)
    (some (lambda (h) (and (<= (car h) at) (<= end (cdr h)))) holes))

  (defun mirror-line (guest l) (and (sl-is l) (space-line guest (sl-is l))))

  (defun place-line (l size at map host-holes &optional (top (ash 1 32)))
    "the host's place of the guest's line L, SIZE bytes at AT, or nil: it is cut, or it has no room"
    (let ((spans (map-spans map at (+ at size) top)))
      (and (null (cdr spans)) (holes-hold-p host-holes (caar spans) (cdar spans)) (list l at size (caar spans)))))

  (defun guest-spots (size align map guest-holes host-holes &optional (top (ash 1 32)))
    "places of SIZE bytes in the guest's holes that MAP puts into the host's, lowest first"
    (let ((grain (map-grain map top)) (out nil)
          (turns (if (member (car map) '(:base :same)) '(0) (list 0 (- top) top))))
      (loop for (g . g-end) in guest-holes
            do (loop while (< g g-end)
                     do (let* ((e (if (member (car map) '(:base :same))
                                      g-end
                                      (min g-end (* grain (1+ (floor g grain))))))
                               (delta (- (map-value map g) g)))
                          (if (eq (car map) :base)
                              (let ((lo (up-to g align)) (hi (down-to (- e size) align)))
                                (when (<= lo hi) (pushnew lo out) (pushnew hi out)))
                              (loop for (h . h-end) in host-holes
                                    do (dolist (turn turns)
                                         (let ((lo (up-to (max g (- h delta turn)) align))
                                               (hi (down-to (- (min e (- h-end delta turn)) size) align)))
                                           (when (<= lo hi) (pushnew lo out) (pushnew hi out))))))
                          (setq g e))))
      (sort out #'<)))

  (defun place-ours (lines map guest-holes host-holes &optional (top (ash 1 32)) (guest-top top))
    "a place for each of LINES ((line size side) ...), SIDE :guest (under MAP) or :host -> the places, or :none"
    (if (null lines)
        (if (and (eq (car map) :base)
                 (not (some (lambda (h) (>= (- (cdr h) (car h)) guest-top)) host-holes)))
            :none
            nil)
        (destructuring-bind (l size side) (first lines)
          (let ((spots (if (eq side :guest)
                           (guest-spots size (sl-align l) map guest-holes host-holes top)
                           (loop for (a . e) in host-holes
                                 for lo = (up-to a (sl-align l))
                                 when (<= (+ lo size) e) collect lo
                                 when (<= (+ lo size) e) collect (down-to (- e size) (sl-align l))))))
            (when (sl-at l) (push (sl-at l) spots))
            (dolist (at spots :none)
              (let ((p (cond ((and (eq side :guest) (eq (car map) :base))
                              (and (holes-hold-p guest-holes at (+ at size)) (list l at size at)))
                             ((eq side :guest)
                              (and (holes-hold-p guest-holes at (+ at size)) (place-line l size at map host-holes top)))
                             (t
                              (and (holes-hold-p host-holes at (+ at size)) (list l nil size at))))))
                (when p
                  (let ((rest (place-ours (rest lines) map
                                          (if (eq side :guest) (holes-less guest-holes at (+ at size)) guest-holes)
                                          (if (and (eq side :guest) (eq (car map) :base))
                                              host-holes
                                              (holes-less host-holes (fourth p) (+ (fourth p) size)))
                                          top guest-top)))
                    (unless (eq rest :none) (return (cons p rest)))))))))))

  (defun try-map (guest host map sizes)
    "the places of all lines under MAP; or nil, and the two lines that meet, or the one that is cut or has no room"
    (let ((holes (space-holes host)) (top (space-top host)) (gtop (space-top guest)) (places nil) (ours nil))
      (dolist (l (space-lines guest))
        (let ((size (sizes-of l sizes)))
          (case (sl-who l)
            (:kept nil)
            (:ours (push (list l size :guest) ours))
            (t (if (eq (car map) :base)
                   (if (> (+ (sl-at l) size) gtop)
                       (return-from try-map (values nil (list :past (sl-name l) (sl-at l))))
                       (push (list l (sl-at l) size (sl-at l)) places))
                   (let* ((p (place-line l size (sl-at l) map holes top)) (of (mirror-line guest l))
                          (q (and of (find of places :key #'first)))
                          (spans (map-spans map (sl-at l) (+ (sl-at l) size) top)))
                     (cond ((and q (null (cdr spans)) (= (caar spans) (fourth q)))   ; the mirror goes where its line went
                            (push (list l (sl-at l) size (fourth q)) places))
                           ((and p (or (null of) (space-twice host)))
                            (push p places)
                            (setq holes (holes-less holes (fourth p) (+ (fourth p) size))))
                           (t (return-from try-map (values nil (map-clash guest host map sizes l places)))))))))))
      (dolist (l (space-lines host))
        (when (eq (sl-who l) :ours) (push (list l (sizes-of l sizes) :host) ours)))
      (setq ours (stable-sort (nreverse ours) #'> :key #'second))
      (let ((put (place-ours ours map (space-holes guest sizes) holes top gtop)))
        (if (eq put :none)
            (values nil (list :no-room (mapcar (lambda (o) (sl-name (first o))) ours)))
            (let ((all (append (nreverse places) put)))
              (when (and (eq (car map) :same) (> (space-bits host) 32) (space-identity host))
                (let ((g-hi nil) (gpage (space-page host)))
                  (dolist (p all)
                    (when (second p)
                      (let ((e (+ (fourth p) (third p))))
                        (setq g-hi (if g-hi (max g-hi e) e)))))
                  (when g-hi
                    (let ((g-end (+ g-hi gpage)))
                      (when (> g-end top)
                        (return-from try-map (values nil (list :past 'guard g-hi))))
                      (dolist (k (space-lines host))
                        (when (and (not (eq (sl-who k) :ours))
                                   (spans-meet-p g-hi g-end (sl-at k) (sl-end k)))
                          (return-from try-map (values nil (list :meet :host 'guard g-hi (sl-name k) (sl-at k))))))
                      (dolist (p all)
                        (when (and (null (second p))
                                   (spans-meet-p g-hi g-end (fourth p) (+ (fourth p) (third p))))
                          (return-from try-map (values nil (list :meet :host 'guard g-hi (sl-name (first p)) (fourth p))))))))))
              all)))))

  (defun map-clash (guest host map sizes l places)
    "why the guest's line L has no place under MAP"
    (let* ((end (+ (sl-at l) (sizes-of l sizes))) (spans (map-spans map (sl-at l) end (space-top host))))
      (if (cdr spans)
          (list :cut (sl-name l) (+ (sl-at l) (- (cdar spans) (caar spans))))
          (destructuring-bind (h . h-end) (first spans)
            (let ((p (find-if (lambda (p) (spans-meet-p h h-end (fourth p) (+ (fourth p) (third p)))) places))
                  (k (find-if (lambda (k) (and (not (eq (sl-who k) :ours))
                                               (spans-meet-p h h-end (sl-at k) (sl-end k))))
                              (space-lines host))))
              (cond ((and (null p) (null k) (sl-is l) (not (space-twice host)))
                     (list :twice (sl-name l) (sl-is l) h (fourth (find (mirror-line guest l) places :key #'first))))
                    (p (list :meet :guest (sl-name l) h (sl-name (first p)) (fourth p)))
                    (k (list :meet :host (sl-name l) h (sl-name k) (sl-at k)))
                    (t (list :past (sl-name l) h))))))))

  (defun edge-moves (lines host align)
    "the displacements that put a line of LINES ((at . end) ...) against an edge of the host's holes: when any
     displacement holds, sliding it until a line stops it gives one of these"
    (let ((out (list 0)) (top (space-top host)))
      (loop for (h . h-end) in (space-holes host)
            do (loop for (at . end) in lines
                     do (pushnew (mod (up-to (- h at) align) top) out)
                        (pushnew (mod (down-to (- h-end end) align) top) out)))
      (sort out #'<)))

  (defun guest-spans (guest sizes &optional (part (constantly t)))
    (loop for l in (space-lines guest)
          when (and (sl-at l) (not (eq (sl-who l) :kept)) (funcall part (sl-at l)))
            collect (cons (sl-at l) (+ (sl-at l) (sizes-of l sizes)))))

  (defparameter *map-step* (ash 1 24) "the step of an XOR's or an AND's constant in the search")

  (defun map-candidates (kind guest host sizes)
    "the maps of KIND worth a look"
    (let ((align (max (space-page guest) (space-page host))) (top (space-top host)))
      (labels ((moves (map)   ; the lines after the map, then slid to the host's edges
                 (edge-moves (loop for (at . end) in (guest-spans guest sizes)
                                   for spans = (map-spans map at end top)
                                   collect (cons (caar spans) (cdar spans)))
                             host align))
               (whole-p (map)
                 (loop for (at . end) in (guest-spans guest sizes) never (cdr (map-spans map at end top)))))
        (ecase kind
          ((:base :same) (list (list kind)))
          (:add (mapcar (lambda (d) (list :add d)) (moves '(:add 0))))
          ((:xor :and)
           (loop for n from 1 below (floor top *map-step*)
                 for k = (if (eq kind :xor) (* n *map-step*) (- (1- top) (* n *map-step*)))
                 when (whole-p (list kind k 0))
                   append (mapcar (lambda (d) (list kind k d)) (moves (list kind k 0)))))
          (:sign
           (let ((low (edge-moves (guest-spans guest sizes (lambda (at) (not (logbitp 31 at)))) host align))
                 (high (edge-moves (guest-spans guest sizes (lambda (at) (logbitp 31 at))) host align)))
             (loop for d in low
                   append (loop for e in high unless (= d e) collect (list :sign (mod (- e d) top) d)))))))))

  (defun grow-steps (guest host sizes)
    "SIZES with one line a step longer, for each line that may still grow, in the rows' order"
    (loop for l in (append (space-lines guest) (space-lines host))
          for now = (sizes-of l sizes)
          when (< now (sl-size l))
            collect (acons l (min (sl-size l) (+ now (sl-align l))) (remove l sizes :key #'car))))

  (defun fit-kind (guest host kind)
    "the first map of KIND that holds the lines at their least sizes, then each line grown while one of them still does
     -> map and places, or nil and why the best of them failed"
    (let ((map nil) (places nil) (sizes nil) (why nil))
      (flet ((fit (sizes)
               (dolist (m (map-candidates kind guest host sizes) nil)
                 (multiple-value-bind (p w) (try-map guest host m sizes)
                   (when p (return (list m p)))
                   (when (or (null why) (eq (car w) :no-room)) (setq why w))))))
        (let ((first (fit nil)))
          (when first
            (setq map (first first) places (second first))
            (loop (let ((better (dolist (s (grow-steps guest host sizes) nil)
                                  (let ((f (fit s))) (when f (return (cons s f)))))))
                    (unless better (return))
                    (setq sizes (first better) map (second better) places (third better)))))))
      (if map (values map places) (values nil why))))

  (defun space-kinds (host model)
    "the kinds of map there are on HOST with their prices, the cheapest first"
    (stable-sort (mapcar (lambda (k) (cons k (map-price k host model)))
                         (if (> (space-bits host) 32)
                             (if (space-identity host) '(:same :base) '(:base))
                             '(:same :add :and :xor :sign)))
                 #'< :key #'cdr))

  (defun say-why (guest host why)
    (let ((g (string-downcase (space-name guest))) (h (string-downcase (space-name host))))
      (ecase (car why)
        (:meet (destructuring-bind (side l at m m-at) (cdr why)
                 (format nil "~A on ~A: ~(~A~), which would be at ~8,'0X, meets ~A's ~(~A~) at ~8,'0X" g h l at
                         (if (eq side :host) h g) m m-at)))
        (:cut (format nil "~A on ~A: ~(~A~) would be cut at ~8,'0X" g h (second why) (third why)))
        (:twice (format nil "~A on ~A: ~(~A~), the same memory as ~(~A~), would be at ~8,'0X and it at ~8,'0X, and ~A maps nothing twice"
                        g h (second why) (third why) (fourth why) (fifth why) h))
        (:past (format nil "~A on ~A: ~(~A~), which would be at ~8,'0X, runs past the end of the space" g h (second why) (third why)))
        (:no-room (format nil "~A on ~A: no room for all of ~{~(~A~)~^, ~}" g h (second why))))))

  (defun space-plan-or-why (guest host &key (model 'generic-cpu) map)
    "the plan of GUEST's space on HOST's (names or SPACEs) under the cost MODEL, or nil and why the cheapest kind of map
     holds none. MAP forces one, for a test: it is held to the same rules"
    (let ((guest (if (space-p guest) guest (find-space guest))) (host (if (space-p host) host (find-space host))) (why nil))
      (when (> (space-bits guest) (space-bits host))
        (error "the address space ~(~A~) has ~D bits, wider than ~(~A~)'s ~D"
               (space-name guest) (space-bits guest) (space-name host) (space-bits host)))
      (flet ((done (map places)
               (let ((p (make-plan :guest guest :host host :map map :places places :price (map-price (car map) host model))))
                 (let ((fault (plan-fault p)))
                   (when fault (error "the search's own plan is wrong: ~A" fault)))
                 p)))
        (if map
            (multiple-value-bind (places w) (try-map guest host map nil)
              (if places (done map places) (values nil (say-why guest host w))))
            (loop for (kind) in (space-kinds host model)
                  do (multiple-value-bind (m places) (fit-kind guest host kind)
                       (when m (return (done m places)))
                       (unless why (setq why places)))
                  finally (return (values nil (say-why guest host why))))))))

  (defun space-plan (guest host &rest keys)
    (multiple-value-bind (plan why) (apply #'space-plan-or-why guest host keys)
      (or plan (error "no map: ~A" why))))

;;; ---- the plan, read ------------------------------------------------------------------------------

  (defun plan-place (plan name)
    (or (find name (plan-places plan) :key (lambda (p) (sl-name (first p))) :test #'same-name-p)
        (error "the plan of ~(~A on ~A~) has no line ~S" (space-name (plan-guest plan)) (space-name (plan-host plan)) name)))
  (defun plan-at (plan name) "the guest's address of the line NAME" (second (plan-place plan name)))
  (defun plan-size (plan name) (third (plan-place plan name)))
  (defun plan-host-at (plan name) (fourth (plan-place plan name)))

  (defun plan-fault (plan)
    "what is wrong with PLAN, or nil: the three sentences of this file's head, from the plan alone"
    (let* ((guest (plan-guest plan)) (host (plan-host plan)) (map (plan-map plan)) (places (plan-places plan))
           (base-p (eq (car map) :base)) (htop (space-top host)) (gtop (space-top guest)))
      (flet ((name (p) (sl-name (first p))))
        (dolist (l (append (space-lines guest) (space-lines host)))
          (unless (or (eq (sl-who l) :kept) (find l places :key #'first)
                      (and (not (eq (sl-who l) :ours)) (find l (space-lines host))))
            (return-from plan-fault (format nil "~(~A~) has no place" (sl-name l)))))
        (dolist (p places)
          (destructuring-bind (l at size h) p
            (when (and at (not (eq (sl-who l) :ours)) (/= at (sl-at l)))
              (return-from plan-fault (format nil "~(~A~) was moved" (name p))))
            (when (and at (not (equal (map-spans map at (+ at size) htop) (list (cons h (+ h size))))))
              (return-from plan-fault (format nil "~(~A~) is not one piece at ~8,'0X" (name p) h)))
            (when (> (+ h size) (if (and base-p at) gtop htop))
              (return-from plan-fault (format nil "~(~A~) runs past the end of the space" (name p))))
            (unless (and base-p at)
              (dolist (k (space-lines host))
                (when (and (not (eq (sl-who k) :ours)) (spans-meet-p h (+ h size) (sl-at k) (sl-end k)))
                  (return-from plan-fault (format nil "~(~A~) meets the host's ~(~A~)" (name p) (sl-name k))))))
            (when (and at (eq (sl-who l) :ours))
              (dolist (k (space-lines guest))
                (when (and (eq (sl-who k) :kept) (spans-meet-p at (+ at size) (sl-at k) (sl-end k)))
                  (return-from plan-fault (format nil "~(~A~) is in the guest's ~(~A~)" (name p) (sl-name k))))))
            (dolist (q (cdr (member p places)))
              (destructuring-bind (m m-at m-size m-h) q
                (when (and at m-at (spans-meet-p at (+ at size) m-at (+ m-at m-size)))
                  (return-from plan-fault (format nil "~(~A and ~A~) meet in the guest's space" (name p) (name q))))
                (when (and (or (not base-p) (and at m-at) (and (null at) (null m-at)))
                           (spans-meet-p h (+ h size) m-h (+ m-h m-size))
                           (not (and (= h m-h) at m-at (same-name-p (or (sl-is l) (sl-name l)) (or (sl-is m) (sl-name m))))))
                  (return-from plan-fault (format nil "~(~A and ~A~) meet" (name p) (name q))))))))
        nil)))

;;; ---- the build's own plan ------------------------------------------------------------------------

  (defun build-plan ()
    "the plan of the build's machine on its host, or nil: a build with no model (a test), a machine that declares no space,
     or a host whose places are still given by hand (:host-space nil, cmake/switch.cmake). :host-space names an IA-32
     host's row; without it the host's addresses are wider than the guest's. :space-map forces the map, for a test"
    (let* ((b (find-model 'build nil)) (machine (and b (getf b :machine))) (host (getf b :host-space :wide)))
      (when (and machine host (= (getf b :mem-size #x100000000) #x100000000) (space-declared-p machine))
        (space-plan machine host :map (getf b :space-map)))))

  (defun build-identity-admissible-p ()
    "true iff the build's address-space plan selects identity mapping (:same)"
    (let ((plan (build-plan)))
      (and plan (equal (plan-map plan) '(:same)))))

  (defun build-plan-of (space)
    "the build's plan when it is the guest SPACE's, else nil"
    (let ((plan (build-plan))) (and plan (same-name-p (space-name (plan-guest plan)) space) plan))))

(defmacro build-line-at (space line)
  "the guest's address of LINE of SPACE: the plan's in a build of that machine, else the declared one"
  (let ((plan (build-plan-of space))) (if plan (plan-at plan line) (space-line-at space line))))
(defmacro build-line-size (space line &optional other)
  "LINE's bytes, as BUILD-LINE-AT; without a plan OTHER, when it is given"
  (let ((plan (build-plan-of space))) (if plan (plan-size plan line) (or other (space-line-size space line)))))
