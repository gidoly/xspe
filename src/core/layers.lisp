;;;; layers.lisp - a picture of layers and sprites, said once: a pixel's instructions, and what a line works out for them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Most machines with a video chip and no frame buffer show one kind of picture: maps of small cells that scroll,
;;;; sprites out of the same kind of cells, an order among them, a dot that lets through what lies behind, and a table of
;;;; colours. DEFLAYERS says one. From it come a DEFREGS and a DEFISA with the instructions of a pixel, so the processor's
;;;; code (DEFINE-EXECUTOR) and a graphics chip's graph (DEFINE-PIXEL-NODES), and what the machine works out as a line
;;;; begins (LIB:DEFINE-LAYER-ROWS, src/lib/layerrows.lisp): the line's values and the search for its sprites.
;;;;
;;;;   (deflayers mode4 "what it is"
;;;;     (:size 256 192)                    ; dots a line, lines
;;;;     (:memory vram 16384 8)             ; words, bits a word; read as (vram PLACE) by anything
;;;;     (:chip r 16 8)                     ; the same, but no dot can read it: registers, a table of sprites
;;;;     (:chip pal 32 8 :dot)              ; a table that a dot reads, at a place of its own: in a :BEAM's span, so the program may
;;;;                                        ; write it mid-line. Bits a word divide 32; the place's bits cannot reach past the table
;;;;     (:colours 32)                      ; how many colour numbers there are; the machine gives each one's colour
;;;;     (:let (NAME FORM) ...)             ; names for what follows. X and Y are the dot's place
;;;;     (:cells tile vram (8 8) 4 BIT)     ; cells of 8 x 8 dots of 4 bits. BIT says where bit PLANE of the dot at COLUMN and ROW
;;;;                                        ; of cell CELL lies: counted in bits from the memory's first one, a word's lowest first
;;;;     (:backdrop FORM)                   ; the colour number behind all
;;;;     (:layer map                        ; a map, or a mask: whatever has a colour at a dot
;;;;       (:when TEST)                     ; it is on, for a whole line
;;;;       (:let ...)
;;;;       (:at ACROSS DOWN)                ; the dot's place in the map: the names PX and PY from here on
;;;;       (:cell tile FORM :flip-x TEST :flip-y TEST)  ; the cell that lies there: COLUMN and ROW, the dot's place in it, and DOT
;;;;       (:shows TEST)                    ; it has a colour here. Left out: DOT is not 0; without a cell, always
;;;;       (:colour FORM) (:rank FORM))     ; its colour number; the smallest rank is in front, of two equal the one said first
;;;;     (:sprites objects (n 64)           ; a table of 64, N the number in it; the first is in front, with (n 64 :last) the last
;;;;       (:when TEST) (:let ...)
;;;;       (:end TEST) (:skip TEST)         ; the table ends before N; N is no sprite
;;;;       (:next FORM STEPS)               ; the table is a list: after N comes FORM, and 0, or a number past the table, ends it. STEPS,
;;;;                                        ; which the line may change, are how many it looks at; left out, as many as the table has
;;;;       (:size WIDE TALL)
;;;;       (:row FORM)                      ; which row of it the line shows: the name ROW. It is on the line for 0 to TALL - 1
;;;;       (:most 8 overflow)               ; so many on a line, and what the machine calls it when there is one more
;;;;       (:order FORM)                    ; of those on the line the one with the least is in front, of two equal the first (or :LAST)
;;;;       (:meet collision TEST)           ; what the machine calls it when two on the line have a dot of the screen where TEST
;;;;                                        ; holds. Left out: where both show
;;;;       (:carry NAME MOST FORM)          ; a number from 0 to MOST that goes from sprite to sprite of a line: 0 for the first, and
;;;;                                        ; what FORM makes of it for the next one. Dots that are left, a sprite that hides the rest
;;;;       (:along NAME MOST FORM)          ; a number from 0 to MOST that goes along the table, whether an entry is on the line or not:
;;;;                                        ; it becomes FORM at each entry, and there NAME is what it was at the one before, 0 before
;;;;                                        ; the first. So a sprite hangs on the one before it. Said before the :ROW
;;;;       (:tell late TEST)                ; what the machine calls it when TEST holds for a sprite on the line
;;;;       (:left FORM)                     ; the dot where it begins: the name ACROSS, the dot's place in it
;;;;       (:around 512)                    ; the dots are counted round: what leaves on one side comes in on the other
;;;;       (:cell tile FORM :flip-x TEST :flip-y TEST)  ; COLUMN and ROW are its place in the sprite, turned; or (:dot FORM)
;;;;       (:shows TEST) (:colour FORM) (:rank FORM)
;;;;       (:drawn TEST))                   ; it has the dot, but its colour is only seen where TEST holds
;;;;     (:mix FORM)                        ; last: the colour number that is seen, of NUMBER and RANK, those of what is in front, and
;;;;                                        ; of what the parts say with (:value NAME MOST FORM), a number from 0 to MOST: a layer's
;;;;                                        ; counts where it does not show too, a sprite's is that of the sprite that has the dot
;;;;     (:beam 32 (NAME MOST) ...)         ; the program may write a :CHIP's words while a line is drawn: 32 times at most that
;;;;                                        ; change what a dot sees. The NAMEs are what the chip's clocked part gives at each dot, a
;;;;                                        ; number from 0 to MOST each. Said after the :SIZE; a part's :WHEN is then asked at each dot
;;;;     (:pairs collision TEST (A B) ...)) ; what the machine calls it when A and B, two of those names or of the :LET's tests, are
;;;;                                        ; there at one dot where TEST holds, with the pair's place in this list. NIL is no pair
;;;;
;;;; Among the sprites the first that shows has the dot, whatever its rank; its rank is then set against the layers'. That is
;;;; what these chips do: a sprite behind a map still hides the sprite behind it.
;;;;
;;;; Nobody says what is worked out when. A form changes with nothing, with the line (Y, a :CHIP's word, a memory's word at
;;;; such a place), with the sprite on the line (N, ROW) or with the dot. The largest parts of a dot's forms that no dot changes
;;;; become values the processor works out once: registers of the line, or a sprite's bits in the line's list, each as wide
;;;; as the form can be (LAYERS-RANGE). So a sprite whose cell no dot changes brings its bytes along, a map that scrolls by
;;;; the column reads its scroll at each dot, and both are the same words here.
;;;;
;;;; The sprites of a line are a list in a memory of the picture, LIST. One instruction draws any of them, by the number in
;;;; its word, and a line's program has as many as the line needs. A graphics chip that draws rectangles need not run them all
;;;; for every dot: it draws each sprite over its own dots, with that one instruction, into a picture of the sprites' registers
;;;; (LAYERS-APART), and the line's program reads those there.
;;;;
;;;; A place that can leave its memory wraps round at the memory's size, as address lines do; where that is no power of two,
;;;; the form is refused.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(deflayers layers-of))

  (defvar *layers* nil "((name . what DEFLAYERS keeps for LIB:DEFINE-LAYER-ROWS) ...)")
  (defun layers-of (name) (or (cdr (assoc name *layers*)) (error "no DEFLAYERS ~S" name)))

  ;; while a DEFLAYERS is read
  (defvar *layers-files* nil "((name kind words bits) ...), KIND :MEMORY or :CHIP")
  (defvar *layers-names* nil "((name . own) ...): what a name of the text is here, a name of the picture's own or a number")
  (defvar *layers-env* nil "((own rate range) ...)")
  (defvar *layers-lets* nil "((own form) ...) of one layer or table of sprites, the last first")
  (defvar *layers-dots* nil "((own form) ...): the picture's :LETs that a dot changes, each part's instruction has those that it needs")
  (defvar *layers-given* nil "the names of what a :BEAM gives at each dot")
  (defvar *layers-line* nil "the line's registers: ((form register range) ...), the last first")
  (defvar *layers-own* nil "a sprite's bits: ((form name place width range) ...), PLACE the first one's in its words; the last first")

  ;; what a form changes with
  (defconstant +rate-never+ 0) (defconstant +rate-line+ 1) (defconstant +rate-sprite+ 2) (defconstant +rate-dot+ 3)

  (defun layers-sym (fmt &rest args) (intern (apply #'format nil fmt args) *package*))
  (defun layers-file (x) (and (consp x) (assoc (car x) *layers-files* :test #'same-name-p)))
  (defun layers-known (own) (or (cdr (assoc own *layers-env*)) (error "deflayers: ~S has no meaning here" own)))
  (defun layers-ones (n) "the smallest 2^k - 1 that is not below N" (1- (ash 1 (integer-length n))))

  (defun layers-name (name rate range &optional (kept range))
    "NAME is known from here on -> its own name, another one where the picture has NAME already. KEPT is its range by *LAYERS-KEPT*"
    (let ((own (if (assoc name *layers-env* :test #'same-name-p) (layers-sym "~A-~D" name (length *layers-env*)) name)))
      (push (list own rate range kept) *layers-env*)
      (push (cons name own) *layers-names*)
      own))

  ;; ---- a form: its words, how large it can be, what it changes with

  (defvar *layers-kept* nil "true: a part that no dot changes is as large as its register can be, as the search for a pixel's code takes it")

  (defun layers-before-p (x) "no dot changes X, and it is no number" (< +rate-never+ (layers-rate x) +rate-dot+))

  (defun layers-range (x)
    "the least and the most that X, one of LAYERS-FORM, can be, (lo hi); or :BOOL, a test"
    (when (and *layers-kept* (layers-before-p x))
      (let* ((*layers-kept* nil) (r (layers-range x)))
        (return-from layers-range
          (cond ((eq r :bool) r)
                ((< (first r) 0) (let ((top (ash 1 (1- (layers-width r))))) (list (- top) (1- top))))
                (t (list 0 (layers-ones (second r))))))))
    (labels ((num (y) (let ((r (layers-range y))) (if (eq r :bool) (error "deflayers: a test where a number is wanted: ~S" y) r)))
             (bits (y) (let ((r (num y))) (if (< (first r) 0) (error "deflayers: bits of a number that can be below 0: ~S" y) r)))
             (above-0 (y) (let ((r (num y))) (if (< (first r) 1) (error "deflayers: a division by a number that can be 0: ~S" y) r)))
             (ends (f a b)
               (let ((all (list (funcall f (first a) (first b)) (funcall f (first a) (second b))
                                (funcall f (second a) (first b)) (funcall f (second a) (second b)))))
                 (list (reduce #'min all) (reduce #'max all))))
             (fold (f &optional (parts (cdr x))) (reduce (lambda (a b) (ends f a b)) (mapcar #'num parts))))
      (cond ((integerp x) (list x x))
            ((member x '(t nil)) :bool)
            ((atom x) (if *layers-kept* (third (layers-known x)) (second (layers-known x))))
            ((layers-file x) (list 0 (1- (ash 1 (fourth (layers-file x))))))
            (t (ecase (car x)
                 (+ (let ((before (if *layers-kept* (remove-if-not #'layers-before-p (cdr x)) nil)))
                      ;; LAYERS-DOT makes one value of them
                      (if (cdr before) (fold #'+ (cons `(+ ,@before) (remove-if #'layers-before-p (cdr x)))) (fold #'+))))
                 (* (fold #'*)) (min (fold #'min)) (max (fold #'max))
                 (- (if (cddr x) (fold #'-) (let ((r (num (second x)))) (list (- (second r)) (- (first r))))))
                 (ash (ends #'ash (num (second x)) (num (third x))))
                 (logand (let ((plain (remove-if (lambda (r) (< (first r) 0)) (mapcar #'num (cdr x)))))
                           (if plain (list 0 (reduce #'min (mapcar #'second plain))) (error "deflayers: LOGAND of numbers that can all be below 0: ~S" x))))
                 ((logior logxor) (list 0 (layers-ones (reduce #'max (mapcar (lambda (y) (second (bits y))) (cdr x))))))
                 (mod (bits (second x)) (list 0 (1- (second (above-0 (third x))))))
                 (floor (ends (lambda (a b) (values (floor a b))) (num (second x)) (above-0 (third x))))
                 (if (let ((a (layers-range (third x))) (b (layers-range (fourth x))))
                       (cond ((and (eq a :bool) (eq b :bool)) :bool)
                             ((or (eq a :bool) (eq b :bool)) (error "deflayers: a choice between a test and a number: ~S" x))
                             (t (list (min (first a) (first b)) (max (second a) (second b)))))))
                 ((= /= < <= > >=) (mapc #'num (cdr x)) :bool)
                 ((and or not) :bool))))))

  (defun layers-table-p (file) "a :CHIP that a dot reads" (eq (fifth file) :dot))
  (defun layers-table-words (file) (ceiling (* (third file) (fourth file)) 32))
  (defun layers-table-at (file)
    "the word of a span where FILE's table begins: the tables lie first, in the order they were said"
    (loop for f in (reverse *layers-files*) until (eq f file) when (layers-table-p f) sum (layers-table-words f)))

  (defun layers-table-read (file place)
    "the instruction's reading of FILE's table at PLACE, which a dot changes: the word of the dot's span, the entry in it"
    (let* ((width (fourth file)) (per (floor 32 width)) (at (layers-table-at file))
           (word `(reg spans (logand (+ (reg span-at) ,@(when (> at 0) (list at)) ,(if (= per 1) place `(ash ,place ,(- (1- (integer-length per))))))
                                     *layers-span-mask*))))
      (cond ((= per 1) word)
            (t `(logand (ash ,word (- (ash (logand ,place ,(1- per)) ,(1- (integer-length width))))) ,(1- (ash 1 width)))))))

  (defun layers-place (place file)
    "PLACE, one of LAYERS-FORM, held inside FILE"
    ;; a table that a dot reads is not clamped: the bits of the place cannot reach past it
    (when (and (layers-table-p file) (= (layers-rate place) +rate-dot+))
      (destructuring-bind (lo hi) (let ((*layers-kept* t)) (layers-range place))
        (unless (and (<= 0 lo) (< hi (third file)))
          (error "deflayers: a dot's place in ~A goes from ~D to ~D by its bits, and ~A has ~D words" (first file) lo hi (first file) (third file))))
      (return-from layers-place place))
    (destructuring-bind (lo hi) (let ((*layers-kept* (= (layers-rate place) +rate-dot+))) (layers-range place))
      (cond ((and (<= 0 lo) (< hi (third file))) place)
            ((= (logcount (third file)) 1) `(logand ,place ,(1- (third file))))
            (t (error "deflayers: a place from ~D to ~D in ~A, which has ~D words" lo hi (first file) (third file))))))

  (defun layers-fold (x)
    "X, an operator of what LAYERS-FORM made: worked out where that is only numbers, so that nothing that changes with nothing is a form"
    (destructuring-bind (op . of) x
      (flet ((known (y) (or (integerp y) (member y '(t nil)))))
        (cond ((and (eq op 'if) (known (first of))) (if (first of) (second of) (third of)))
              ((or (eq op 'if) (notevery #'known of)) x)
              ((eq op 'and) (every #'identity of))
              ((eq op 'or) (if (some #'identity of) t nil))
              (t (apply op of))))))

  (defun layers-form (x)
    "X of the text in few words: numbers, own names, reads of the memories at places inside them, and LAYERS-RANGE's operators"
    (flet ((f (y) (layers-form y)))
      (cond ((or (integerp x) (member x '(t nil))) x)
            ((atom x) (let ((known (assoc x *layers-names* :test #'same-name-p)))
                        (if known (cdr known) (error "deflayers: ~A has no meaning here" x))))
            ((layers-file x) (list (first (layers-file x)) (layers-place (f (second x)) (layers-file x))))
            (t (case (car x)
                 ((+ - * ash min max logand logior logxor if = /= < <= > >= and or not) (layers-fold (cons (car x) (mapcar #'layers-form (cdr x)))))
                 (1+ (f `(+ ,(second x) 1)))
                 (1- (f `(- ,(second x) 1)))
                 (evenp (f `(= (logand ,(second x) 1) 0)))
                 (oddp (f `(/= (logand ,(second x) 1) 0)))
                 (mod (let ((a (f (second x))) (n (f (third x))))
                        (if (and (integerp n) (= (logcount n) 1))
                            (layers-fold `(logand ,a ,(1- n)))
                            ;; what can be below 0 goes round from as many times N
                            (let ((lo (first (layers-range a)))) (layers-fold `(mod ,(if (and (< lo 0) (integerp n)) (layers-fold `(+ ,a ,(* n (ceiling (- lo) n)))) a) ,n))))))
                 (floor (let ((a (f (second x))) (n (f (third x)))) (cond
                                                                      ((integerp a) (values (floor a n)))
                                                                      ((and (integerp n) (= (logcount n) 1))
                                                                        `(ash ,a ,(- (1- (integer-length n)))))
                                                                      (t `(floor ,a ,n)))))
                 (logbitp (f `(= (logand (ash ,(third x) (- ,(second x))) 1) 1)))
                 (bit-field (f `(logand (ash ,(second x) ,(- (third x))) ,(1- (ash 1 (fourth x))))))
                 (sext (let ((top (ash 1 (1- (second x))))) (f `(- (logxor (logand ,(third x) ,(1- (* 2 top))) ,top) ,top))))
                 (cond (destructuring-bind (test form) (or (second x) (error "deflayers: a COND without a last T"))
                         (if (eq test t) (f form) (f `(if ,test ,form (cond ,@(cddr x)))))))
                 (case (destructuring-bind (keys form) (or (third x) (error "deflayers: a CASE without a last T"))
                         (if (eq keys t)
                             (f form)
                             (let ((tests (mapcar (lambda (k) `(= ,(second x) ,k)) (if (consp keys) keys (list keys)))))
                               (f `(if ,(if (cdr tests) `(or ,@tests) (first tests)) ,form (case ,(second x) ,@(cdddr x))))))))
                 (t (if (and (symbolp (car x)) (macro-function (car x)))
                        (f (macroexpand-1 x))
                        (error "deflayers: ~S is no word of a picture's forms" (car x)))))))))

  (defun layers-rate (x)
    "what X changes with, the fastest"
    (cond ((or (integerp x) (member x '(t nil))) +rate-never+)
          ((atom x) (first (layers-known x)))
          (t (reduce #'max (mapcar #'layers-rate (cdr x)) :initial-value (if (layers-file x) +rate-line+ +rate-never+)))))

  (defun layers-bind (name form)
    "NAME is FORM, one of LAYERS-FORM, from here on -> its own name"
    (let ((own (layers-name name (layers-rate form) (layers-range form) (let ((*layers-kept* t)) (layers-range form)))))
      (push (list own form) *layers-lets*)
      own))

  (defun layers-in (name x) "NAME is in X" (if (consp x) (or (layers-in name (car x)) (layers-in name (cdr x))) (eq name x)))
  (defun layers-needed (lets forms)
    "those of LETS, in their order, that FORMS need"
    (let ((kept nil))
      (dolist (l (reverse lets) kept)
        (when (or (layers-in (first l) forms) (some (lambda (k) (layers-in (first l) (second k))) kept)) (push l kept)))))

  ;; ---- what no dot changes is worked out before

  (defun layers-width (range)
    (cond ((eq range :bool) 1)
          ((< (first range) 0) (1+ (max (integer-length (first range)) (integer-length (second range)))))
          (t (max 1 (integer-length (second range))))))

  (defun layers-kept (form range)
    "the bits that keep FORM, which has RANGE; LAYERS-TAKEN reads them"
    (cond ((eq range :bool) `(if ,form 1 0))
          ((< (first range) 0) `(logand ,form ,(1- (ash 1 (layers-width range)))))
          (t form)))

  (defun layers-taken (bits range)
    (cond ((eq range :bool) `(= ,bits 1))
          ((< (first range) 0) (let ((top (ash 1 (1- (layers-width range))))) `(- (logxor ,bits ,top) ,top)))
          (t bits)))

  (defun layers-before (x)
    "X, which no dot changes, as an instruction reads it: a register of the line, or bits that the sprite brings"
    (let ((range (layers-range x)))
      (if (<= (layers-rate x) +rate-line+)
          (let ((known (or (find x *layers-line* :key #'first :test #'equal)
                           (car (push (list x (if (atom x) (layers-sym "LINE-~A" x) (layers-sym "LINE-~D" (length *layers-line*))) range) *layers-line*)))))
            (layers-taken `(reg ,(second known)) range))
          (let ((known (find x *layers-own* :key #'first :test #'equal)) (width (layers-width range)))
            (unless known
              (when (> width 32) (error "deflayers: a sprite's value of ~D bits: ~S" width x))
              (let ((at (if *layers-own* (+ (third (first *layers-own*)) (fourth (first *layers-own*))) 0)))
                ;; a value lies in one word
                (when (/= (floor at 32) (floor (+ at width -1) 32)) (setq at (* 32 (ceiling at 32))))
                (setq known (list x (if (atom x) (layers-sym "OWN-~A" x) (layers-sym "OWN-~D" (length *layers-own*))) at width range))
                (push known *layers-own*)))
            (layers-taken (second known) range)))))

  (defun layers-dot (x)
    "X, one of LAYERS-FORM, as an instruction has it"
    (cond ((= (layers-rate x) +rate-never+) x)
          ((< (layers-rate x) +rate-dot+) (layers-before x))
          ((atom x) x)
          ((layers-file x)
           (cond ((layers-table-p (layers-file x)) (layers-table-read (layers-file x) (layers-dot (second x))))
                 ((eq (second (layers-file x)) :chip)
                  (error "deflayers: a dot reads ~S, and ~A is a :CHIP; what a dot reads is a :MEMORY, or a :CHIP said :DOT" x (car x)))
                 (t `(reg ,(car x) ,(layers-dot (second x))))))
          ;; of a sum what no dot changes is one value; a number stays, so that places beside one another share the value
          ((eq (car x) '+)
           (let* ((numbers (remove-if-not #'integerp (cdr x)))
                  (before (remove-if-not #'layers-before-p (cdr x)))
                  (all (append (when before (list (layers-before (if (cdr before) `(+ ,@before) (first before)))))
                               (mapcar #'layers-dot (remove-if-not (lambda (y) (= (layers-rate y) +rate-dot+)) (cdr x)))
                               (when numbers (list (reduce #'+ numbers))))))
             (if (cdr all) `(+ ,@all) (first all))))
          ;; a shift down by what no dot changes: that is kept as the number above 0
          ((and (eq (car x) 'ash) (layers-before-p (third x)) (<= (second (layers-range (third x))) 0))
           (let ((by (third x)))
             `(ash ,(layers-dot (second x)) (- ,(layers-before (if (and (consp by) (eq (car by) '-) (null (cddr by))) (second by) `(- ,by)))))))
          (t (cons (car x) (mapcar #'layers-dot (cdr x))))))

  (defun layers-dots (lets forms)
    "the bindings of an instruction that needs FORMS: those of LETS that a dot changes"
    (loop for (own form) in (layers-needed lets forms) when (= (layers-rate own) +rate-dot+) collect (list own (layers-dot form))))
  (defun layers-givens (x) "the bindings of what a :BEAM gives, as far as X needs them"
    (loop for g in *layers-given* when (layers-in g x) collect `(,g (reg ,g))))

  ;; ---- cells: where the bits of a dot lie

  (defun layers-terms (x k)
    "K times X as a sum: ((factor . form) ...), a number's form 1"
    (cond ((integerp x) (list (cons (* k x) 1)))
          ((atom x) (list (cons k x)))
          ((eq (car x) '+) (loop for y in (cdr x) append (layers-terms y k)))
          ((eq (car x) '-) (if (cddr x)
                               (append (layers-terms (second x) k) (loop for y in (cddr x) append (layers-terms y (- k))))
                               (layers-terms (second x) (- k))))
          ((and (eq (car x) '*) (integerp (second x)) (null (cdddr x))) (layers-terms (third x) (* k (second x))))
          ((and (eq (car x) '*) (integerp (third x)) (null (cdddr x))) (layers-terms (second x) (* k (third x))))
          ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0)) (layers-terms (second x) (ash k (third x))))
          (t (list (cons k x)))))

  (defun layers-sum (terms)
    (let* ((n (loop for (k . f) in terms when (eql f 1) sum k))
           (forms (loop for (k . f) in terms unless (or (eql f 1) (= k 0)) collect (if (= k 1) f `(* ,k ,f))))
           (all (if (or (/= n 0) (null forms)) (append forms (list n)) forms)))
      (if (cdr all) `(+ ,@all) (first all))))

  (defun layers-bit (at width)
    "where the bit AT of a memory of words of WIDTH bits lies -> the word's place, the bit in it without its number, and the number"
    (let* ((terms (layers-terms at 1)) (n (loop for (k . f) in terms when (eql f 1) sum k)) (terms (remove 1 terms :key #'cdr))
           (words (remove-if-not (lambda (y) (= (mod (car y) width) 0)) terms)) (rest (remove-if (lambda (y) (= (mod (car y) width) 0)) terms)))
      (multiple-value-bind (more left) (floor n width)
        (let ((range (layers-range (layers-sum (append rest (list (cons left 1)))))))
          (unless (and (<= 0 (first range)) (< (second range) width))
            (error "deflayers: the bit ~S of a word of ~D is from ~D to ~D: each term of a cell's bit is so many whole words, or stays inside one" at width (first range) (second range)))
          (values (layers-sum (append (mapcar (lambda (y) (cons (/ (car y) width) (cdr y))) words) (list (cons more 1)))) rest left)))))

  (defun layers-bits (cells cell column row)
    "the number of the dot at COLUMN and ROW of CELL, one of CELLS. The words it lies in are bound"
    (destructuring-bind (name memory size planes at) cells
      (declare (ignore name size))
      (let ((file (or (layers-file (list memory)) (error "deflayers: cells in ~A, which is no :MEMORY" memory))) (words nil) (fields nil))
        (dotimes (plane planes)
          (multiple-value-bind (place rest left)
              (let ((*layers-names* (list* (cons 'cell cell) (cons 'column column) (cons 'row row) (cons 'plane plane) *layers-names*)))
                (layers-bit (layers-form at) (fourth file)))
            (let* ((read (list (first file) (layers-place place file)))
                   (word (or (cdr (assoc read words :test #'equal))
                             (cdar (push (cons read (layers-bind (layers-sym "WORD") read)) words))))
                   (last (first fields)))
              ;; the bit after the last plane's, in the same word: one field
              (if (and last (eq (first last) word) (equal (second last) rest) (= (+ (third last) (fourth last)) left))
                  (incf (fourth last))
                  (push (list word rest left 1 plane) fields)))))
        (let ((all (loop for (word rest left n plane) in (reverse fields)
                         collect (let* ((bit (layers-sum (append rest (list (cons left 1)))))
                                        (v `(logand (ash ,word ,(if (integerp bit) (- bit) `(- ,bit))) ,(1- (ash 1 n)))))
                                   (if (= plane 0) v `(ash ,v ,plane))))))
          (if (cdr all) `(logior ,@all) (first all))))))

  (defun layers-turned (flip form size)
    "FORM, a place in SIZE, counted from the other side where the test FLIP says so"
    (if flip
        (let* ((v `(if ,(layers-form flip) (- ,(if (integerp size) (1- size) `(- ,size 1)) ,form) ,form))
               (range (layers-range v)) (ones (layers-ones (1- (second (layers-range size))))))
          (if (and (<= 0 (first range)) (<= (second range) ones)) v `(logand ,v ,ones)))
        form))

  (defun layers-inside (form size)
    "FORM in a cell of SIZE"
    (cond
      ((< (second (layers-range form)) size) form)
      ((= (logcount size) 1) `(logand ,form ,(1- size)))
      (t `(mod ,form ,size))))

  ;; ---- a layer, or a table of sprites

  (defun layers-in-front (shows colour rank)
    `(let* ((front (and ,shows (< ,rank (reg rank)))) (new-number (if front ,colour (reg number))) (new-rank (if front ,rank (reg rank))))
       (set-reg number new-number) (set-reg rank new-rank)))

  (defun layers-part (kind clauses all-cells group at-dots)
    "the :LAYER or :SPRITES (KIND) of CLAUSES -> a plist: its instruction's :BODY and what the machine works out for it. GROUP is a
     table of sprites' number among them, AT-DOTS true where its :WHEN is asked at each dot"
    (let* ((*layers-names* *layers-names*) (*layers-lets* nil) (*layers-own* nil) (on t) (dot nil) (shows nil) (colour nil) (rank nil)
           (across nil) (down nil) (wide nil) (tall nil)
           (count nil) (last nil) (n nil) (end nil) (skip nil) (raw nil) (row nil) (left nil) (around nil) (most nil) (event nil) (late 0)
           (next nil) (steps nil) (key nil) (meet nil) (solid nil) (carried nil) (along nil) (told nil) (values nil) (drawn t))
      (when (eq kind :sprites)
        (destructuring-bind (name entries &optional order) (pop clauses)
          (unless (member order '(nil :last)) (error "deflayers: the sprites' order is ~S: left out, the first in front, or :LAST" order))
          (setq count entries last order most entries n (layers-name name +rate-sprite+ (list 0 (1- entries))))))
      (flet ((form (c what most-rate)
               (let ((f (layers-form (second c))))
                 (when (> (layers-rate f) most-rate) (error "deflayers: ~A ~S changes faster than it is asked for" what (second c)))
                 f)))
        (dolist (c clauses)
          (ecase (car c)
            (:when (setq on (form c "the :WHEN" +rate-line+)))
            (:let (dolist (l (cdr c)) (layers-bind (first l) (layers-form (second l)))))
            (:shows (setq shows (layers-form (second c))))
            (:colour (setq colour (layers-form (second c))))
            (:rank (setq rank (layers-form (second c))))
            (:value (destructuring-bind (name most form) (cdr c)
                      (let* ((f (layers-form form)) (r (layers-range f)))
                        (unless (and (consp r) (<= 0 (first r)) (<= (second r) most)) (error "deflayers: the :VALUE ~A is ~S, and ~D is the most" name r most))
                        (push (list name most f) values))))
            (:dot (setq dot (layers-bind (layers-sym "DOT") (layers-form (second c)))))
            (:cell (unless (and across down) (error "deflayers: a :CELL comes after the place in it: a layer's :AT, a sprite's :ROW and :LEFT"))
             (destructuring-bind (name number &key flip-x flip-y) (cdr c)
               (let* ((cells (or (assoc name all-cells :test #'same-name-p) (error "deflayers: there are no :CELLS ~A" name))) (size (third cells)))
                 (when (eq kind :layer) (setq wide (first size) tall (second size)))
                 (let* ((column (layers-bind (layers-sym "COLUMN") (layers-turned flip-x (if (eq kind :layer) (layers-inside across wide) across) wide)))
                        (line (layers-bind (layers-sym "ROW") (layers-turned flip-y (if (eq kind :layer) (layers-inside down tall) down) tall)))
                        (cell (layers-bind (layers-sym "CELL") (layers-form number))))
                   (setq dot (layers-bind (layers-sym "DOT") (layers-bits cells cell (layers-inside column (first size)) (layers-inside line (second size)))))))))
            (:at (unless (eq kind :layer) (error "deflayers: a sprite has a :ROW and a :LEFT, no :AT"))
             (setq across (layers-bind (layers-sym "PX") (layers-form (second c))) down (layers-bind (layers-sym "PY") (layers-form (third c)))))
            ((:end :skip :next :order :meet :carry :along :tell :drawn :size :row :left :around :most)
             (unless (eq kind :sprites) (error "deflayers: ~S is a sprite's, no layer's" (car c)))
             (ecase (car c)
               (:end (setq end (form c "the :END" +rate-sprite+)))
               (:skip (setq skip (form c "the :SKIP" +rate-sprite+)))
               (:next (setq next (form c "the :NEXT" +rate-sprite+) steps (if (cddr c) (form (cdr c) "the steps of a :NEXT" +rate-line+) count))
                (let ((r (layers-range steps)))
                  (unless (and (consp r) (<= 0 (first r)) (<= (second r) count))
                    (error "deflayers: the steps ~S of a :NEXT are ~S, and the table has ~D" (third c) r count))))
               (:order (setq key (form c "the :ORDER" +rate-sprite+))
                (unless (and (consp (layers-range key)) (<= 0 (first (layers-range key)))) (error "deflayers: the :ORDER ~S can be below 0" (second c))))
               (:carry (destructuring-bind (name most f) (cdr c)
                         (let* ((own (layers-name name +rate-sprite+ (list 0 most))) (f (form (list :carry f) "a :CARRY" +rate-sprite+)) (r (layers-range f)))
                           (unless (and (consp r) (<= 0 (first r)) (<= (second r) most)) (error "deflayers: the :CARRY ~A becomes ~S, and ~D is the most" name r most))
                           (push (list own f) carried))))
               (:along (destructuring-bind (name most f) (cdr c)
                         (when row (error "deflayers: the :ALONG ~A comes after the :ROW" name))
                         (let* ((was (layers-name name +rate-sprite+ (list 0 most))) (f (form (list :along f) "an :ALONG" +rate-sprite+)) (r (layers-range f)))
                           (unless (and (consp r) (<= 0 (first r)) (<= (second r) most)) (error "deflayers: the :ALONG ~A becomes ~S, and ~D is the most" name r most))
                           (push (list was (layers-bind name f)) along))))
               (:tell (push (list (second c) (form (cdr c) "the test of a :TELL" +rate-sprite+)) told))
               (:drawn (setq drawn (layers-form (second c))))
               (:meet (setq meet (second c) solid (and (cddr c) (layers-form (third c)))))
               (:size (setq wide (form c "a sprite's width" +rate-sprite+) tall (layers-form (third c))))
               (:most (setq most (second c) event (third c)))
               (:around (setq around (second c)))
               (:row (unless tall (error "deflayers: a sprite's :ROW comes after its :SIZE"))
                (setq raw (form c "a sprite's :ROW" +rate-sprite+) late (+ (length *layers-dots*) (length *layers-lets*))
                      row (layers-name (layers-sym "ROW") +rate-sprite+ (list 0 (1- (second (layers-range tall))))) down row))
               (:left (unless wide (error "deflayers: a sprite's :LEFT comes after its :SIZE"))
                (setq left (form c "a sprite's :LEFT" +rate-sprite+)
                      across (layers-name (layers-sym "ACROSS") +rate-dot+ (list 0 (layers-ones (1- (second (layers-range wide))))))))))))
        (unless (and colour rank) (error "deflayers: neither :COLOUR nor :RANK may be left out"))
        (let* ((lets (append *layers-dots* (reverse *layers-lets*))) (shows (let ((s (or shows (if dot `(/= ,dot 0) t)))) (if (or (not at-dots) (eq on t)) s `(and ,on ,s))))
               (dots (layers-dots lets (list shows colour rank drawn values)))
               (shown (layers-dot shows)) (painted (layers-dot colour)) (ranked (if (eq drawn t) (layers-dot rank) `(if ,(layers-dot drawn) ,(layers-dot rank) *layers-behind*)))
               (values (loop for (name most form) in (reverse values) collect (list name most (layers-dot form))))
               (given (layers-givens (list dots shown painted ranked values)))
               (part (list :values (mapcar #'butlast values) :when (or at-dots on) :colour (layers-range colour) :rank (layers-range rank)
                           :lets (loop for l in lets when (<= (layers-rate (first l)) +rate-line+) collect l)))
               (x (cdr (assoc 'x *layers-names* :test #'same-name-p))))
          (if (eq kind :layer)
              (list* :body `(let* ((,x (reg x)) ,@given ,@dots) ,@(loop for (name nil form) in values collect `(set-reg ,name ,form)) ,(layers-in-front shown painted ranked)) part)
              (let* ((slot (layers-sym "SLOT")) (first-one (layers-sym "FIRST-~D" group)) (how-many (layers-sym "COUNT-~D" group))
                     (from `(- ,x ,(progn (unless left (error "deflayers: sprites without a :LEFT")) (layers-dot left)))) (broad (layers-dot wide))
                     (own (reverse *layers-own*)) (words (if own (ceiling (+ (third (first *layers-own*)) (fourth (first *layers-own*))) 32) 1))
                     (sprite-lets (lambda (l) (remove-if-not (lambda (l) (= (layers-rate (first l)) +rate-sprite+)) l))))
                (when (and around (/= (logcount around) 1)) (error "deflayers: sprites counted round at ~D dots: a power of two is taken" around))
                (list* :body
                       `(let* ((,x (reg x)) (live (< ,slot (reg ,how-many)))
                               (at (if live (+ (reg ,first-one) (* ,words ,(if last `(- (- (reg ,how-many) 1) ,slot) slot))) 0))
                               ,@(loop for w below words when (some (lambda (o) (= (floor (third o) 32) w)) own)
                                       collect `(,(layers-sym "BITS-~D" w) (reg list (logand ,(if (= w 0) 'at `(+ at ,w)) *layers-room*))))
                               ,@(loop for (nil name at width) in own
                                       collect (let ((word (layers-sym "BITS-~D" (floor at 32))) (low (mod at 32)))
                                                 (list name (cond ((= width 32) word) ((= low 0) `(logand ,word ,(1- (ash 1 width)))) (t `(logand (ash ,word ,(- low)) ,(1- (ash 1 width))))))))
                               (from ,(if around `(logand ,from ,(1- around)) from)) (,across (logand from ,(second (layers-range across)))) ,@dots
                               (here (and live (= (reg taken) 0) (>= from 0) (< from ,broad) ,shown))
                               (new-number (if here ,painted (reg sprite-number))) (new-rank (if here ,ranked (reg sprite-rank))) (new-taken (if here 1 (reg taken)))
                               ,@(loop for (name nil form) in values collect `(,(layers-sym "NEW-~A" name) (if here ,form (reg ,name)))))
                          ,@(loop for (name) in values collect `(set-reg ,name ,(layers-sym "NEW-~A" name)))
                          (set-reg sprite-number new-number) (set-reg sprite-rank new-rank) (set-reg taken new-taken))
                       :n n :count count :end end :skip skip :next next :steps steps :key key :last last :carried (reverse carried) :along (reverse along) :told (reverse told) :raw (or raw (error "deflayers: sprites without a :ROW")) :row row :tall tall :most most :event event
                       :first first-one :how-many how-many :words words
                       :before (funcall sprite-lets (subseq lets 0 late)) :after (funcall sprite-lets (nthcdr late lets))
                       :meet meet :solid (or solid shows) :wide wide :left left :around around :across across
                       :dots (and meet (remove-if-not (lambda (l) (= (layers-rate (first l)) +rate-dot+)) lets))
                       :own (loop for (form nil at nil range) in own collect (list at (layers-kept form range)))
                       part)))))))

  (defun layers-apart (part high room number-width rank-width)
    "PART's sprites as rectangles of their own -> a plist, or nil when these words do not hold them. :SEEN what a line's program has to
     know of the sprite that has the dot, ((register bit width) ...) in 24 bits: with whether one has it, a pixel. A sprite on a line is
     two words: its place in the list and from the bit :AT-BITS on the line; its :LEFT, 16 bits, and its width, :WIDE. A width below 0
     is none. The place goes to the sprite's program in a float with a half on it, exact up to 2^23"
    (let* ((at 0) (at-bits (integer-length (1- room))) (left (layers-range (getf part :left))) (wide (layers-range (getf part :wide))) (around (getf part :around))
           (seen (loop for (reg width) in (list* (list 'sprite-number number-width) (list 'sprite-rank rank-width)
                                                 (loop for (v most) in (getf part :values) collect (list v (max 1 (integer-length most)))))
                       collect (prog1 (list reg at width) (incf at width)))))
      (when (and (<= at 24) (<= at-bits 23) (<= (+ at-bits (integer-length (1- high))) 32) (< (second wide) 65536)
                 (if around (<= around 32768) (and (>= (first left) -32768) (< (second left) 32768))))
        (list :seen seen :at-bits at-bits :wide (if (< (first wide) 0) `(max 0 ,(getf part :wide)) (getf part :wide))))))

  ;; ---- what is seen, last

  (defun layers-mixed (picture form known colours)
    "the :MIX's instruction: FORM of KNOWN, ((register most) ...)"
    (let* ((own (loop for (name most) in known collect (list (layers-name name +rate-dot+ (list 0 most) (list 0 (layers-ones most))) name)))
           (f (layers-form form)) (r (layers-range f)) (x (cdr (assoc 'x *layers-names* :test #'same-name-p))) (dots (layers-dots *layers-dots* f)))
      (unless (and (consp r) (<= 0 (first r)) (< (second r) colours)) (error "deflayers ~A: the :MIX is ~S, and there are ~D colours" picture r colours))
      `(let* ((,x (reg x)) ,@(loop for (o name) in own collect `(,o (reg ,name))) ,@(layers-givens (list f dots)) ,@dots) (set-reg number ,(layers-dot f)))))

  (defun layers-type (own) (let ((r (second (layers-known own)))) (cond ((eq r :bool) t) ((< (first r) 0) 's32) (t 'u32))))
  (defun layers-typed (lets) (loop for (own form) in lets collect (list own form (layers-type own))))
  (defun layers-storage (width) (cond ((<= width 8) 8) ((<= width 16) 16) (t 32)))

  ;; ---- the registers change while the line is drawn

  (defun layers-packed (items width-of)
    "ITEMS one after the other in words of 32 bits, WIDTH-OF bits each, none over a word's end -> ((item word bit width) ...), and the words"
    (let ((at 0))
      (values (loop for i in items
                    collect (let ((w (funcall width-of i)))
                              (when (/= (floor at 32) (floor (+ at w -1) 32)) (setq at (* 32 (ceiling at 32))))
                              (multiple-value-bind (word bit) (floor at 32) (incf at w) (list i word bit w))))
              (max 1 (ceiling at 32)))))

  (defun layers-beam (picture beam line wide high tables)
    "what a :BEAM needs, a plist: a word a dot, what was given there and the number of the line's span; and each span's values, LINE, in :WORDS words"
    (destructuring-bind (most given) beam
      (multiple-value-bind (packed words) (layers-packed line (lambda (l) (layers-width (third l))))
        ;; the tables that a dot reads lie first in the span, their entries as line values that no register takes
        (let ((before (loop for f in tables sum (layers-table-words f))))
          (setq packed (mapcar (lambda (p) (list (first p) (+ (second p) before) (third p) (fourth p))) packed)
                words (if (and line (> before 0)) (+ before words) (max words before)))
          (setq packed (append (loop for f in tables
                                     append (loop with per = (floor 32 (fourth f)) with at = (layers-table-at f)
                                                  for i below (third f)
                                                  collect (list (list (list (first f) i) nil (list 0 (1- (ash 1 (fourth f))))) (+ at (floor i per)) (* (mod i per) (fourth f)) (fourth f))))
                               packed)))
        (let* ((outs (layers-packed given (lambda (g) (max 1 (integer-length (second g)))))) (bits (loop for (nil nil nil w) in outs sum w))
               (width (+ bits (integer-length (1- most)))))
          (when (> width 32) (error "deflayers ~A: a dot of the :BEAM has ~D bits" picture width))
          (list :most most :bits bits :width width :wide wide :dots (* wide high)
                :outs (loop for ((own) nil bit w) in outs collect (list own bit w))
                :words words :room (ash 1 (integer-length (1- (* high most words)))) :first (layers-sym "FIRST-SPAN")
                :line (loop for ((form reg range) word bit w) in packed
                            collect (list reg word bit w (cond
                                                           (reg (layers-kept form range))
                                                           ((< w 32) `(logand ,form ,(1- (ash 1 w))))
                                                           (t form)))))))))

  (defun layers-beam-body (beam x y)
    "the :BEAM's instruction: the registers of the dot's span"
    (destructuring-bind (&key bits width wide dots outs words room first line &allow-other-keys) beam
      (flet ((field (word bit w) (let ((v (if (= bit 0) word `(ash ,word ,(- bit))))) (if (= (+ bit w) 32) v `(logand ,v ,(1- (ash 1 w)))))))
        `(let* ((given (reg beam (min (+ (* (reg ,y) ,wide) (reg ,x)) ,(1- dots)))) (at (+ (reg ,first) (* ,words ,(field 'given bits (- width bits)))))
                ;; a table's words are read where a dot reads the table
                ,@(loop for w below words
                        when (find-if (lambda (l) (and (first l) (= (second l) w))) line)
                          collect `(,(layers-sym "SPAN-~D" w) (reg spans (logand ,(if (= w 0) 'at `(+ at ,w)) ,(1- room))))))
           ,@(loop for (own bit w) in outs collect `(set-reg ,own ,(field 'given bit w)))
           ,@(when (find nil line :key #'first) '((set-reg span-at at)))
           ,@(loop for (reg word bit w) in line when reg collect `(set-reg ,reg ,(field (layers-sym "SPAN-~D" word) bit w)))))))

  (defun layers-pairs (picture clause)
    "a :PAIRS -> a plist: what the machine tells each clock of the chip"
    (destructuring-bind (event test &rest pairs) clause
      (let* ((names (remove-duplicates (apply #'append pairs) :test #'same-name-p :from-end t))
             (tests (loop for n in names collect (let ((f (layers-form n))) (if (eq (layers-range f) :bool) f `(/= ,f 0))))))
        (when (> (length names) 32) (error "deflayers ~A: ~D names in :PAIRS, and 32 are taken" picture (length names)))
        (list :event event :test (layers-form test) :tests tests
              :pairs (loop for p in pairs for i from 0
                           when p collect (list i (logior (ash 1 (position (first p) names :test #'same-name-p)) (ash 1 (position (second p) names :test #'same-name-p)))))))))

  ;; ---- the whole

  (defun layers-picture (name doc clauses)
    "DEFLAYERS' expansion"
    (let ((*layers-files* nil) (*layers-names* nil) (*layers-env* nil) (*layers-lets* nil) (*layers-dots* nil) (*layers-given* nil) (*layers-line* nil) (beam nil) (pairs nil) (wide nil) (high nil) (colours nil) (cells nil)
          (backdrop nil) (parts nil) (mix nil) (groups 0) (stage 1) (x (layers-sym "X")) (y (layers-sym "Y")))
      (dolist (c clauses)
        (ecase (car c)
          (:size (setq wide (second c) high (third c)) (layers-name x +rate-dot+ (list 0 (1- wide)) (list 0 (layers-ones (1- wide)))) (layers-name y +rate-line+ (list 0 (1- high))))
          ((:memory :chip)
           (destructuring-bind (name words bits &optional dot) (cdr c)
             (when dot
               (unless (and (eq dot :dot) (eq (car c) :chip)) (error "deflayers: ~S after ~S's bits: only a :CHIP takes a word there, :DOT" dot name))
               (unless (member bits '(1 2 4 8 16 32)) (error "deflayers: ~A is read by a dot and its words have ~D bits: a width that divides 32 is taken" name bits)))
             (push (list* name (car c) words bits (when dot (list dot))) *layers-files*)))
          (:colours (setq colours (second c)))
          (:beam (unless wide (error "deflayers ~A: the :BEAM comes after the :SIZE" name))
           (setq beam (list (second c)
                            (loop for (given most) in (cddr c) collect (list (layers-name given +rate-dot+ (list 0 most) (list 0 (layers-ones most))) most)))
                 *layers-given* (mapcar #'first (second beam))))
          (:let (dolist (l (cdr c))
                  (when (= (layers-rate (layers-bind (first l) (layers-form (second l)))) +rate-dot+)
                    (setq *layers-dots* (append *layers-dots* (list (pop *layers-lets*)))))))
          (:pairs (unless beam (error "deflayers ~A: :PAIRS are of what a :BEAM gives" name)) (setq pairs (layers-pairs name (cdr c))))
          (:cells (push (cdr c) cells))
          (:backdrop (setq backdrop (layers-form (second c)))
           (when (= (layers-rate backdrop) +rate-dot+) (error "deflayers: a dot changes the :BACKDROP ~S: that is a layer" (second c))))
          (:layer (push (list* :layer (second c) (incf stage) (layers-part :layer (cddr c) cells 0 (and beam t))) parts))
          (:sprites (when beam (error "deflayers ~A: :SPRITES with a :BEAM are not written yet" name))
           (push (list* :sprites (second c) (incf stage) (layers-part :sprites (cddr c) cells groups nil)) parts) (incf stage) (incf groups))
          (:mix (when mix (error "deflayers ~A: one :MIX is taken" name)) (setq mix (second c)))))
      (unless (and wide colours backdrop) (error "deflayers ~A: :SIZE, :COLOURS and :BACKDROP are needed" name))
      (setq parts (reverse parts))
      (let ((table (find-if #'layers-table-p *layers-files*)))
        (when (and table (not beam)) (error "deflayers: ~A is a :CHIP read by a dot, which lies in a :BEAM's span: there is no :BEAM" (first table))))
      (loop for (what range) in (cons (list "the backdrop" (layers-range backdrop)) (loop for (nil part nil . p) in parts collect (list part (getf p :colour))))
            unless (and (consp range) (<= 0 (first range)) (< (second range) colours))
              do (error "deflayers ~A: ~A has colour numbers of ~S, and there are ~D" name what range colours))
      (loop for (nil part nil . p) in parts
            unless (and (consp (getf p :rank)) (<= 0 (first (getf p :rank)))) do (error "deflayers ~A: ~A has ranks of ~S" name part (getf p :rank)))
      (let* ((behind (1+ (reduce #'max (loop for (nil nil nil . p) in parts collect (second (getf p :rank))) :initial-value 0)))
             (values-of (loop for (nil nil nil . p) in parts append (getf p :values)))
             (mixed (when mix
                      (layers-mixed name mix (list* (list 'number (1- colours)) (list 'rank behind) values-of) colours)))
             (mix-stage (when mix (incf stage)))
             (ground (layers-dot backdrop)) (line (reverse *layers-line*))
             (tables (remove-if-not #'layers-table-p (reverse *layers-files*)))
             (beam (when beam (layers-beam name beam line wide high tables))) (beam-stage (when beam (incf stage))) (memories (remove :chip (reverse *layers-files*) :key #'second))
             ;; a power of two, more than the lines can fill: a place in the list is inside it by a mask
             (room (let ((most (loop for (kind nil nil . p) in parts when (eq kind :sprites) sum (* high (getf p :most) (getf p :words))))) (if (= most 0) 0 (ash 1 (integer-length most)))))
             (number-width (integer-length (1- colours))) (rank-width (integer-length behind))
             (files `(,@(loop for (m nil words bits) in memories collect (list m :count words :width bits))
                      ,@(when (> room 0) `((list :count ,room :width 32 :doc "the lines' sprites, each line's together")))
                      ,@(when beam
                          `((beam :count ,(getf beam :dots) :width ,(getf beam :width) :doc "what the chip gave at each dot, and the number of the line's span there")
                            (spans :count ,(getf beam :room) :width 32 :doc "the registers' values, each line's spans together")
                            (,(getf beam :first) :width ,(integer-length (1- (getf beam :room))) :doc "where the line's spans begin")
                            ,@(when tables `((span-at :width 32 :doc "where the dot's span begins")))
                            ,@(loop for (own nil w) in (getf beam :outs) collect (list own :width w))))
                      (colours :count ,colours :width 24 :doc "the colours by their numbers, #xRRGGBB")
                      (x :width ,(layers-width (list 0 (1- wide)))) (y :width ,(layers-width (list 0 (1- high))))
                      ,@(loop for (form reg range) in line collect (list reg :width (layers-width range) :doc (format nil "the line's ~(~S~)" form)))
                      ,@(loop for (kind nil nil . p) in parts
                              when (eq kind :sprites)
                                append `((,(getf p :first) :width ,(integer-length (1- room)) :doc "where the line's sprites begin in the list")
                                         (,(getf p :how-many) :width ,(integer-length (getf p :most)) :doc "how many they are")))
                      (number :width ,number-width :doc "the colour number in front") (rank :width ,rank-width :doc "its rank")
                      ,@(when (> groups 0) `((sprite-number :width ,number-width :doc "the sprites' colour number") (sprite-rank :width ,rank-width) (taken :width 1 :doc "1: a sprite has the dot")))
                      ,@(loop for (v most) in values-of collect (list v :width (max 1 (integer-length most)) :doc "what a part says to the :MIX"))
                      (rgb :width 24)))
             (steps (+ (if mix 3 2) (if beam 1 0) (loop for (kind nil nil . p) in parts sum (if (eq kind :sprites) (1+ (getf p :most)) 1)))))
        (flet ((insn (n stage field doc body) `(definsn ,name ,(layers-sym "~A" n) ,(format nil "~8,'0B ~A" stage field) (:doc ,doc) ,body)))
          (when tables
            (let ((mask (1- (getf beam :room))))
              (setq parts (subst mask '*layers-span-mask* parts) mixed (subst mask '*layers-span-mask* mixed))))
          `(progn
             (eval-when (:compile-toplevel :load-toplevel :execute)
               (setq *layers*
                     (cons '(,name :size (,wide ,high) :x ,x :y ,y :colours ,colours :files ,(reverse *layers-files*) :room ,room :steps ,steps :stage ,(1+ stage) :mix ,mix-stage :beam-stage ,beam-stage :beam ,beam
                             :pairs ,(when pairs (list* :lets (layers-typed (layers-needed (append (reverse *layers-lets*) *layers-dots*) (list (getf pairs :test) (getf pairs :tests)))) pairs))
                             :lets ,(layers-typed (append (reverse *layers-lets*) (loop for (nil nil nil . p) in parts append (getf p :lets))))
                             :line ,(loop for (form reg range) in line collect (list reg (layers-kept form range)))
                             :parts ,(loop for (kind part stage . p) in parts
                                           collect (list* kind part stage :when (getf p :when)
                                                          (when (eq kind :sprites)
                                                            (append (loop for key in '(:n :count :end :skip :next :steps :key :last :carried :along :told :raw :row :tall :most :event :first :how-many :words :own
                                                                                       :meet :solid :wide :left :around :across)
                                                                          append (list key (getf p key)))
                                                                    (list :before (layers-typed (getf p :before)) :after (layers-typed (getf p :after)) :dots (layers-typed (getf p :dots))
                                                                          :apart (layers-apart p high room number-width rank-width))))))
                             :clauses ,clauses)
                           (remove ',name *layers* :key #'first))))
             (defstruct (,name (:conc-name ,(layers-sym "~A-" name)))
               ,@(loop for (f . keys) in files
                       collect (let ((count (getf keys :count)) (bits (layers-storage (getf keys :width))))
                                 (if count
                                     `(,(layers-sym "~A" f) (make-array ,count :element-type '(unsigned-byte ,bits) :initial-element 0) :type (simple-array (unsigned-byte ,bits) (,count)))
                                     `(,(layers-sym "~A" f) 0 :type u32)))))
             (defregs ,name
               ,@(loop for (f . keys) in files collect (list* (layers-sym "~A" f) :storage (if (getf keys :count) (layers-storage (getf keys :width)) 32) keys)))
             (defisa ,name :width 16 :word 16 :endian :big :state ,name :doc ,doc)
             ,(insn "IDLE" 0 "--------" "nothing: the line's program is over" '(set-reg number (reg number)))
             ,(insn "BACKDROP" 1 "--------" "what lies behind all"
                    `(progn (set-reg number ,ground) (set-reg rank ,behind) ,@(when (> groups 0) '((set-reg sprite-number 0) (set-reg sprite-rank 0) (set-reg taken 0)))
                              ,@(loop for (v) in values-of collect `(set-reg ,v 0))))
             ,@(loop for (kind part stage . p) in parts
                     append (if (eq kind :layer)
                                (list (insn part stage "--------" (format nil "the layer ~(~A~)" part) (getf p :body)))
                                (list (insn part stage "slot:8" (format nil "one of the line's ~(~A~): the first that shows has the dot" part) (subst behind '*layers-behind* (subst (1- room) '*layers-room* (getf p :body))))
                                      (insn (layers-sym "~A-OVER" part) (1+ stage) "--------" (format nil "the dot of ~(~A~) among the layers" part)
                                            (append (layers-in-front '(= (reg taken) 1) '(reg sprite-number) '(reg sprite-rank)) '((set-reg taken 0)))))))
             ,@(when beam (list (insn "BEAM" beam-stage "--------" "what the chip gave at the dot, and the registers as they were there" (layers-beam-body beam x y))))
             ,@(when mix (list (insn "MIX" mix-stage "--------" "what is seen of what is in front and what the parts say" mixed)))
             ,(insn "COLOUR" (1+ stage) "--------" "the colour of the number" '(set-reg rgb (reg colours (reg number))))
             (defun ,(layers-sym "~A-ILLEGAL" name) (cpu insn)
               (declare (type ,name cpu) (type (unsigned-byte 16) insn) (ignore cpu))
               (host-write-string ,(format nil "~(~A~): no instruction of a pixel has the word " name)) (host-write-hex insn 4) (host-newline)
               nil)
             (define-executor ,(layers-sym "~A-STEP" name) ,name :illegal ,(layers-sym "~A-ILLEGAL" name))))))))

(defmacro deflayers (name doc &rest clauses)
  "the picture NAME, in this file's words: the state and the ISA of that name, and NAME-STEP, which runs one of its instructions"
  (layers-picture name doc clauses))
