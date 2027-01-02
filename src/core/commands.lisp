;;;; commands.lisp - a unit's commands, each declared once: its word, what follows it, what it does and answers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What tells a chip, a card or a drive what to do is an instruction set, and is written as one. DEFCOMMANDS declares the
;;;; set (a DEFISA, isa.lisp), a plain DEFINSN each command, and DEFINE-COMMANDS, after the last one, makes the functions. What
;;;; a command does stays Lisp, as an instruction's body; which bits are what, how many words or bytes follow, which of them
;;;; is which, and what an unknown one does is said here and nowhere else.
;;;;
;;;;   (defcommands NAME
;;;;     :width 32                ; the bits of an ITEM: a word of a stream, or a byte. A command's first item decodes it
;;;;     :state TYPE              ; the unit, CPU in the bodies as in DEFINSN; or (TYPE VAR). Without it: globals
;;;;     :with ((NAME TYPE) ...)  ; what every function takes besides, after the unit: the bodies call it NAME
;;;;     :order :be               ; an operand of several items has its high part in the first; :le: in the last
;;;;     :items ((K) PLACE)       ; where the unit keeps item K of a command, 0 the first: a packet, a buffer, a FIFO
;;;;     :item NAME               ; what the bodies call an item that comes (V)
;;;;     :word PLACE              ; where it keeps the first item while the others come (TAKE)
;;;;     :left PLACE :at PLACE    ; how many are still to come, and the number of the next, from 0 (TAKE)
;;;;     :step PLACE              ; in place of these two, where a line ends a command (a chip select) and no count: 0, a
;;;;                              ; command comes next, K its Kth item
;;;;     :begin (FORM ...)        ; before each command, an unknown one too
;;;;     :done (FORM ...)         ; after its last item, or after the command where none follows
;;;;     :unknown (FORM ...)      ; the body of a word that no command has
;;;;     :answers TYPE            ; a body gives this, and so does each item (:then). Without it nothing is answered
;;;;     :more N                  ; added to the answer of an item after which the command has another (an acknowledge line)
;;;;     :doc "...")
;;;;
;;;;   (definsn NAME COMMAND "ENCODING" OPTION ... BODY ...)
;;;;
;;;; The encoding is DEFINSN's, from the first item's top bit on. It may be longer than one item: then the command has that many,
;;;; and a field in them is an operand, "00000010 min:8 sec:8 frame:8". Only the first item decodes. A body has the fields that it
;;;; names itself, and INSN, the first item; a macro that needs one takes it as an argument. The options besides :DOC and :ASM:
;;;;
;;;;   (:when FORM)               ; the unit has this command only where FORM holds (its model, its mode; asked with every item);
;;;;                              ; else it is another command of the same word, or an unknown one
;;;;   (:takes FORM)              ; so many items follow, where the encoding does not say it: a FORM over its fields
;;;;   (:then ROW ...)            ; the items that follow are not kept, each acts as it comes
;;;;
;;;; A command with operands, or with :TAKES, runs when they are all there, and (item K) is the Kth, 0 the command itself. One
;;;; with :THEN runs at once, and then each of its rows, a body like the command's own, takes one item, or several:
;;;;
;;;;   (FORM ...)                 ; what the item V does
;;;;   ATOM                       ; an answer alone, in a set that answers: #x5A, *sum*
;;;;   (:times N FORM ...)        ; the same for N items, I the number of the item among them; N a form, over the fields too.
;;;;                              ; N is t: this one and all that come
;;;;   (:end FORM ...)            ; no item: after the last one, or at once where the counts are 0 (sets with :left); in a set
;;;;                              ; with :step when the line ends the command (:release), I the items that came
;;;;
;;;; In a set that answers, a row's value is the answer to its item. An item that no row has is answered as an unknown command
;;;; is. In a :TIMES row with N t no item is followed by another: none is acknowledged (:more).
;;;;
;;;;   (define-commands NAME      ; after the last one. Each function takes the unit, the :with names, then:
;;;;     :run NAME                ; (NAME word): decode it and run its body, its operands there. No word where :ITEMS says it
;;;;     :takes NAME              ; (NAME word): the items that follow
;;;;     :item NAME               ; (NAME word at v): the item V, number AT after the command WORD, acts; -> the answer. The
;;;;                              ; last operand of a command that keeps them runs it
;;;;     :take NAME               ; (NAME v): the next item of the stream, whatever it is
;;;;     :release NAME)           ; (NAME): the line ends the command, if there is one, and the next item is a command (:step)
;;;;
;;;; Who writes a stream says it with the same encoding, and so does a tool that reads one:
;;;;
;;;;   (command-word NAME COMMAND (FIELD FORM) ...)   ; the first item, made at run time, each FORM cut to its field
;;;;   (command-of 'NAME item)                        ; -> the command's name or NIL, and its fields as a plist (build time)
;;;;   (command-case NAME item ((COMMAND ...) FORM ...) ... (t FORM ...))   ; which one a first item is, at run time: a CASE
;;;;                                                  ; whose forms have the fields of their command; no other file asks its bits
;;;;
;;;; A count (:takes, :times) is asked for when the command comes, before its body, in a set with :LEFT; with each item in the
;;;; others. ISA-LISTING, ISA-ENCODE and the rest of isa.lisp know the first item of a set's commands as of any ISA.
;;;;
;;;; Both kinds, whole. A card that is selected, told what to do by a byte, and answers each byte after it with one; the caller
;;;; keeps the first byte and counts:
;;;;
;;;;   (defcommands card :width 8 :item b :answers u32 :unknown (#xFF))
;;;;   (definsn card read "01010010" (:doc "a page: its number comes, then its 128 bytes go")
;;;;     (:then ((setq *page* b) #x5D)
;;;;            (:times 128 (aref *data* (+ (* 128 (logand *page* 7)) i)))
;;;;            (:times t #x47)))
;;;;   (define-commands card :item card-item)              ; (card-item #x52 0 page) -> #x5D, (card-item #x52 1 0) -> a byte
;;;;
;;;; And a unit that is sent words, a command's fields in the first and its data in as many as the command says:
;;;;
;;;;   (defcommands blit :width 32 :state (blit u) :word (blit-word u) :left (blit-left u) :at (blit-at u))
;;;;   (definsn blit colour "0001 ---- value:24" (setf (blit-colour u) value))
;;;;   (definsn blit load   "0010 ---- count:8 to:16" (:then (:times count (setf (aref (blit-ram u) (logand (+ to i) 255)) v))))
;;;;   (define-commands blit :take blit-take)              ; (blit-take u word) for each word that comes

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defcommands define-commands command-set command-word command-of command-case))

  (defvar *command-sets* (make-hash-table :test 'eq) "NAME -> DEFCOMMANDS's options, a plist")

  (defun command-set (name)
    (or (gethash name *command-sets*) (error "no command set ~S is declared (DEFCOMMANDS)" name)))

  (defun command-symbol (set name)
    "the symbol NAME as SET's bodies write it"
    (intern name (getf (command-set set) :package)))

  (defun command-item-name (set) (or (getf (command-set set) :item) (command-symbol set "V")))

  (defun split-encoding (encoding width)
    "ENCODING, a string longer than WIDTH bits -> its first WIDTH bits, and the bits of the whole"
    (let ((n (length encoding)) (i 0) (bits 0) (first nil))
      (flet ((space-p (c) (member c '(#\Space #\Tab #\|))))
        (loop
          (loop while (and (< i n) (space-p (char encoding i))) do (incf i))
          (when (and (null first) (= bits width)) (setq first (subseq encoding 0 i)))
          (when (>= i n) (return))
          (let ((start i))
            (loop while (and (< i n) (not (space-p (char encoding i)))) do (incf i))
            (let* ((tok (subseq encoding start i)) (colon (position #\: tok)))
              (incf bits (if colon
                             (parse-integer tok :start (1+ colon) :end (position #\! tok :start colon))
                             (length tok))))
            (when (and (null first) (> bits width))
              (error "the encoding ~S has no end at bit ~D, its first item's" encoding width)))))
      (values (or first encoding) bits)))

  (defun operand-form (set fields-bits field)
    "FIELD (name lsb width) of an encoding of FIELDS-BITS bits, in the items after the first: a form over them"
    (let* ((info (command-set set)) (w (getf info :width)) (n (floor fields-bits w))
           (parts (loop for k from 0 below n
                        for base = (* w (- n k 1))
                        for lo = (max (second field) base) for hi = (min (+ (second field) (third field)) (+ base w))
                        when (< lo hi) collect (list k (- lo base) (- hi lo)))))   ; the items, the first on the wire first
      (when (and (cdr parts) (eq (getf info :order) :le)
                 (notevery (lambda (p) (and (= (second p) 0) (= (third p) w))) parts))
        (error "~S: the field ~A lies in several items and not in whole ones, and :le does not say how" set (first field)))
      (let* ((ordered (if (eq (getf info :order) :le) (reverse parts) parts)) (at (third field))
             (forms (loop for (k lo bits) in ordered
                          do (decf at bits)
                          collect (let ((v (if (= bits w) (command-item set k) `(ldb (byte ,bits ,lo) ,(command-item set k)))))
                                    (if (= at 0) v `(ash ,v ,at))))))
        (if (cdr forms) `(logior ,@forms) (first forms)))))

  (defun command-item (set k)
    "the place of item K of a command of SET"
    (let ((items (getf (command-set set) :items)))
      (unless items (error "~S has no :items, so nothing keeps item ~A of a command" set k))
      (destructuring-bind ((var) place) items (subst k var place))))

  (defun define-command (set name encoding options body)
    "DEFINSN's expansion for a command set (DEFISA's :definer)"
    (let* ((info (command-set set)) (width (getf info :width)) (props nil) (doc nil) (asm nil))
      (dolist (o options)
        (case (first o)
          (:doc (setq doc (second o)))
          (:asm (setq asm (rest o)))
          ((:when :takes) (unless (= (length o) 2) (error "~S ~S: ~S is one form" set name o))
           (setq props (append props (list (first o) (second o)))))
          (:then (setq props (append props (list :then (rest o)))))
          (t (error "~S ~S: the option ~S; a command has :doc, :asm, :when, :takes and :then" set name o))))
      (multiple-value-bind (first bits) (split-encoding encoding width)
        (unless (and (= (mod bits width) 0) (> bits 0))
          (error "~S ~S: the encoding ~S has ~D bits, and an item ~D" set name encoding bits width))
        (multiple-value-bind (mask match fields) (parse-encoding encoding bits)
          (declare (ignore match))
          (unless (= (ldb (byte (- bits width) 0) mask) 0)
            (error "~S ~S: the encoding ~S has fixed bits after its first item, which decodes alone; say them with :when"
                   set name encoding))
          (let ((operands (remove-if (lambda (f) (>= (second f) (- bits width))) fields)))
            (when (and (> bits width) (getf props :then))
              (error "~S ~S: its items are operands (~S) and :then rows at once" set name encoding))
            (when (and (> bits width) (getf props :takes))
              (error "~S ~S: the encoding says that ~D items follow, and :takes says it again" set name (1- (floor bits width))))
            (when (and (getf props :takes) (getf props :then)) (error "~S ~S: :takes beside :then, whose rows count" set name))
            `(eval-when (:compile-toplevel :load-toplevel :execute)
               (register-insn ',set ',name ,first ',asm ,doc ',body nil
                              ',(append (when (> bits width)
                                          (list :operands (mapcar (lambda (f) (list (first f) (operand-form set bits f))) operands)
                                                :takes (1- (floor bits width))))
                                        props))
               ',name))))))

  ;; ---- the rows of :then --------------------------------------------------------------------------------------------

  (defun constant-count (form)
    (cond ((integerp form) form)
          ((and form (symbolp form) (not (eq form t)) (constantp form)) (eval form))))

  (defun command-rows (insn)
    "INSN's rows as ((COUNT FORM ...) ...), COUNT 1, a form or t; the :end forms second"
    (let ((rows nil) (end nil) (answers (getf (command-set (insn-isa insn)) :answers)))
      (loop for (row . more) on (getf (insn-props insn) :then)
            do (cond ((atom row)
                      (unless answers
                        (error "~S ~S: the row ~S is an answer, and the set answers nothing" (insn-isa insn) (insn-name insn) row))
                      (push (list 1 row) rows))
                     ((eq (first row) :end)
                      (when more (error "~S ~S: a row after :end" (insn-isa insn) (insn-name insn)))
                      (setq end (rest row)))
                     ((eq (first row) :times)
                      (when (and (eq (second row) t) more
                                 (not (and (consp (first more)) (eq (car (first more)) :end)
                                           (getf (command-set (insn-isa insn)) :step))))
                        (error "~S ~S: a row after the one that takes all that come" (insn-isa insn) (insn-name insn)))
                      (push (rest row) rows))
                     ((keywordp (first row))
                      (error "~S ~S: the row ~S; there are :times and :end" (insn-isa insn) (insn-name insn) row))
                     (t (push (cons 1 row) rows))))
      (values (nreverse rows) end)))

  (defun sum-form (counts)
    (let ((n (reduce #'+ (remove nil (mapcar #'constant-count counts)))) (forms (remove-if #'constant-count counts)))
      (cond ((null forms) n) ((= n 0) (if (cdr forms) `(+ ,@forms) (first forms))) (t `(+ ,@forms ,n)))))

  (defun command-takes-form (insn)
    "how many items follow INSN's word"
    (cond ((getf (insn-props insn) :takes))
          (t (let ((rows (command-rows insn)))
               (when (some (lambda (r) (eq (first r) t)) rows)
                 (error "~S ~S: a row takes all that come, so its items have no number" (insn-isa insn) (insn-name insn)))
               (sum-form (mapcar #'first rows))))))

  (defun rows-form (set rows past &key sure)
    "ROWS on the item V, number AT; PAST where they have none left. SURE: the caller has counted, there is one"
    (let* ((info (command-set set)) (answers (getf info :answers)) (more (getf info :more)) (i (command-symbol set "I"))
           (all (find t rows :key #'first)) (counts (mapcar #'first (remove all rows)))
           (fixed (every #'constant-count counts)) (total (sum-form counts)))
      (labels ((acted (row followed)          ; FOLLOWED: t, nil or a form
                 (let* ((forms (rest row)) (v (car (last forms))))
                   (cond ((null answers) `(progn ,@forms nil))
                         ((not (and more followed)) `(progn ,@forms))
                         ((not (eq followed t)) `(let ((answer (progn ,@forms))) (if ,followed (+ answer ,more) answer)))
                         ((integerp v) `(progn ,@(butlast forms) ,(+ v more)))
                         (t `(+ ,more (progn ,@forms))))))
               (numbered (base form)
                 `(let ((,i ,(if (eql base 0) 'at `(- at ,base)))) (declare (type u32 ,i) (ignorable ,i)) ,form))
               (from (rows base known)        ; BASE a number where KNOWN
                 (if (null rows)
                     past
                     (let* ((row (first rows)) (n (constant-count (first row))))
                       (cond ((eq (first row) t) (numbered base (acted row nil)))
                             ((and sure (null (rest rows))) (numbered base (acted row nil)))
                             ((and known n)
                              (let ((form (acted row (cond ((not fixed) (if all t `(< (1+ at) total)))
                                                           ((or all (< (+ base n) total)) t)
                                                           ((= n 1) nil)
                                                           (t `(< (1+ at) ,total))))))
                                `(if (< at ,(+ base n))
                                     ,(if (= n 1) form (numbered base form))
                                     ,(from (rest rows) (+ base n) t))))
                             (t (let ((end (gensym "END")))
                                  `(let ((,end ,(if (eql base 0) (first row) `(+ ,base ,(first row)))))
                                     (declare (type u32 ,end))
                                     (if (< at ,end)
                                         ,(numbered base (acted row (if all t `(< (1+ at) total))))
                                         ,(from (rest rows) end nil))))))))))
        (let ((form (from rows 0 t)))
          (if (and answers more (not fixed) (not all))
              `(let ((total ,total)) (declare (type u32 total)) ,form)
              form)))))

  ;; ---- the functions ------------------------------------------------------------------------------------------------

  (defun names-p (form name)
    "is the symbol NAME anywhere in FORM, an operator or a COND's test too?"
    (or (eq form name)
        (and (consp form) (or (names-p (car form) name) (names-p (cdr form) name)))))

  (defun command-fields (insn form)
    "FORM with INSN's fields bound"
    (let ((fields (append (mapcar (lambda (f) (list (first f) `(ldb (byte ,(third f) ,(second f)) insn) (third f)))
                                  (insn-fields insn))
                          (mapcar (lambda (o) (list (first o) (second o) nil)) (getf (insn-props insn) :operands)))))
      (setq fields (remove-if-not (lambda (f) (names-p form (first f))) fields))
      (if fields
          `(let ,(mapcar (lambda (f) (list (first f) (second f))) fields)
             (declare ,@(mapcar (lambda (f) `(type ,(if (third f) `(unsigned-byte ,(third f)) 'u32) ,(first f))) fields))
             ,form)
          form)))

  (defun command-tree (set leaf unknown)
    "the decode of INSN: LEAF gives a command's form, UNKNOWN is that of no command. Commands of one word are told apart by
     :when, in the order written"
    (let ((groups nil))
      (dolist (i (isa-insn-list set))
        (let ((g (find-if (lambda (g) (and (= (insn-mask (first g)) (insn-mask i)) (= (insn-match (first g)) (insn-match i))
                                           (equal (insn-excludes (first g)) (insn-excludes i))))
                          groups)))
          (if g (nconc g (list i)) (push (list i) groups))))
      (dolist (g groups)
        (loop for (i . more) on g
              do (when (and more (null (getf (insn-props i) :when)))
                   (error "~S: ~A and ~A have one encoding, and only a :when tells such commands apart"
                          set (insn-name i) (insn-name (first more))))))
      ;; GROUPS becomes ((its first command . its form) ...)
      (setq groups (mapcar (lambda (g)
                             (cons (first g)
                                   (let ((clauses (loop for i in g
                                                        for given = (getf (insn-props i) :when)
                                                        collect (list (if given (command-fields i given) t)
                                                                      (command-fields i (funcall leaf i))))))
                                     (cond ((eq (first (first clauses)) t) (second (first clauses)))
                                           ((every (lambda (c) (equal (second c) unknown)) clauses) unknown)
                                           (t `(cond ,@clauses ,@(unless (eq (first (car (last clauses))) t) `((t ,unknown)))))))))
                           (nreverse groups)))
      ;; what does the same as an unknown one is not asked for, unless its word is also a wider command's
      (setq groups (remove-if (lambda (g)
                                (and (equal (cdr g) unknown)
                                     (notany (lambda (o) (let ((both (logand (insn-mask (car o)) (insn-mask (car g)))))
                                                           (and (not (eq o g))
                                                                (= (logand both (insn-match (car o)))
                                                                   (logand both (insn-match (car g)))))))
                                             groups)))
                              groups))
      ;; one table of every value is for a CPU's decoder; of more than 8 bits it is thousands of keys, for a word that comes seldom
      (let ((*decode-flat* (and *decode-flat*
                                (<= (logcount (reduce #'logior (mapcar (lambda (g) (insn-decoded-bits (car g))) groups))) 8))))
        (decode-tree (mapcar #'car groups) 0 (lambda (i) (cdr (assoc i groups))) unknown))))

  (defun command-macros (set body)
    "BODY, a list of forms, with ITEM and the ISA in scope"
    (let ((item (command-symbol set "ITEM")))
      (cond
        ((names-p body item) `(macrolet ((,item (k) (command-item ',set k))) ,@body))
        ((cdr body) `(progn ,@body))
        (t (first body)))))

  (defun command-value (set forms)
    "a body's: what it gives in a set that answers, else NIL"
    (if (getf (command-set set) :answers)
        (command-macros set (or forms '(0)))
        (command-macros set (append forms '(nil))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun command-of (set item)
    "the command of SET that ITEM is and its fields as a plist; NIL where no command has it"
    (let ((i (find-if (lambda (i) (insn-word-p i item))
                      (sort (copy-list (isa-insn-list set)) #'> :key (lambda (i) (logcount (insn-mask i)))))))
      (when i (values (insn-name i) (isa-fields-of set (insn-name i) item))))))

(defmacro command-word (set name &rest fields)
  "the first item of the command NAME of SET, made at run time: a field that is not named is 0, and a value is cut to its field"
  (let ((i (find-insn set (command-symbol set (symbol-name name)))))   ; the caller's package may be another
    (dolist (f fields)
      (unless (find (first f) (insn-fields i) :key #'first :test #'string=)
        (error "COMMAND-WORD ~S ~S: no field ~S" set name (first f))))
    `(logior ,(insn-match i)
             ,@(loop for (f pos bits) in (insn-fields i)
                     for given = (find f fields :key #'first :test #'string=)
                     when given collect `(ash (ldb (byte ,bits 0) ,(second given)) ,pos)))))

(defmacro command-case (set word &rest clauses)
  "the header"
  (let ((names nil) (other '(progn nil)))
    (loop for ((key . forms) . more) on clauses
          do (cond ((not (eq key t))
                    (dolist (n (if (listp key) key (list key)))
                      (let ((i (find-insn set (command-symbol set (symbol-name n)))))
                        (when (getf (insn-props i) :when)
                          (error "COMMAND-CASE ~S: ~A has a :when, which only the unit can ask" set (insn-name i)))
                        (when (assoc i names) (error "COMMAND-CASE ~S: ~A stands there twice" set (insn-name i)))
                        (push (cons i `(progn ,@forms)) names))))
                   (more (error "COMMAND-CASE ~S: a clause after the one of all others" set))
                   (t (setq other `(progn ,@forms)))))
    `(let ((insn ,word))
       (declare (type (unsigned-byte ,(getf (command-set set) :width)) insn) (ignorable insn))
       ,(command-tree set (lambda (i) (let ((c (assoc i names))) (if c (cdr c) other))) other))))

(defmacro defcommands (name &rest options
                       &key (width 32) state with (order :be) items item word left at step begin done unknown answers more doc)
  "the header"
  (declare (ignore begin done unknown with item))
  (unless (member order '(:be :le)) (error "DEFCOMMANDS ~S: :order ~S is not :be or :le" name order))
  (when (and items (not (and (= (length items) 2) (consp (first items)) (= (length (first items)) 1))))
    (error "DEFCOMMANDS ~S: :items ~S is not ((K) PLACE)" name items))
  (when (and more (null answers)) (error "DEFCOMMANDS ~S: :more ~S is added to an answer, and there is no :answers" name more))
  (when (and step (or left at)) (error "DEFCOMMANDS ~S: :step beside :left and :at" name))
  (when (not (eq (null left) (null at))) (error "DEFCOMMANDS ~S: :left and :at go together" name))
  (when (and (or left step) (null word))
    (error "DEFCOMMANDS ~S: a stream's items come one by one, so :word says where the command is kept" name))
  (let ((definer (intern (format nil "DEFINE-~A-COMMAND" name))) (type (if (consp state) (first state) state)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (gethash ',name *command-sets*)
               (list* :package ',(package-name *package*) :width ,width :order ,order
                      ',(loop for (k v) on options by #'cddr unless (member k '(:width :order)) append (list k v))))
         (defun ,definer (name encoding options body) (define-command ',name name encoding options body)))
       (defisa ,name :width ,width :endian ,(if (eq order :le) :little :big) :state ,(or type 'u32) :doc ,doc :definer ,definer))))

(defmacro define-commands (set &key run takes item take release)
  "the header"
  (let* ((info (command-set set)) (width (getf info :width)) (unit `(unsigned-byte ,width)) (answers (getf info :answers))
         (state (getf info :state)) (var (cond ((null state) nil) ((consp state) (second state)) (t 'cpu)))
         (type (if (consp state) (first state) state)) (with (getf info :with)) (v (command-item-name set))
         (word (getf info :word)) (left (getf info :left)) (at (getf info :at)) (step (getf info :step))
         (args (append (when var (list var)) (mapcar #'first with)))
         (types (append (when var `((type ,type ,var))) (mapcar (lambda (w) `(type ,(second w) ,(first w))) with)
                        (when args `((ignorable ,@args)))))
         (unknown (command-value set (getf info :unknown)))
         (first-item (and (getf info :items) (null word) (command-item set 0))))
    (when (and release (not step)) (error "DEFINE-COMMANDS ~S: :release ends a command that has a :step, and there is none" set))
    (when (and (getf info :done) (not left))
      (error "DEFINE-COMMANDS ~S: :done is after the last item, and without :left nobody counts them" set))
    (labels ((collected (i) (getf (insn-props i) :takes))
             (body (i) (command-value set (insn-body i)))
             (end (i) (nth-value 1 (command-rows i)))
             (run-tree () (command-tree set #'body unknown))
             (item-tree (counted &optional released) ; COUNTED: a :left says that the item is one of the command's
               (command-tree set
                             (lambda (i)
                               (when (and (end i) (not counted) (not released))
                                 (error "DEFINE-COMMANDS ~S: ~A has an :end, and without :left or a :release nobody knows it"
                                        set (insn-name i)))
                               (let ((keep `(setf ,(if (collected i) (command-item set '(1+ at)) 0) ,v)))
                                 (cond ((and (collected i) counted) `(progn ,keep nil))
                                       ((collected i)
                                        `(let ((total ,(collected i)))
                                           (declare (type u32 total))
                                           (if (< at total)
                                               (progn ,keep (if (= (1+ at) total) ,(body i) ,unknown))
                                               ,unknown)))
                                       (t (rows-form set (command-rows i) (if counted nil unknown) :sure counted)))))
                             (if counted nil unknown))))
      `(progn
         ,@(when run
             `((defun ,run (,@args ,@(unless first-item '(insn)))
                 (declare ,@types ,@(unless first-item `((type ,unit insn) (ignorable insn))))
                 ,(if first-item
                      `(let ((insn ,first-item)) (declare (type ,unit insn) (ignorable insn)) ,(run-tree))
                      (run-tree)))))
         ,@(when takes
             `((defun ,takes (,@args insn)
                 (declare ,@types (type ,unit insn) (ignorable insn))
                 (the u32 ,(command-tree set #'command-takes-form 0)))))
         ,@(when item
             `((defun ,item (,@args insn at ,v)
                 (declare ,@types (type ,unit insn) (type u32 at) (type ,unit ,v) (ignorable insn at ,v))
                 ,(item-tree nil))))
         ,@(when take
             (cond
               (left
                `((defun ,take (,@args ,v)
                    (declare ,@types (type ,unit ,v))
                    (if (> ,left 0)
                        (let ((insn ,word) (at ,at))
                          (declare (type ,unit insn) (type u32 at) (ignorable insn at))
                          ,(item-tree t)
                          (setf ,at (1+ at) ,left (- ,left 1)))
                        (let ((insn ,v))
                          (declare (type ,unit insn))
                          (setf ,word insn ,at 0)
                          ,@(getf info :begin)
                          (setf ,left (the u32 ,(command-tree set #'command-takes-form 0)))
                          ;; a command whose items are kept runs when they are there
                          ,(command-tree set (lambda (i) (if (collected i) nil (body i))) unknown)))
                    (when (= ,left 0)
                      (let ((insn ,word))
                        (declare (type ,unit insn) (ignorable insn))
                        ,(command-tree set (lambda (i) (if (collected i) (body i) (command-value set (end i)))) nil)
                        ,@(getf info :done)))
                    nil)))
               (step
                (unless answers (error "DEFINE-COMMANDS ~S: a set with :step answers each item (:answers)" set))
                `((defun ,take (,@args ,v)
                    (declare ,@types (type ,unit ,v))
                    (if (= ,step 0)
                        (let ((insn ,v))
                          (declare (type ,unit insn))
                          ,@(getf info :begin)
                          ;; the step counts from here only where items follow: else the next one is a command again
                          ,(let ((stays `(setf ,word insn ,step 1)))
                             (command-tree set
                                           (lambda (i)
                                             (if (or (collected i) (command-rows i) (end i)) `(progn ,stays ,(body i)) (body i)))
                                           `(progn ,stays ,unknown))))
                        (let ((insn ,word) (at (- ,step 1)))
                          (declare (type ,unit insn) (type u32 at) (ignorable insn at))
                          (setf ,step (+ ,step 1))
                          ,(item-tree nil release))))))
               (t (error "DEFINE-COMMANDS ~S: :take needs to know where a stream is: :left and :at, or :step" set))))
         ,@(when release
             (let ((i (command-symbol set "I")))
               `((defun ,release (,@args)
                   (declare ,@types)
                   (when (/= ,step 0)
                     (let ((insn ,word) (,i (- ,step 1)))
                       (declare (type ,unit insn) (type u32 ,i) (ignorable insn ,i))
                       ,(command-tree set (lambda (c) (command-macros set (append (end c) '(nil)))) nil)))
                   (setf ,step 0)
                   nil))))))))
