;;;; pixelbatch.lisp - many primitives of a machine drawn by one shader from the machine's own rules, whatever their programs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-PIXEL-DRAWS (pixeldraws.lisp) makes a pipeline for each program and a dispatch for each primitive. A machine that
;;;; draws thousands of small ones a frame, whose registers switch many stages on and off (the PS2), wants them in one
;;;; dispatch: here one shader has all the instructions, each group of them behind a bit of the primitive's program, and walks the
;;;; primitives in their order.
;;;;
;;;; The machine describes a primitive in programs of instructions, one for each rate (src/isa/gs/prim.lisp is the example). Its
;;;; set-up runs on the processor; what runs for a row and what runs for a pixel both run here, one after the other, for each
;;;; pixel of the box:
;;;;
;;;;   (define-pixel-batch (NAME (g gsm))           ; the machine's state, for the registers' values
;;;;     :programs ((core::gs-gs-row-nodes *ROWS*   ; the nodes' function that the kit's build wrote, the array with the program's words
;;;;                 row (bound0 bound1) ...)       ; and all that such a program can be, in its order: GROUPs
;;;;                (core::gs-gs-pixel-nodes *PIXEL* begin cover (:while keep) (weigh0) ...))
;;;;     :x x :y y                                  ; the pixel's place
;;;;     :given (texels clut)                       ; numbers that the caller gives with a program, for :MEMORIES
;;;;     :memories ((vram :card 1024) (clut :card 1024 clut))) ; in the card's memory, rows of 1024 words, from the row that a given number says
;;;;
;;;; A GROUP is the name of an instruction that every program has; or a list of instructions that a program has all of, one after
;;;; the other, or none; or (:while REGISTER): the rest is done only for a pixel whose REGISTER is not 0. In place of an instruction
;;;; (INSTRUCTION :also (OTHER ...) :rows ((MEMORY GIVEN) ...)) stands for OTHER too, and reads MEMORY from the row GIVEN on.
;;;;
;;;; It defines
;;;;   (NAME-match N ... GIVEN ...) -> 1 when the programs, of N ... words, are such, and their state block is in *NAME-STATE*; or 0,
;;;;                                 said once: the caller has the processor draw;
;;;;   (NAME-record TO state x0 y0 x1 y1 k) -> the words that the primitive's record has in TO, for the program that was matched
;;;;                                 last: its box, the ends excluded, its state block's number K, and those of its
;;;;                                 registers that this program reads;
;;;;   (NAME-shader), (NAME-walk-shader), the shaders, and +NAME-STATE-WORDS+.
;;;;
;;;; NAME-shader is a batch: invocation (x, y) is the pixel (:PB-OX + x, :PB-OY + y), and it draws all of the :PB-N records from the
;;;; word :PB-BASE on whose boxes hold it, in their order. So each pixel gets the primitives in the machine's order, but a pixel does
;;;; not see what another one stores: the caller parts primitives that read or write where others write.
;;;; NAME-walk-shader is one primitive whose pixels do see one another: an invocation draws those of its tile, 2^:PB-KW by 2^:PB-KH, one
;;;; after the other, row by row; with 16 and 16 it is one invocation for all of them.
;;;;
;;;; A state block is what the program's words say, kept once for the primitives that share it: which groups there are, each
;;;; register's word that an instruction has fields of, the given numbers, and where in the record each class of registers is.
;;;; A class is the registers that the same groups read; a record has only those of the groups that its program has.
;;;;
;;;; A store changes only the bits of its word that are the pixel's, and of these only those that differ, in one step with
;;;; whoever stores the others (an AND and an OR): a pixel that reads a field which nobody changes never sees it change.

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-batch +pixel-batch-most+)))

(define-sx-params (8 :pb-n) :pb-base :pb-sbase :pb-ox :pb-oy :pb-kw :pb-kh)

(defconstant +pixel-batch-head+ 3 "a record's words before its registers: the box's near corner, its far one, and 256 times the state's number with the record's words")
(defconstant +pixel-batch-most+ 256 "a record has fewer words")

(declaim (type (simple-array u32 (4)) *pixel-batch-whiles*))
(defvar *pixel-batch-whiles* (make-array 4 :element-type 'u32 :initial-element 0) "the (:while ...) that are open in the body being built")

(defun pixel-batch-store (text)
  "the stores that the rules have asked for, made; none is left -> 1, or 0 (said) for a memory that is not the card's"
  (declare (type string text))
  (dotimes (i *pixel-store-n*)
    (let ((m (aref *pixel-store-storage* i)))
      (declare (type u32 m))
      (when (/= (aref *pixel-page* m) +pixel-card+)
        (host-write-string "present: ") (host-write-string text) (host-write-string " stores to a memory that is not the card's") (host-newline)
        (return-from pixel-batch-store 0))
      (let* ((shift (aref *pixel-memory-at* m)) (place (aref *pixel-store-place* i)) (new (aref *pixel-store-value* i)) (keep (aref *pixel-store-keep* i))
             (x (sxg-node "and" place (sxg-const (- (ash 1 shift) 1)))) (y (sxg-node "shr" place (sxg-const shift)))
             (when (sx-when-begin (sxg-node "ne" (aref *pixel-store-when* i) (sxg-const 0)))))
        (declare (type u32 shift place new keep x y when))
        (if (and (isel::grv-const-p keep) (= (isel::grv-imm-of keep) 0))
            (sx-mem-write x y new)
            (let ((whole (sxg-if-begin (sxg-node "eq" keep (sxg-const 0)))))
              (declare (type u32 whole))
              (sx-mem-write x y new)
              (sxg-if-else whole 0)
              (let ((old (sx-mem-read x y)))
                (declare (type u32 old))
                ;; what is 1 and shall be 0, then what is 0 and shall be 1
                (sx-mem-and x y (sx (lognot (logand old (lognot (logior keep new))))))
                (sx-mem-or x y (sx (logand new (lognot old)))))
              (sxg-if-end whole 0)))
        (sx-when-end when))))
  (setq *pixel-store-n* 0)
  1)

(defmacro define-pixel-batch ((name (state type)) &key programs x y given memories)
  (let* ((text (string-downcase (symbol-name name))) (progs nil) (groups nil) (registers nil) (optional 0))
    ;; the programs, their groups in one list: (program kind bit items), an item (instruction also rows)
    (loop for (nodes words . forms) in programs for p from 0 do
      (destructuring-bind (isa regs storages insns)
          (cdr (or (assoc nodes core::*pixel-programs*) (error "define-pixel-batch ~S: no nodes ~S are loaded (XSPE_MACHINE_PIXELS)" name nodes)))
        (labels ((insn (n) (or (find n insns :key #'first :test #'core::same-name-p) (error "define-pixel-batch ~S: ~S has no instruction ~S" name isa n)))
                 (item (f) (if (consp f)
                               (destructuring-bind (n &key also rows) f
                                 (list (insn n) (mapcar #'insn also)
                                       (loop for (m by) in rows
                                             collect (list (or (position m storages :test #'core::same-name-p) (error "define-pixel-batch ~S: ~S reads no memory ~S" name isa m))
                                                           (or (position by given) (error "define-pixel-batch ~S: ~S is not :GIVEN" name by))))))
                               (list (insn f) nil nil)))
                 (item-p (f) (or (symbolp f) (keywordp (second f)))))
          (setq registers (union registers regs :test #'equal))
          (push (list nodes words isa regs storages (intern (format nil "*~A-NODES-~D*" name p)) (intern (format nil "~A-KIND" nodes) (symbol-package nodes))) progs)
          (dolist (f forms)
            (cond ((and (consp f) (eq (first f) :while)) (push (list p :while nil (second f)) groups))
                  ((item-p f) (push (list p :always nil (list (item f))) groups))
                  (t (push (list p :when optional (mapcar #'item f)) groups) (incf optional)))))))
    (setq progs (nreverse progs) groups (nreverse groups))
    (let* ((masks (ceiling optional 32)) (n (length registers)) (at masks) (slots nil) (classes nil) (words-most (isa-word-bits (find-isa (third (first progs))))))
      (labels ((prog-of (g) (elt progs (first g)))
               (number (p k) "register K of program P among all of them" (position (elt (fourth (elt progs p)) k) registers :test #'equal))
               (local (p r) "register R's place in program P's nodes, or nil" (position (elt registers r) (fourth (elt progs p)) :test #'equal))
               (named (f) (position-if (lambda (r) (and (core::same-name-p (car r) f) (null (cdr r)))) registers))
               (items (g) (if (eq (second g) :while) nil (fourth g)))
               (of (g which) (remove-duplicates (loop for (i) in (items g) append (mapcar (lambda (k) (number (first g) k)) (funcall which i)))))
               (reads (g) (if (eq (second g) :while) (list (named (fourth g))) (of g #'fourth)))
               (writes (g) (of g #'fifth))
               (written-p (r) (some (lambda (g) (member r (writes g))) groups))
               (value (r) (destructuring-bind (file . k) (elt registers r)
                            (let ((slot (core::rf-slot (some (lambda (p) (core::regs-file (isa-state (find-isa (third p))) file)) progs))))
                              `(wrap 32 ,(if k `(aref (,slot ,state) ,k) `(,slot ,state))))))
               ;; the parts of an instruction's word that have its fields: 32 bits each
               (parts (i) (remove-duplicates (loop for (nil at w) in (sixth i) append (loop for b from (floor at 32) to (floor (+ at w -1) 32) collect b))))
               (slot (i) (and (sixth i) (find (sixth i) slots :key #'first :test #'equal))))
        (dolist (g groups)
          (dolist (it (items g))
            (let ((i (first it)))
              (when (and (sixth i) (not (slot i))) (push (list (sixth i) at (sort (parts i) #'<)) slots) (incf at (length (parts i)))))))
        (let* ((given-at at) (class-at (+ at (length given))) (px (named x)) (py (named y))
               (inputs (loop for r below n unless (or (eql r px) (eql r py) (written-p r)) collect r)))
          ;; a class: (the groups that read it, or :always, its registers, its number)
          (dolist (r inputs)
            (let* ((gs (loop for g in groups for k from 0 when (member r (reads g)) collect k))
                   (key (if (some (lambda (k) (not (eq (second (elt groups k)) :when))) gs) :always gs)) (c (assoc key classes :test #'equal)))
              (if c (setf (second c) (append (second c) (list r))) (push (list key (list r)) classes))))
          (setq classes (let ((k -1)) (mapcar (lambda (c) (append c (list (if (eq (first c) :always) nil (incf k))))) (reverse classes))))
          (let* ((always (second (assoc :always classes))) (some (remove :always classes :key #'first)) (state-words (+ class-at (length some)))
                 (most (+ +pixel-batch-head+ (length always) (loop for c in some sum (length (second c))))))
            (when (>= most +pixel-batch-most+) (error "define-pixel-batch ~S: a record can have ~D words, and ~D is the most" name most (- +pixel-batch-most+ 1)))
            (destructuring-bind (*state* *kinds* *size* *said* +state+ match record body shader walk)
                (loop for s in '("*~A-STATE*" "*~A-KINDS*" "*~A-SIZE*" "*~A-SAID*" "+~A-STATE-WORDS+" "~A-MATCH" "~A-RECORD" "~A-BODY" "~A-SHADER" "~A-WALK-SHADER")
                      collect (intern (format nil s name)))
              (labels ((active (c) "is one of the groups that read the class C in the program that was matched"
                         `(/= (logior ,@(loop for m below masks
                                              for bits = (loop for k in (first c) for b = (third (elt groups k)) when (= (floor b 32) m) sum (ash 1 (mod b 32)))
                                              when (/= bits 0) collect `(logand (aref ,*state* ,m) ,bits)))
                              0))
                       (node (p r) `(aref ,(sixth (elt progs p)) ,(local p r)))
                       (set-all (r form) "FORM as register R wherever a program has it"
                         `(let ((v ,form)) (declare (type u32 v)) (setf ,@(loop for p from 0 below (length progs) when (local p r) append (list (node p r) 'v)))))
                       (run (g it) "the instruction of IT into the nodes, and its stores"
                         (destructuring-bind (i also rows) it
                           (declare (ignore also))
                           (let ((s (slot i)) (p (prog-of g)))
                             `(,@(loop for part below (ceiling words-most 32)
                                       collect `(setf (aref core:*pixel-word-nodes* ,part)
                                                      ,(if (and s (member part (third s)))
                                                           `(sxg-up (sxg-node "add" st (sxg-const ,(+ (second s) (position part (third s))))))
                                                           `(sxg-const ,(ldb (byte 32 (* 32 part)) (third i))))))
                               ;; these rows for this instruction, and then the memory's own again
                               (let (,@(loop for (m) in rows collect `(,(intern (format nil "B~D" m)) (aref *pixel-band* ,m))))
                                 ,@(loop for (m by) in rows collect `(setf (aref *pixel-band* ,m) (sxg-up (sxg-node "add" st (sxg-const ,(+ given-at by))))))
                                 (,(first p) ,(third i) ,(sixth p))
                                 ,@(loop for (m) in rows collect `(setf (aref *pixel-band* ,m) ,(intern (format nil "B~D" m)))))
                               (when (/= *pixel-why* 0)
                                 (host-write-string ,(format nil "present: ~A's ~(~A~) is no graph, reason " text (first i))) (host-write-udec *pixel-why*) (host-newline)
                                 (return-from ,body 0))
                               (when (= (pixel-batch-store ,text) 0) (return-from ,body 0))))))
                       (group (g k) "the group G, number K, into the shader"
                         (let* ((p (first g)) (later (nthcdr (+ k 1) groups)) (w (writes g)) (live (remove-if-not (lambda (r) (some (lambda (h) (member r (reads h))) later)) w))
                                (mine (remove-if-not (lambda (c) (member k (first c))) some)) (out (length live)))
                           (ecase (second g)
                             (:while (let ((r (named (fourth g)))) `((setf (aref *pixel-batch-whiles* nwhiles) (sx-when-begin (sxg-node "ne" ,(node p r) (sxg-const 0))) nwhiles (+ nwhiles 1)) (core:pixel-begin))))
                             (:always `(,@(loop for it in (items g) append (run g it))
                                        ,@(loop for r in w collect (set-all r (node p r)))
                                        (core:pixel-begin)))
                             (:when
                              `((let ((tok (sxg-if-begin (sxg-node "ne" (sxg-node "and" ,(format-mask (third g)) (sxg-const ,(ash 1 (mod (third g) 32)))) (sxg-const 0))))
                                      ,@(loop for r in w for j from 0 collect `(,(intern (format nil "W~D" j)) ,(node p r))))
                                  (declare (type u32 tok ,@(loop for nil in w for j from 0 collect (intern (format nil "W~D" j)))) (ignorable ,@(loop for nil in w for j from 0 collect (intern (format nil "W~D" j)))))
                                  ,@(loop for c in mine
                                          collect `(let ((from (sxg-node "add" rec (sxg-up (sxg-node "add" st (sxg-const ,(+ class-at (third c))))))))
                                                     (declare (type u32 from))
                                                     (setf ,@(loop for r in (second c) for j from 0 append `(,(node p r) (sxg-up (sxg-node "add" from (sxg-const ,j))))))))
                                  ,@(loop for it in (items g) append (run g it))
                                  (setf ,@(loop for r in live for j from 0 append `((aref *sxg-vals* ,j) ,(node p r) (aref *sxg-vtys* ,j) isel::+grv-u32+)))
                                  (sxg-if-else tok ,out)
                                  (setf ,@(loop for r in live for j from 0 append `((aref *sxg-vals* ,j) ,(intern (format nil "W~D" (position r w))))))
                                  (sxg-if-end tok ,out)
                                  ;; what was made in the group is not known outside of it
                                  ,@(loop for r in live for j from 0 collect (set-all r `(aref *sxg-vals* ,j)))
                                  (setf ,@(loop for r in w for j from 0 unless (member r live) append `(,(node p r) none))
                                        ,@(loop for c in mine append (loop for r in (second c) append `(,(node p r) none))))
                                  (core:pixel-begin)))))))
                       (format-mask (bit) (intern (format nil "M~D" (floor bit 32)))))
                `(progn
                   (defconstant ,+state+ ,state-words)
                   (declaim (type (simple-array u32 (,state-words)) ,*state*) (type (simple-array u32 (64)) ,*kinds*) (type u32 ,*size* ,*said*)
                            ,@(loop for p in progs collect `(type (simple-array u32 (,(length (fourth p)))) ,(sixth p))))
                   (defvar ,*state* (make-array ,state-words :element-type 'u32 :initial-element 0) "the state block of the programs that were matched last")
                   (defvar ,*kinds* (make-array 64 :element-type 'u32 :initial-element 0))
                   (defparameter ,*size* 0 "the words of a record with this state")
                   (defparameter ,*said* 0 "1: why a program was not matched was said")
                   ,@(loop for p in progs collect `(defvar ,(sixth p) (make-array ,(length (fourth p)) :element-type 'u32 :initial-element 0)))

                   (defun ,match (,@(loop for nil in progs for p from 0 collect (intern (format nil "N~D" p))) ,@given)
                     "the programs' state block into its array -> 1, or 0 where they are not what the shader has (said once)"
                     (declare (type u32 ,@(loop for nil in progs for p from 0 collect (intern (format nil "N~D" p))) ,@given))
                     (let ((k 0) (size ,(+ +pixel-batch-head+ (length always))) ,@(loop for s in slots for j from 0 collect `(,(intern (format nil "S~D" j)) 0)))
                       (declare (type u32 k size ,@(loop for nil in slots for j from 0 collect (intern (format nil "S~D" j)))))
                       (flet ((refuse (p word what)
                                (declare (type u32 p word) (type string what))
                                (when (= ,*said* 0)
                                  (setq ,*said* 1)
                                  (host-write-string ,(format nil "present: ~A: program " text)) (host-write-udec p) (host-write-string what) (host-write-udec word)
                                  (host-write-string ": the processor draws it (said once)") (host-newline))
                                0))
                         (dotimes (i ,state-words) (setf (aref ,*state* i) 0))
                         ,@(loop for p in progs for pn from 0 for count = (intern (format nil "N~D" pn))
                                 append `((when (> ,count 63) (return-from ,match (refuse ,pn ,count " has too many words, ")))
                                          (dotimes (i ,count) (setf (aref ,*kinds* i) (wrap 32 (,(seventh p) (aref ,(second p) i)))))
                                          (setf (aref ,*kinds* ,count) #xFFFFFFFF)
                                          (setq k 0)
                                          ,@(loop for g in groups
                                                  when (and (= (first g) pn) (items g))
                                                    collect (let* ((is (items g))
                                                                   (steps (loop for (i also) in is
                                                                                collect `(unless ,(if also `(or ,@(loop for o in (cons i also) collect `(= (aref ,*kinds* k) ,(second o)))) `(= (aref ,*kinds* k) ,(second i)))
                                                                                           (return-from ,match (refuse ,pn k " has another instruction than the shader at ")))
                                                                                when (slot i)
                                                                                  collect (let* ((s (slot i)) (v (intern (format nil "S~D" (position s slots)))) (w `(aref ,(second p) k)))
                                                                                            `(if (= ,v 0)
                                                                                                 (setf ,v 1 ,@(loop for part in (third s) for j from (second s) append `((aref ,*state* ,j) (ldb (byte 32 ,(* 32 part)) ,w))))
                                                                                                 (unless (and ,@(loop for part in (third s) for j from (second s) collect `(= (aref ,*state* ,j) (ldb (byte 32 ,(* 32 part)) ,w))))
                                                                                                   (return-from ,match (refuse ,pn k " has two values of one register, the second at ")))))
                                                                                collect '(setq k (+ k 1)))))
                                                              (if (eq (second g) :always)
                                                                  `(progn ,@steps)
                                                                  `(when ,(let ((i (first is))) (if (second i) `(or ,@(loop for o in (cons (first i) (second i)) collect `(= (aref ,*kinds* k) ,(second o)))) `(= (aref ,*kinds* k) ,(second (first i)))))
                                                                     (setf (aref ,*state* ,(floor (third g) 32)) (logior (aref ,*state* ,(floor (third g) 32)) ,(ash 1 (mod (third g) 32))))
                                                                     ,@steps))))
                                          (when (/= k ,count) (return-from ,match (refuse ,pn k " has an instruction that the shader has no place for at ")))))
                         (setf ,@(loop for v in given for j from given-at append `((aref ,*state* ,j) ,v)))
                         ,@(loop for c in some collect `(when ,(active c) (setf (aref ,*state* ,(+ class-at (third c))) size) (setq size (+ size ,(length (second c))))))
                         (setq ,*size* size)
                         1)))

                   (defun ,record (to ,state x0 y0 x1 y1 k)
                     "the record of the primitive that STATE has set up, for the programs that were matched last, into TO -> its words"
                     (declare (type (simple-array u32 (,+pixel-batch-most+)) to) (type ,type ,state) (type (unsigned-byte 16) x0 y0 x1 y1) (type (unsigned-byte 24) k))
                     (let ((at ,(+ +pixel-batch-head+ (length always))))
                       (declare (type u32 at))
                       (setf (aref to 0) (logior x0 (ash y0 16)) (aref to 1) (logior x1 (ash y1 16)) (aref to 2) (logior ,*size* (ash k 8)))
                       (setf ,@(loop for r in always for j from +pixel-batch-head+ append `((aref to ,j) ,(value r))))
                       ,@(loop for c in some
                               collect `(when ,(active c)
                                          (setf ,@(loop for r in (second c) for j from 0 append `((aref to (+ at ,j)) ,(value r))))
                                          (setq at (+ at ,(length (second c))))))
                       at))

                   (defun ,body (rec st px py)
                     "the primitive whose record is at the word REC, with the state block at ST, at the pixel (PX, PY): nodes -> 1, or 0 (said)"
                     (declare (type u32 rec st px py))
                     (let ((none (sxg-const 0)) (nwhiles 0)
                           ,@(loop for m below masks collect `(,(intern (format nil "M~D" m)) (sxg-up (sxg-node "add" st (sxg-const ,m))))))
                       (declare (type u32 none nwhiles ,@(loop for m below masks collect (intern (format nil "M~D" m)))))
                       (core:pixel-begin)
                       (setq core:*pixel-merge* 1 core:*pixel-word-n* ,(ceiling words-most 32))
                       (dotimes (i 16) (setf (aref *pixel-page* i) +pixel-no-memory+ (aref *pixel-memory-at* i) 0 (aref *pixel-band* i) 0))
                       ,@(loop for p in progs for k from 0 collect `(dotimes (i ,(length (fourth p))) (setf (aref ,(sixth p) i) none)))
                       ,@(when px (list (set-all px 'px))) ,@(when py (list (set-all py 'py)))
                       ,@(loop for r in always for j from +pixel-batch-head+ collect (set-all r `(sxg-up (sxg-node "add" rec (sxg-const ,j)))))
                       ,@(loop with last = nil for g in groups for k from 0
                               for p = (first g)
                               ;; each program has its own numbers for the memories
                               unless (eql p last)
                                 append (loop for (m nil words by) in memories
                                              for number = (position m (fifth (elt progs p)) :test #'core::same-name-p)
                                              when number append `((setf (aref *pixel-page* ,number) +pixel-card+ (aref *pixel-memory-at* ,number) ,(1- (integer-length words)))
                                                                   ,@(when by `((setf (aref *pixel-band* ,number) (sxg-up (sxg-node "add" st (sxg-const ,(+ given-at (or (position by given) (error "define-pixel-batch ~S: ~S is not :GIVEN" name by)))))))))))
                               do (setq last p)
                               append (group g k))
                       (loop while (> nwhiles 0) do (setq nwhiles (- nwhiles 1)) (sx-when-end (aref *pixel-batch-whiles* nwhiles)))
                       1))

                   (defun ,shader ()
                     "a batch's shader, built -> 1, or 0 (said)"
                     (sx-begin)
                     (let* ((gx (sx-gid 0)) (gy (sx-gid 1)) (px (sx (+ (param :pb-ox) gx))) (py (sx (+ (param :pb-oy) gy)))
                            (inside (sx (and (< gx (param :w)) (< gy (param :h))))) (vi (sx-private 0)) (vr (sx-private 0)) (fine 1))
                       (declare (type u32 gx gy px py inside vi vr fine))
                       (sx-store vi 0 (sx-const 0)) (sx-store vr 0 (sx (param :pb-base)))
                       (sx-loop-enter)
                       (let ((i (sx-load 0 vi)) (rec (sx-load 0 vr)))
                         (declare (type u32 i rec))
                         (sx-loop-cond (sx (and inside (< i (param :pb-n)))))
                         (let* ((near (sx (up rec))) (far (sx (up (+ rec 1)))) (head (sx (up (+ rec 2))))
                                (hit (sx-when-begin (sx (and (>= px (logand near #xFFFF)) (>= py (lsr near 16)) (< px (logand far #xFFFF)) (< py (lsr far 16)))))))
                           (declare (type u32 near far head hit))
                           (setq fine (,body rec (sx (+ (param :pb-sbase) (* (lsr head 8) (sx-const ,state-words)))) px py) core:*pixel-merge* 0 core:*pixel-word-n* 0)
                           (when (= fine 0) (return-from ,shader 0))
                           (sx-when-end hit)
                           (sx-loop-cont)
                           (sx-store vi 0 (sx (+ i 1))) (sx-store vr 0 (sx (+ rec (logand head 255))))))
                       (sx-loop-exit)
                       (sx-end)
                       1))

                   (defun ,walk ()
                     "the shader of one primitive whose pixels see one another, built -> 1, or 0 (said)"
                     (sx-begin)
                     (let* ((gx (sx-gid 0)) (gy (sx-gid 1)) (inside (sx (and (< gx (param :w)) (< gy (param :h))))) (rec (sx (param :pb-base)))
                            (near (sx (up rec))) (far (sx (up (+ rec 1)))) (head (sx (up (+ rec 2)))) (kw (sx (param :pb-kw))) (kh (sx (param :pb-kh)))
                            (x0 (sx (logand near #xFFFF))) (y0 (sx (lsr near 16))) (tx (sx (+ (lsr x0 kw) gx))) (ty (sx (+ (lsr y0 kh) gy)))
                            (from-x (sx (max x0 (shl tx kw)))) (to-x (sx (min (logand far #xFFFF) (shl (+ tx 1) kw))))
                            (from-y (sx (max y0 (shl ty kh)))) (to-y (sx (if inside (min (lsr far 16) (shl (+ ty 1) kh)) 0)))
                            (st (sx (+ (param :pb-sbase) (* (lsr head 8) (sx-const ,state-words))))) (vx (sx-private 0)) (vy (sx-private 0)) (fine 1))
                       (declare (type u32 gx gy inside rec near far head kw kh x0 y0 tx ty from-x to-x from-y to-y st vx vy fine))
                       (sx-store vy 0 from-y)
                       (sx-loop-enter)
                       (let ((y (sx-load 0 vy)))
                         (declare (type u32 y))
                         (sx-loop-cond (sx (< y to-y)))
                         (sx-store vx 0 from-x)
                         (sx-loop-enter)
                         (let ((x (sx-load 0 vx)))
                           (declare (type u32 x))
                           (sx-loop-cond (sx (< x to-x)))
                           (setq fine (,body rec st x y) core:*pixel-merge* 0 core:*pixel-word-n* 0)
                           (when (= fine 0) (return-from ,walk 0))
                           (sx-loop-cont)
                           (sx-store vx 0 (sx (+ x 1))))
                         (sx-loop-exit)
                         (sx-loop-cont)
                         (sx-store vy 0 (sx (+ y 1))))
                       (sx-loop-exit)
                       (sx-end)
                       1)))))))))))
