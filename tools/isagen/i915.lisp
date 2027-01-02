;;;; i915.lisp - the Intel GPU description's tables (src/isa/i915/gen) from Mesa's genxml and its EU encodings
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: mesa (a Mesa source tree, the release tarball cpmfile.json pins as "mesa"), version and sha512 (the
;;;; release and its SHA-512, named in the headers), part (the file of src/isa/i915/gen to write on standard
;;;; output: structs, cmds, mmio or eu). A port of tools/i915.lisp/i915.lisp.c; it reads
;;;;
;;;;   src/intel/genxml/gen40.xml to xe3p.xml, every generation meson.build lists, each with what it imports, and
;;;;     from gen 12.5 on its ray-tracing file (gen125_rt.xml ...): the command streamer's commands
;;;;     (<instruction>), the structs they and the GPU's memory hold (<struct>), the enumerations (<enum>) and
;;;;     the MMIO registers (<register>) of each generation
;;;;   src/intel/compiler/gen/pre_xe.json, xe.json: the EU instruction encodings (Pre_Xe, Xe, Xe2, Xe3P,
;;;;     Xe3P_64bit): each field's bit ranges, the sub-fields relative to a field, the compact (64-bit) fields
;;;;   src/intel/compiler/gen/gen_opcodes.py: the EU opcodes, each with its format, its sources and its
;;;;     opcode number in each encoding
;;;;   src/intel/compiler/elk/elk_inst.h, elk_eu.c, src/intel/compiler/intel_gfx_ver_enum.h: the EU of gens 4
;;;;     to 8 (encodings Gen4, Gen45, Gen5, Gen6, Gen7, Gen75, Gen8): elk's field macros evaluated for each
;;;;     generation, its opcode table
;;;;
;;;; and writes one of
;;;;
;;;;   structs.lisp  every enumeration and struct (DEFI915-ENUM, DEFI915-STRUCT)
;;;;   cmds.lisp     every command (DEFI915-CMD)
;;;;   mmio.lisp     every register (DEFI915-REG)
;;;;   eu.lisp       the encodings and the opcodes (DEFI915-ENCODING, DEFI915-OP)
;;;;
;;;; each form with the generations it is in (:gens, Mesa's verx10: 40 45 50 60 70 75 80 90 110 120 125 200 300
;;;; 350). A generation's set is its file's own items and, by name, what it imports and does not exclude or
;;;; redefine (intel_genxml.py's merge_imported); one form serves every generation where the item reads the same.
;;;;
;;;; Data only: names, numbers, bit positions, the type names. Every element and attribute the formats have is
;;;; known here; one the generator does not know stops it with the file, the line and the name. It checks that
;;;; every field's bits lie in its element (a struct's or a command's length, a register's, a group's size),
;;;; that every field type is a builtin, a fixed-point type, an enum or a struct of the same generation, and
;;;; that the EU ranges pair up. The output depends only on the input: a rerun gives identical bytes.

(in-package :isagen)

(defvar *i915-mesa* "")
(defvar *i915-version* "")
(defvar *i915-sha512* "")
(defvar *i915-read-files* nil)          ; the files read, in the order first read, the last first

(defun i915-path (rel) (concatenate 'string *i915-mesa* "/" rel))

;;; ---- text

(defun i915-space-p (c)
  (or (char= c #\Space) (char= c #\Newline) (char= c #\Tab) (char= c #\Return) (char= c #\Page)
      (char= c (code-char 11))))

(defun i915-at (text pos str)
  "does STR start at POS of TEXT?"
  (let ((n (length str)))
    (and (<= (+ pos n) (length text))
         (dotimes (i n t)
           (unless (char= (char str i) (char text (+ pos i))) (return nil))))))

(defun i915-char-pos (text c start end)
  "the position of C in TEXT from START to END, or NIL"
  (do ((i start (1+ i))) ((>= i end) nil)
    (when (char= (char text i) c) (return i))))

(defun i915-find (text str start end)
  "the position of STR in TEXT at or after START, all of it before END, or NIL: C's strstr"
  (let ((n (length str)))
    (if (zerop n)
        start
        (let ((c0 (char str 0)) (last (- end n)))
          (do ((i start (1+ i))) ((> i last) nil)
            (when (and (char= (char text i) c0) (i915-at text i str))
              (return i)))))))

(defun i915-strtoll (s start base)
  "C's strtoll of S from START in BASE (0 or 10): the value and the end, START when no digits"
  (let ((n (length s)) (p start) (neg nil) (radix 10))
    (loop while (and (< p n) (i915-space-p (char s p))) do (incf p))
    (when (and (< p n) (or (char= (char s p) #\+) (char= (char s p) #\-)))
      (setq neg (char= (char s p) #\-))
      (incf p))
    (when (= base 0)
      (cond ((and (< (+ p 2) n) (char= (char s p) #\0) (char-equal (char s (1+ p)) #\x)
                  (digit-char-p (char s (+ p 2)) 16))
             (setq radix 16 p (+ p 2)))
            ((and (< p n) (char= (char s p) #\0))
             (setq radix 8))))
    (let ((d0 p))
      (loop while (and (< p n) (digit-char-p (char s p) radix)) do (incf p))
      (if (= p d0)
          (values 0 start)
          (let ((v (parse-integer s :start d0 :end p :radix radix)))
            (values (if neg (- v) v) p))))))

(defun i915-lines-string (&rest lines)
  "LINES, each with a line break after it"
  (let ((o (make-string-output-stream)))
    (dolist (l lines) (write-string l o) (terpri o))
    (get-output-stream-string o)))

(defun i915-read-text (path)
  "the file at PATH as text, read by lines (the genxml files are ASCII), each line ended by a line break"
  (let ((o (make-string-output-stream)))
    (with-open-file (s path)
      (loop
        (let ((l (read-line s nil nil)))
          (unless l (return))
          (write-string l o)
          (terpri o))))
    (get-output-stream-string o)))

;;; ---- a small XML reader (a port of tools/xmlr/xmlr.c): elements, attributes, text and the five predefined
;;; entities. Comments, processing instructions and the document type are skipped. A node keeps its position
;;; (its line is found from it); a text node keeps its end in TEXT, as it is read only to check that it is blank

(defstruct i915x tag text attrs kids pos) ; TAG NIL for a text node; ATTRS ((name . value) ...)

(defstruct i915doc rel text root nl)      ; NL: the positions of the line breaks, made when a line is asked

(defvar *i915-xt* "")
(defvar *i915-xp* 0)
(defvar *i915-xn* 0)
(defvar *i915-xwhat* "")

(defun i915-xml-die (why)
  (let ((line 1))
    (dotimes (i (min *i915-xp* *i915-xn*))
      (when (char= (char *i915-xt* i) #\Newline) (incf line)))
    (die "~A line ~D: ~A" *i915-xwhat* line why)))

(defun i915-xml-skip-ws ()
  (let ((text *i915-xt*) (n *i915-xn*) (p *i915-xp*))
    (loop while (and (< p n) (i915-space-p (char text p))) do (incf p))
    (setq *i915-xp* p)))

(defun i915-xml-skip-past (str)
  (let ((at (i915-find *i915-xt* str *i915-xp* *i915-xn*)))
    (unless at
      (setq *i915-xp* *i915-xn*)
      (i915-xml-die "unterminated construct"))
    (setq *i915-xp* (+ at (length str)))))

(defun i915-name-char-p (c)
  (or (and (< (char-code c) 128) (alphanumericp c))
      (char= c #\_) (char= c #\-) (char= c #\:) (char= c #\.)))

(defun i915-xml-name ()
  (let ((text *i915-xt*) (n *i915-xn*) (s *i915-xp*) (p *i915-xp*))
    (loop while (and (< p n) (i915-name-char-p (char text p))) do (incf p))
    (when (= p s) (i915-xml-die "name expected"))
    (setq *i915-xp* p)
    (subseq text s p)))

(defun i915-xml-decode (start end)
  (let* ((text *i915-xt*) (amp (i915-char-pos text #\& start end)))
    (if (null amp)
        (subseq text start end)
        (let ((o (make-string-output-stream)) (i start))
          (loop while (< i end)
                do (let ((c (char text i)))
                     (if (not (char= c #\&))
                         (progn (write-char c o) (incf i))
                         (let ((e (find-if (lambda (e) (and (<= (+ i (length (car e))) end)
                                                            (i915-at text i (car e))))
                                           '(("&lt;" . #\<) ("&gt;" . #\>) ("&amp;" . #\&) ("&quot;" . #\")
                                             ("&apos;" . #\')))))
                           (unless e (i915-xml-die "unknown entity"))
                           (write-char (cdr e) o)
                           (incf i (length (car e)))))))
          (get-output-stream-string o)))))

(defun i915-xml-elem ()
  "at the '<' of a start tag: the element and all that it holds"
  (let ((text *i915-xt*) (x (make-i915x :pos *i915-xp*)) (attrs nil) (kids nil))
    (incf *i915-xp*)
    (setf (i915x-tag x) (i915-xml-name))
    (loop
      (i915-xml-skip-ws)
      (when (i915-at text *i915-xp* "/>")
        (incf *i915-xp* 2)
        (setf (i915x-attrs x) (nreverse attrs))
        (return-from i915-xml-elem x))
      (when (i915-at text *i915-xp* ">")
        (incf *i915-xp*)
        (return))
      (let ((name (i915-xml-name)))
        (i915-xml-skip-ws)
        (unless (i915-at text *i915-xp* "=") (i915-xml-die "= expected"))
        (incf *i915-xp*)
        (i915-xml-skip-ws)
        (let ((q (and (< *i915-xp* *i915-xn*) (char text *i915-xp*))))
          (unless (or (eql q #\") (eql q #\')) (i915-xml-die "quote expected"))
          (let* ((s (1+ *i915-xp*))
                 (e (or (i915-char-pos text q s *i915-xn*) *i915-xn*)))
            (push (cons name (i915-xml-decode s e)) attrs)
            (setq *i915-xp* (min *i915-xn* (1+ e)))))))
    (setf (i915x-attrs x) (nreverse attrs))
    (loop
      (when (>= *i915-xp* *i915-xn*) (i915-xml-die "unterminated element"))
      (cond ((i915-at text *i915-xp* "<!--") (i915-xml-skip-past "-->"))
            ((i915-at text *i915-xp* "</")
             (incf *i915-xp* 2)
             (i915-xml-name)
             (i915-xml-skip-ws)
             (setq *i915-xp* (min *i915-xn* (1+ *i915-xp*)))
             (setf (i915x-kids x) (nreverse kids))
             (return x))
            ((i915-at text *i915-xp* "<") (push (i915-xml-elem) kids))
            (t (let* ((s *i915-xp*)
                      (e (or (i915-char-pos text #\< s *i915-xn*) *i915-xn*)))
                 (setq *i915-xp* e)
                 (push (make-i915x :pos s :text e) kids)))))))

(defun i915-xml-parse (text what)
  (setq *i915-xt* text *i915-xp* 0 *i915-xn* (length text) *i915-xwhat* what)
  (loop
    (i915-xml-skip-ws)
    (cond ((i915-at text *i915-xp* "<?") (i915-xml-skip-past "?>"))
          ((i915-at text *i915-xp* "<!--") (i915-xml-skip-past "-->"))
          ((i915-at text *i915-xp* "<!") (i915-xml-skip-past ">"))
          ((i915-at text *i915-xp* "<") (return (i915-xml-elem)))
          (t (i915-xml-die "element expected")))))

(defun i915-attr (x name) (cdr (assoc name (i915x-attrs x) :test #'string=)))
(defun i915-is (x tag) (and (i915x-tag x) (string= (i915x-tag x) tag)))

;;; ---- genxml: reading

(defvar *i915-docs*)                    ; rel -> i915doc
(defvar *i915-cur* nil)                 ; the i915doc of the element being read or written (C's cur_file)

(defun i915-load-doc (rel)
  (or (gethash rel *i915-docs*)
      (let* ((text (i915-read-text (i915-path rel)))
             (doc (make-i915doc :rel rel :text text)))
        (setf (i915doc-root doc) (i915-xml-parse text (concatenate 'string "i915.lisp: " rel)))
        (push rel *i915-read-files*)
        (setf (gethash rel *i915-docs*) doc))))

(defun i915-line (x)
  "the line of node X in the current file"
  (let ((doc *i915-cur*) (pos (i915x-pos x)))
    (unless (i915doc-nl doc)
      (let* ((text (i915doc-text doc)) (l nil) (k 0))
        (dotimes (i (length text))
          (when (char= (char text i) #\Newline) (push i l) (incf k)))
        (let ((v (make-array k)))
          (dolist (p l) (decf k) (setf (aref v k) p))
          (setf (i915doc-nl doc) v))))
    (let* ((v (i915doc-nl doc)) (lo 0) (hi (length v)))
      (loop while (< lo hi)
            do (let ((mid (floor (+ lo hi) 2)))
                 (if (< (aref v mid) pos) (setq lo (1+ mid)) (setq hi mid))))
      (1+ lo))))

(defun i915-cur-rel () (i915doc-rel *i915-cur*))

(defun i915-known-attrs (x allowed)
  (dolist (a (i915x-attrs x))
    (unless (member (car a) allowed :test #'string=)
      (die "~A line ~D: <~A> has the attribute ~A=\"~A\", which i915.lisp does not read" (i915-cur-rel) (i915-line x)
           (i915x-tag x) (car a) (cdr a)))))

(defun i915-need (x name)
  (or (i915-attr x name)
      (die "~A line ~D: <~A> has no ~A" (i915-cur-rel) (i915-line x) (i915x-tag x) name)))

(defun i915-number (x name v)
  (when (or (null v) (zerop (length v)))
    (die "~A line ~D: <~A> ~A is empty" (i915-cur-rel) (i915-line x) (i915x-tag x) name))
  (multiple-value-bind (n end) (i915-strtoll v 0 0)
    (unless (= end (length v))
      (die "~A line ~D: <~A> ~A=\"~A\" is not a number" (i915-cur-rel) (i915-line x) (i915x-tag x) name v))
    n))

(defun i915-boolean (x name)
  (let ((v (i915-attr x name)))
    (cond ((or (null v) (string= v "false")) nil)
          ((string= v "true") t)
          (t (die "~A line ~D: <~A> ~A=\"~A\" is neither true nor false" (i915-cur-rel) (i915-line x) (i915x-tag x)
                  name v)))))

(defun i915-dont-use (v)
  "gen_pack_header.py's Value: dont_use is a number, set when not 0"
  (and (i915-attr v "dont_use") (/= 0 (i915-number v "dont_use" (i915-attr v "dont_use")))))

(defun i915-known-kids (x tags)
  "the element children of X, each one of TAGS; text must be blank"
  (let ((text (i915doc-text *i915-cur*)))
    (dolist (c (i915x-kids x))
      (if (null (i915x-tag c))
          (do ((i (i915x-pos c) (1+ i))) ((>= i (i915x-text c)))
            (unless (i915-space-p (char text i))
              (die "~A line ~D: <~A> holds text, which i915.lisp does not read" (i915-cur-rel) (i915-line c)
                   (i915x-tag x))))
          (unless (member (i915x-tag c) tags :test #'string=)
            (die "~A line ~D: <~A> holds a <~A>, which i915.lisp does not read" (i915-cur-rel) (i915-line c)
                 (i915x-tag x) (i915x-tag c)))))))

(defstruct i915item tag name file x)    ; FILE: the i915doc

(defparameter *i915-sep* (string (code-char 1)))

(defun i915-key (tag name) (concatenate 'string tag *i915-sep* name))

(defparameter *i915-field-attrs* '("name" "dword" "bits" "start" "end" "type" "default" "prefix" "nonzero"))
(defparameter *i915-group-attrs* '("count" "dword" "offset_bits" "start" "size"))
(defparameter *i915-value-attrs* '("name" "value" "dont_use"))

(defun i915-check-body (x)
  "every element and attribute below a struct, instruction or register (fields, groups, values)"
  (i915-known-kids x '("field" "group"))
  (dolist (c (i915x-kids x))
    (when (i915x-tag c)
      (if (string= (i915x-tag c) "group")
          (progn (i915-known-attrs c *i915-group-attrs*)
                 (i915-check-body c))
          (progn (i915-known-attrs c *i915-field-attrs*)
                 (i915-known-kids c '("value"))
                 (dolist (v (i915x-kids c))
                   (when (i915x-tag v)
                     (i915-known-attrs v *i915-value-attrs*)
                     (i915-known-kids v nil))))))))

(defvar *i915-merged*)                  ; rel -> its items with its imports merged

(defun i915-load-genxml (rel)
  "the items of genxml file REL with its imports merged, as intel_genxml.py's merge_imported takes them: an
   imported item is kept unless the file defines one of the same tag and name or the import excludes its name"
  (multiple-value-bind (items found) (gethash rel *i915-merged*)
    (if found
        items
        (setf (gethash rel *i915-merged*) (i915-merge rel)))))

(defun i915-merge (rel)
  (let* ((path (concatenate 'string "src/intel/genxml/" rel))
         (doc (i915-load-doc path))
         (root (i915doc-root doc))
         (own nil) (ownh (make-hash-table :test 'equal)) (out nil))
    (setq *i915-cur* doc)
    (unless (i915-is root "genxml")
      (die "~A: the document element is <~A>, not <genxml>" path (i915x-tag root)))
    (i915-known-attrs root '("name" "gen"))
    (i915-known-kids root '("import" "enum" "struct" "instruction" "register"))
    (i915-need root "name")
    (dolist (c (i915x-kids root))
      (let ((tag (i915x-tag c)))
        (when (and tag (not (string= tag "import")))
          (setq *i915-cur* doc)
          (if (string= tag "enum")
              (progn (i915-known-attrs c '("name" "prefix"))
                     (i915-known-kids c '("value"))
                     (dolist (v (i915x-kids c))
                       (when (i915x-tag v)
                         (i915-known-attrs v *i915-value-attrs*)
                         (i915-known-kids v nil))))
              (progn (i915-known-attrs c (cond ((string= tag "struct") '("name" "length"))
                                               ((string= tag "instruction") '("name" "bias" "length" "engine"))
                                               (t '("name" "length" "num"))))
                     (i915-check-body c)))
          (let* ((name (i915-need c "name")) (key (i915-key tag name)))
            (when (gethash key ownh)
              (die "~A line ~D: a second <~A> ~A" path (i915-line c) tag name))
            (setf (gethash key ownh) t)
            (push (make-i915item :tag tag :name name :file doc :x c) own)))))
    (setq out own)
    (dolist (c (i915x-kids root))
      (when (i915-is c "import")
        (setq *i915-cur* doc)
        (i915-known-attrs c '("name"))
        (i915-known-kids c '("exclude"))
        (let ((excl nil))
          (dolist (k (i915x-kids c))
            (when (i915x-tag k)
              (i915-known-attrs k '("name"))
              (i915-known-kids k nil)
              (when (>= (length excl) 256) (die "~A line ~D: too many excludes" path (i915-line c)))
              (push (i915-need k "name") excl)))
          (let ((name (i915-need c "name")))
            (when (i915-char-pos name #\/ 0 (length name))
              (die "~A line ~D: an import from another folder (~A)" path (i915-line c) name))
            (dolist (it (i915-load-genxml name))
              (unless (or (gethash (i915-key (i915item-tag it) (i915item-name it)) ownh)
                          (member (i915item-name it) excl :test #'string=))
                (push it out)))))))
    (nreverse out)))

;;; ---- genxml: one item as Lisp

(defvar *i915-cur-tag* "")
(defvar *i915-pending* nil)             ; the field types to find among the generation's enums and structs
(defvar *i915-outside*)                 ; the notes of fields outside their element, the last first: (tag . text)
(defvar *i915-outside-seen*)            ; text -> t

(defun i915-note-outside (c owner lo hi limit)
  (let ((text (if (i915-is c "group")
                  (format nil "~A line ~D: ~A's group at bits ~D..~D, past its ~D bits" (subseq (i915-cur-rel) 17)
                          (i915-line c) owner lo hi limit)
                  (format nil "~A line ~D: ~A's field \"~A\" at bits ~D..~D, past its ~D bits" (subseq (i915-cur-rel) 17)
                          (i915-line c) owner (i915-need c "name") lo hi limit))))
    (unless (gethash text *i915-outside-seen*)
      (when (>= (hash-table-count *i915-outside-seen*) 4096) (die "too many fields outside their element"))
      (setf (gethash text *i915-outside-seen*) t)
      (push (cons *i915-cur-tag* text) *i915-outside*))))

(defun i915-fixed-type-p (s)
  "uM.N or sM.N: a fixed-point number (gen_pack_header.py's ufixed and sfixed)"
  (let ((n (length s)) (p 1))
    (and (>= n 2) (or (char= (char s 0) #\u) (char= (char s 0) #\s)) (digit-char-p (char s 1))
         (progn (loop while (and (< p n) (digit-char-p (char s p))) do (incf p))
                (and (< p n) (char= (char s p) #\.)
                     (progn (incf p)
                            (and (< p n) (digit-char-p (char s p))
                                 (progn (loop while (and (< p n) (digit-char-p (char s p))) do (incf p))
                                        (= p n)))))))))

(defun i915-check-type (f type)
  (unless (or (member type '("address" "offset" "int" "uint" "bool" "float" "mbo" "mbz") :test #'string=)
              (i915-fixed-type-p type))
    (push (cons f type) *i915-pending*)))

(defun i915-bstr (o s)
  "a Lisp string of S (\\ and \" escaped)"
  (write-char #\" o)
  (if (or (i915-char-pos s #\" 0 (length s)) (i915-char-pos s #\\ 0 (length s)))
      (dotimes (i (length s))
        (let ((c (char s i)))
          (when (or (char= c #\") (char= c #\\)) (write-char #\\ o))
          (write-char c o)))
      (write-string s o))
  (write-char #\" o))

(defun i915-indent (o n)
  (terpri o)
  (dotimes (i n) (write-char #\Space o)))

(defun i915-write-body (o x limit owner indent)
  "the fields and groups of X, each bit position relative to X's start; LIMIT bits (0: not checked)"
  (dolist (c (i915x-kids x))
    (when (i915x-tag c)
      (if (string= (i915x-tag c) "group")
          (let* ((start (if (i915-attr c "start")
                            (i915-number c "start" (i915-attr c "start"))
                            (+ (* 32 (i915-number c "dword" (i915-need c "dword")))
                               (if (i915-attr c "offset_bits")
                                   (i915-number c "offset_bits" (i915-attr c "offset_bits"))
                                   0))))
                 (count (i915-number c "count" (i915-need c "count")))
                 (size (i915-number c "size" (i915-need c "size"))))
            (when (or (< start 0) (< count 0) (<= size 0))
              (die "~A line ~D: a group of ~A at bit ~D, ~D of ~D bits" (i915-cur-rel) (i915-line c) owner start count
                   size))
            (i915-indent o indent)
            (format o "(:group ~D ~D ~D" start count size)
            (when (and (/= limit 0) (/= count 0) (> (+ start (* count size)) limit))
              (write-string " :outside t" o)
              (i915-note-outside c owner start (+ start (* count size) -1) limit))
            (i915-write-body o c size owner (+ indent 2))
            (write-string ")" o))
          (let ((lo 0) (hi 0) (name (i915-attr c "name")) (type (i915-attr c "type")))
            (if (i915-attr c "start")
                (setq lo (i915-number c "start" (i915-attr c "start"))
                      hi (i915-number c "end" (i915-need c "end")))
                (let* ((bits (i915-need c "bits"))
                       (dw (i915-number c "dword" (i915-need c "dword"))))
                  (multiple-value-bind (h e) (i915-strtoll bits 0 10)
                    (unless (and (< e (length bits)) (char= (char bits e) #\:))
                      (die "~A line ~D: bits=\"~A\" is not HIGH:LOW" (i915-cur-rel) (i915-line c) bits))
                    (multiple-value-bind (l e2) (i915-strtoll bits (1+ e) 10)
                      (unless (= e2 (length bits))
                        (die "~A line ~D: bits=\"~A\" is not HIGH:LOW" (i915-cur-rel) (i915-line c) bits))
                      (setq lo (+ l (* 32 dw)) hi (+ h (* 32 dw)))))))
            (when (or (< lo 0) (< hi lo))
              (die "~A line ~D: the field ~A of ~A at bits ~D..~D" (i915-cur-rel) (i915-line c) (or name "(no name)")
                   owner lo hi))
            (i915-indent o indent)
            (write-char #\( o)
            ;; a field of no name is a must-be-one or must-be-zero bit (gen70.xml's BLEND_STATE_POINTERS ...):
            ;; nil, packed by its type
            (if (and (null name) type (or (string= type "mbo") (string= type "mbz")))
                (write-string "nil" o)
                (i915-bstr o (i915-need c "name")))
            (format o " ~D ~D " lo hi)
            (i915-check-type c (i915-need c "type"))
            (i915-bstr o (i915-need c "type"))
            (when (i915-attr c "default")
              (format o " :default ~D" (i915-number c "default" (i915-attr c "default"))))
            (when (i915-attr c "prefix")
              (write-string " :prefix " o)
              (i915-bstr o (i915-attr c "prefix")))
            (when (i915-boolean c "nonzero")
              (write-string " :nonzero t" o))
            (when (and (/= limit 0) (>= hi limit))
              ;; kept, marked and listed: gen_pack_header.py packs only the element's length, so Mesa never
              ;; writes such a field
              (write-string " :outside t" o)
              (i915-note-outside c owner lo hi limit))
            (let ((any nil))
              (dolist (v (i915x-kids c))
                (when (i915x-tag v)
                  (write-string (if any " (" " :values ((") o)
                  (i915-bstr o (i915-need v "name"))
                  (format o " ~D~A)" (i915-number v "value" (i915-need v "value"))
                          (if (i915-dont-use v) " :dont-use t" ""))
                  (setq any t)))
              (when any (write-string ")" o)))
            (write-string ")" o))))))

(defun i915-write-item (it)
  "ITEM as a form, its generations to be put at the mark (code 1)"
  (let ((o (make-string-output-stream)) (x (i915item-x it)) (tag (i915item-tag it)) (name (i915item-name it)))
    (setq *i915-cur* (i915item-file it) *i915-cur-tag* tag)
    (cond ((string= tag "enum")
           (write-string "(defi915-enum " o)
           (i915-bstr o name)
           (write-string " :gens " o)
           (write-string *i915-sep* o)
           (when (i915-attr x "prefix")
             (write-string " :prefix " o)
             (i915-bstr o (i915-attr x "prefix")))
           (dolist (v (i915x-kids x))
             (when (i915x-tag v)
               (write-string (string #\Newline) o)
               (write-string "  (" o)
               (i915-bstr o (i915-need v "name"))
               (format o " ~D~A)" (i915-number v "value" (i915-need v "value")) (if (i915-dont-use v) " :dont-use t" ""))))
           (write-string ")" o)
           (terpri o))
          ((string= tag "struct")
           (let ((len (if (i915-attr x "length") (i915-number x "length" (i915-attr x "length")) 0)))
             (write-string "(defi915-struct " o)
             (i915-bstr o name)
             (when (/= len 0) (format o " :length ~D" len))
             (write-string " :gens " o)
             (write-string *i915-sep* o)
             (i915-write-body o x (* 32 len) name 2)
             (write-string ")" o)
             (terpri o)))
          ((string= tag "instruction")
           (let ((len (if (i915-attr x "length") (i915-number x "length" (i915-attr x "length")) 0)))
             (write-string "(defi915-cmd " o)
             (i915-bstr o name)
             (when (/= len 0) (format o " :length ~D" len))
             (when (i915-attr x "bias") (format o " :bias ~D" (i915-number x "bias" (i915-attr x "bias"))))
             (when (i915-attr x "engine")
               (write-string " :engine " o)
               (i915-bstr o (i915-attr x "engine")))
             (write-string " :gens " o)
             (write-string *i915-sep* o)
             (i915-write-body o x (* 32 len) name 2)
             (write-string ")" o)
             (terpri o)))
          (t
           (let ((len (i915-number x "length" (i915-need x "length"))))
             (write-string "(defi915-reg " o)
             (i915-bstr o name)
             (format o " #x~X :length ~D :gens " (i915-number x "num" (i915-need x "num")) len)
             (write-string *i915-sep* o)
             (i915-write-body o x (* 32 len) name 2)
             (write-string ")" o)
             (terpri o))))
    (get-output-stream-string o)))

;;; ---- genxml: the generations

;;; every generation the release's genxml describes (meson.build's gen_xml_files), with its ray-tracing file
;;; (gen_xml_rt_files: structs only, their names apart from the generation's own) where it has one, and its
;;; verx10 (intel_gfx_ver_enum.h's gfx_ver_from_devinfo; a file's gen attribute times ten)
(defparameter *i915-gens*
  '(("gen40.xml" nil 40) ("gen45.xml" nil 45) ("gen50.xml" nil 50) ("gen60.xml" nil 60) ("gen70.xml" nil 70)
    ("gen75.xml" nil 75) ("gen80.xml" nil 80) ("gen90.xml" nil 90) ("gen110.xml" nil 110) ("gen120.xml" nil 120)
    ("gen125.xml" "gen125_rt.xml" 125) ("xe2.xml" "xe2_rt.xml" 200) ("xe3.xml" "xe3_rt.xml" 300)
    ("xe3p.xml" "xe3p_rt.xml" 350)))

(defvar *i915-gen-names* nil)           ; each generation's name, in order

(defstruct i915form tag name text in first) ; IN: a vector of a flag for each generation

(defvar *i915-forms* nil)               ; the last first
(defvar *i915-form-of-text*)            ; tag, name and text -> the form
(defvar *i915-form-of-x*)               ; an element -> its form
(defvar *i915-types-of-x*)              ; an element -> its field types to find: ((field . type) ...)

(defun i915-check-gen-attr (file verx10)
  "a file's gen attribute (\"4.5\", \"12.5\", \"20\") is VERX10 / 10"
  (let* ((rel (concatenate 'string "src/intel/genxml/" file))
         (doc (i915-load-doc rel)))
    (setq *i915-cur* doc)
    (let* ((v (i915-need (i915doc-root doc) "gen"))
           (dot (i915-char-pos v #\. 0 (length v)))
           (x (+ (* 10 (i915-strtoll v 0 10)) (if dot (i915-strtoll v (1+ dot) 10) 0))))
      (unless (= x verx10)
        (die "~A: gen=\"~A\", not the verx10 ~D i915.lisp gives it" rel v verx10)))))

(defun i915-form-of (it g)
  (let ((x (i915item-x it)))
    (or (gethash x *i915-form-of-x*)
        (let* ((*i915-pending* nil)
               (text (i915-write-item it))
               (key (concatenate 'string (i915-key (i915item-tag it) (i915item-name it)) *i915-sep* text))
               (f (gethash key *i915-form-of-text*)))
          (setf (gethash x *i915-types-of-x*) *i915-pending*)
          (unless f
            (setq f (make-i915form :tag (i915item-tag it) :name (i915item-name it) :text text
                                   :in (make-array (length *i915-gens*) :initial-element nil) :first g))
            (push f *i915-forms*)
            (setf (gethash key *i915-form-of-text*) f))
          (setf (gethash x *i915-form-of-x*) f)))))

(defun i915-read-genxml (tags)
  "every generation's items; the forms of those of TAGS"
  (let ((g 0))
    (dolist (gen *i915-gens*)
      (let* ((file (first gen)) (rt (second gen)) (verx10 (third gen))
             (items (i915-load-genxml file))
             (h (make-hash-table :test 'equal)))
        (setq *i915-cur* (i915-load-doc (concatenate 'string "src/intel/genxml/" file)))
        (push (i915-need (i915doc-root *i915-cur*) "name") *i915-gen-names*)
        (i915-check-gen-attr file verx10)
        (dolist (it items) (setf (gethash (i915-key (i915item-tag it) (i915item-name it)) h) t))
        (when rt
          (let ((rti (i915-load-genxml rt)))
            (i915-check-gen-attr rt verx10)
            (dolist (it rti)
              (let ((key (i915-key (i915item-tag it) (i915item-name it))))
                (when (gethash key h)
                  (die "~A: <~A> ~A is in ~A too" rt (i915item-tag it) (i915item-name it) file))
                (setf (gethash key h) t)))
            (setq items (append items rti))))
        (dolist (it items)
          (when (member (i915item-tag it) tags :test #'string=)
            (let ((f (i915-form-of it g)))
              (dolist (p (gethash (i915item-x it) *i915-types-of-x*))
                (unless (or (gethash (i915-key "enum" (cdr p)) h) (gethash (i915-key "struct" (cdr p)) h))
                  (setq *i915-cur* (i915item-file it))
                  (die "~A line ~D: the field ~A has the type ~A, no builtin, enum or struct of gen ~D" (i915-cur-rel)
                       (i915-line (car p)) (or (i915-attr (car p) "name") "(no name)") (cdr p) verx10)))
              (setf (aref (i915form-in f) g) t))))
        (incf g)))
    (setq *i915-gen-names* (nreverse *i915-gen-names*))
    (setq *i915-forms*
          (stable-sort (reverse *i915-forms*)
                       (lambda (a b)
                         (let ((na (i915form-name a)) (nb (i915form-name b)))
                           (or (string< na nb)
                               (and (string= na nb) (< (i915form-first a) (i915form-first b))))))))))

;;; ---- output

(defun i915-open-out (name line1)
  (emit ";;;; ~A - ~A (generated by tools/isagen (i915.lisp), do not edit).~%" name line1)
  (emit ";;;; SPDX-License-Identifier: GPL-3.0-or-later~%;;;;~%"))

(defun i915-genxml-header (what)
  (let ((g 0) (n (length *i915-gens*)))
    (emit ";;;; From Mesa ~A's genxml ([MESAINTEL], MIT): ~A of" *i915-version* what)
    (dolist (gen *i915-gens*)
      (emit "~A ~A~A~A (~A, gen ~D)~A" (if (zerop (mod g 3)) (format nil "~%;;;;") "") (first gen)
            (if (second gen) " + " "") (or (second gen) "") (nth g *i915-gen-names*) (third gen)
            (if (< (1+ g) n) "," ""))
      (incf g))
    (emit ",~%;;;; each with what it imports. The files read, under src/intel/genxml/:~%")
    (dolist (f (reverse *i915-read-files*))
      (when (prefixp "src/intel/genxml/" f)
        (emit ";;;;   ~A~%" (subseq f 17))))
    (emit ";;;; The release tarball's SHA-512 is ~A.~%" *i915-sha512*)
    (emit ";;;; :gens are the generations (Mesa's verx10) where the form reads as written.~%~%")
    (emit "(in-package :isa.i915)~%")))

(defun i915-write-forms (tag)
  (let ((n 0))
    (dolist (f *i915-forms*)
      (when (string= (i915form-tag f) tag)
        (let* ((text (i915form-text f)) (m (i915-char-pos text (code-char 1) 0 (length text))) (any nil))
          (terpri)
          (write-string (subseq text 0 m))
          (write-string "(")
          (dotimes (g (length *i915-gens*))
            (when (aref (i915form-in f) g)
              (emit "~A~D" (if any " " "") (third (nth g *i915-gens*)))
              (setq any t)))
          (write-string ")")
          (write-string (subseq text (1+ m))))
        (incf n)))
    (emit "~%;;; ~D forms of <~A>" n tag)
    (dotimes (g (length *i915-gens*))
      (let ((c 0))
        (dolist (f *i915-forms*)
          (when (and (string= (i915form-tag f) tag) (aref (i915form-in f) g)) (incf c)))
        (emit "~A gen ~D: ~D" (if (zerop g) ";" ",") (third (nth g *i915-gens*)) c)))
    (terpri)
    (let ((k 0))
      (dolist (o (reverse *i915-outside*))
        (when (string= (car o) tag)
          (emit "~A~A~%"
                (if (zerop k)
                    (format nil ";;; fields and groups past their element's length, kept and marked :outside~%~
                                 ;;; (gen_pack_header.py packs the length only: a driver writes them itself):~%;;;   ")
                    ";;;   ")
                (cdr o))
          (incf k))))))

(defun i915-genxml-part (part)
  (setq *i915-docs* (make-hash-table :test 'equal)
        *i915-merged* (make-hash-table :test 'equal)
        *i915-form-of-text* (make-hash-table :test 'equal)
        *i915-form-of-x* (make-hash-table :test 'eq)
        *i915-types-of-x* (make-hash-table :test 'eq)
        *i915-outside-seen* (make-hash-table :test 'equal)
        *i915-outside* nil)
  (cond ((string= part "structs")
         (i915-read-genxml '("enum" "struct"))
         (i915-open-out "structs.lisp" "the Intel GPUs' enumerations and structs, from Mesa's genxml")
         (i915-genxml-header "every <enum> and <struct>")
         (i915-write-forms "enum")
         (i915-write-forms "struct"))
        ((string= part "cmds")
         (i915-read-genxml '("instruction"))
         (i915-open-out "cmds.lisp" "the Intel GPUs' command streamer commands, from Mesa's genxml")
         (i915-genxml-header "every <instruction>")
         (i915-write-forms "instruction"))
        (t
         (i915-read-genxml '("register"))
         (i915-open-out "mmio.lisp" "the Intel GPUs' MMIO registers, from Mesa's genxml")
         (i915-genxml-header "every <register>")
         (i915-write-forms "register"))))

;;; ---- JSON (the EU encodings)

(defstruct i915j kind num str keys vals line) ; KIND :null :num :str :arr :obj; KEYS and VALS in order

(defvar *i915-jt* "")
(defvar *i915-jp* 0)
(defvar *i915-jn* 0)
(defvar *i915-jline* 1)
(defvar *i915-jfile* "")

(defun i915-jdie (why) (die "~A line ~D: ~A" *i915-jfile* *i915-jline* why))

(defun i915-jc ()
  (if (< *i915-jp* *i915-jn*) (char *i915-jt* *i915-jp*) (code-char 0)))

(defun i915-jspace ()
  (loop while (and (< *i915-jp* *i915-jn*) (i915-space-p (char *i915-jt* *i915-jp*)))
        do (when (char= (char *i915-jt* *i915-jp*) #\Newline) (incf *i915-jline*))
           (incf *i915-jp*)))

(defun i915-jstring ()
  (unless (char= (i915-jc) #\") (i915-jdie "a string expected"))
  (incf *i915-jp*)
  (let ((s *i915-jp*))
    (loop until (char= (i915-jc) #\")
          do (let ((c (i915-jc)))
               (when (or (>= *i915-jp* *i915-jn*) (char= c #\Newline)) (i915-jdie "an unterminated string"))
               (when (char= c #\\) (i915-jdie "an escape in a string, which i915.lisp does not read"))
               (incf *i915-jp*)))
    (incf *i915-jp*)
    (subseq *i915-jt* s (1- *i915-jp*))))

(defun i915-jvalue ()
  (let ((j (make-i915j)))
    (i915-jspace)
    (setf (i915j-line j) *i915-jline*)
    (let ((c (i915-jc)))
      (cond ((or (char= c #\{) (char= c #\[))
             (let* ((obj (char= c #\{)) (close (if obj #\} #\])) (keys nil) (vals nil))
               (setf (i915j-kind j) (if obj :obj :arr))
               (incf *i915-jp*)
               (i915-jspace)
               (if (char= (i915-jc) close)
                   (progn (incf *i915-jp*) j)
                   (loop
                     (when obj
                       (i915-jspace)
                       (let ((k (i915-jstring)))
                         (when (member k keys :test #'string=) (i915-jdie "a key given twice"))
                         (push k keys))
                       (i915-jspace)
                       (unless (char= (i915-jc) #\:) (incf *i915-jp*) (i915-jdie "':' expected"))
                       (incf *i915-jp*))
                     (push (i915-jvalue) vals)
                     (i915-jspace)
                     (cond ((char= (i915-jc) #\,) (incf *i915-jp*))
                           (t (unless (char= (i915-jc) close) (i915-jdie "',' or the closing bracket expected"))
                              (incf *i915-jp*)
                              (setf (i915j-keys j) (nreverse keys) (i915j-vals j) (nreverse vals))
                              (return j)))))))
            ((char= c #\")
             (setf (i915j-kind j) :str (i915j-str j) (i915-jstring))
             j)
            ((i915-at *i915-jt* *i915-jp* "null")
             (setf (i915j-kind j) :null)
             (incf *i915-jp* 4)
             j)
            ((or (char= c #\-) (digit-char-p c))
             (multiple-value-bind (v end) (i915-strtoll *i915-jt* *i915-jp* 10)
               (setf (i915j-kind j) :num (i915j-num j) v)
               (setq *i915-jp* end)
               (let ((c2 (i915-jc)))
                 (when (or (char= c2 #\.) (char= c2 #\e) (char= c2 #\E))
                   (i915-jdie "a number that is not an integer")))
               j))
            (t (i915-jdie "a value expected"))))))

(defun i915-read-json (rel)
  (setq *i915-jt* (file-string (i915-path rel)) *i915-jp* 0 *i915-jn* (length *i915-jt*) *i915-jfile* rel
        *i915-jline* 1)
  (push rel *i915-read-files*)
  (let ((j (i915-jvalue)))
    (i915-jspace)
    (when (< *i915-jp* *i915-jn*) (i915-jdie "text after the document"))
    (unless (eq (i915j-kind j) :obj) (i915-jdie "the document is not an object"))
    j))

;;; ---- the EU encodings

(defparameter *i915-kinds* '("fields" "sub-fields" "compact-fields"))

(defstruct i915ef name r null)          ; R: the ranges hi lo hi lo ..., the first the most significant bits
(defstruct i915enc name import file raw f done busy) ; F: a vector of three field lists, one for each kind

(defvar *i915-encs* nil)                ; the encodings, the last first
(defvar *i915-enc-by-name*)
(defvar *i915-elk-names*)               ; encoding, kind and name -> t: the elk fields already given

(defun i915-new-enc (name file)
  (let ((e (make-i915enc :name name :file file :f (vector nil nil nil))))
    (push e *i915-encs*)
    (setf (gethash name *i915-enc-by-name*) e)
    e))

(defun i915-collapse (r)
  "adjacent ranges that continue each other as one"
  (let ((out nil))
    (loop while r
          do (let ((hi (first r)) (lo (second r)))
               (if (and out (= (1- (cdr (car out))) hi))
                   (setf (cdr (car out)) lo)
                   (push (cons hi lo) out)))
             (setq r (cddr r)))
    (let ((flat nil))
      (dolist (p out) (push (cdr p) flat) (push (car p) flat))
      flat)))

(defun i915-enc-resolve (e)
  "gen_inst_info.py's __init_with_inheritance and __process_ranges: the imported encoding's fields that this one
   does not name are added after its own; '#' keys are comments; a null drops the field; adjacent ranges that
   continue each other are one"
  (unless (i915enc-done e)
    (when (i915enc-busy e) (die "~A: the encoding ~A imports itself" (i915enc-file e) (i915enc-name e)))
    (setf (i915enc-busy e) t)
    (let ((base nil) (raw (i915enc-raw e)))
      (when (i915enc-import e)
        (setq base (gethash (i915enc-import e) *i915-enc-by-name*))
        (unless base
          (die "~A: the encoding ~A imports ~A, which no file has" (i915enc-file e) (i915enc-name e) (i915enc-import e)))
        (i915-enc-resolve base))
      (let ((k 0))
        (dolist (kind *i915-kinds*)
          (let ((d nil) (v nil) (names (make-hash-table :test 'equal)))
            (let ((ks (i915j-keys raw)) (vs (i915j-vals raw)))
              (loop while ks
                    do (when (string= (car ks) kind) (setq d (car vs)))
                       (setq ks (cdr ks) vs (cdr vs))))
            (when (and d (not (eq (i915j-kind d) :obj)))
              (die "~A line ~D: ~A of ~A is not an object" (i915enc-file e) (i915j-line d) kind (i915enc-name e)))
            (when d
              (let ((ks (i915j-keys d)) (vs (i915j-vals d)))
                (loop while ks
                      do (let ((name (car ks)) (r (car vs)))
                           (unless (char= (char name 0) #\#)
                             (let ((f (make-i915ef :name name)))
                               (if (eq (i915j-kind r) :null)
                                   (setf (i915ef-null f) t)
                                   (let ((nums nil))
                                     (when (or (not (eq (i915j-kind r) :arr)) (null (i915j-vals r))
                                               (oddp (length (i915j-vals r))))
                                       (die "~A line ~D: ~A.~A is no list of bit pairs" (i915enc-file e) (i915j-line r)
                                            (i915enc-name e) name))
                                     (dolist (p (i915j-vals r))
                                       (unless (eq (i915j-kind p) :num)
                                         (die "~A line ~D: ~A.~A holds a value that is not a number" (i915enc-file e)
                                              (i915j-line r) (i915enc-name e) name))
                                       (push (i915j-num p) nums))
                                     (setq nums (nreverse nums))
                                     (let ((q nums))
                                       (loop while q
                                             do (let ((hi (first q)) (lo (second q)))
                                                  (when (or (< hi lo) (< lo 0) (> hi 127))
                                                    (die "~A line ~D: ~A.~A: ~D..~D is no range of 128 bits"
                                                         (i915enc-file e) (i915j-line r) (i915enc-name e) name lo hi)))
                                                (setq q (cddr q))))
                                     (setf (i915ef-r f) nums)))
                               (setf (gethash name names) t)
                               (push f v))))
                         (setq ks (cdr ks) vs (cdr vs)))))
            (when base
              (dolist (f (aref (i915enc-f base) k))
                (unless (gethash (i915ef-name f) names)
                  (setf (gethash (i915ef-name f) names) t)
                  (push f v))))
            ;; drop the nulls, collapse the ranges
            (let ((out nil))
              (dolist (f (nreverse v))
                (unless (i915ef-null f)
                  (push (make-i915ef :name (i915ef-name f) :r (i915-collapse (i915ef-r f))) out)))
              (setf (aref (i915enc-f e) k) (nreverse out))))
          (incf k))))
    (setf (i915enc-busy e) nil (i915enc-done e) t)))

(defun i915-read-encodings (rel)
  (let ((doc (i915-read-json rel)))
    (let ((ks (i915j-keys doc)) (vs (i915j-vals doc)))
      (loop while ks
            do (let ((name (car ks)) (e (car vs)))
                 (unless (eq (i915j-kind e) :obj)
                   (die "~A line ~D: the encoding ~A is not an object" rel (i915j-line e) name))
                 (when (gethash name *i915-enc-by-name*)
                   (die "~A line ~D: a second encoding ~A" rel (i915j-line e) name))
                 (when (>= (length *i915-encs*) 16) (die "too many encodings"))
                 (let ((x (i915-new-enc name rel)))
                   (setf (i915enc-raw x) e)
                   (let ((eks (i915j-keys e)) (evs (i915j-vals e)))
                     (loop while eks
                           do (let ((k (car eks)) (v (car evs)))
                                (cond ((string= k "import")
                                       (unless (eq (i915j-kind v) :str)
                                         (die "~A line ~D: ~A's import is not a string" rel (i915j-line v) name))
                                       (setf (i915enc-import x) (i915j-str v)))
                                      ((not (member k *i915-kinds* :test #'string=))
                                       (die "~A line ~D: the encoding ~A has ~A, which i915.lisp does not read" rel
                                            (i915j-line v) name k))))
                              (setq eks (cdr eks) evs (cdr evs))))))
               (setq ks (cdr ks) vs (cdr vs))))))

;;; ---- the EU opcodes (gen_opcodes.py)

(defstruct i915op name format srcs props hw elkhw) ; HW: a vector, one for each hw key; ELKHW: one for each elk gen

(defvar *i915-ops* nil)                 ; the last first
(defvar *i915-op-by-up*)                ; the name upper-cased -> the op

;;; gen_opcodes.py's Props, in its order
(defparameter *i915-prop-names* '("HAS_JIP" "HAS_UIP" "BRANCH_CTRL" "NO_DST"))
(defconstant +i915-branch-ctrl+ 4)
(defconstant +i915-no-dst+ 8)

;;; normalize_hw_opcode's keys, each defaulting to the one before it
(defparameter *i915-hw-keys* '("pre_xe" "xe" "xe2" "xe3p" "xe3p_64bit"))

(defvar *i915-pt* "")
(defvar *i915-pp* 0)
(defvar *i915-pfile* "")
(defvar *i915-pline* 1)

(defun i915-pdie (why) (die "~A line ~D: ~A" *i915-pfile* *i915-pline* why))

(defun i915-pc (&optional (k 0))
  (let ((i (+ *i915-pp* k)))
    (if (< i (length *i915-pt*)) (char *i915-pt* i) (code-char 0))))

(defun i915-pspace ()
  (loop (let ((c (i915-pc)))
          (unless (or (char= c #\Space) (char= c #\Newline) (char= c #\Tab)) (return))
          (when (char= c #\Newline) (incf *i915-pline*))
          (incf *i915-pp*))))

(defun i915-word-char-p (c) (or (and (< (char-code c) 128) (alphanumericp c)) (char= c #\_)))

(defun i915-pword (w)
  (i915-pspace)
  (when (and (i915-at *i915-pt* *i915-pp* w) (not (i915-word-char-p (i915-pc (length w)))))
    (incf *i915-pp* (length w))
    t))

(defun i915-pexpect (c)
  (i915-pspace)
  (unless (char= (i915-pc) c) (i915-pdie (format nil "'~C' expected" c)))
  (incf *i915-pp*))

(defun i915-pstr ()
  (i915-pspace)
  (let ((q (i915-pc)))
    (unless (or (char= q #\') (char= q #\")) (i915-pdie "a string expected"))
    (incf *i915-pp*)
    (let ((s *i915-pp*))
      (loop until (char= (i915-pc) q)
            do (let ((c (i915-pc)))
                 (when (or (>= *i915-pp* (length *i915-pt*)) (char= c #\Newline) (char= c #\\))
                   (i915-pdie "a string i915.lisp does not read"))
                 (incf *i915-pp*)))
      (incf *i915-pp*)
      (subseq *i915-pt* s (1- *i915-pp*)))))

(defun i915-pint ()
  (i915-pspace)
  (unless (digit-char-p (i915-pc)) (i915-pdie "a number expected"))
  (multiple-value-bind (v end) (i915-strtoll *i915-pt* *i915-pp* 10)
    (setq *i915-pp* end)
    v))

(defun i915-pprops ()
  "Props.A | Props.B ..."
  (let ((v 0))
    (loop
      (unless (i915-pword "Props") (i915-pdie "Props.<name> expected"))
      (i915-pexpect #\.)
      (let ((k (let ((i 0))
                 (dolist (p *i915-prop-names* nil)
                   (when (i915-pword p) (return i))
                   (incf i)))))
        (unless k
          (if (i915-pword "NONE") (setq k 99) (i915-pdie "a Props value i915.lisp does not know")))
        (unless (= k 99) (setq v (logior v (ash 1 k)))))
      (i915-pspace)
      (unless (char= (i915-pc) #\|) (return v))
      (incf *i915-pp*))))

(defun i915-phw ()
  "an opcode number or a dict of them: a vector by the hw keys, -1 for None, normalized"
  (let ((nk (length *i915-hw-keys*)))
    (i915-pspace)
    (if (not (char= (i915-pc) #\{))
        (make-array nk :initial-element (i915-pint))
        (let ((given (make-array nk :initial-element nil)) (v (make-array nk :initial-element 0))
              (hw (make-array nk :initial-element -1)))
          (incf *i915-pp*)
          (loop
            (i915-pspace)
            (when (char= (i915-pc) #\})
              (incf *i915-pp*)
              (return))
            (let* ((key (i915-pstr))
                   (k (position key *i915-hw-keys* :test #'string=)))
              (unless k (i915-pdie "an opcode key i915.lisp does not know"))
              (i915-pexpect #\:)
              (setf (aref v k) (if (i915-pword "None") -1 (i915-pint)))
              (setf (aref given k) t)
              (i915-pspace)
              (when (char= (i915-pc) #\,) (incf *i915-pp*))))
          (dotimes (k nk hw)
            (setf (aref hw k) (cond ((aref given k) (aref v k))
                                    ((> k 0) (aref hw (1- k)))
                                    (t -1))))))))

;;; the exact helper definitions the calls below are read with; another text stops the generator
(defparameter *i915-helpers*
  (list
   (i915-lines-string "def basic1(name: str, hw_opcode: HwOpcodeInput,"
                      "           props: Props = Props.NONE) -> None:"
                      "    op(name, 'GEN_FORMAT_BASIC_ONE_SRC', hw_opcode, props, num_srcs=1)")
   (i915-lines-string "def basic2(name: str, hw_opcode: HwOpcodeInput,"
                      "           props: Props = Props.NONE) -> None:"
                      "    op(name, 'GEN_FORMAT_BASIC_TWO_SRC', hw_opcode, props, num_srcs=2)")
   (i915-lines-string "def basic3(name: str, hw_opcode: HwOpcodeInput,"
                      "           props: Props = Props.NONE) -> None:"
                      "    op(name, 'GEN_FORMAT_BASIC_THREE_SRC', hw_opcode, props, num_srcs=3)")
   (i915-lines-string "def branch1(name: str, hw_opcode: HwOpcodeInput,"
                      "            props: Props = Props.NONE) -> None:"
                      "    branch_props = Props.NO_DST"
                      "    if name != 'join':"
                      "        branch_props |= Props.BRANCH_CTRL"
                      "    op(name, 'GEN_FORMAT_BRANCH_ONE_SRC', hw_opcode, branch_props | props,"
                      "       num_srcs=1)")
   (i915-lines-string "def branch2(name: str, hw_opcode: HwOpcodeInput,"
                      "            props: Props = Props.NONE) -> None:"
                      "    op(name, 'GEN_FORMAT_BRANCH_TWO_SRC', hw_opcode,"
                      "       Props.BRANCH_CTRL | Props.NO_DST | props, num_srcs=2)")
   (i915-lines-string "    pre_xe = hw_opcode.get(\"pre_xe\")"
                      "    xe = hw_opcode.get(\"xe\", pre_xe)"
                      "    xe2 = hw_opcode.get(\"xe2\", xe)"
                      "    xe3p = hw_opcode.get(\"xe3p\", xe2)"
                      "    xe3p_64bit = hw_opcode.get(\"xe3p_64bit\", xe3p)")))

(defparameter *i915-calls*
  '(("basic1(" "BASIC_ONE_SRC" 1) ("basic2(" "BASIC_TWO_SRC" 2) ("basic3(" "BASIC_THREE_SRC" 3)
    ("branch1(" "BRANCH_ONE_SRC" 1) ("branch2(" "BRANCH_TWO_SRC" 2) ("op(" nil 0)))

(defun i915-add-op (o)
  (let ((up (string-upcase (i915op-name o))))
    (push o *i915-ops*)
    (setf (gethash up *i915-op-by-up*) o)))

(defun i915-read-opcodes (rel)
  (let* ((text (file-string (i915-path rel))) (n (length text)) (line 0) (lineno 1)
         (names (make-hash-table :test 'equal)))
    (push rel *i915-read-files*)
    (setq *i915-pfile* rel *i915-pt* text)
    (dolist (h *i915-helpers*)
      (unless (i915-find text h 0 n)
        (die "~A: a helper is not as i915.lisp reads it:~%~A" rel h)))
    (loop while (< line n)
          do (let ((eol (i915-char-pos text #\Newline line n))
                   (call (find-if (lambda (c) (i915-at text line (first c))) *i915-calls*)))
               (if call
                   (let ((o (make-i915op :elkhw (make-array 7 :initial-element -1) :props 0)) (hw nil))
                     (setq *i915-pp* (+ line (length (first call))) *i915-pline* lineno)
                     (setf (i915op-name o) (i915-pstr))
                     (if (second call)
                         (progn
                           (setf (i915op-format o) (second call) (i915op-srcs o) (third call))
                           (i915-pexpect #\,)
                           (setq hw (i915-phw))
                           (i915-pspace)
                           (when (char= (i915-pc) #\,)
                             (incf *i915-pp*)
                             (setf (i915op-props o) (i915-pprops)))
                           (cond ((string= (first call) "branch1(")
                                  (setf (i915op-props o) (logior (i915op-props o) +i915-no-dst+))
                                  (unless (string= (i915op-name o) "join")
                                    (setf (i915op-props o) (logior (i915op-props o) +i915-branch-ctrl+))))
                                 ((string= (first call) "branch2(")
                                  (setf (i915op-props o)
                                        (logior (i915op-props o) +i915-branch-ctrl+ +i915-no-dst+)))))
                         (progn
                           (i915-pexpect #\,)
                           (let ((fmt (i915-pstr)))
                             (unless (prefixp "GEN_FORMAT_" fmt) (i915-pdie "a format that is not GEN_FORMAT_*"))
                             (setf (i915op-format o) (subseq fmt 11)))
                           (i915-pexpect #\,)
                           (setq hw (i915-phw))
                           (i915-pexpect #\,)
                           (i915-pspace)
                           (unless (i915-at text *i915-pp* "num_srcs")
                             (setf (i915op-props o) (i915-pprops))
                             (i915-pexpect #\,))
                           (unless (i915-pword "num_srcs") (i915-pdie "num_srcs= expected"))
                           (i915-pexpect #\=)
                           (setf (i915op-srcs o) (i915-pint))))
                     (i915-pexpect #\))
                     (setf (i915op-hw o) hw)
                     (when (gethash (i915op-name o) names) (i915-pdie "an opcode named twice"))
                     (setf (gethash (i915op-name o) names) t)
                     (i915-add-op o)
                     (loop while (char= (i915-pc) #\Space) do (incf *i915-pp*))
                     (unless (or (>= *i915-pp* n) (char= (i915-pc) #\Newline)) (i915-pdie "text after the call"))
                     (setq lineno *i915-pline*)
                     (setq line (if (< *i915-pp* n) (1+ *i915-pp*) *i915-pp*)))
                   (setq line (if eol (1+ eol) n)))
               (incf lineno)))
    (unless *i915-ops* (die "~A: no opcodes" rel))))

;;; ---- the EU before gen 9: Mesa's elk (src/intel/compiler/elk)
;;;
;;; elk_inst.h describes the 128-bit and the compact (64-bit) instruction of gens 4 to 8 as macro calls, each at
;;; the start of a line: F(name, hi, lo), FC(name, hi, lo, condition), FJ (as FC), F8(name, hi, lo, hi8, lo8),
;;; FF(name, a range for each of 4, 4.5, 5, 6, 7 and 8), ELK_IA1_ADDR_IMM and ELK_IA16_ADDR_IMM(reg, hi4, lo4,
;;; nine8, hi8, lo8); -1 is a field the generation does not have, a false condition one it asserts against.
;;; REG_TYPE calls convert types (no bits of their own) and are skipped. The compact ones are those after the
;;; #define that writes elk_compact_inst. Gen 7.5 reads gen 7's ranges (BOUNDS: ver >= 7); it is an encoding
;;; of its own because its opcodes are not gen 7's. elk_eu.c's opcode_descs give the opcodes, each with the
;;; generations (intel_gfx_ver_enum.h's enum gfx_ver bits) where its number holds.

(defparameter *i915-elk-gens*
  '(("Gen4" "GFX4" 40) ("Gen45" "GFX45" 45) ("Gen5" "GFX5" 50) ("Gen6" "GFX6" 60) ("Gen7" "GFX7" 70)
    ("Gen75" "GFX75" 75) ("Gen8" "GFX8" 80)))

(defvar *i915-elk-encs* nil)            ; elk's encodings, in the order of *i915-elk-gens*

(defvar *i915-ep* "")
(defvar *i915-epos* 0)
(defvar *i915-efile* "")
(defvar *i915-eline* 0)
(defvar *i915-ever10* 0)

(defun i915-edie (why) (die "~A near line ~D: ~A" *i915-efile* *i915-eline* why))

(defun i915-ec (&optional (k 0))
  (let ((i (+ *i915-epos* k)))
    (if (< i (length *i915-ep*)) (char *i915-ep* i) (code-char 0))))

(defun i915-espace ()
  (loop (let ((c (i915-ec)))
          (unless (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline)) (return))
          (when (char= c #\Newline) (incf *i915-eline*))
          (incf *i915-epos*))))

(defun i915-eword (w)
  (i915-espace)
  (when (and (i915-at *i915-ep* *i915-epos* w) (not (i915-word-char-p (i915-ec (length w)))))
    (incf *i915-epos* (length w))
    t))

(defun i915-esym (s)
  (i915-espace)
  (when (i915-at *i915-ep* *i915-epos* s)
    (incf *i915-epos* (length s))
    t))

(defun i915-eprim ()
  "a number, -x, (x), MD(x) (x + 96: a message descriptor bit), devinfo->ver, devinfo->verx10, true, false"
  (i915-espace)
  (cond ((i915-esym "-") (- (i915-eprim)))
        ((i915-esym "(")
         (let ((v (i915-eor)))
           (unless (i915-esym ")") (i915-edie "no )"))
           v))
        ((i915-eword "MD")
         (unless (i915-esym "(") (i915-edie "MD without ("))
         (let ((v (i915-eor)))
           (unless (i915-esym ")") (i915-edie "no ) after MD"))
           (+ v 96)))
        ((i915-eword "true") 1)
        ((i915-eword "false") 0)
        ((i915-eword "devinfo")
         (unless (i915-esym "->") (i915-edie "devinfo without ->"))
         (cond ((i915-eword "verx10") *i915-ever10*)
               ((i915-eword "ver") (floor *i915-ever10* 10))
               (t (i915-edie "a devinfo member other than ver and verx10"))))
        ((digit-char-p (i915-ec))
         (multiple-value-bind (v end) (i915-strtoll *i915-ep* *i915-epos* 0)
           (setq *i915-epos* end)
           v))
        (t (i915-edie "an expression i915.lisp does not read"))))

(defun i915-eadd ()
  (let ((v (i915-eprim)))
    (loop
      (cond ((i915-esym "+") (setq v (+ v (i915-eprim))))
            ((and (char= (i915-ec) #\-) (not (char= (i915-ec 1) #\>)) (i915-esym "-"))
             (setq v (- v (i915-eprim))))
            (t (return v))))))

(defun i915-ecmp ()
  (let ((v (i915-eadd)))
    (i915-espace)
    (cond ((i915-esym ">=") (if (>= v (i915-eadd)) 1 0))
          ((i915-esym "<=") (if (<= v (i915-eadd)) 1 0))
          ((i915-esym "==") (if (= v (i915-eadd)) 1 0))
          ((i915-esym "!=") (if (/= v (i915-eadd)) 1 0))
          ((i915-esym ">") (if (> v (i915-eadd)) 1 0))
          ((i915-esym "<") (if (< v (i915-eadd)) 1 0))
          (t v))))

(defun i915-eand ()
  (let ((v (i915-ecmp)))
    (loop while (i915-esym "&&")
          do (let ((w (i915-ecmp)))
               (setq v (if (and (/= v 0) (/= w 0)) 1 0))))
    v))

(defun i915-eor ()
  (let ((v (i915-eand)))
    (loop while (i915-esym "||")
          do (let ((w (i915-eand)))
               (setq v (if (or (/= v 0) (/= w 0)) 1 0))))
    v))

(defun i915-earg (args a verx10 line)
  "argument A (0-based) of the call whose arguments are ARGS (a vector of their texts), evaluated for generation
   VERX10"
  (let ((save-ep *i915-ep*) (save-pos *i915-epos*))
    (when (>= a (length args)) (die "~A line ~D: a call with ~D arguments" *i915-efile* line (length args)))
    (setq *i915-ep* (aref args a) *i915-epos* 0 *i915-eline* line *i915-ever10* verx10)
    (let ((v (i915-eor)))
      (i915-espace)
      (when (< *i915-epos* (length *i915-ep*)) (i915-edie "text after an argument"))
      (setq *i915-ep* save-ep *i915-epos* save-pos)
      v)))

(defun i915-elk-add (e k name r line)
  "a field of encoding E, kind K: name NAME (upper-cased), ranges R (hi lo ...); none when a range is -1"
  (let ((top (if (= k 2) 64 128)) (up (string-upcase name)))
    (let ((q r))
      (loop while q
            do (let ((hi (first q)) (lo (second q)))
                 (when (or (= hi -1) (= lo -1))
                   (unless (and (= hi -1) (= lo -1))
                     (die "~A line ~D: ~A has a range (~D ~D) half -1" *i915-efile* line up hi lo))
                   (return-from i915-elk-add nil)))
               (setq q (cddr q))))
    (let ((q r))
      (loop while q
            do (let ((hi (first q)) (lo (second q)))
                 (when (or (< hi lo) (< lo 0) (>= hi top) (/= (floor hi 64) (floor lo 64)))
                   (die "~A line ~D: ~A's range (~D ~D) in ~A" *i915-efile* line up hi lo (i915enc-name e))))
               (setq q (cddr q))))
    (let ((key (format nil "~A ~D ~A" (i915enc-name e) k up)))
      (when (gethash key *i915-elk-names*)
        (die "~A line ~D: a second ~A in ~A" *i915-efile* line up (i915enc-name e)))
      (setf (gethash key *i915-elk-names*) t))
    (push (make-i915ef :name up :r r) (aref (i915enc-f e) k))))

(defun i915-elk-clean (rel)
  "the text of REL with comments removed and continued lines joined (line breaks kept, for the line numbers)"
  (let* ((src (file-string (i915-path rel))) (n (length src)) (o (make-string-output-stream)) (i 0)
         (nul (code-char 0)))
    (push rel *i915-read-files*)
    (loop while (< i n)
          do (let ((c (char src i)) (c1 (if (< (1+ i) n) (char src (1+ i)) nul)))
               (cond ((and (char= c #\/) (char= c1 #\*))
                      (setq i (+ i 2))
                      (loop while (and (< i n)
                                       (not (and (char= (char src i) #\*) (< (1+ i) n) (char= (char src (1+ i)) #\/))))
                            do (when (char= (char src i) #\Newline) (write-char #\Newline o))
                               (incf i))
                      (incf i)
                      (write-char #\Space o))
                     ((and (char= c #\/) (char= c1 #\/))
                      (loop while (and (< i n) (not (char= (char src i) #\Newline))) do (incf i))
                      (decf i))
                     ((and (char= c #\\) (char= c1 #\Newline))
                      (write-char #\Space o)
                      (write-char (code-char 1) o)   ; a joined line: counted, not a break
                      (incf i))
                     (t (write-char c o))))
             (incf i))
    (get-output-stream-string o)))

(defun i915-unjoin (s)
  "S with each joined-line mark as a space"
  (if (i915-char-pos s (code-char 1) 0 (length s))
      (let ((o (make-string-output-stream)))
        (dotimes (i (length s))
          (let ((c (char s i)))
            (write-char (if (char= c (code-char 1)) #\Space c) o)))
        (get-output-stream-string o))
      s))

(defun i915-word-end (s start)
  "the end of the text of S from START up to a space or a line break (C's strcspn \" \\n\")"
  (let ((p start))
    (loop while (and (< p (length s)) (not (char= (char s p) #\Space)) (not (char= (char s p) #\Newline)))
          do (incf p))
    p))

(defparameter *i915-elk-macros*
  '("F" "FC" "FJ" "F8" "FF" "ELK_IA1_ADDR_IMM" "ELK_IA16_ADDR_IMM" "REG_TYPE"))

(defun i915-elk-call (macro args compact at)
  "one field macro call of elk_inst.h, its arguments ARGS (a vector), for each elk generation"
  (let ((nargs (length args)) (k (if compact 2 0)) (g 0))
    (dolist (gen *i915-elk-gens*)
      (block one
        (let* ((v (third gen)) (e (nth g *i915-elk-encs*)) (r nil)
               (a0 (aref args 0))
               (s0 (let ((p 0))
                     (loop while (and (< p (length a0)) (or (char= (char a0 p) #\Space) (char= (char a0 p) #\Newline)))
                           do (incf p))
                     p))
               (name (subseq a0 s0 (min (i915-word-end a0 s0) (+ s0 63)))))
          ;; every argument but the name read, so each holds an expression i915.lisp knows
          (do ((i 1 (1+ i))) ((>= i nargs)) (i915-earg args i v at))
          (cond ((string= macro "F")
                 (unless (= nargs 3) (die "~A line ~D: F with ~D arguments" *i915-efile* at nargs))
                 (setq r (list (i915-earg args 1 v at) (i915-earg args 2 v at))))
                ((or (string= macro "FC") (string= macro "FJ"))
                 (unless (= nargs 4) (die "~A line ~D: ~A with ~D arguments" *i915-efile* at macro nargs))
                 (when (= 0 (i915-earg args 3 v at)) (return-from one))
                 (setq r (list (i915-earg args 1 v at) (i915-earg args 2 v at))))
                ((string= macro "F8")
                 (unless (= nargs 5) (die "~A line ~D: F8 with ~D arguments" *i915-efile* at nargs))
                 (setq r (list (i915-earg args (if (>= v 80) 3 1) v at) (i915-earg args (if (>= v 80) 4 2) v at))))
                ((string= macro "FF")
                 ;; BOUNDS: ver >= 8, >= 7, >= 6, >= 5, verx10 >= 45, else 4
                 (let ((i (cond ((>= v 80) 5) ((>= v 70) 4) ((>= v 60) 3) ((>= v 50) 2) ((>= v 45) 1) (t 0))))
                   (when (or (/= nargs 13) compact) (die "~A line ~D: FF with ~D arguments" *i915-efile* at nargs))
                   (setq r (list (i915-earg args (+ 1 (* 2 i)) v at) (i915-earg args (+ 2 (* 2 i)) v at)))))
                (t
                 ;; ELK_IA1_ADDR_IMM, ELK_IA16_ADDR_IMM: on 8 bit 9 alone and the bits below it (IA16: AddrImm[8:4],
                 ;; the value shifted right by 4)
                 (when (or (/= nargs 6) compact)
                   (die "~A line ~D: ~A with ~D arguments" *i915-efile* at macro nargs))
                 (setq name (format nil "~A_~A_addr_imm" (subseq a0 0 (i915-word-end a0 0))
                                    (if (i915-find macro "IA16" 0 (length macro)) "ia16" "ia1")))
                 (if (>= v 80)
                     (let ((nine (i915-earg args 3 v at)))
                       (setq r (list nine nine (i915-earg args 4 v at) (i915-earg args 5 v at))))
                     (setq r (list (i915-earg args 1 v at) (i915-earg args 2 v at))))))
          (i915-elk-add e k name r at)))
      (incf g))))

(defun i915-read-elk-inst (rel)
  (let* ((text (i915-elk-clean rel)) (n (length text)) (line 0) (lineno 1) (compact nil) (any0 nil) (any1 nil))
    (setq *i915-efile* rel)
    (setq *i915-elk-encs*
          (mapcar (lambda (gen)
                    (let ((e (i915-new-enc (first gen) rel)))
                      (setf (i915enc-done e) t)
                      e))
                  *i915-elk-gens*))
    (loop while (< line n)
          do (let ((eol (i915-char-pos text #\Newline line n)) (at lineno) (joined 0))
               (if (char= (char text line) #\#)
                   ;; a directive (with its joined lines): the compact macros are defined to write elk_compact_inst
                   (let ((end (or eol n)))
                     (when (and (i915-at text line "#define") (i915-find text "elk_compact_inst_set_bits" line end))
                       (setq compact t)))
                   (let ((m (find-if (lambda (m) (let ((len (length m)))
                                                   (and (i915-at text line m) (< (+ line len) n)
                                                        (char= (char text (+ line len)) #\())))
                                     *i915-elk-macros*)))
                     (when m
                       ;; the arguments: split at the commas outside parentheses, up to the closing one
                       (let ((p (+ line (length m) 1)) (depth 0) (astart 0) (args nil) (nargs 1))
                         (setq astart p)
                         (loop
                           (when (>= p n) (die "~A line ~D: no closing parenthesis" rel at))
                           (let ((c (char text p)))
                             (cond ((char= c #\Newline) (incf lineno))
                                   ((char= c #\() (incf depth))
                                   ((char= c #\))
                                    (if (= depth 0) (return) (decf depth)))
                                   ((and (char= c #\,) (= depth 0))
                                    (push (i915-unjoin (subseq text astart p)) args)
                                    (when (= nargs 16) (die "~A line ~D: too many arguments" rel at))
                                    (incf nargs)
                                    (setq astart (1+ p)))))
                           (incf p))
                         (push (i915-unjoin (subseq text astart p)) args)
                         (setq eol (i915-char-pos text #\Newline (1+ p) n))
                         (unless (string= m "REG_TYPE")
                           (let ((v (make-array (length args))) (i (length args)))
                             (dolist (a args) (decf i) (setf (aref v i) a))
                             (i915-elk-call m v compact at))
                           (if compact (setq any1 t) (setq any0 t)))
                         ;; the marks in the call are spaces now (as i915.lisp.c writes them): not counted below
                         (setq line (1+ p))))))
               (if (null eol)
                   (setq line n)
                   (progn
                     (do ((i line (1+ i))) ((>= i eol))
                       (when (char= (char text i) (code-char 1)) (incf joined)))
                     (setq lineno (+ lineno joined 1))
                     (setq line (1+ eol))))))
    (unless (and any0 any1) (die "~A: no ~A fields" rel (if any0 "compact" "128-bit")))
    (dolist (e *i915-elk-encs*)
      (dotimes (k 3) (setf (aref (i915enc-f e) k) (reverse (aref (i915enc-f e) k)))))))

;;; intel_gfx_ver_enum.h: each gfx_ver's bit, and the three macros that combine them, as i915.lisp reads them

(defvar *i915-gfxv* nil)                ; ((name . bit) ...), in order

(defun i915-sc-ws (text p)
  (loop while (and (< p (length text)) (i915-space-p (char text p))) do (incf p))
  p)

(defun i915-sc-set (text p ok max)
  "sscanf's %[...]: the end of the run of characters OK accepts from P (MAX at most), or NIL when none"
  (let ((s p))
    (loop while (and (< p (length text)) (< (- p s) max) (funcall ok (char text p))) do (incf p))
    (if (= p s) nil p)))

(defun i915-sc-int (text p)
  "sscanf's %d: the value and the end, or NIL"
  (let ((q (i915-sc-ws text p)))
    (multiple-value-bind (v end) (i915-strtoll text q 10)
      (if (= end q) nil (values v end)))))

(defun i915-sc-lit (text p c) (and p (< p (length text)) (char= (char text p) c) (1+ p)))

(defun i915-upper-name-char-p (c)
  (or (and (char<= #\A c) (char<= c #\Z)) (and (char<= #\0 c) (char<= c #\9)) (char= c #\_)))

(defun i915-read-gfx-vers (rel)
  (let* ((text (i915-elk-clean rel)) (n (length text))
         (p (i915-find text "enum gfx_ver {" 0 n))
         (end (and p (i915-find text "};" p n))))
    (unless (and p end) (die "~A: no enum gfx_ver" rel))
    (dolist (d '("#define GFX_LT(ver) ((ver) - 1)" "#define GFX_GE(ver) (~GFX_LT(ver))"
                 "#define GFX_LE(ver) (GFX_LT(ver) | (ver))"))
      (unless (i915-find text d 0 n)
        (die "~A: no \"~A\": i915.lisp reads GFX_LT, GFX_GE and GFX_LE so" rel d)))
    (setq p (+ p (length "enum gfx_ver {")))
    (loop
      (loop while (and (< p end) (or (i915-space-p (char text p)) (char= (char text p) #\,))) do (incf p))
      (when (>= p end) (return))
      (let* ((ne (i915-sc-set text p #'i915-upper-name-char-p 31))
             (name (and ne (subseq text p ne)))
             (q (and ne (i915-sc-lit text (i915-sc-ws text ne) #\=)))
             (q (and q (i915-sc-ws text q)))
             (done nil))
        ;; "%31[A-Z0-9_] = (1 << %d)%n"
        (let* ((a (i915-sc-lit text q #\())
               (a (i915-sc-lit text a #\1))
               (a (and a (i915-sc-ws text a)))
               (a (i915-sc-lit text a #\<))
               (a (i915-sc-lit text a #\<))
               (a (and a (i915-sc-ws text a))))
          (when a
            (multiple-value-bind (shift e) (i915-sc-int text a)
              (let ((e2 (and shift (i915-sc-lit text e #\)))))
                (when e2
                  (push (cons name (ash 1 shift)) *i915-gfxv*)
                  (setq p e2 done t))))))
        ;; "%31[A-Z0-9_] = ~0%n"
        (unless done
          (let* ((a (i915-sc-lit text q #\~))
                 (a (i915-sc-lit text a #\0)))
            (if (and a (string= name "GFX_ALL"))
                (progn (push (cons name -1) *i915-gfxv*)
                       (setq p a))
                (die "~A: an enum gfx_ver value i915.lisp does not read: ~A" rel
                     (subseq text p (min n (+ p 40))))))))
      (when (>= (length *i915-gfxv*) 32) (die "~A: too many gfx_ver values" rel)))
    (setq *i915-gfxv* (nreverse *i915-gfxv*))))

(defun i915-gprim ()
  (i915-espace)
  (cond ((i915-esym "~") (lognot (i915-gprim)))
        ((i915-esym "(")
         (let ((v (i915-gor)))
           (unless (i915-esym ")") (i915-edie "no )"))
           v))
        (t
         (let ((kind (cond ((i915-eword "GFX_LT") 1) ((i915-eword "GFX_GE") 2) ((i915-eword "GFX_LE") 3) (t 0))))
           (if (/= kind 0)
               (progn
                 (unless (i915-esym "(") (i915-edie "no ( after GFX_*"))
                 (let ((v (i915-gor)))
                   (unless (i915-esym ")") (i915-edie "no ) after GFX_*"))
                   ;; the #defines read_gfx_vers found: (ver) - 1, ~GFX_LT(ver), GFX_LT(ver) | (ver)
                   (case kind
                     (1 (- v 1))
                     (2 (lognot (- v 1)))
                     (t (logior (- v 1) v)))))
               (dolist (g *i915-gfxv* (i915-edie "a generation i915.lisp does not know"))
                 (when (i915-eword (car g)) (return (cdr g)))))))))

(defun i915-gand ()
  (let ((v (i915-gprim)))
    (loop (i915-espace)
          (unless (char= (i915-ec) #\&) (return v))
          (incf *i915-epos*)
          (setq v (logand v (i915-gprim))))))

(defun i915-gor ()
  (let ((v (i915-gand)))
    (loop (i915-espace)
          (unless (char= (i915-ec) #\|) (return v))
          (incf *i915-epos*)
          (setq v (logior v (i915-gand))))))

(defun i915-elk-bit (g)
  (let* ((bit (second (nth g *i915-elk-gens*))) (e (assoc bit *i915-gfxv* :test #'string=)))
    (unless e (die "intel_gfx_ver_enum.h has no ~A" bit))
    (cdr e)))

(defun i915-scan-desc (text p)
  "sscanf's \"{ ELK_OPCODE_%63[A-Z0-9_], %d, \\\"%63[^\\\"]\\\", %d, %d,%n\" at P: the IR name, the number, the
   name, the sources, the destinations and the end, or NIL"
  (let* ((a (i915-sc-lit text p #\{))
         (a (and a (i915-sc-ws text a)))
         (a (and a (i915-at text a "ELK_OPCODE_") (+ a 11)))
         (ie (and a (i915-sc-set text a #'i915-upper-name-char-p 63)))
         (ir (and ie (subseq text a ie)))
         (a (i915-sc-lit text ie #\,)))
    (when a
      (multiple-value-bind (hw a) (i915-sc-int text a)
        (let* ((a (and hw (i915-sc-lit text a #\,)))
               (a (and a (i915-sc-ws text a)))
               (a (i915-sc-lit text a #\"))
               (ne (and a (i915-sc-set text a (lambda (c) (not (char= c #\"))) 63)))
               (name (and ne (subseq text a ne)))
               (a (i915-sc-lit text ne #\"))
               (a (i915-sc-lit text a #\,)))
          (when a
            (multiple-value-bind (nsrc a) (i915-sc-int text a)
              (let ((a (and nsrc (i915-sc-lit text a #\,))))
                (when a
                  (multiple-value-bind (ndst a) (i915-sc-int text a)
                    (let ((a (and ndst (i915-sc-lit text a #\,))))
                      (when a
                        (list ir hw name nsrc ndst a)))))))))))))

(defun i915-read-elk-opcodes (rel)
  "elk_eu.c's opcode_descs: { ELK_OPCODE_<IR>, number, \"name\", sources, destinations, generations }. An opcode is
   gen_opcodes.py's when its IR name is that one's enum name (the name upper-cased: CONTINUE is elk's \"cont\"),
   else one of its own, of format \"ELK\""
  (let* ((text (i915-elk-clean rel)) (n (length text))
         (p (i915-find text "opcode_descs[] = {" 0 n))
         (end (and p (i915-find text "};" p n)))
         (nelk 0))
    (unless (and p end) (die "~A: no opcode_descs" rel))
    (setq *i915-efile* rel)
    (setq p (+ p (length "opcode_descs[] = {")))
    (loop
      (loop while (and (< p end) (or (i915-space-p (char text p)) (char= (char text p) #\,))) do (incf p))
      (when (>= p end) (return))
      (let ((d (i915-scan-desc text p)))
        (unless d (die "~A: an opcode_descs entry i915.lisp does not read: ~A" rel (subseq text p (min n (+ p 60)))))
        (let ((close (i915-char-pos text #\} p n)))
          (when (or (null close) (> close end)) (die "~A: an opcode_descs entry with no }" rel))
          (destructuring-bind (ir hw name nsrc ndst a) d
            (setq *i915-ep* (subseq text a close) *i915-epos* 0 *i915-eline* 0)
            (let ((gens (i915-gor)))
              (i915-espace)
              (when (< *i915-epos* (length *i915-ep*)) (i915-edie "text after an opcode's generations"))
              (setq p (1+ close))
              (incf nelk)
              (let ((o (gethash ir *i915-op-by-up*)) (skip nil))
                (unless o
                  ;; an opcode gen_opcodes.py does not have: its IR name lower-cased
                  (let ((on nil))
                    (dotimes (g 7) (when (/= 0 (logand gens (i915-elk-bit g))) (setq on t)))
                    (if (not on)
                        (setq skip t)
                        (let ((lname (string-downcase ir)))
                          (unless (string= lname name)
                            (die "~A: ELK_OPCODE_~A is printed \"~A\", and gen_opcodes.py has no ~A" rel ir name
                                 lname))
                          (setq o (make-i915op :name lname :format "ELK" :srcs nsrc
                                               :props (if (/= ndst 0) 0 +i915-no-dst+)
                                               :hw (make-array (length *i915-hw-keys*) :initial-element -1)
                                               :elkhw (make-array 7 :initial-element -1)))
                          (i915-add-op o)))))
                (unless skip
                  (dotimes (g 7)
                    (when (/= 0 (logand gens (i915-elk-bit g)))
                      (when (>= (aref (i915op-elkhw o) g) 0)
                        (die "~A: two numbers for ~A on ~A" rel (i915op-name o) (first (nth g *i915-elk-gens*))))
                      (setf (aref (i915op-elkhw o) g) hw))))))))))
    (when (= nelk 0) (die "~A: no opcodes" rel))))

(defun i915-eu-part ()
  (setq *i915-enc-by-name* (make-hash-table :test 'equal)
        *i915-elk-names* (make-hash-table :test 'equal)
        *i915-op-by-up* (make-hash-table :test 'equal))
  (let ((opfile "src/intel/compiler/gen/gen_opcodes.py") (encs nil) (ops nil))
    (i915-read-elk-inst "src/intel/compiler/elk/elk_inst.h")
    (i915-read-encodings "src/intel/compiler/gen/pre_xe.json")
    (i915-read-encodings "src/intel/compiler/gen/xe.json")
    (setq encs (reverse *i915-encs*))
    (dolist (e encs) (i915-enc-resolve e))
    (i915-read-opcodes opfile)
    (i915-read-gfx-vers "src/intel/compiler/intel_gfx_ver_enum.h")
    (i915-read-elk-opcodes "src/intel/compiler/elk/elk_eu.c")
    (setq ops (reverse *i915-ops*))
    ;; every encoding but elk's has its key in the opcodes' table (gen_inst_info.py: the encoding's name in lower
    ;; case)
    (dolist (e (nthcdr 7 encs))
      (unless (member (string-downcase (i915enc-name e)) *i915-hw-keys* :test #'string=)
        (die "the encoding ~A has no column in ~A" (i915enc-name e) opfile)))
    (i915-open-out "eu.lisp" "the Intel GPUs' EU instruction encodings and opcodes, from Mesa's compiler")
    (emit ";;;; From Mesa ~A's compilers ([MESAINTEL], MIT), src/intel/compiler/: elk's (gens 4 to 8) and the~%~
           ;;;; EU instruction library's (gen/: gen 9 on):~%" *i915-version*)
    (dolist (f (reverse *i915-read-files*))
      (emit ";;;;   ~A~%" (subseq f (length "src/intel/compiler/"))))
    (emit ";;;; The release tarball's SHA-512 is ~A.~%" *i915-sha512*)
    (emit ";;;; An encoding's fields are flattened as gen_inst_info.py reads them (an import's fields that~%~
           ;;;; the encoding does not name, nulls dropped, adjacent ranges joined); a field's ranges are~%~
           ;;;; (high low) bit pairs, the first the value's most significant bits (gen_compact.cpp's~%~
           ;;;; uc_get). An opcode's :hw is its number in each encoding (normalize_hw_opcode: a missing~%~
           ;;;; key takes the one before it), none where the encoding has no such instruction.~%~
           ;;;; Gen4 to Gen8 are elk_inst.h's fields, named as its accessors upper-cased, each range where~%~
           ;;;; the generation has one and the accessor does not assert against it (Gen75 reads Gen7's);~%~
           ;;;; *_IA16_ADDR_IMM holds AddrImm[9:4] on Gen8. Their opcode numbers are elk_eu.c's~%~
           ;;;; opcode_descs; an opcode gen_opcodes.py lacks has the format \"ELK\" and elk's sources.~%~%")
    (emit "(in-package :isa.i915)~%")
    (dolist (e encs)
      (emit "~%(defi915-encoding \"~A\"" (i915enc-name e))
      (let ((k 0))
        (dolist (kind *i915-kinds*)
          (emit "~%  :~A (" kind)
          (let ((first t))
            (dolist (f (aref (i915enc-f e) k))
              (emit "~A(\"~A\"" (if first "" (format nil "~%    ")) (i915ef-name f))
              (let ((q (i915ef-r f)))
                (loop while q do (emit " (~D ~D)" (first q) (second q)) (setq q (cddr q))))
              (emit ")")
              (setq first nil)))
          (emit ")")
          (incf k)))
      (emit ")~%"))
    ;; a field whose ranges share a bit: kept as Mesa writes it, listed (no value of it reads back whole)
    (let ((any nil))
      (dolist (e encs)
        (let ((k 0))
          (dolist (kind *i915-kinds*)
            (dolist (f (aref (i915enc-f e) k))
              (let* ((r (i915ef-r f)) (nr (floor (length r) 2))
                     (v (make-array (length r))) (i 0))
                (dolist (x r) (setf (aref v i) x) (incf i))
                (block pairs
                  (dotimes (a nr)
                    (do ((b (1+ a) (1+ b))) ((>= b nr))
                      (when (and (<= (aref v (1+ (* 2 a))) (aref v (* 2 b)))
                                 (<= (aref v (1+ (* 2 b))) (aref v (* 2 a))))
                        (emit "~A~A ~A ~A: (~D ~D) and (~D ~D)~%"
                              (if any ";;;   " (format nil "~%;;; fields whose ranges share bits, as Mesa writes them:~%;;;   "))
                              (i915enc-name e) kind (i915ef-name f) (aref v (* 2 a)) (aref v (1+ (* 2 a)))
                              (aref v (* 2 b)) (aref v (1+ (* 2 b))))
                        (setq any t)
                        (return-from pairs nil)))))))
            (incf k)))))
    (emit "~%;;; the opcodes, in gen_opcodes.py's order, then elk's that it lacks, in opcode_descs' order~%~%")
    (dolist (o ops)
      (let ((any nil) (k 0))
        (emit "(defi915-op \"~A\" :format \"~A\" :srcs ~D :props (" (i915op-name o) (i915op-format o) (i915op-srcs o))
        (dolist (p *i915-prop-names*)
          (when (/= 0 (logand (i915op-props o) (ash 1 k)))
            (emit "~A:~A" (if any " " "") (substitute #\- #\_ (string-downcase p)))
            (setq any t))
          (incf k))
        (emit ") :hw (")
        (setq any nil)
        (dotimes (g 7)
          (when (>= (aref (i915op-elkhw o) g) 0)
            (emit "~A(\"~A\" ~D)" (if any " " "") (first (nth g *i915-elk-gens*)) (aref (i915op-elkhw o) g))
            (setq any t)))
        (dolist (e (nthcdr 7 encs))
          (let ((k2 (position (string-downcase (i915enc-name e)) *i915-hw-keys* :test #'string=)))
            (when (and k2 (>= (aref (i915op-hw o) k2) 0))
              (emit "~A(\"~A\" ~D)" (if any " " "") (i915enc-name e) (aref (i915op-hw o) k2))
              (setq any t))))
        (emit "))~%")))
    (emit "~%;;; ~D encodings, ~D opcodes~%" (length encs) (length ops))))

;;; ---- the run

(defun i915 ()
  (setq *i915-mesa* (need-setting "mesa")
        *i915-version* (need-setting "version")
        *i915-sha512* (need-setting "sha512"))
  (let ((part (need-setting "part")))
    (cond ((member part '("structs" "cmds" "mmio") :test #'string=) (i915-genxml-part part))
          ((string= part "eu") (i915-eu-part))
          (t (die "the part ~A is not structs, cmds, mmio or eu" part)))))

(i915)
