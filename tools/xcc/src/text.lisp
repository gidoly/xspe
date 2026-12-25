;;;; text.lisp - xcc's bytes: the files' texts, the interned names, the scratch, messages and output
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The C xcc's malloc'd strings (util.c's sbuf, sym_intern, each file's text) as fixed arrays, whose sizes
;;;; the build gives (ctil --set xcc-NAME=N, core's BUILD-SETTING): the tests run with the small defaults,
;;;; and the xcc binary with sizes for the largest unit it compiles (build/kit.c, 83 MB). A full array stops
;;;; the run with a message that names the setting (XCC-FULL).
;;;;
;;;; The names are util.c's: one pool of bytes, each name once, with the same FNV-1a hash and the same ids
;;;; in the same order (id 0 the empty name). A literal of the source (a directive's name, a punctuator) is
;;;; interned or compared by a macro that writes its bytes, as cbcaot's main.lisp does: no run-time string.
;;;; Every byte array of text holds 8-bit codes.

(in-package :xcc)

;;; ---- capacities -----------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cap (name default)
    "the capacity NAME: the build's --set xcc-NAME=N, else DEFAULT"
    (let ((s (build-setting (format nil "xcc-~A" name))))
      (if s (parse-integer s) default)))
  (defun pow2-above (n)
    "the least power of two at least 2N (a hash table's size)"
    (let ((p 1)) (loop while (< p (* 2 n)) do (setq p (* p 2))) p)))

(defconstant +text-cap+ (cap "text" (* 4 1024 1024)) "bytes of every file read, a 0 after each")
(defconstant +sbuf-cap+ (cap "sbuf" 65536) "bytes of the sliding read buffer for a streamed input file")
(defconstant +stream-start+ #xFFFFFFFE "sentinel text start for a top-level file streamed through sbuf")
(defconstant +files-cap+ (cap "files" 4096) "files of every unit, the built-in texts included")
(defconstant +fname-bytes-cap+ (cap "fname-bytes" (* 1024 1024)) "bytes of the files' names and #line's")
(defconstant +syn-cap+ (cap "syn" (* 16 1024 1024)) "bytes of the units' synthetic texts (pasted, stringized)")
(defconstant +names-cap+ (cap "names" 1048576) "interned names")
(defconstant +name-bytes-cap+ (cap "name-bytes" (* 16 1024 1024)) "bytes of the interned names")
(defconstant +name-ht+ (pow2-above +names-cap+))
(defconstant +scr-cap+ (cap "scratch" (* 1024 1024)) "bytes of one name, string or stringized argument")
(defconstant +msg-cap+ 65536 "bytes of the messages of one run")
(defconstant +out-cap+ (cap "out" (* 16 1024 1024)) "bytes of the text one unit writes (-E, -c)")

;; guest memory, for the host's file and argument calls (src/lib/hosts.lisp): a path, then a chunk of a file
(defconstant +stage+ #x1000 "a path or an argument, at most +stage-max+ bytes")
(defconstant +stage-max+ #xF000)
(defconstant +io+ #x100000 "a chunk of a file read or written")
(defconstant +io-max+ #x100000)

;;; ---- the stores ----------------------------------------------------------------------------------

(defmacro defaccess (name var)
  "(NAME slot) the counter SLOT of the store in VAR, (NAME slot i) element I of its array SLOT, as
   ctil's RDS and HPS"
  `(defmacro ,name (slot &optional (index nil index-p))
     (let ((reader (intern (format nil "~A-~A" ',name slot) :xcc)))
       (if index-p `(aref (,reader ,',var) ,index) `(,reader ,',var)))))

(defaccess tx *tx*)

(defstore tx *tx*
  ;; why the run stopped: 0, or the +full-...+ of the array that is full, and a sub-code when shared
  (full) (full-sub)
  ;; the files' texts, each with a 0 after it; a file of a unit is its base (FBASE) plus its index
  (ntext) (text +text-cap+ (unsigned-byte 8))
  ;; the bytes that the last text-read kept, the 0 after them not counted
  (nread)
  (nfiles) (f-start +files-cap+) (f-len +files-cap+) (f-stream +files-cap+ (unsigned-byte 8))
  (f-builtin +files-cap+ (unsigned-byte 8))
  ;; sliding read window for a streamed top-level input file (unlimited file size, zero +text-cap+ use)
  (sopen) (sfd) (ssize) (spos) (slen) (seof)
  (sbuf +sbuf-cap+ (unsigned-byte 8))
  ;; their names (pp.c's strdup'd fname, not interned: the names' ids stay the C xcc's): in FNB
  (f-nstart +files-cap+) (f-nlen +files-cap+) (nfnb) (fnb +fname-bytes-cap+ (unsigned-byte 8))
  ;; the synthetic text of the current unit (pp.c's PP.syntext): from SYN-BASE on, a 0 after each piece;
  ;; SYN-AT: by name id, where (+ 1) the unit's piece of that text is, so a text pasted again (UINT64_C(...)
  ;; by the million in a kit's tables) is the piece already there, not a new one
  (nsyn) (syn-base) (syn +syn-cap+ (unsigned-byte 8)) (syn-at +names-cap+)
  ;; the interned names
  (nnames) (nname-bytes)
  (nm-start +names-cap+) (nm-len +names-cap+) (nm-ht +name-ht+)
  (nm-bytes +name-bytes-cap+ (unsigned-byte 8))
  ;; a name, a string or a message part being made
  (nscr) (scr +scr-cap+ (unsigned-byte 8))
  ;; the messages of the run, and the text of the unit (-E)
  (nmsg) (msg +msg-cap+ (unsigned-byte 8))
  (nout) (out +out-cap+ (unsigned-byte 8)))

(defconstant +full-text+ 1)
(defconstant +full-files+ 2)
(defconstant +full-syn+ 3)
(defconstant +full-names+ 4)
(defconstant +full-name-bytes+ 5)
(defconstant +full-scr+ 6)
(defconstant +full-out+ 7)
(defconstant +full-tokens+ 8 "a region of the tokens (pp.lisp): the detail in *tk-full-region*")
(defconstant +full-macros+ 9)
(defconstant +full-frames+ 10)
(defconstant +full-strs+ 11 "the strings of str.lisp")
(defconstant +full-types+ 12 "the types of ctype.lisp, or ct-str's text")
(defconstant +full-ast+ 13 "the nodes or the lists of ast.lisp")
(defconstant +full-syms+ 14 "the symbols, the scopes or the units of ast.lisp")
(defconstant +full-pack-stk+ 15 "#pragma pack(push) nesting stack")
(defconstant +full-packh+ 16 "#pragma pack transition table")
(defconstant +full-msav+ 17 "#pragma push_macro stack")
(defconstant +full-once+ 18 "#pragma once file table")

(defun xcc-full (which)
  "a capacity is full: the first one is kept, and the run stops where it next looks (TX FULL)"
  (declare (type (unsigned-byte 32) which))
  (when (= (tx full) 0) (setf (tx full) which (tx full-sub) 0)))

(defun xcc-full-sub (which sub)
  "a capacity is full (WHICH, with sub-code SUB for shared categories): the first one is kept"
  (declare (type (unsigned-byte 32) which sub))
  (when (= (tx full) 0) (setf (tx full) which (tx full-sub) sub)))

;;; ---- literals -------------------------------------------------------------------------------------

(defmacro scr-lit (text)
  "TEXT's bytes after the scratch's"
  (let ((n (length text)))
    `(let ((at (tx nscr)))
       (declare (type (unsigned-byte 32) at))
       (cond ((> (+ at ,n) +scr-cap+) (xcc-full +full-scr+))
             (t ,@(loop for c across text for i from 0
                        collect `(setf (tx scr (+ at ,i)) ,(char-code c)))
                (setf (tx nscr) (+ at ,n)))))))

(defmacro lit-sym (text)
  "the name TEXT, interned"
  `(let ((s (tx nscr)))
     (declare (type (unsigned-byte 32) s))
     (scr-lit ,text)
     (prog1 (sym-intern-scr s ,(length text)) (setf (tx nscr) s))))

(defun scr-byte (c)
  "byte C after the scratch's"
  (declare (type (unsigned-byte 32) c))
  (let ((at (tx nscr)))
    (declare (type (unsigned-byte 32) at))
    (cond ((>= at +scr-cap+) (xcc-full +full-scr+))
          (t (setf (tx scr at) (logand c 255) (tx nscr) (+ at 1))))))

(defun scr-dec (v)
  "V in decimal after the scratch's"
  (declare (type (signed-byte 64) v))
  (let ((digits (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)) (n 0)
        (u (if (< v 0) (- v) v)))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) u))
    (when (< v 0) (scr-byte 45))
    (loop do (setf (aref digits n) (+ 48 (mod u 10)) n (+ n 1) u (floor u 10))
          while (> u 0))
    (loop while (> n 0) do (setq n (- n 1)) (scr-byte (aref digits n)))))

(defun scr-udec (u)
  "U, unsigned, in decimal after the scratch's"
  (declare (type (unsigned-byte 64) u))
  (let ((digits (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)) (n 0))
    (declare (type (unsigned-byte 32) n))
    (loop do (setf (aref digits n) (+ 48 (mod u 10)) n (+ n 1) u (floor u 10))
          while (> u 0))
    (loop while (> n 0) do (setq n (- n 1)) (scr-byte (aref digits n)))))

(defun scr-name (id)
  "the bytes of name ID after the scratch's"
  (declare (type (unsigned-byte 32) id))
  (let ((s (tx nm-start id)) (n (tx nm-len id)))
    (declare (type (unsigned-byte 32) s n))
    (dotimes (i n) (scr-byte (tx nm-bytes (+ s i))))))

;;; ---- names ---------------------------------------------------------------------------------------

(defun scr-fnv (off len)
  "FNV-1a of the scratch's LEN bytes at OFF (util.c's fnv)"
  (declare (type (unsigned-byte 32) off len))
  (let ((h 2166136261))
    (declare (type (unsigned-byte 32) h))
    (dotimes (i len) (setq h (ldb (byte 32 0) (* (logxor h (tx scr (+ off i))) 16777619))))
    h))

(defun name-is-scr (id off len)
  "is name ID the scratch's LEN bytes at OFF"
  (declare (type (unsigned-byte 32) id off len))
  (and (= (tx nm-len id) len)
       (let ((s (tx nm-start id)) (same 1))
         (declare (type (unsigned-byte 32) s same))
         (dotimes (i len) (when (/= (tx nm-bytes (+ s i)) (tx scr (+ off i))) (setq same 0)))
         (= same 1))))

(defun name-new (off len)
  "a new name of the scratch's LEN bytes at OFF -> its id"
  (declare (type (unsigned-byte 32) off len))
  (let ((id (tx nnames)) (at (tx nname-bytes)))
    (declare (type (unsigned-byte 32) id at))
    (cond ((>= id +names-cap+) (xcc-full +full-names+) 0)
          ((> (+ at len) +name-bytes-cap+) (xcc-full +full-name-bytes+) 0)
          (t (dotimes (i len) (setf (tx nm-bytes (+ at i)) (tx scr (+ off i))))
             (setf (tx nm-start id) at (tx nm-len id) len (tx nname-bytes) (+ at len) (tx nnames) (+ id 1))
             id))))

(defun sym-slot (off len)
  "The hash slot for the scratch name, empty when the name has not been interned."
  (declare (type (unsigned-byte 32) off len))
  (let ((j (logand (scr-fnv off len) (- +name-ht+ 1))))
    (declare (type (unsigned-byte 32) j))
    (loop while (and (/= (tx nm-ht j) 0) (not (name-is-scr (- (tx nm-ht j) 1) off len)))
          do (setq j (logand (+ j 1) (- +name-ht+ 1))))
    j))

(defun sym-intern-scr (off len)
  "the id of the name of the scratch's LEN bytes at OFF, interned once (util.c's sym_intern)"
  (declare (type (unsigned-byte 32) off len))
  ;; id 0 is the empty name: 0 reads as "no name"
  (when (and (= (tx nnames) 0) (> len 0))
    (name-new 0 0)
    (setf (tx nm-ht (logand (scr-fnv 0 0) (- +name-ht+ 1))) 1))
  (let ((j (sym-slot off len)))
    (declare (type (unsigned-byte 32) j))
    (if (/= (tx nm-ht j) 0)
        (- (tx nm-ht j) 1)
        (let ((id (name-new off len)))
          (declare (type (unsigned-byte 32) id))
          (when (= (tx full) 0) (setf (tx nm-ht j) (+ id 1)))
          id))))

(defun name-len (id) (declare (type (unsigned-byte 32) id)) (if (< id (tx nnames)) (tx nm-len id) 0))
(defun name-byte (id i)
  (declare (type (unsigned-byte 32) id i))
  (if (and (< id (tx nnames)) (< i (tx nm-len id))) (tx nm-bytes (+ (tx nm-start id) i)) 0))

(defmacro name-is (id text)
  "is name ID the literal TEXT"
  (let ((v (gensym "ID")))
    `(let ((,v ,id))
       (declare (type (unsigned-byte 32) ,v))
       (and (= (name-len ,v) ,(length text))
            ,@(loop for c across text for i from 0 collect `(= (name-byte ,v ,i) ,(char-code c)))))))

;;; ---- files ---------------------------------------------------------------------------------------

(defun fname-from-scr (off len)
  "the scratch's LEN bytes at OFF as a file's name -> its start in the names of files"
  (declare (type (unsigned-byte 32) off len))
  (let ((at (tx nfnb)))
    (declare (type (unsigned-byte 32) at))
    (cond ((> (+ at len) +fname-bytes-cap+) (xcc-full +full-files+) 0)
          (t (dotimes (i len) (setf (tx fnb (+ at i)) (tx scr (+ off i))))
             (setf (tx nfnb) (+ at len))
             at))))

(defun file-add (nstart nlen start len)
  "a file of the text pool (or streamed when START is +stream-start+): its name (NLEN bytes at NSTART
   of the names of files), its LEN bytes at START -> its global index"
  (declare (type (unsigned-byte 32) nstart nlen start len))
  (let ((f (tx nfiles)) (is-stream (if (= start +stream-start+) 1 0)))
    (declare (type (unsigned-byte 32) f) (type (unsigned-byte 8) is-stream))
    (cond ((>= f +files-cap+) (xcc-full +full-files+) 0)
          (t (setf (tx f-start f) (if (= is-stream 1) 0 start) (tx f-len f) len (tx f-stream f) is-stream
                   (tx f-builtin f) 0
                   (tx f-nstart f) nstart (tx f-nlen f) nlen (tx nfiles) (+ f 1))
             f))))

(defun text-from-scr (off len)
  "the scratch's LEN bytes at OFF as a new text of the pool, a 0 after it -> its start"
  (declare (type (unsigned-byte 32) off len))
  (let ((at (tx ntext)))
    (declare (type (unsigned-byte 32) at))
    (cond ((> (+ at len 1) +text-cap+) (xcc-full +full-text+) 0)
          (t (dotimes (i len) (setf (tx text (+ at i)) (tx scr (+ off i))))
             (setf (tx text (+ at len)) 0 (tx ntext) (+ at len 1))
             at))))

(defun scr-to-stage (off len)
  "the scratch's LEN bytes at OFF into guest memory at +stage+ (a path for the host) -> 1, or 0: too long"
  (declare (type (unsigned-byte 32) off len))
  (cond ((> len +stage-max+) 0)
        (t (dotimes (i len) (mem-write 8 (+ +stage+ i) (tx scr (+ off i)))) 1)))

(defun text-read (off len whole)
  "the file named by the scratch's LEN bytes at OFF, read into the text pool with a 0 after it -> its
   start, or #xFFFFFFFF when it does not open or read; the bytes kept in (TX NREAD). WHOLE 1: all its
   bytes (ar.c's read_all); 0: up to its first 0 byte, as pp.c's read_file (its text is a C string)."
  (declare (type (unsigned-byte 32) off len whole))
  (if (= (scr-to-stage off len) 0)
      #xFFFFFFFF
      (let ((h (lib::host-file-open +stage+ len)))
        (declare (type (signed-byte 32) h))
        (if (< h 0)
            #xFFFFFFFF
            (let ((size (lib::host-file-size h)) (at (tx ntext)) (pos 0) (ok 1))
              (declare (type (signed-byte 64) size) (type (unsigned-byte 32) at) (type (unsigned-byte 64) pos)
                       (type (unsigned-byte 8) ok))
              (cond ((< size 0) (setq ok 0))
                    ((> (+ at size 1) +text-cap+) (xcc-full +full-text+) (setq ok 0))
                    (t (loop while (and (= ok 1) (< pos size))
                             do (let* ((want (min +io-max+ (- size pos)))
                                       (got (lib::host-file-read h pos +io+ want)))
                                  (declare (type (unsigned-byte 32) want) (type (signed-byte 64) got))
                                  (cond ((<= got 0) (setq ok 0))
                                        (t (dotimes (i got)
                                             (setf (tx text (+ at pos i)) (mem-read 8 (+ +io+ i))))
                                           (setq pos (+ pos got))))))))
              (lib::host-file-close h)
              (cond ((= ok 0) #xFFFFFFFF)
                    (t ;; up to the first 0 byte, as a C string
                     (let ((n 0))
                       (declare (type (unsigned-byte 64) n))
                       (if (= whole 1)
                           (setq n size)
                           (loop while (and (< n size) (/= (tx text (+ at n)) 0)) do (setq n (+ n 1))))
                       (setf (tx text (+ at n)) 0 (tx ntext) (+ at n 1) (tx nread) n)
                       at))))))))

(defun text-find-cached (off len)
  "find an already-read non-streamed disk file whose stored name equals the scratch's LEN bytes at OFF -> its
   start in the text pool (setting (TX NREAD) to its length), or #xFFFFFFFF"
  (declare (type (unsigned-byte 32) off len))
  (dotimes (k (tx nfiles))
    (when (and (= (tx f-stream k) 0) (= (tx f-builtin k) 0) (= (tx f-nlen k) len))
      (let ((ns (tx f-nstart k)) (eq 1))
        (declare (type (unsigned-byte 32) ns) (type (unsigned-byte 8) eq))
        (dotimes (j len)
          (when (/= (tx fnb (+ ns j)) (tx scr (+ off j)))
            (setq eq 0)
            (return)))
        (when (= eq 1)
          (setf (tx nread) (tx f-len k))
          (return-from text-find-cached (tx f-start k))))))
  #xFFFFFFFF)

(defun text-read-file (off len)
  "the file named by the scratch's LEN bytes at OFF as a C string in the text pool (reusing an existing
   copy when the same path was already read)"
  (declare (type (unsigned-byte 32) off len))
  (let ((c (text-find-cached off len)))
    (declare (type (unsigned-byte 32) c))
    (if (/= c #xFFFFFFFF) c (text-read off len 0))))

(defun stream-close ()
  "close the active streamed input file handle, if any"
  (when (= (tx sopen) 1)
    (lib::host-file-close (tx sfd))
    (setf (tx sopen) 0 (tx slen) 0 (tx seof) 1))
  nil)

(defun stream-fill (off)
  "fill (tx sbuf) from the open streamed input file starting at byte offset OFF, stopping at EOF or NUL"
  (declare (type (unsigned-byte 32) off))
  (when (= (tx sopen) 0) (return-from stream-fill nil))
  (let* ((size (tx ssize))
         (rem (if (< off size) (- size off) 0))
         (target (min +sbuf-cap+ rem))
         (pos 0) (ok 1))
    (declare (type (unsigned-byte 32) size rem target pos) (type (unsigned-byte 8) ok))
    (loop while (and (= ok 1) (< pos target))
          do (let* ((want (min +io-max+ (- target pos)))
                    (got (lib::host-file-read (tx sfd) (+ off pos) +io+ want)))
               (declare (type (unsigned-byte 32) want) (type (signed-byte 64) got))
               (cond ((<= got 0) (setq ok 0))
                     (t (dotimes (i got)
                          (setf (tx sbuf (+ pos i)) (mem-read 8 (+ +io+ i))))
                        (setq pos (+ pos got))))))
    ;; truncate at first NUL byte, matching text-read's C-string semantics
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (loop while (and (< n pos) (/= (tx sbuf n) 0)) do (setq n (+ n 1)))
      (setf (tx spos) off (tx slen) n)
      (cond ((< n pos)
             (setf (tx ssize) (+ off n) (tx seof) 1))
            ((or (= ok 0) (>= (+ off n) size))
             (setf (tx seof) 1))
            (t (setf (tx seof) 0)))))
  nil)

(defun stream-peek-head (off len)
  "read at most 512 bytes of the file named by the scratch's LEN bytes at OFF into (tx sbuf) and close it ->
   +stream-start+ (for cc-object inspection without touching (tx text)), or #xFFFFFFFF on open error"
  (declare (type (unsigned-byte 32) off len))
  (if (= (scr-to-stage off len) 0)
      #xFFFFFFFF
      (let ((h (lib::host-file-open +stage+ len)))
        (declare (type (signed-byte 32) h))
        (if (< h 0)
            #xFFFFFFFF
            (let ((got (lib::host-file-read h 0 +io+ 512)) (n 0))
              (declare (type (signed-byte 64) got) (type (unsigned-byte 32) n))
              (lib::host-file-close h)
              (stream-close)
              (when (< got 0) (return-from stream-peek-head #xFFFFFFFF))
              (dotimes (i got) (setf (tx sbuf i) (mem-read 8 (+ +io+ i))))
              (loop while (and (< n got) (/= (tx sbuf n) 0)) do (setq n (+ n 1)))
              (setf (tx spos) 0 (tx slen) n (tx ssize) n (tx seof) 1)
              +stream-start+)))))

(defun stream-open (off len)
  "open the unit file named by the scratch's LEN bytes at OFF: small files (< +sbuf-cap+ that fit in
   (tx text)) are read into the text pool as usual; larger files stream through (tx sbuf) and return
   +stream-start+ with their byte length in (tx ssize)"
  (declare (type (unsigned-byte 32) off len))
  (if (= (scr-to-stage off len) 0)
      #xFFFFFFFF
      (let ((h (lib::host-file-open +stage+ len)))
        (declare (type (signed-byte 32) h))
        (if (< h 0)
            #xFFFFFFFF
            (let ((size (lib::host-file-size h)) (at (tx ntext)))
              (declare (type (signed-byte 64) size) (type (unsigned-byte 32) at))
              (cond
                ((< size 0) (lib::host-file-close h) #xFFFFFFFF)
                ((and (< size +sbuf-cap+) (<= (+ at size 1) +text-cap+))
                 (let ((pos 0) (ok 1))
                   (declare (type (unsigned-byte 64) pos) (type (unsigned-byte 8) ok))
                   (loop while (and (= ok 1) (< pos size))
                         do (let* ((want (min +io-max+ (- size pos)))
                                   (got (lib::host-file-read h pos +io+ want)))
                              (declare (type (unsigned-byte 32) want) (type (signed-byte 64) got))
                              (cond ((<= got 0) (setq ok 0))
                                    (t (dotimes (i got)
                                         (setf (tx text (+ at pos i)) (mem-read 8 (+ +io+ i))))
                                       (setq pos (+ pos got))))))
                   (lib::host-file-close h)
                   (cond ((= ok 0) #xFFFFFFFF)
                         (t (let ((n 0))
                              (declare (type (unsigned-byte 64) n))
                              (loop while (and (< n size) (/= (tx text (+ at n)) 0)) do (setq n (+ n 1)))
                              (setf (tx text (+ at n)) 0 (tx ntext) (+ at n 1) (tx nread) n)
                              at)))))
                ((> size #xFFFFFFF0)
                 (lib::host-file-close h) (xcc-full +full-text+) #xFFFFFFFF)
                (t
                 (stream-close)
                 (setf (tx sopen) 1 (tx sfd) h (tx ssize) size (tx spos) 0 (tx slen) 0 (tx seof) 0)
                 (stream-fill 0)
                 (setf (tx nread) (tx ssize))
                 +stream-start+)))))))

;;; ---- messages and output -------------------------------------------------------------------------

(defmacro msg-lit (text)
  (let ((n (length text)))
    `(let ((at (tx nmsg)))
       (declare (type (unsigned-byte 32) at))
       (when (<= (+ at ,n) +msg-cap+)
         ,@(loop for c across text for i from 0 collect `(setf (tx msg (+ at ,i)) ,(char-code c)))
         (setf (tx nmsg) (+ at ,n))))))

(defun msg-byte (c)
  (declare (type (unsigned-byte 32) c))
  (when (< (tx nmsg) +msg-cap+) (setf (tx msg (tx nmsg)) (logand c 255) (tx nmsg) (+ (tx nmsg) 1))))

(defun msg-scr (off len)
  "the scratch's LEN bytes at OFF after the message's"
  (declare (type (unsigned-byte 32) off len))
  (dotimes (i len) (msg-byte (tx scr (+ off i)))))

(defun msg-name (id)
  (declare (type (unsigned-byte 32) id))
  (dotimes (i (name-len id)) (msg-byte (name-byte id i))))

(defun msg-udec (u)
  (declare (type (unsigned-byte 64) u))
  (let ((mark (tx nscr)))
    (declare (type (unsigned-byte 32) mark))
    (scr-udec u)
    (msg-scr mark (- (tx nscr) mark))
    (setf (tx nscr) mark)))

(defun out-byte (c)
  (declare (type (unsigned-byte 32) c))
  (cond ((>= (tx nout) +out-cap+) (xcc-full +full-out+))
        (t (setf (tx out (tx nout)) (logand c 255) (tx nout) (+ (tx nout) 1)))))

(defmacro out-lit (text)
  `(progn ,@(loop for c across text collect `(out-byte ,(char-code c)))))

(defun out-name (id)
  (declare (type (unsigned-byte 32) id))
  (dotimes (i (name-len id)) (out-byte (name-byte id i))))

(defun out-udec (u)
  (declare (type (unsigned-byte 64) u))
  (let ((mark (tx nscr)))
    (declare (type (unsigned-byte 32) mark))
    (scr-udec u)
    (dotimes (i (- (tx nscr) mark)) (out-byte (tx scr (+ mark i))))
    (setf (tx nscr) mark)))

(defun write-msg ()
  "the messages to stderr, then none: a byte at a time, as the resolute's host-write-bytes writes to stdout
   only (host-write-char follows host-console-error)"
  (run:host-console-error 1)
  (dotimes (i (tx nmsg)) (run:host-write-char (tx msg i)))
  (setf (tx nmsg) 0)
  (run:host-console-error 0))

(defun write-out-stdout ()
  "the unit's text to stdout -> 1"
  (let ((pos 0) (n (tx nout)))
    (declare (type (unsigned-byte 32) pos n))
    (loop while (< pos n)
          do (let ((k (min +io-max+ (- n pos))))
               (declare (type (unsigned-byte 32) k))
               (dotimes (i k) (mem-write 8 (+ +io+ i) (tx out (+ pos i))))
               (lib::host-write-bytes +io+ k)
               (setq pos (+ pos k))))
    1))

(defun write-out-file (off len)
  "the unit's text to the file named by the scratch's LEN bytes at OFF -> 1, or 0 when it cannot"
  (declare (type (unsigned-byte 32) off len))
  (if (= (scr-to-stage off len) 0)
      0
      (let ((h (lib::host-file-create +stage+ len)) (pos 0) (n (tx nout)) (ok 1))
        (declare (type (signed-byte 32) h) (type (unsigned-byte 32) pos n) (type (unsigned-byte 8) ok))
        (if (< h 0)
            0
            (progn
              (loop while (and (= ok 1) (< pos n))
                    do (let ((k (min +io-max+ (- n pos))))
                         (declare (type (unsigned-byte 32) k))
                         (dotimes (i k) (mem-write 8 (+ +io+ i) (tx out (+ pos i))))
                         (if (= (lib::host-file-write h pos +io+ k) k)
                             (setq pos (+ pos k))
                             (setq ok 0))))
              (lib::host-file-close h)
              ok)))))
