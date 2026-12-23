;;;; keys.lisp - the user's keys: prod.keys and title.keys read in place, the title keys of a dump's tickets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A dump's NCAs are encrypted with the console's keys, which the user
;;;; dumps from a console (Lockpick_RCM writes prod.keys and title.keys):
;;;; lines "name = hex", read by lib's keyfile.lisp (every machine's keys
;;;; files' one reader). The kit reads them where they are, from the options
;;;; --keys and --title-keys (KEYS-OPTIONS, the machine's main.lisp), else
;;;; where ScarletNX reads them (HOST-NX-KEYS-PATH: its data folder, then
;;;; ~/.switch, as hactool keeps them; [SCARLETNX] setup.c, snx_keys_found).
;;;; Nothing is copied: a file is staged for the load (KEYS-LOAD, before the
;;;; loader stages anything for a while only) and its bytes are zeroed after
;;;; it (KEYS-FORGET), and no key is ever said. A file that is not there is
;;;; said when a key is asked of it: a decrypted dump needs none.
;;;;
;;;; (key-get kind gen out): the key KIND of master key generation GEN at
;;;; OUT -> 1, or 0 when the file has neither the key nor what makes it
;;;; (said, with the name of the key). The keys a dump needs
;;;; ([SWITCHBREW] "NCA"; [HACTOOL] pki.c, its derivations):
;;;;   header_key                    32 bytes, the NCA headers' XTS keys; else
;;;;                                 made from master_key_00 as below with
;;;;                                 header_kek_source, then header_key_source
;;;;                                 decrypted with it
;;;;   key_area_key_<kind>_<gen>     the key area's keys (application, ocean,
;;;;                                 system); else made: master_key_<gen>
;;;;                                 decrypts aes_kek_generation_source, that
;;;;                                 decrypts key_area_key_<kind>_source, and
;;;;                                 that decrypts aes_key_generation_source
;;;;   titlekek_<gen>                the title keys' key; else titlekek_source
;;;;                                 decrypted with master_key_<gen>
;;;; The decryptions are AES-128 ECB. GEN is written as two lowercase hex
;;;; digits, as Lockpick_RCM writes them; a name is compared without case.
;;;;
;;;; A title key (an NCA whose rights ID is not zero): a common ticket of the
;;;; dump holds it as it is (TICKET-ADD; [SCARLETNX] container.c,
;;;; snx_ticket_key: the ticket's body after its signature, the title key
;;;; block at 40h, its type at 141h, the rights ID at 160h), else title.keys
;;;; has the line "<rights ID> = <title key>"; titlekek_<gen> decrypts it.
;;;; A personalized ticket's key is encrypted for one console: refused.

(in-package :os.horizon)

(defconstant keys-file-max #x400000)  ; a prod.keys is a few KiB, a large title.keys up to 4 MiB
(defconstant keys-path-max 4096)
(defconstant tik-max 256)             ; the tickets a dump holds (one for each title of its NCAs)

;; the platform's place of a keys file: WHICH 0 prod.keys, 1 title.keys -> the length of the path written at EA (at
;; most MAX bytes), or -1 when there is none. unix: ScarletNX's data folder ($XDG_DATA_HOME/scarletnx, else
;; ~/.local/share/scarletnx; ~/Library/Application Support/scarletnx on macOS), then ~/.switch, the first that
;; holds the file. The reference: *REF-NX-KEYS-PATHS*, set by the tests
(defvar *ref-nx-keys-paths* (list nil nil) "Reference only: the prod.keys and title.keys paths the platform finds")
(defhost host-nx-keys-path ((which u32) (ea u32) (max u32)) s32
  (let ((p (nth which *ref-nx-keys-paths*)))
    (if (null p)
        -1
        (let ((n (min max (length p))))
          (dotimes (i n) (mem-write 8 (+ ea i) (char-code (char p i))))
          n))))

(declaim (type (simple-array u32 (2)) *keys-text* *keys-len* *keys-path* *keys-path-len* *keys-given*
               *keys-opt* *keys-opt-len*)
         (type (simple-array (signed-byte 32) (2)) *keys-state*)
         (type (simple-array (signed-byte 64) (2)) *keys-size*)
         (type u32 *keys-name* *keys-name-len* *keys-work* *tik-count* *tik-personal*)
         (type (simple-array u8 (4096)) *tik-rights* *tik-key*))
(defparameter *keys-text* (make-array 2 :element-type 'u32 :initial-element 0))     ; the staged file
(defparameter *keys-len* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *keys-path* (make-array 2 :element-type 'u32 :initial-element 0))     ; its staged path
(defparameter *keys-path-len* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *keys-given* (make-array 2 :element-type 'u32 :initial-element 0))    ; 1: an option named it
(defparameter *keys-opt* (make-array 2 :element-type 'u32 :initial-element 0))      ; the options' paths, staged
(defparameter *keys-opt-len* (make-array 2 :element-type 'u32 :initial-element 0))
;; 0 not read yet, 1 read, below 0 why it is not (KEYS-LOAD)
(defparameter *keys-state* (make-array 2 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *keys-size* (make-array 2 :element-type '(signed-byte 64) :initial-element 0))
(defparameter *keys-name* 0)        ; a key's name, staged: 64 bytes
(defparameter *keys-name-len* 0)
(defparameter *keys-work* 0)        ; 128 staged bytes the derivations work in, zeroed after each
;; the common tickets' rights IDs and their title keys as stored (encrypted with titlekek), TIK-MAX of 16 bytes
(defparameter *tik-rights* (make-array 4096 :element-type 'u8 :initial-element 0))
(defparameter *tik-key* (make-array 4096 :element-type 'u8 :initial-element 0))
(define-run-variables *tik-key*)        ; in no state
(defparameter *tik-count* 0)
(defparameter *tik-personal* 0)     ; personalized tickets seen

(defun keys-options (prod plen title tlen)
  "the paths the options --keys and --title-keys give, the PLEN and TLEN bytes staged at PROD and TITLE (a length 0:
   none given): they replace the places the platform finds"
  (declare (type u32 prod plen title tlen))
  (setf (aref *keys-opt* 0) prod (aref *keys-opt-len* 0) plen (aref *keys-opt* 1) title (aref *keys-opt-len* 1) tlen)
  nil)

(defun keys-reset ()
  "no keys file read, no ticket, the scratch staged again (after the staging area's reset)"
  (dotimes (w 2)
    (setf (aref *keys-text* w) 0 (aref *keys-len* w) 0 (aref *keys-state* w) 0 (aref *keys-path-len* w) 0
          (aref *keys-given* w) 0))
  (dotimes (i 4096) (setf (aref *tik-rights* i) 0 (aref *tik-key* i) 0))
  (setq *tik-count* 0 *tik-personal* 0 *keys-name* (stage-alloc 64) *keys-work* (stage-alloc 128))
  nil)

(defun keys-forget ()
  "the staged keys files and the scratch zeroed: what the load needed is in the NCAs' slots"
  (dotimes (w 2)
    (when (/= (aref *keys-text* w) 0) (guest-zero (aref *keys-text* w) (aref *keys-len* w)))
    (setf (aref *keys-text* w) 0 (aref *keys-len* w) 0 (aref *keys-state* w) 0))
  (when (/= *keys-work* 0) (guest-zero *keys-work* 128))
  nil)

(defun say-keys-file (w)
  "the keys file W's path, and the option that named it, as part of a line"
  (declare (type u32 w))
  (say-on 0 (text (aref *keys-path* w) (aref *keys-path-len* w)))
  (when (= (aref *keys-given* w) 1) (if (= w 0) (say-on 0 " (--keys)") (say-on 0 " (--title-keys)")))
  nil)

(defmacro say-keys-name ()
  `(say-on 0 (text *keys-name* *keys-name-len*)))

(defun keys-load (w)
  "the keys file W (0 prod.keys, 1 title.keys) staged, said nothing (KEYS-SAY says why it is not there when a key is
   asked of it): *KEYS-STATE* 1, or -1 none found, -2 it cannot be opened, -3 its size is not a keys file's (in
   *KEYS-SIZE*), -4 it could not be read whole. The loader calls it before it stages anything for a while only"
  (declare (type u32 w))
  (let ((p (stage-alloc keys-path-max)) (n 0))
    (declare (type (signed-byte 32) n))
    (if (/= (aref *keys-opt-len* w) 0)
        (progn (setq n (min (aref *keys-opt-len* w) keys-path-max))
               (guest-move p (aref *keys-opt* w) n)
               (setf (aref *keys-given* w) 1))
        (setq n (host-nx-keys-path w p keys-path-max)))
    (if (<= n 0)
        (setf (aref *keys-state* w) -1)
        ;; lib's reader (keyfile.lisp) stages the file: its state is this file's
        (let ((text (keyfile-stage p (wrap 32 n) keys-file-max)))
          (declare (type u32 text))
          (setf (aref *keys-path* w) p (aref *keys-path-len* w) n (aref *keys-state* w) *keyfile-state*
                (aref *keys-size* w) *keyfile-size*)
          (unless (= text 0) (setf (aref *keys-text* w) text (aref *keys-len* w) *keyfile-len*)))))
  nil)

(defun keys-say (w)
  "why the keys file W is not there, in a line (its state below 1: KEYS-LOAD)"
  (declare (type u32 w))
  (let ((s (aref *keys-state* w)))
    (declare (type (signed-byte 32) s))
    (if (= s -1)
        (if (= w 0)
            (say 0 "keys: no prod.keys: --keys names one; none in ScarletNX's data folder or ~/.switch")
            (say 0 "keys: no title.keys: --title-keys names one; none in ScarletNX's data folder or ~/.switch"))
        (progn
          (say-on 0 "keys: ") (say-keys-file w)
          (cond ((= s -2) (say 0 " cannot be opened"))
                ((= s -3) (say 0 " is " (dec (aref *keys-size* w)) " bytes: a keys file is from 1 to "
                               (udec keys-file-max)))
                (t (say 0 " could not be read whole")))))
    nil))

(defun keys-ready (w)
  "-> 1 when the keys file W is staged, else 0 with why said"
  (declare (type u32 w))
  (if (= (aref *keys-state* w) 1) 1 (progn (keys-say w) 0)))

;;; ---- a line's key -------------------------------------------------------------------------

(defun keys-find (w out nbytes)
  "the key *KEYS-NAME* in the keys file W, its NBYTES bytes to OUT -> 1; 0 when no line names it; -1 when its
   line's value is not NBYTES * 2 hex digits (lib's KEYFILE-FIND: a name without case, its first line)"
  (declare (type u32 w out nbytes))
  (keyfile-find (aref *keys-text* w) (aref *keys-len* w) *keys-name* *keys-name-len* out nbytes))

(defmacro key-name (prefix &optional gen)
  "*KEYS-NAME*: the literal PREFIX, then GEN as two lowercase hex digits when given"
  (let ((g (gensym "G")))
    `(progn
       (put-literal *keys-name* ,prefix)
       (setq *keys-name-len* ,(length prefix))
       ,@(when gen
           `((let ((,g ,gen))
               (declare (type u32 ,g))
               (dotimes (k 2)
                 (let ((d (ldb (byte 4 (- 4 (* 4 k))) ,g)))
                   (declare (type u32 d))
                   (mem-write 8 (+ *keys-name* ,(length prefix) k) (if (< d 10) (+ 48 d) (+ 87 d)))))
               (setq *keys-name-len* ,(+ 2 (length prefix))))))
       nil)))

(defmacro key-read (prefix gen out nbytes)
  "the key PREFIX (GEN its generation, or nil) of prod.keys at OUT -> 1, 0 or -1 (KEYS-FIND)"
  `(progn (key-name ,prefix ,@(when gen (list gen)))
          (keys-find 0 ,out ,nbytes)))

(defun say-key-bad (nbytes)
  (declare (type u32 nbytes))
  (say-on 0 "keys: ") (say-keys-file 0) (say-on 0 "'s ") (say-keys-name)
  (say 0 " is not " (udec (* 2 nbytes)) " hex digits"))

(defun say-key-missing ()
  "the start of the line that says *KEYS-NAME* is missing"
  (say-on 0 "keys: ") (say-keys-file 0) (say-on 0 " has no ") (say-keys-name))

(defmacro key-need (prefix gen out nbytes)
  "the key PREFIX (GEN or nil) at OUT -> 1, else 0 with the line said: it is missing, or its value is wrong"
  (let ((r (gensym "R")))
    `(let ((,r (key-read ,prefix ,gen ,out ,nbytes)))
       (declare (type (signed-byte 32) ,r))
       (cond ((= ,r 1) 1)
             ((= ,r -1) (say-key-bad ,nbytes) 0)
             (t (say-key-missing) (say 0 ", which this dump needs") 0)))))

(defun key-dec (key src dst n)
  "the N bytes at SRC decrypted with the AES-128 key at KEY (ECB), to DST"
  (declare (type u32 key src dst n))
  (guest-move dst src n)
  (aes-set-key key 128)
  (aes-ecb-decrypt dst n))

(defun key-kek (src master out)
  "a key made as the console makes a key-area or header key (KEKs, [HACTOOL] pki.c generate_kek): MASTER decrypts
   aes_kek_generation_source, the result decrypts the 16 bytes at SRC, and that decrypts aes_key_generation_source,
   to OUT -> 1, or 0 when a source is missing (said)"
  (declare (type u32 src master out))
  (let ((w *keys-work*))
    (declare (type u32 w))
    (if (or (= (key-need "aes_kek_generation_source" nil (+ w 64) 16) 0)
            (= (key-need "aes_key_generation_source" nil (+ w 80) 16) 0))
        0
        (progn (key-dec master (+ w 64) (+ w 96) 16)
               (key-dec (+ w 96) src (+ w 112) 16)
               (key-dec (+ w 112) (+ w 80) out 16)
               1))))

(defmacro key-or-made (prefix gen mgen out nbytes source &body make)
  "the key PREFIX (GEN its generation, or nil), else MAKE's (1 or 0) from master_key_MGEN (at *KEYS-WORK*) and
   SOURCE (at *KEYS-WORK* + 16, NBYTES bytes) when prod.keys has them -> 1, or 0 said"
  (let ((r (gensym "R")))
    `(let ((,r (key-read ,prefix ,gen ,out ,nbytes)))
       (declare (type (signed-byte 32) ,r))
       (cond ((= ,r 1) 1)
             ((= ,r -1) (say-key-bad ,nbytes) 0)
             (t (let ((m (key-read "master_key_" ,mgen *keys-work* 16))
                      (s (key-read ,source nil (+ *keys-work* 16) ,nbytes)))
                  (declare (type (signed-byte 32) m s))
                  (if (and (= m 1) (= s 1))
                      (progn ,@make)
                      (progn (key-name ,prefix ,@(when gen (list gen)))
                             (say-key-missing)
                             (key-name "master_key_" ,mgen)
                             (say-on 0 ", nor ") (say-keys-name)
                             (say 0 " and " ,source " to make it")
                             0))))))))

(defconstant key-header 0)
(defconstant key-titlekek 1)
(defconstant key-area 2)              ; + the key area's index: 0 application, 1 ocean, 2 system

(defun key-get (kind gen out)
  "the key KIND (KEY-HEADER: 32 bytes; KEY-TITLEKEK, KEY-AREA + index: 16) of master key generation GEN at OUT ->
   1, or 0 when prod.keys has neither it nor what makes it, or there is no prod.keys (said)"
  (declare (type u32 kind gen out))
  (let ((r (if (= (keys-ready 0) 0)
               0
               (cond
                 ((= kind key-header)
                  ;; master_key_00 makes the header KEK from header_kek_source; it decrypts header_key_source
                  (key-or-made "header_key" nil 0 out 32 "header_key_source"
                    (let ((w *keys-work*))
                      (declare (type u32 w))
                      (if (or (= (key-need "header_kek_source" nil (+ w 48) 16) 0)
                              (= (key-kek (+ w 48) w (+ w 48)) 0))
                          0
                          (progn (key-dec (+ w 48) (+ w 16) out 32) 1)))))
                 ((= kind key-titlekek)
                  (key-or-made "titlekek_" gen gen out 16 "titlekek_source"
                    (key-dec *keys-work* (+ *keys-work* 16) out 16) 1))
                 ((= kind key-area)
                  (key-or-made "key_area_key_application_" gen gen out 16 "key_area_key_application_source"
                    (key-kek (+ *keys-work* 16) *keys-work* out)))
                 ((= kind (+ key-area 1))
                  (key-or-made "key_area_key_ocean_" gen gen out 16 "key_area_key_ocean_source"
                    (key-kek (+ *keys-work* 16) *keys-work* out)))
                 (t
                  (key-or-made "key_area_key_system_" gen gen out 16 "key_area_key_system_source"
                    (key-kek (+ *keys-work* 16) *keys-work* out)))))))
    (declare (type u32 r))
    (guest-zero *keys-work* 128)
    r))

;;; ---- title keys ------------------------------------------------------------------------------

(defun ticket-add (ea size)
  "the ticket of SIZE bytes staged at EA: a common ticket's rights ID and title key kept -> 1; 0 for a personalized
   ticket (counted), -1 for one this does not read (its signature's type unknown, or cut)"
  (declare (type u32 ea size))
  (let* ((sig (if (>= size 4) (at32 ea 0) 0))
         (body (case sig
                 ((#x10000 #x10003) (+ 4 #x200 #x3C))
                 ((#x10001 #x10004) (+ 4 #x100 #x3C))
                 ((#x10002 #x10005) (+ 4 #x3C #x40))
                 (#x10006 (+ 4 #x14 #x28))
                 (t 0))))
    (declare (type u32 sig body))
    (cond ((or (= body 0) (< size (+ body #x170))) -1)
          ((/= (mem-read 8 (+ ea body #x141)) 0) (setq *tik-personal* (+ *tik-personal* 1)) 0)
          (t (let ((dup 0))
               (declare (type u32 dup))
               (dotimes (k *tik-count*)
                 (let ((same 1))
                   (declare (type u32 same))
                   (dotimes (i 16)
                     (when (/= (aref *tik-rights* (+ (* 16 k) i)) (mem-read 8 (+ ea body #x160 i))) (setq same 0)))
                   (when (= same 1) (setq dup 1))))
               (cond ((= dup 1) 1)
                     ((>= *tik-count* tik-max) -1)
                     (t (dotimes (i 16)
                          (setf (aref *tik-rights* (+ (* 16 *tik-count*) i)) (mem-read 8 (+ ea body #x160 i))
                                (aref *tik-key* (+ (* 16 *tik-count*) i)) (mem-read 8 (+ ea body #x40 i))))
                        (setq *tik-count* (+ *tik-count* 1))
                        1)))))))

(defun say-rights (rights)
  "the rights ID at RIGHTS, 32 hex digits, as part of a line"
  (declare (type u32 rights))
  (dotimes (i 16) (say-on 0 (hex (mem-read 8 (+ rights i)) 2))))

(defun title-key-get (rights gen out)
  "the title key of the rights ID at RIGHTS, decrypted with titlekek_GEN, at OUT -> 1, or 0 when no ticket of the
   dump and no line of title.keys has it, or titlekek_GEN is missing (said)"
  (declare (type u32 rights gen out))
  (let ((at tik-max) (top *stage-top*) (enc (stage-alloc 32)))
    (declare (type u32 at top enc))
    (dotimes (k *tik-count*)
      (let ((same 1))
        (declare (type u32 same))
        (dotimes (i 16) (when (/= (aref *tik-rights* (+ (* 16 k) i)) (mem-read 8 (+ rights i))) (setq same 0)))
        (when (and (= same 1) (= at tik-max)) (setq at k))))
    (let ((found
            (cond ((< at tik-max)
                   (dotimes (i 16) (mem-write 8 (+ enc i) (aref *tik-key* (+ (* 16 at) i))))
                   1)
                  ((= (aref *keys-state* 1) 1)
                   ;; title.keys: the rights ID, 32 hex digits, names the line
                   (dotimes (i 16)
                     (let ((b (mem-read 8 (+ rights i))))
                       (declare (type u32 b))
                       (dotimes (k 2)
                         (let ((d (ldb (byte 4 (- 4 (* 4 k))) b)))
                           (declare (type u32 d))
                           (mem-write 8 (+ *keys-name* (* 2 i) k) (if (< d 10) (+ 48 d) (+ 87 d)))))))
                   (setq *keys-name-len* 32)
                   (let ((r (keys-find 1 enc 16)))
                     (declare (type (signed-byte 32) r))
                     (cond ((= r 1) 1)
                           ((= r 0) 0)
                           (t (say-on 0 "keys: ") (say-keys-file 1) (say-on 0 "'s line ") (say-rights rights)
                              (say 0 " is not 32 hex digits")
                              2))))
                  (t 0))))
      (declare (type u32 found))
      (when (= found 0)
        (say-on 0 "dump: no title key for the rights ID ") (say-rights rights)
        (say-on 0 ": the dump has " (udec *tik-count*) " common tickets without it")
        (when (> *tik-personal* 0)
          (say-on 0 " and " (udec *tik-personal*) " personalized (their keys are one console's: not read)"))
        (cond ((= (aref *keys-state* 1) 1)
               (say-on 0 ", and ") (say-keys-file 1) (say 0 " has no line for it"))
              ((= (aref *keys-state* 1) -1) (say 0 ", and there is no title.keys (--title-keys names one)"))
              (t (say 0 ", and title.keys is not there:") (keys-say 1))))
      (let ((r (if (and (= found 1) (= (key-get key-titlekek gen (+ enc 16)) 1))
                   (progn (key-dec (+ enc 16) enc out 16) 1)
                   0)))
        (declare (type u32 r))
        (guest-zero enc 32)
        (setq *stage-top* top)
        r))))
