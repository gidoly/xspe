;;;; mii.lisp - mii:e and mii:u: a fixed database of eleven Miis and the console's six default Miis.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c (mii) and
;;;; src/common/utilities/mii_db.c ([SCARLETNX]), which are ported from Eden
;;;; (src/core/hle/service/mii/mii.cpp, mii_manager.cpp, mii_result.h,
;;;; types/char_info.h, types/raw_data.cpp: the six default Miis):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2023 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's misc.swipc first declared them (src/os/horizon/ipc/ifaces.lisp). The Miis and their CharInfo are
;;;; src/lib/mii's (db.lisp: the 3DS gives the same Miis in its form).
;;;;
;;;;   * GetDatabaseService: a database for each key code.
;;;;   * Source Database (flag 1): ScarletNX's eleven Miis, pre-baked and never
;;;;     changed, so IsUpdated and IsFullDatabase answer 0 (their stubs). The
;;;;     user's Mii comes first: ScarletNX's users.ini names it, and the kit's
;;;;     one user has the first (Baguette), so the order is the table's.
;;;;   * Source Default (flag 2): the six default Miis after them, each with a
;;;;     new create id (a version 4 UUID, its first byte never 0, from the
;;;;     services' sequence, rand.lisp) and the name "no name".
;;;;   * GetCount: the Miis of the sources asked. Get and Get1: each, in that
;;;;     order, as a CharInfo (0x58 bytes), Get's after it its source (0
;;;;     Database, 1 Default); a buffer with no room for the next one is
;;;;     BufferTooSmall, after the ones that fit.
;;;;   * BuildDefault: a default Mii by its index; past the sixth, Invalid.
;;;;   * UpdateLatest and GetIndex: a database Mii found by its create id
;;;;     (NotFound otherwise, or for another type); UpdateLatest answers
;;;;     NotUpdated when the program's copy is the database's.
;;;;   * Get2 and Get3: Get's and Get1's Miis as StoreData (44h bytes:
;;;;     CoreData's seven words of bit fields, the nickname, the create id,
;;;;     then two CRC-16s, each stored big-endian so that the CRC over what it
;;;;     covers and itself is zero: the data's over CoreData and the create
;;;;     id, the device's over those and the data's, from the CRC of the
;;;;     console's Mii author id; [SCARLETNX] misc.c, mii_store, after
;;;;     Ryubing's Helper.cs and StoreData.cs). The author id is the one
;;;;     set:sys GetMiiAuthorId gives, its stub's zeros, so a game that checks
;;;;     the device's CRC by it finds it right.
;;;;   * BuildRandom: a Mii of the age, gender and race asked (any where one
;;;;     says All), as Eden's CoreData::BuildRandom draws one from the tables
;;;;     of miirand.lisp; of the ones our own three fit (a woman, not old, not
;;;;     of the first race), one in ten is one of them, under a create id of
;;;;     its own ([SCARLETNX] misc.c, BuildRandom). An age, gender or race past
;;;;     All is Invalid. The draws are the services' sequence's (rand.lisp).
;;;;
;;;; Results: Switchbrew "Error codes", module 126.

(in-package :os.horizon.service)

(defconstant rc-mii-invalid #x27E)                 ; 126-1 Invalid
(defconstant rc-mii-buffer-too-small #x47E)        ; 126-2 BufferTooSmall
(defconstant rc-mii-not-updated #x67E)             ; 126-3 NotUpdated
(defconstant rc-mii-not-found #x87E)               ; 126-4 NotFound

(defconstant mii-source-database 1)
(defconstant mii-source-default 2)
(defconstant mii-element 92)                       ; CharInfoElement: the CharInfo and its source

;; the database, CharInfo and MII-BUILD are src/lib/mii's (db.lisp), which the 3DS shares

(defun mii-new-id ()
  "*MII-ID*: a new create id, a version 4 UUID from the services' sequence, its first byte never 0 (the invalid
   id is all zeros)"
  (let ((a (rand64)) (b (rand64)))
    (declare (type (unsigned-byte 64) a b))
    (dotimes (i 8)
      (setf (aref *mii-id* i) (ldb (byte 8 (* 8 i)) a) (aref *mii-id* (+ i 8)) (ldb (byte 8 (* 8 i)) b))))
  (when (= (aref *mii-id* 0) 0) (setf (aref *mii-id* 0) 1))
  (setf (aref *mii-id* 6) (logior #x40 (logand (aref *mii-id* 6) #x0F))
        (aref *mii-id* 8) (logior #x80 (logand (aref *mii-id* 8) #x3F)))
  nil)

(defun mii-default (index)
  "*MII-CI*: default Mii INDEX (below 6) with a new create id"
  (declare (type (unsigned-byte 32) index))
  (mii-new-id)
  (mii-build 0 (* index mii-fields) 0 0 0))

;;; ---- BuildRandom --------------------------------------------------------------------------------

(defconstant mii-age-all 3)                        ; Young, Normal, Old, All
(defconstant mii-gender-all 2)                     ; Male, Female, All
(defconstant mii-race-all 3)                       ; Black, White, Asian, All
(defconstant mii-own-odds 30)                      ; of these draws, the first MII-DB-OWN are our own Miis

;; the eyes' and the eyebrows' rotation of each type [EDEN raw_data.cpp: EyeRotateLookup, EyebrowRotateLookup]; the
;; tables' colours are the 3DS's, which src/lib/mii's MII-COLOR gives as the Switch's (Eden's Ver3*ColorTable)
(declaim (type (simple-array (unsigned-byte 8) (62)) *mii-eye-rotate*)
         (type (simple-array (unsigned-byte 8) (24)) *mii-eyebrow-rotate*))
(defparameter *mii-eye-rotate*
  (make-array 62 :element-type '(unsigned-byte 8) :initial-contents
   '(3 4 4 4 3 4 4 4 3 4 4 4 4 3 3 4 4 4 3 3 4 3 4 3 3 4 3 4 4 3 4 4 4 3 3 3 4 4 3 3 3 4 4 3 3 3 3 3 3 3 3 3 4 4
     4 4 3 4 4 3 4 4)))
(defparameter *mii-eyebrow-rotate*
  (make-array 24 :element-type '(unsigned-byte 8) :initial-contents
   '(6 6 5 7 6 7 6 7 4 7 6 8 5 5 6 6 7 7 6 6 5 6 7 5)))

(defun mii-draw (most)
  "a draw from 0 to MOST, both included, as nn::mii's random values take one (MiiUtil::GetRandomValue)"
  (declare (type (unsigned-byte 32) most))
  (ldb (byte 32 32) (* (ldb (byte 32 0) (rand64)) (+ most 1))))

(defmacro mii-pick (table row)
  "one of the values of row ROW of the random table TABLE (miirand.lisp). Eden draws the place from 0 to the count,
   both included, so one draw in count + 1 reads the zero past the row; here it is one of the row's values"
  (let ((v (intern (format nil "*~A*" (symbol-name table))))
        (r (intern (format nil "*~A-ROWS*" (symbol-name table))))
        (at (gensym "AT")))
    `(let ((,at (aref ,r ,row)))
       (declare (type (unsigned-byte 32) ,at))
       (aref ,v (+ ,at 1 (mii-draw (- (aref ,v ,at) 1)))))))

(defun mii-build-random (age gender race)
  "*MII-CI*: a random Mii of AGE, GENDER and RACE (each below its All, or All), under a new create id; 0, or 1 when
   one is past its All"
  (declare (type (unsigned-byte 32) age gender race))
  (if (or (> age mii-age-all) (> gender mii-gender-all) (> race mii-race-all))
      1
      (let ((own (if (and (/= gender 0) (/= age 2) (/= race 0)) (mii-draw (- mii-own-odds 1)) mii-own-odds))
            (axis-y 0) (index 0))
        (declare (type (unsigned-byte 32) own axis-y index))
        (mii-new-id)
        (if (< own mii-db-own)
            (mii-build 1 (* own mii-fields) (* own 11) 1 1)
            (progn
              (when (= gender mii-gender-all) (setq gender (mii-draw 1)))
              (when (= age mii-age-all)
                (let ((r (mii-draw 10)))
                  (declare (type (unsigned-byte 32) r))
                  (setq age (cond ((>= r 8) 2) ((>= r 4) 1) (t 0)))))
              (when (= race mii-race-all)
                (let ((r (mii-draw 10)))
                  (declare (type (unsigned-byte 32) r))
                  (setq race (cond ((>= r 8) 0) ((>= r 4) 1) (t 2)))))
              (dotimes (i mii-fields) (setf (aref *mii-given* i) 0))
              (when (and (= gender 1) (= age 0)) (setq axis-y (mii-draw 3)))
              (setq index (+ (* 3 age) (* 9 gender) race))
              (setf (aref *mii-given* 0) (mii-pick mii-faceline index)
                    (aref *mii-given* 1) (mii-pick mii-faceline-color (+ (* 3 gender) race))
                    (aref *mii-given* 2) (mii-pick mii-faceline-wrinkle index)
                    (aref *mii-given* 3) (mii-pick mii-faceline-makeup index)
                    (aref *mii-given* 4) (mii-pick mii-hair-type index)
                    (aref *mii-given* 5) (mii-color 2 (logand (mii-pick mii-hair-color (+ (* 3 race) age)) 7))
                    (aref *mii-given* 6) (mii-draw 1)
                    (aref *mii-given* 7) (mii-pick mii-eye-type index)
                    (aref *mii-given* 8) (mii-color 3 (mod (mii-pick mii-eye-color race) 6))
                    (aref *mii-given* 9) 4
                    (aref *mii-given* 10) 3)
              (setf (aref *mii-given* 11) (wrap 8 (- (+ (- 32 (aref *mii-eye-rotate* (if (= gender 1) 4 2)))
                                              (if (= gender 1) 3 4))
                                           (- 32 (aref *mii-eye-rotate* (mod (aref *mii-given* 7) 62)))))
                    (aref *mii-given* 12) 2
                    (aref *mii-given* 13) (+ axis-y 12)
                    (aref *mii-given* 14) (mii-pick mii-eyebrow-type index))
              (setf (aref *mii-given* 15) (aref *mii-given* 5)
                    (aref *mii-given* 16) 4
                    (aref *mii-given* 17) 3
                    (aref *mii-given* 18) (wrap 8 (- (+ (- 32 (aref *mii-eyebrow-rotate* (if (= race 2) 6 0))) 6)
                                           (- 32 (aref *mii-eyebrow-rotate* (mod (aref *mii-given* 14) 24)))))
                    (aref *mii-given* 19) 2
                    ;; CharInfo's eyebrow height is CoreData's plus 3
                    (aref *mii-given* 20) (+ axis-y (if (= race 2) 6 7) 3)
                    (aref *mii-given* 21) (mii-pick mii-nose-type index)
                    (aref *mii-given* 22) (if (= gender 1) 3 4)
                    (aref *mii-given* 23) (+ axis-y 9)
                    (aref *mii-given* 24) (mii-pick mii-mouth-type index)
                    (aref *mii-given* 25) (mii-color 4 (if (= gender 1) (mii-draw 4) 0))
                    (aref *mii-given* 26) 4
                    (aref *mii-given* 27) 3
                    (aref *mii-given* 28) (+ axis-y 13)
                    (aref *mii-given* 31) (aref *mii-given* 5)            ; the beard's colour is the hair's
                    (aref *mii-given* 32) 4)
              (if (and (= gender 0) (/= age 0) (< (mii-draw 10) 2))
                  (let ((flag (mii-draw 3)))      ; beard 1, mustache 2
                    (declare (type (unsigned-byte 32) flag))
                    (setf (aref *mii-given* 30) (if (logbitp 0 flag) (+ 1 (mii-draw 4)) 0)
                          (aref *mii-given* 29) (if (logbitp 1 flag) (+ 1 (mii-draw 4)) 0)
                          (aref *mii-given* 33) 10))
                  (setf (aref *mii-given* 33) (+ axis-y 10)))
              (let ((r (mii-draw 100)) (i 0) (at (aref *mii-glass-type-rows* age)))
                (declare (type (unsigned-byte 32) r i at))
                ;; the first threshold of the age's row the draw is not below: its place is the glasses' type
                (loop while (and (< i (aref *mii-glass-type* at)) (< r (aref *mii-glass-type* (+ at 1 i))))
                      do (setq i (+ i 1)))
                (setf (aref *mii-given* 34) (if (>= i (aref *mii-glass-type* at)) 0 i)))
              (setf (aref *mii-given* 35) (mii-color 5 0)   ; the 3DS's glasses colour 0
                    (aref *mii-given* 36) 4
                    (aref *mii-given* 37) (+ axis-y 10)
                    (aref *mii-given* 39) 4
                    (aref *mii-given* 40) 2
                    (aref *mii-given* 41) 20
                    (aref *mii-given* 42) 64
                    (aref *mii-given* 43) 64
                    (aref *mii-given* 44) gender
                    (aref *mii-given* 45) (mii-draw 11))
              (mii-build 2 0 0 0 1)))
        0)))

;;; ---- StoreData ----------------------------------------------------------------------------------

(defconstant mii-store 68)                         ; nn::mii::StoreData's bytes
(defconstant mii-store-name #x1C)
(defconstant mii-store-id #x30)
(defconstant mii-store-crc #x40)
(defconstant mii-eyebrow-y #x41)                   ; CharInfo's eyebrow height: CoreData's plus 3
;; CoreData's fields: where each is in CharInfo, its word, its first bit and its bits [SCARLETNX misc.c,
;; mii_store_field, after Eden's CoreData::BuildFromCharInfo]
(declaim (type (simple-array (unsigned-byte 8) (196)) *mii-store-field*)
         (type (simple-array (unsigned-byte 8) (68)) *mii-st*))
(defparameter *mii-store-field*
  (make-array 196 :element-type '(unsigned-byte 8) :initial-contents
   '(#x31 0 0 8  #x29 0 8 7  #x53 0 15 1  #x2a 0 16 7  #x33 0 23 1  #x32 0 24 7  #x2b 0 31 1  #x35 1 0 7
     #x28 1 7 1  #x3c 1 8 7  #x46 1 16 7  #x4a 1 24 7  #x50 2 0 7  #x34 2 8 6  #x2c 2 14 2  #x45 2 16 6
     #x26 2 22 2  #x3a 2 24 5  #x51 2 29 3  #x3b 3 0 5  #x4c 3 5 3  #x42 3 8 5  #x4b 3 13 3  #x44 3 16 5
     #x48 3 21 3  #x49 3 24 5  #x3e 3 29 3  #x4e 4 0 5  #x38 4 5 3  #x52 4 8 5  #x37 4 13 3  #x55 4 16 5
     #x36 4 21 3  #x56 4 24 5  #x4f 5 0 5  #x27 5 8 4  #x2d 5 12 4  #x2e 5 16 4  #x2f 5 20 4  #x30 5 24 4
     #x39 5 28 4  #x3d 6 0 4  #x3f 6 4 4  #x40 6 8 4  #x41 6 12 4  #x43 6 16 4  #x47 6 20 4  #x4d 6 24 4
     #x54 6 28 4)))
(defparameter *mii-st* (make-array 68 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mii-crc16 (n crc)
  "CRC-16/XMODEM (polynomial 1021h) of the first N bytes of *MII-ST*, from CRC"
  (declare (type (unsigned-byte 32) n crc))
  (dotimes (i n)
    (setq crc (logxor crc (ash (aref *mii-st* i) 8)))
    (dotimes (j 8)
      (setq crc (logand (logxor (ash crc 1) (if (logbitp 15 crc) #x1021 0)) #xFFFF))))
  crc)

(defun mii-store-build ()
  "*MII-ST*: *MII-CI* as StoreData, its two CRC-16s big-endian; the device's from the CRC of the console's Mii author
   id, set:sys's sixteen zeros: from 0"
  (dotimes (i mii-store) (setf (aref *mii-st* i) 0))
  (dotimes (k 49)
    (let* ((c (aref *mii-store-field* (* 4 k))) (w (aref *mii-store-field* (+ (* 4 k) 1)))
           (first (aref *mii-store-field* (+ (* 4 k) 2))) (bits (aref *mii-store-field* (+ (* 4 k) 3)))
           (v (logand (wrap 8 (- (aref *mii-ci* c) (if (= c mii-eyebrow-y) 3 0))) (- (ash 1 bits) 1))))
      (declare (type (unsigned-byte 32) c w first bits v))
      ;; the field's bits into its word's little-endian bytes
      (dotimes (b bits)
        (when (logbitp b v)
          (let ((at (+ (* 32 w) first b)))
            (declare (type (unsigned-byte 32) at))
            (setf (aref *mii-st* (ash at -3)) (logior (aref *mii-st* (ash at -3)) (ash 1 (logand at 7)))))))))
  (dotimes (i 20) (setf (aref *mii-st* (+ mii-store-name i)) (aref *mii-ci* (+ mii-name i))))
  (dotimes (i 16) (setf (aref *mii-st* (+ mii-store-id i)) (aref *mii-ci* i)))
  (let ((crc (mii-crc16 mii-store-crc 0)))
    (declare (type (unsigned-byte 32) crc))
    (setf (aref *mii-st* mii-store-crc) (ash crc -8) (aref *mii-st* (+ mii-store-crc 1)) (logand crc #xFF)))
  (let ((crc (mii-crc16 (+ mii-store-crc 2) 0)))
    (declare (type (unsigned-byte 32) crc))
    (setf (aref *mii-st* (+ mii-store-crc 2)) (ash crc -8) (aref *mii-st* (+ mii-store-crc 3)) (logand crc #xFF)))
  nil)

(defun mii-database (listed)
  "*MII-CI*: the database Mii at the place LISTED (the user's Mii, the first, is first)"
  (declare (type (unsigned-byte 32) listed))
  (dotimes (i 16) (setf (aref *mii-id* i) (aref *mii-db-ids* (+ (* listed 16) i))))
  (mii-build 1 (* listed mii-fields) (* listed 11) 1 (if (< listed mii-db-own) 1 0)))

(defun mii-find (a)
  "the place of the database Mii whose create id is the CharInfo's at A, or MII-DB-COUNT"
  (declare (type (unsigned-byte 64) a))
  (dotimes (d mii-db-count mii-db-count)
    (let ((same t))
      (dotimes (i 16) (when (/= (wr8 (+ a i)) (aref *mii-db-ids* (+ (* d 16) i))) (setq same nil)))
      (when same (return d)))))

(defun mii-give (flag a size element store)
  "Get (ELEMENT 1) or Get1, as StoreData Get2 and Get3 (STORE 1), of the sources FLAG into SIZE bytes at A ->
   (count << 32) | result"
  (declare (type (signed-byte 32) flag) (type (unsigned-byte 64) a size) (type (unsigned-byte 32) element store))
  (let* ((len (if (= store 1) mii-store mii-charinfo)) (n 0) (r rc-ok) (stride (+ len (* 4 element))))
    (declare (type (unsigned-byte 32) len n r stride))
    (dotimes (i (+ mii-db-count mii-defaults))
      (let ((default (if (>= i mii-db-count) 1 0)))
        (declare (type (unsigned-byte 32) default))
        (when (and (= r rc-ok) (/= (logand flag (if (= default 1) mii-source-default mii-source-database)) 0))
          (if (or (= a 0) (< size (* (+ n 1) stride)))
              (setq r rc-mii-buffer-too-small)
              (let ((at (+ a (* n stride))))
                (declare (type (unsigned-byte 64) at))
                (if (= default 1) (mii-default (- i mii-db-count)) (mii-database i))
                (if (= store 1)
                    (progn (mii-store-build) (dotimes (k mii-store) (ww8 (+ at k) (aref *mii-st* k))))
                    (dotimes (k mii-charinfo) (ww8 (+ at k) (aref *mii-ci* k))))
                (when (= element 1) (ww32 (+ at len) default))
                (setq n (+ n 1)))))))
    (logior (ash n 32) r)))

(defun mii-out (off)
  "*MII-CI* into the reply's raw data at OFF"
  (declare (type (unsigned-byte 32) off))
  (dotimes (k mii-charinfo) (out-put (+ off k) 1 (aref *mii-ci* k)))
  nil)

(defipc-command "nn::mii::detail::IStaticService" 0 "GetDatabaseService"
  :args ((key-code i32))
  :out-objects ((database "nn::mii::detail::IDatabaseService"))
  (let ((o (obj-new (iface-of "nn::mii::detail::IDatabaseService") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq database (+ o 1)) rc-ok))))

(declaim (type (unsigned-byte 32) *mii-iface-version*))
(defparameter *mii-iface-version* 0)

;; UNVERIFIED: fixed database never updates and holds 11 < 100 entries
(defipc-command "nn::mii::detail::IDatabaseService" 0 "IsUpdated"
  :args ((source-flag i32))
  :outs ((updated b8))
  (setq updated 0) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 1 "IsFullDatabase"
  :outs ((full b8))
  (setq full 0) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 2 "GetCount"
  :args ((source-flag i32))
  :outs ((count i32))
  (setq count (+ (if (/= (logand source-flag mii-source-database) 0) mii-db-count 0)
                 (if (/= (logand source-flag mii-source-default) 0) mii-defaults 0)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 3 "Get"
  :args ((source-flag i32))
  :buffers ((elements #x6 (bytes #x5C)))
  :outs ((count i32))
  (let ((v (mii-give source-flag elements elements-size 1 0)))
    (declare (type (unsigned-byte 64) v))
    (setq count (ldb (byte 32 32) v))
    (ldb (byte 32 0) v)))

(defipc-command "nn::mii::detail::IDatabaseService" 4 "Get1"
  :args ((source-flag i32))
  :buffers ((infos #x6 (bytes #x58)))
  :outs ((count i32))
  (let ((v (mii-give source-flag infos infos-size 0 0)))
    (declare (type (unsigned-byte 64) v))
    (setq count (ldb (byte 32 32) v))
    (ldb (byte 32 0) v)))

(defipc-command "nn::mii::detail::IDatabaseService" 5 "UpdateLatest"
  :args ((info "nn::mii::CharInfo") (source-flag i32))
  :outs ((latest "nn::mii::CharInfo"))
  (let ((d (mii-find info)))
    (declare (type (unsigned-byte 32) d))
    (if (or (= (logand source-flag mii-source-database) 0) (= d mii-db-count))
        rc-mii-not-found
        (progn
          (mii-database d)
          (cond ((/= (aref *mii-ci* mii-type) (wr8 (+ info mii-type))) rc-mii-not-found)
                ((let ((same t))
                   (dotimes (k mii-charinfo) (when (/= (aref *mii-ci* k) (wr8 (+ info k))) (setq same nil)))
                   same)
                 rc-mii-not-updated)
                (t (mii-out latest) rc-ok))))))

(defipc-command "nn::mii::detail::IDatabaseService" 6 "BuildRandom"
  :args ((age u32) (gender u32) (race u32))
  :outs ((info "nn::mii::CharInfo"))
  (if (= (mii-build-random age gender race) 1)
      rc-mii-invalid
      (progn (mii-out info) rc-ok)))

(defipc-command "nn::mii::detail::IDatabaseService" 7 "BuildDefault"
  :args ((index u32))
  :outs ((info "nn::mii::CharInfo"))
  (if (>= index mii-defaults)
      rc-mii-invalid
      (progn (mii-default index) (mii-out info) rc-ok)))

(defipc-command "nn::mii::detail::IDatabaseService" 8 "Get2"
  :args ((source-flag i32))
  :buffers ((elements #x6 (bytes #x48)))
  :outs ((count i32))
  (let ((v (mii-give source-flag elements elements-size 1 1)))
    (declare (type (unsigned-byte 64) v))
    (setq count (ldb (byte 32 32) v))
    (ldb (byte 32 0) v)))

(defipc-command "nn::mii::detail::IDatabaseService" 9 "Get3"
  :args ((source-flag i32))
  :buffers ((infos #x6 (bytes #x44)))
  :outs ((count i32))
  (let ((v (mii-give source-flag infos infos-size 0 1)))
    (declare (type (unsigned-byte 64) v))
    (setq count (ldb (byte 32 32) v))
    (ldb (byte 32 0) v)))

(defipc-command "nn::mii::detail::IDatabaseService" 21 "GetIndex"
  :args ((info "nn::mii::CharInfo"))
  :outs ((index i32))
  (let ((d (mii-find info)))
    (declare (type (unsigned-byte 32) d))
    (if (= d mii-db-count)
        (progn (setq index -1) rc-mii-not-found)
        (progn (setq index d) rc-ok))))

;; UNVERIFIED: tracked Mii database interface version
(defipc-command "nn::mii::detail::IDatabaseService" 22 "SetInterfaceVersion"
  :args ((version u32))
  (setq *mii-iface-version* version) rc-ok)

;;; ---- promoted mii family commands [UNVERIFIED] --------------------------------------------

(defipc-interface "nn::mii::detail::IImageDatabaseService" :prefix "mii-imgdb" :fallback "stub_ok")

(defipc-command "nn::mii::detail::IDatabaseService" 10 "UpdateLatest1"
  :args ((in-raw (bytes #x48 8)))
  :outs ((out-raw (bytes #x44 4)))
  (sysh-zero-out out-raw 68) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 11 "FindIndex"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((special (wr8 (+ in-raw 16))) (d (mii-find in-raw)))
    (declare (type (unsigned-byte 32) special d))
    (if (or (/= special 0) (= d mii-db-count))
        (progn (out-put out-raw 4 #xFFFFFFFF) rc-mii-not-found)
        (progn (out-put out-raw 4 d) rc-ok))))

(defipc-command "nn::mii::detail::IDatabaseService" 12 "Move"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 13 "AddOrReplace"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 14 "Delete"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 15 "DestroyFile"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 16 "DeleteFile"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 17 "Format"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 18 "Import"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 19 "Export"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 20 "IsBrokenDatabaseWithClearFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 23 "Convert"
  :args ((in-raw (bytes #x60 8)))
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 24 "ConvertCoreDataToCharInfo"
  :args ((in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 25 "ConvertCharInfoToCoreData"
  :args ((in-raw (bytes #x58 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 26 "Append"
  :args ((in-raw (bytes #x58 8)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 27 "ImportMigrationData"
  :args ((in-raw (bytes #x44 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 0 "Initialize"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 10 "Reload"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 11 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 12 "IsEmpty"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 13 "IsFull"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 14 "GetAttribute"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x3A 2)))
  (sysh-zero-out out-raw 58) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 15 "LoadImage"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 16 "AddOrUpdateImage"
  :args ((in-raw (bytes #x3A 2)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 17 "DeleteImages"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 18 "AddImageForMigration"
  :args ((in-raw (bytes #x3A 2)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 19 "ClearHeaderForMigration"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 20 "SaveHeaderForMigration"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 100 "DeleteFile"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 101 "DestroyFile"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 102 "ImportFile"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 103 "ExportFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 104 "ForceInitialize"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)
