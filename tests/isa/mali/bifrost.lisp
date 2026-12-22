;;;; bifrost.lisp - the Bifrost ISA (src/isa/mali/defbi.lisp, bifrost.lisp) against Mesa's disassembler, its encoder, and the clause.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1. Mesa's disassembler: the 3912 words of bifrost-mesa.lisp (Mesa's bi_disasm_fma / bi_disasm_add text) must
;;;;    read the same through BI-DISASM-CT, the sources named as that register block names them.
;;;; 2. The run-time decoders (BI-DECODE-FMA, BI-DECODE-ADD, the trees) against BI-DECODE-CT: those words and 20000
;;;;    random ones per unit.
;;;; 3. The encoder: for each state, words with its exact bits and random other bits that decode to it are read
;;;;    (BI-FIELDS-CT) and written again (BI-ENCODE-CT): the same word on the bits the state gives meaning, or
;;;;    one that reads the same, or the word of the other instruction an :alias value names (IADD.u32 without
;;;;    saturation is written as IADD.s32's word, as Mesa's packer writes it; its disassembler names it IADD.s32;
;;;;    a BRANCH with equal sources takes the values for ordering 'eq').
;;;; 4. The clause: Mesa's test-packing.cpp (sync bytes, tuples' bits) and test-pack-formats.cpp (eight clauses of
;;;;    a blob's tuples: each format's words), then each of those clauses read back (BI-UNPACK-CLAUSE-CT) to its
;;;;    tuples, and their instructions named.
;;;; 5. The encoder macro and BI-MOD at run time.

(in-package :isa.mali)

(defvar *seed* #x9E3779B97F4A7C15)
(defun rnd64 ()
  (let ((x *seed*))
    (setq x (logxor x (ash x -12)))
    (setq x (ldb (byte 64 0) (logxor x (ash x 25))))
    (setq x (logxor x (ash x -27)))
    (setq *seed* x)
    (ldb (byte 64 0) (* x #x2545F4914F6CDD1D))))

(format t "model ~(~A~), Bifrost v~D: ~D FMA states, ~D ADD states~%" (mali-model) (bi-arch)
        (length (bi-states :fma)) (length (bi-states :add)))
(unless (= (length (core:isa-insn-list 'mali-bifrost-fma)) (length (bi-states :fma)))
  (error "mali-bifrost-fma definsn count mismatch"))
(unless (= (length (core:isa-insn-list 'mali-bifrost-add)) (length (bi-states :add)))
  (error "mali-bifrost-add definsn count mismatch"))

;; 1. Mesa's text
(defun mesa-src (unit)
  (lambda (f) (case f (0 "r1") (1 "r2") (2 "r3") (3 (if (eq unit :fma) "#0" "t")) (4 "#0.x") (5 "#0.y") (6 "t0")
                (t "t1"))))
(let ((same 0) (bad 0))
  (dolist (e *bi-mesa*)
    (destructuring-bind (unit word text) e
      (let ((got (bi-disasm-ct unit word (mesa-src unit) (if (eq unit :fma) "r4:t0.h0" "t1") 0)))
        (if (string= got text)
            (incf same)
            (progn (incf bad)
                   (when (< bad 20) (format t "BAD ~(~A~) ~X: ~A, Mesa ~A~%" unit word got text)))))))
  (format t "Mesa's disassembler: ~D words the same, ~D apart~%" same bad))

;; 2. the run-time decoders
(let ((bad 0) (n 0) (none 0))
  (flet ((check (unit word)
           (let ((ct (bi-decode-ct unit word))
                 (rt (if (eq unit :fma) (bi-decode-fma word) (bi-decode-add word))))
             (incf n)
             (when (= ct -1) (incf none))
             (unless (= ct rt)
               (incf bad)
               (when (< bad 20) (format t "BAD ~(~A~) ~X: tree ~D, search ~D~%" unit word rt ct))))))
    (dolist (e *bi-mesa*) (check (first e) (second e)))
    (dotimes (k 20000)
      (check :fma (ldb (byte 23 0) (rnd64)))
      (check :add (ldb (byte 20 0) (rnd64)))))
  (format t "run-time decoders: ~D words (~D no instruction), ~D apart from the search~%" n none bad))

;; 3. read and written again
(defun meaningful-bits (s)
  (logior (bs-mask s)
          (loop for (start) in (bs-srcs s) sum (ash 7 start))
          (loop for m in (bs-mods s) when (second m) sum (ash (1- (ash 1 (third m))) (second m)))
          (loop for i in (bs-imms s) sum (ash (1- (ash 1 (third i))) (second i)))
          (loop for d in (bs-derived s) sum (ash (1- (ash 1 (second d))) (first d)))))
(defun has-alias-p (c)
  (and (consp c) (or (eq (first c) :alias) (some #'has-alias-p (rest c)))))
(defun alias-written-p (s word)
  "did the encoder take a derived value with an :alias in its condition for WORD (the word of another instruction,
   or of equal sources, as Mesa's packer writes it)?"
  (some (lambda (d) (has-alias-p (nth (ldb (byte (second d) (first d)) word) (third d)))) (bs-derived s)))
(let ((words 0) (bad 0) (reserved 0) (canonical 0) (aliased 0) (unreachable nil))
  (dolist (unit '(:fma :add))
    (dolist (s (bi-states unit))
      (let ((got 0))
        (dotimes (k 64)
          (let* ((w (logior (bs-exact s) (logandc2 (ldb (byte (if (eq unit :fma) 23 20) 0) (rnd64)) (bs-mask s)))))
            (when (and (< got 8) (= (bi-decode-ct unit w) (bs-index s)))
              (let ((f (bi-fields-ct s w)))
                (if (find "reserved" (getf f :mods) :key #'second :test #'string=)
                    (incf reserved)
                    (let ((again (or (bi-encode-ct (bs-ins s) :srcs (getf f :srcs) :mods (getf f :mods)
                                                                  :imms (getf f :imms) :check nil :soft t)
                                     (format nil "no encoding for ~S" f))))
                      (incf got) (incf words)
                      (cond ((and (integerp again) (= again (logand w (meaningful-bits s)))))
                            ((and (integerp again) (= (bi-decode-ct unit again) (bs-index s))
                                  (equal (bi-fields-ct s again) f))
                             (incf canonical))
                            ((and (integerp again) (alias-written-p s again))
                             (incf aliased))
                            (t
                        (incf bad)
                        (when (< bad 20) (format t "BAD ~A ~X: written again ~A~%" (bs-name s) w
                                                 (if (integerp again) (format nil "~X" again) again)))))))))))
        (when (= got 0) (push (bs-name s) unreachable)))))
  (format t "read and written again: ~D words, ~D written back as they were, ~D as another word that reads the same, ~
             ~D as the word an :alias value names (another instruction's, as Mesa's packer writes it), ~D apart; ~
             ~D with a reserved value skipped~%"
          words (- words bad canonical aliased) canonical aliased bad reserved)
  (format t "states no random word of reaches: ~{~A~^ ~}~%" (reverse unreachable)))

;; 4. the clause: Mesa's test-packing.cpp
(let ((tuples (mapcar (lambda (u) (list 0 (ash u 11))) '(3 5 7 0 2 6 5 4))))
  (format t "sync: ~{~2,'0X~^ ~} (Mesa: CF CC EC 2C 6C)~%"
          (list (bi-pack-sync-ct '(:l 3) '(:l 1) '(:l 7) tuples nil) (bi-pack-sync-ct '(:l 3) '(:l 1) '(:u 7) tuples nil)
                (bi-pack-sync-ct '(:l 3) '(:u 1) '(:u 7) tuples nil) (bi-pack-sync-ct :z '(:u 1) '(:u 7) tuples nil)
                (bi-pack-sync-ct :z '(:u 1) '(:u 7) tuples t))))

;; test-pack-formats.cpp: (tuples header ec0 z formats expected)
(defparameter *pack-formats*
  '((((#x2380cb1c02200000 #x10e0)) #x021000011800 0 t (1) (#x80cb1c022000004a #x10800008c000e023))
    (((#x9380cb6044000044 #xf65) (#xaf8721a05c000081 #x1831)) #x52800011800 0 nil (0 2)
     (#x80cb604400004429 #x29400008c0076593 #x8721a05c00008103 #x60000000000031af))
    (((#x93805b8040000000 #xf65) (#x93886db05c000000 #xf65) (#xb380cb180c000080 #x18b1)) #x3100000000 0 t (0 3 4)
     (#x805b804000000029 #x0188000000076593 #x886db05c00000021 #x58c0600004076593 #x0000000000000044
      #x60002c6ce0300000))
    (((#xad8c87004000005f #x2f18) (#xad8c87385c00004f #x2f18) (#xad8c87385c00006e #x2f18) (#xb380cb182c000080 #x18b1))
     #x3100000000 #x10000001ff00000 nil (0 3 6)
     (#x8c87004000005f2d #x01880000000718ad #x8c87385c00004f25 #x39c2e000037718ad #x80cb182c00008005
      #xac01c62b6320b1b3))
    (((#x9380688040000000 #xf65) (#xd4057300c000040 #xf26) (#x1f80cb1858000000 #x19ab) (#x937401f85c000000 #xf65)
      (#xb380cb180c000080 #x18a1))
     #x3100000000 #x183f80000 t (0 3 7 8)
     (#x8068804000000029 #x0188000000076593 #x4057300c00004021 #x58c2c0000007260d #x7401f85c0000008b
      #x00006ac7e0376593 #x80cb180c00008053 #x000000183f80a1b3))
    (((#xad8c870068000048 #x2f18) (#xad8c87385c000050 #x2f18) (#xad8c87385c00006a #x2f18) (#xad8c87385c000074 #x2f18)
      (#xad8c87385c000020 #x2f18) (#xad8c87385c000030 #x2f18))
     #x60000011800 #x34567891234567 nil (0 3 5 9 10)
     (#x8c8700680000482d #x30000008c00718ad #x8c87385c00005025 #x39c2e000035718ad #x8c87385c00007401
      #xb401c62b632718ad #x8c87385c00002065 #x39c2e000018718ad #x3456789123456706 #xa001c62b63200000))
    (((#x9020074040000083 #xf65) (#x90000d4058100080 #xf65) (#x90000a3058700082 #xf65) (#x9020074008114581 #xf65)
      (#x90000d0058000080 #xf65) (#x9000083058700082 #xf65) (#x2380cb199ac38400 #x327a))
     #x3000100000 0 t (0 3 5 9 11)
     (#x2007404000008329 #x0180008000076590 #x000d405810008021 #x5182c38004176590 #x2007400811458101
      #x2401d96400076590 #x000d005800008061 #x4182c38004176590 #x80cb199ac3840047 #x3801d96400027a23))
    (((#x442087037a2f8643 #x3021) (#x84008d0586100043 #x200) (#x7c008d0028014543 #x0) (#x1c00070058200081 #x1980)
      (#x1600dd878320400 #x200) (#x49709c1b08308900 #x200) (#x6c2007807881ca00 #x40) (#x8d70fc0d94900083 #x800))
     #x61001311800 #x32e635d t (0 3 5 9 12 13)
     (#x2087037a2f86432e #x30800988c0002144 #x008d058610004320 #x6801400a2a1a0084 #x0007005820008101
      #x0c00001f0021801c #x600dd87832040060 #xe0d8418448020001 #x2007807881ca00c0 #xc6ba80125c20406c
      #x70fc0d9490008359 #x0000000032e0008d))))

(let ((n 0) (bad 0))
  (dolist (c *pack-formats*)
    (destructuring-bind (tuples header ec0 z formats expected) c
      (incf n)
      (let ((got (loop for f in formats append (bi-pack-format-ct f tuples header ec0 0 z))))
        (unless (equal got expected)
          (incf bad)
          (format t "BAD clause ~D: ~{~16,'0X~^ ~}~%" n got)))))
  (format t "Mesa's test-pack-formats: ~D clauses, ~D apart~%" n bad))

;; test-packing.cpp's PackUpper and PackTupleBits
(let ((up (mapcar (lambda (u) (list 0 (ash u 11))) '(3 1 7 0 2 6 5 4)))
      (tb '((#x1234567801234567 #x3A) (#x9876543299999999 #x1B) (#xABCDEF0101234567 #x7C))))
  (format t "upper: ~{~D~^ ~} (Mesa: 3 1 7 0 2 6 5 4)~%"
          (loop for k below 8 collect (bi-pack-sync-ct '(:l 0) '(:l 0) (list :u k) up nil)))
  (format t "tuple bits: ~X ~X ~X (Mesa: 1234567 CA66666 4DEF)~%"
          (bi-tuple-bits-ct tb 0 0 30) (bi-tuple-bits-ct tb 1 10 30) (bi-tuple-bits-ct tb 2 40 15)))

;; each test-pack-formats clause read back: its tuples' register blocks, FMA and ADD words, and its header
(let ((n 0) (bad 0))
  (dolist (c *pack-formats*)
    (destructuring-bind (tuples header ec0 z formats expected) c
      (declare (ignore ec0 z formats))
      (incf n)
      (let* ((u (bi-unpack-clause-ct expected)) (want (mapcar #'bi-tuple-parts-ct tuples)))
        (unless (and (equal (getf u :tuples) want) (= (getf u :header) header))
          (incf bad)
          (format t "BAD clause ~D read back: ~S~%" n u))
        (format t "clause ~D: ~{~A~^ ~}~%" n
                (loop for (nil fma add) in (getf u :tuples)
                      for f = (bi-decode-ct :fma fma) for a = (bi-decode-ct :add add)
                      collect (format nil "{~A ~A}" (if (< f 0) "?" (bs-name (nth f (bi-states :fma))))
                                      (if (< a 0) "?" (bs-name (nth a (bi-states :add))))))))))
  (format t "clauses read back: ~D, ~D apart~%" n bad))

;; a clause packed whole (BI-PACK-CLAUSE-CT) and read back, with constants: 1 to 8 tuples
(let ((bad 0))
  (loop for count from 1 to 8
        do (let* ((tuples (loop repeat count collect (bi-tuple-ct (ldb (byte 35 0) (rnd64)) (ldb (byte 23 0) (rnd64))
                                                                  (ldb (byte 20 0) (rnd64)))))
                  (consts (loop repeat (if (bi-ec0-packed-p count) 3 2) collect (logandc2 (rnd64) 15)))
                  (header (bi-header-ct :flow-control 3 :staging-register 5 :dependency-wait #x81 :message-type 5))
                  (words (bi-pack-clause-ct tuples header consts))
                  (u (bi-unpack-clause-ct words)))
             (unless (and (equal (getf u :tuples) (mapcar #'bi-tuple-parts-ct tuples)) (= (getf u :header) header)
                          (= (* 2 (getf u :size)) (length words)) (equal (getf u :constants) consts))
               (incf bad)
               (format t "BAD ~D tuples: ~S~%" count u))))
  (format t "clauses of 1 to 8 tuples with constants packed and read back: ~D apart~%" bad))

;; 5. the encoder macro and BI-MOD at run time
(defun enc-fadd (a b) (bi-encode "*FADD.f32" :srcs (a b) :round "rtz" :neg1 "neg"))
(defun enc-fadd16 (a b) (bi-encode "*FADD.v2f16" :srcs (a b) :abs0 "abs" :abs1 "none"))
(let ((bad 0))
  (dotimes (a 8)
    (dotimes (b 8)
      (when (and (logbitp a #xFB) (logbitp b #xFB))
        (unless (= (enc-fadd a b) (bi-encode-ct "*FADD.f32" :srcs (list a b) :mods '(("round" "rtz") ("neg1" "neg"))))
          (incf bad))
        (unless (or (= a b)
                    (= (enc-fadd16 a b) (bi-encode-ct "*FADD.v2f16" :srcs (list a b) :mods '(("abs0" "abs")))))
          (incf bad)))))
  (format t "the encoder macro with run-time sources: ~D apart~%" bad))
(let ((w (bi-encode "*FADD.v2f16" :srcs (4 1) :abs0 "abs" :swz1 "h10")))
  (format t "*FADD.v2f16 sources 4 1, abs0, swz1 h10: ~6,'0X, abs0 ~D abs1 ~D swz1 ~D~%" w (bi-mod "*FADD.v2f16" "abs0" w)
          (bi-mod "*FADD.v2f16" "abs1" w) (bi-mod "*FADD.v2f16" "swz1" w))
  (bi-say-fma (bi-decode-fma w)))
(host-write-string (string #\Newline))
