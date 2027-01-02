;;;; lang.lisp - shared --language option, canonical language IDs, and per-console mapping tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A single shared CLI option (--language CODE) parsed from the host's
;;;; command-line bytes via host-arg-byte (case-insensitive; '_' treated as
;;;; '-'). Canonical language IDs 0..17 follow Horizon's nn::settings::Language
;;;; order; each console maps the canonical ID through a declarative 18-entry
;;;; lookup table in its own boot/apply-options hook.

(in-package :run)

(defconstant +lang-ja+      0)
(defconstant +lang-en-us+   1)
(defconstant +lang-fr+      2)
(defconstant +lang-de+      3)
(defconstant +lang-it+      4)
(defconstant +lang-es+      5)
(defconstant +lang-zh-cn+   6)
(defconstant +lang-ko+      7)
(defconstant +lang-nl+      8)
(defconstant +lang-pt+      9)
(defconstant +lang-ru+      10)
(defconstant +lang-zh-tw+   11)
(defconstant +lang-en-gb+   12)
(defconstant +lang-fr-ca+   13)
(defconstant +lang-es-419+  14)
(defconstant +lang-zh-hans+ 15)
(defconstant +lang-zh-hant+ 16)
(defconstant +lang-pt-br+   17)
(defconstant +lang-count+   18)

(declaim (type u32 *opt-language*))
(defparameter *opt-language* arg-none)

(defun lang-norm-byte (b)
  "normalize an ASCII byte for case-insensitive language matching: A..Z -> a..z, '_' -> '-'"
  (declare (type s32 b))
  (cond ((and (>= b 65) (<= b 90)) (+ b 32))
        ((= b 95) 45)
        (t b)))

(defmacro arg-lang-is (i literal)
  "T when command-line argument I matches lowercase LITERAL case-insensitively ('_' == '-')"
  (let ((v (gensym "I")))
    `(let ((,v ,i))
       (and ,@(loop for c across literal for k from 0
                    collect `(= (lang-norm-byte (host-arg-byte ,v ,k)) ,(char-code c)))
            (= (host-arg-byte ,v ,(length literal)) -1)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *lang-aliases*
    '((+lang-ja+      "ja" "jp" "ja-jp" "japanese")
      (+lang-en-us+   "en-us" "en" "us" "english")
      (+lang-fr+      "fr" "fr-fr" "french")
      (+lang-de+      "de" "de-de" "german")
      (+lang-it+      "it" "it-it" "italian")
      (+lang-es+      "es" "es-es" "spanish")
      (+lang-zh-cn+   "zh-cn" "zh")
      (+lang-ko+      "ko" "kr" "ko-kr" "korean")
      (+lang-nl+      "nl" "nl-nl" "dutch")
      (+lang-pt+      "pt" "pt-pt" "portuguese")
      (+lang-ru+      "ru" "ru-ru" "russian")
      (+lang-zh-tw+   "zh-tw")
      (+lang-en-gb+   "en-gb" "uk")
      (+lang-fr-ca+   "fr-ca")
      (+lang-es-419+  "es-419" "es-mx" "es-la")
      (+lang-zh-hans+ "zh-hans")
      (+lang-zh-hant+ "zh-hant")
      (+lang-pt-br+   "pt-br"))
    "declarative mapping from canonical language IDs to accepted CLI code aliases"))

(defmacro define-lang-parser ()
  `(defun lang-parse-arg (i)
     "parse command-line argument I as a canonical language ID (0..17), or -1 if unknown"
     (declare (type u32 i))
     (cond
       ,@(loop for (id . names) in *lang-aliases*
               collect `((or ,@(loop for s in names collect `(arg-lang-is i ,s))) ,id))
       (t -1))))

(define-lang-parser)

(defun lang-given-p ()
  "T when --language was explicitly given on the command line"
  (/= *opt-language* arg-none))

(defun lang-check ()
  "validate --language if given -> 0, or -1 after saying what was refused"
  (if (= *opt-language* arg-none)
      0
      (if (< (lang-parse-arg *opt-language*) 0)
          (progn
            (option-error
              (host-write-string "--language: unknown language code '")
              (say-arg *opt-language*)
              (host-write-string "' (expected e.g. ja, en-US, fr, de, it, es, zh-CN, ko, nl, pt, ru, zh-TW, en-GB, fr-CA, es-419, zh-Hans, zh-Hant, pt-BR)"))
            -1)
          0)))

(defun lang-id ()
  "canonical language ID 0..17 from --language (default +LANG-EN-US+ when unset)"
  (if (= *opt-language* arg-none)
      +lang-en-us+
      (let ((id (lang-parse-arg *opt-language*)))
        (declare (type s32 id))
        (if (< id 0) +lang-en-us+ (wrap 8 id)))))

;;; ---- per-console declarative language mapping tables -------------------------------------------
;;; Canonical index order (0..17):
;;;   0:ja 1:en-US 2:fr 3:de 4:it 5:es 6:zh-CN 7:ko 8:nl 9:pt 10:ru 11:zh-TW
;;;   12:en-GB 13:fr-CA 14:es-419 15:zh-Hans 16:zh-Hant 17:pt-BR

(defmacro define-lang-map (fn-name var-name doc values)
  (unless (= (length values) 18)
    (error "define-lang-map ~A: expected 18 entries, got ~D" fn-name (length values)))
  `(progn
     (declaim (type (simple-array u8 (18)) ,var-name))
     (defparameter ,var-name (make-array 18 :element-type 'u8 :initial-contents ',values))
     (defun ,fn-name (id)
       ,doc
       (declare (type u8 id))
       (aref ,var-name (if (< id +lang-count+) id +lang-en-us+)))))

;; 3DS (CFG_Language) & Wii U (SCI_LANGUAGE): 0=JA 1=EN 2=FR 3=DE 4=IT 5=ES 6=ZH-CN 7=KO 8=NL 9=PT 10=RU 11=ZH-TW
(define-lang-map lang-ctr *lang-ctr-map*
  "map canonical language ID to 3DS CFG_Language (0..11)"
  (0 1 2 3 4 5 6 7 8 9 10 11 1 2 5 6 11 9))

(define-lang-map lang-wiiu *lang-wiiu-map*
  "map canonical language ID to Wii U SCI_LANGUAGE / cafe.language (0..11)"
  (0 1 2 3 4 5 6 7 8 9 10 11 1 2 5 6 11 9))

;; GameCube SRAM language byte: 0=EN 1=DE 2=FR 3=ES 4=IT 5=NL
(define-lang-map lang-gc *lang-gc-map*
  "map canonical language ID to GameCube SRAM language byte (0..5)"
  (0 0 2 1 4 3 0 0 5 0 0 0 0 2 3 0 0 0))

;; Wii SYSCONF IPL.LNG: 0=JA 1=EN 2=DE 3=FR 4=ES 5=IT 6=NL 7=ZH-CN 8=ZH-TW 9=KO
(define-lang-map lang-wii *lang-wii-map*
  "map canonical language ID to Wii SYSCONF IPL.LNG (0..9)"
  (0 1 3 2 5 4 7 9 6 1 1 8 1 3 4 7 8 1))

;; NDS firmware user settings language (0..7): 0=JA 1=EN 2=FR 3=DE 4=IT 5=ES 6=ZH 7=KO
(define-lang-map lang-nds *lang-nds-map*
  "map canonical language ID to NDS firmware language (0..7)"
  (0 1 2 3 4 5 6 7 1 1 1 6 1 2 5 6 6 1))

;; PS2 *console-language* (1-indexed; 0 is auto): 1=JA 2=EN 3=FR 4=ES 5=DE 6=IT 7=NL 8=PT
(define-lang-map lang-ps2 *lang-ps2-map*
  "map canonical language ID to PS2 *console-language* (1..8)"
  (1 2 3 5 6 4 2 2 7 8 2 2 2 3 4 2 2 8))

;; PS3 CELL_SYSUTIL_LANG_* & Vita SCE_SYSTEM_PARAM_LANG_*:
;; 0=JA 1=EN-US 2=FR 3=ES 4=DE 5=IT 6=NL 7=PT-PT 8=RU 9=KO 10=ZH-T 11=ZH-S 17=PT-BR 18=EN-GB
(define-lang-map lang-ps3 *lang-ps3-map*
  "map canonical language ID to PS3/Vita SCE_SYSTEM_PARAM_LANG_* (0..18)"
  (0 1 2 4 5 3 11 9 6 7 8 10 18 2 3 11 10 17))

;; PS4/PS5 Orbis SCE_SYSTEM_PARAM_LANG_*:
;; adds 20=ES-419/ES-MX, 22=FR-CA over PS3
(define-lang-map lang-orbis *lang-orbis-map*
  "map canonical language ID to PS4/PS5 Orbis SCE_SYSTEM_PARAM_LANG_* (0..22)"
  (0 1 2 4 5 3 11 9 6 7 8 10 18 22 20 11 10 17))

;; PSP PSP_SYSTEMPARAM_LANGUAGE_*: 0=JA 1=EN 2=FR 3=ES 4=DE 5=IT 6=NL 7=PT 8=RU 9=KO 10=ZH-TW 11=ZH-CN
(define-lang-map lang-psp *lang-psp-map*
  "map canonical language ID to PSP PSP_SYSTEMPARAM_LANGUAGE_* (0..11)"
  (0 1 2 4 5 3 11 9 6 7 8 10 1 2 3 11 10 7))

;; Dreamcast SYSCFG / metadata language: 0=JA 1=EN 2=DE 3=FR 4=ES 5=IT
(define-lang-map lang-dreamcast *lang-dreamcast-map*
  "map canonical language ID to Dreamcast language (0..5)"
  (0 1 3 2 5 4 1 1 1 1 1 1 1 3 4 1 1 1))

;; Xbox XC_LANGUAGE: 1=EN 2=JA 3=DE 4=FR 5=ES 6=IT 7=KO 8=ZH 9=PT
(define-lang-map lang-xbox *lang-xbox-map*
  "map canonical language ID to Xbox XC_LANGUAGE (1..9)"
  (2 1 4 3 6 5 8 7 1 9 1 8 1 4 5 8 8 9))
