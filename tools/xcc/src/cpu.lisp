;;;; cpu.lisp - -march, -mtune and -mcpu: the CPU of a target and its macros (cpu.c)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; cpu.c's tables as data the build reads: the x86 features (the forms' :cpuid keywords, the CPUID bit that
;;;; gives each ([SDM] Vol. 2A, CPUID), the state of the OS it needs, GCC's macros for it), the levels ([X86PSABI]
;;;; and the IA-32 names), the cores of -march=native ([GCC15-CPUINFO]) and the cost models (cpumodel.lisp, which
;;;; tools/xcc/cpumodel.cmake writes from the tree's models). The macros are GCC 16.2.1's ([GCC16]). Each name,
;;;; mask and list the tables give is made as the build reads them; the run compares bytes and ORs masks.
;;;;
;;;; A model is its index in *cc-models*; an ISA of the models is its 1-based index in *cc-model-isas* (0: none).

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; name leaf subleaf register (0 EAX .. 3 EDX) bit state (0 none, 1 YMM: XCR0[2:1], 2 ZMM: and XCR0[7:5]) macros
  (defparameter *feats*
    '(("mmx" 1 0 3 23 0 "__MMX__") ("fxsr" 1 0 3 24 0 "__FXSR__") ("sse" 1 0 3 25 0 "__SSE__")
      ("sse2" 1 0 3 26 0 "__SSE2__") ("sse3" 1 0 2 0 0 "__SSE3__") ("pclmulqdq" 1 0 2 1 0 "__PCLMUL__")
      ("ssse3" 1 0 2 9 0 "__SSSE3__") ("fma" 1 0 2 12 1 "__FMA__") ("sse4-1" 1 0 2 19 0 "__SSE4_1__")
      ("sse4-2" 1 0 2 20 0 "__SSE4_2__ __CRC32__") ("movbe" 1 0 2 22 0 "__MOVBE__")
      ("popcnt" 1 0 2 23 0 "__POPCNT__") ("aes" 1 0 2 25 0 "__AES__") ("xsave" 1 0 2 26 0 "__XSAVE__")
      ("avx" 1 0 2 28 1 "__AVX__") ("f16c" 1 0 2 29 1 "__F16C__") ("rdrand" 1 0 2 30 0 "__RDRND__")
      ("bmi1" 7 0 1 3 0 "__BMI__") ("avx2" 7 0 1 5 1 "__AVX2__") ("bmi2" 7 0 1 8 0 "__BMI2__")
      ("avx512f" 7 0 1 16 2 "__AVX512F__") ("avx512dq" 7 0 1 17 2 "__AVX512DQ__")
      ("rdseed" 7 0 1 18 0 "__RDSEED__") ("adx" 7 0 1 19 0 "__ADX__") ("clwb" 7 0 1 24 0 "__CLWB__")
      ("avx512cd" 7 0 1 28 2 "__AVX512CD__") ("sha" 7 0 1 29 0 "__SHA__") ("avx512bw" 7 0 1 30 2 "__AVX512BW__")
      ("avx512vl" 7 0 1 31 2 "__AVX512VL__") ("avx512vbmi" 7 0 2 1 2 "__AVX512VBMI__")
      ("avx512vbmi2" 7 0 2 6 2 "__AVX512VBMI2__") ("gfni" 7 0 2 8 0 "__GFNI__") ("vaes" 7 0 2 9 1 "__VAES__")
      ("vpclmulqdq" 7 0 2 10 1 "__VPCLMULQDQ__") ("avx512vnni" 7 0 2 11 2 "__AVX512VNNI__")
      ;; the rest of cmake/hostcpu.c's, so that --host-cpu says what it says; GCC 16 has no macro for hle
      ("hle" 7 0 1 4 0 "") ("rtm" 7 0 1 11 0 "__RTM__") ("rdpid" 7 0 2 22 0 "__RDPID__")
      ("cldemote" 7 0 2 25 0 "__CLDEMOTE__") ("movdiri" 7 0 2 27 0 "__MOVDIRI__")
      ("serialize" 7 0 3 14 0 "__SERIALIZE__") ("avx-vnni" 7 1 0 4 1 "__AVXVNNI__")
      ("avx-ifma" 7 1 0 23 1 "__AVXIFMA__") ("avx-vnni-int8" 7 1 3 4 1 "__AVXVNNIINT8__")
      ("avx-vnni-int16" 7 1 3 10 1 "__AVXVNNIINT16__") ("avx512bitalg" 7 0 2 12 2 "__AVX512BITALG__")
      ("avx512vpopcntdq" 7 0 2 14 2 "__AVX512VPOPCNTDQ__") ("sahf" #x80000001 0 2 0 0 "__LAHF_SAHF__")
      ("lzcnt" #x80000001 0 2 5 0 "__LZCNT__") ("sse4a" #x80000001 0 2 6 0 "__SSE4A__")
      ("prefetchw" #x80000001 0 2 8 0 "__PRFCHW__")
      ("3dnow-a" #x80000001 0 3 30 0 "__3dNOW_A__") ("3dnow" #x80000001 0 3 31 0 "__3dNOW__")))

  (defun words (s)
    "the words of S, between spaces"
    (let ((out '()) (cur '()))
      (loop for c across s
            do (if (char= c #\Space)
                   (when cur (push (coerce (nreverse cur) 'string) out) (setq cur '()))
                   (push c cur)))
      (when cur (push (coerce (nreverse cur) 'string) out))
      (nreverse out)))

  (defun feat-index (name) (position name *feats* :key #'first :test #'string=))

  (defun proc-flag-name (name)
    "Linux /proc/cpuinfo flag name for x86 feature NAME (arch/x86/include/asm/cpufeatures.h)"
    (cond ((string= name "sse3") "pni")
          ((string= name "sha") "sha_ni")
          ((string= name "avx512vbmi2") "avx512_vbmi2")
          ((string= name "avx512vnni") "avx512_vnni")
          ((string= name "avx512bitalg") "avx512_bitalg")
          ((string= name "avx512vpopcntdq") "avx512_vpopcntdq")
          ((string= name "sahf") "lahf_lm")
          ((string= name "lzcnt") "abm")
          ((string= name "prefetchw") "3dnowprefetch")
          ((string= name "3dnow-a") "3dnowext")
          (t (substitute #\_ #\- name))))

  (defun feat-mask (list)
    "cpu.c's feat_set: the mask of the features of LIST (a name not in the table adds nothing)"
    (let ((m 0))
      (dolist (w (words list) m)
        (let ((k (feat-index w))) (when k (setq m (logior m (ash 1 k))))))))

  (defparameter *v1* "mmx fxsr sse sse2")
  (defparameter *v2* (concatenate 'string *v1* " sse3 ssse3 sse4-1 sse4-2 popcnt sahf"))
  (defparameter *v3* (concatenate 'string *v2* " avx avx2 bmi1 bmi2 f16c fma lzcnt movbe xsave"))
  (defparameter *v4* (concatenate 'string *v3* " avx512f avx512bw avx512cd avx512dq avx512vl"))
  ;; the names -march takes: name, long mode, features, macros
  (defparameter *levels*
    (let ((i586 "__i586 __i586__ __pentium __pentium__") (i686 "__i686 __i686__ __pentiumpro __pentiumpro__"))
      (list (list "x86-64" 1 *v1* "__k8 __k8__") (list "x86-64-v2" 1 *v2* "__k8 __k8__")
            (list "x86-64-v3" 1 *v3* "__k8 __k8__") (list "x86-64-v4" 1 *v4* "__k8 __k8__")
            (list "i386" 0 "" "") (list "i486" 0 "" "__i486 __i486__") (list "pentium" 0 "" i586)
            (list "pentium-mmx" 0 "mmx" (concatenate 'string i586 " __pentium_mmx__"))
            (list "pentiumpro" 0 "" i686) (list "pentium2" 0 "mmx fxsr" i686)
            (list "pentium3" 0 "mmx fxsr sse" i686)
            (list "k8-sse3" 1 "mmx fxsr sse sse2 sse3 3dnow 3dnow-a" "__k8 __k8__"))))
  ;; the cores of -march=native: vendor, family, models lo to hi, a feature it needs (nil: none), the name
  (defparameter *cores*
    '(("AuthenticAMD" #x17 #x00 #x1f nil "znver1") ("AuthenticAMD" #x17 #x20 #x2f "clwb" "znver2")
      ("AuthenticAMD" #x17 #x20 #x2f nil "znver1") ("AuthenticAMD" #x17 #x30 #xff nil "znver2")
      ("AuthenticAMD" #x19 #x00 #x0f nil "znver3") ("AuthenticAMD" #x19 #x10 #x1f nil "znver4")
      ("AuthenticAMD" #x19 #x60 #xaf nil "znver4") ("AuthenticAMD" #x19 #x00 #xff "avx512f" "znver4")
      ("AuthenticAMD" #x19 #x00 #xff "vaes" "znver3") ("AuthenticAMD" #x1a #x00 #x77 nil "znver5")
      ("GenuineIntel" 6 #x4e #x4e nil "skylake") ("GenuineIntel" 6 #x5e #x5e nil "skylake")
      ("GenuineIntel" 6 #x8e #x8e nil "skylake") ("GenuineIntel" 6 #x9e #x9e nil "skylake")
      ("GenuineIntel" 6 #xa5 #xa6 nil "skylake") ("GenuineIntel" 6 #x55 #x55 nil "skylake-avx512")
      ("GenuineIntel" 6 #x97 #x97 nil "alderlake") ("GenuineIntel" 6 #x9a #x9a nil "alderlake")
      ("GenuineIntel" 6 #xaa #xaa nil "alderlake") ("GenuineIntel" 6 #xac #xac nil "alderlake")
      ("GenuineIntel" 6 #xb7 #xb7 nil "alderlake") ("GenuineIntel" 6 #xba #xba nil "alderlake")
      ("GenuineIntel" 6 #xbe #xbf nil "alderlake") ("GenuineIntel" 6 #x8f #x8f nil "sapphirerapids")
      ("GenuineIntel" 6 #xcf #xcf nil "sapphirerapids")))

  (defun isa-id (name)
    (if name
        (let ((p (position name *cc-model-isas* :test #'string=)))
          (if p (+ p 1) 0))
        0))

  (defun model-isa-name (isa)
    (and (> isa 0) (<= isa (length *cc-model-isas*)) (nth (- isa 1) *cc-model-isas*)))

  (defun model-find-ct (name isa)
    "cpu.c's model_find on names the build knows -> the model's index, or nil"
    (or (position-if (lambda (m) (and (or (string= (first m) (model-isa-name isa)) (string= (first m) "generic"))
                                      (or (string= (second m) name) (and (third m) (string= (third m) name)))))
                     *cc-models*)
        (when (and (model-isa-name isa) (string= (model-isa-name isa) "x86"))
          (let ((g (find name *cc-gccnames* :key #'first :test #'string=)))
            (when g (model-find-ct (second g) isa))))))

  (defun model-names-ct (isa tune)
    "cpu.c's model_names: the models of ISA and their cores, a \", \" between two"
    (let ((s (if tune "generic" "")))
      (dolist (m *cc-models*)
        (when (string= (first m) (model-isa-name isa))
          (setq s (concatenate 'string s (if (string= s "") "" ", ") (second m)))
          (when (and (third m) (string/= (third m) (second m)))
            (setq s (concatenate 'string s " (" (third m) ")")))))
      (when (and tune (model-isa-name isa) (string= (model-isa-name isa) "x86"))
        (dolist (g *cc-gccnames*)
          (let ((m (nth (model-find-ct (second g) isa) *cc-models*)))
            (when (and (string/= (second m) (first g)) (or (null (third m)) (string/= (third m) (first g))))
              (setq s (concatenate 'string s ", " (first g)))))))
      s)))

(defconstant +nfeat+ #.(length *feats*))
(defconstant +nlevel+ #.(length *levels*))
(defconstant +nmodel+ #.(length *cc-models*))
(defconstant +level-x86-64+ 0 "-march's default for an x86 target (main.c's MARCH_DEFAULT)")

(defconstant +cpu-defs-cap+ 16384)

(defconstant +vendor-len+ 16 "bytes of CPUID's vendor string, a 0 after its 12")
(defconstant +no-cpuid+ (cap "no-cpuid" 0) "1 to skip host-cpuid and use the /proc/cpuinfo fallback")

(defstore cpu *cpu*
  ;; the CPU (cc.h's struct cc_cpu): its name and core (strings, str.lisp; core 0 for none), vendor, family,
  ;; model, features, the level's index + 1 (0 for none), native
  (name) (core) (vendor +vendor-len+ (unsigned-byte 8)) (family) (model) (feat nil (unsigned-byte 64)) (level) (native)
  ;; the macros of the CPU, as #define lines (main.c's cpudefs)
  (ndefs) (defs +cpu-defs-cap+ (unsigned-byte 8)))
(defaccess cpu *cpu*)

(defun cd-byte (c)
  (declare (type (unsigned-byte 32) c))
  (when (< (cpu ndefs) +cpu-defs-cap+) (setf (cpu defs (cpu ndefs)) c (cpu ndefs) (+ (cpu ndefs) 1))))

(defmacro cd-lit (text) `(progn ,@(loop for c across text collect `(cd-byte ,(char-code c)))))

(defmacro cd-macros (list)
  "cpu.c's macro_list of the literal LIST: \"#define NAME 1\" for each name"
  `(progn ,@(loop for w in (words list) collect `(cd-lit ,(format nil "#define ~A 1~%" w)))))

(defun model-isa (tg)
  "cpu.c's cc_model_isa: the ISA id (in *cc-model-isas*) of the cost models of target TG, 0 for none"
  (declare (type (unsigned-byte 32) tg))
  (macrolet ((each ()
               `(case tg
                  ,@(loop for e in *targets* for i from 0
                          collect `((,i) ,(isa-id (nth 12 e))))
                  (t 0))))
    (each)))

(defmacro model-cases (var form-of)
  "a case on model index VAR, each arm FORM-OF applied to the model's entry"
  `(case ,var ,@(loop for m in *cc-models* for i from 0 collect `((,i) ,(funcall (coerce form-of (quote function)) m))) (t nil)))

(defun msg-model-name (k) (declare (type (unsigned-byte 32) k)) (model-cases k (lambda (m) `(msg-lit ,(second m)))))

(defun st-model-name (k)
  "model K's name as a new string"
  (declare (type (unsigned-byte 32) k))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (model-cases k (lambda (m) `(setq r (st-lit ,(second m)))))
    r))

(defun model-find (h isa)
  "cpu.c's model_find: the model of ISA that string H names -> its index + 1, 0 for none"
  (declare (type (unsigned-byte 32) h isa))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (macrolet ((tries ()
                 `(progn
                    ,@(loop for m in *cc-models* for i from 0
                            collect `(when (and (= r 0)
                                                ,(if (string= (first m) "generic") t `(= isa ,(isa-id (first m))))
                                                (or (st-is h ,(second m)) ,(if (third m) `(st-is h ,(third m)) nil)))
                                       (setq r ,(+ i 1))))
                    ,@(loop for g in *cc-gccnames*
                            collect `(when (and (= r 0) (= isa ,(isa-id "x86")) (st-is h ,(first g)))
                                       (setq r ,(+ 1 (model-find-ct (second g) (isa-id "x86")))))))))
      (tries))
    r))

(defun msg-model-names (isa tune)
  "cpu.c's model_names of ISA after the message's"
  (declare (type (unsigned-byte 32) isa tune))
  (macrolet ((each ()
               `(cond ,@(loop for i from 1 to (length *cc-model-isas*) append
                              (loop for tn in '(0 1) collect `((and (= isa ,i) (= tune ,tn))
                                                               (msg-lit ,(model-names-ct i (= tn 1)))))))))
    (each)))

(defun model-alias-is (k h)
  "is string H model K's name or its core"
  (declare (type (unsigned-byte 32) k h))
  (model-cases k (lambda (m) `(or (st-is h ,(second m)) ,(if (third m) `(st-is h ,(third m)) nil)))))

(defun model-isa-x86 (k) (declare (type (unsigned-byte 32) k)) (model-cases k (lambda (m) (if (string= (first m) "x86") t nil))))

(defun model-feat (k)
  "the features model K lists, over the x86-64 baseline; #xFFFFFFFFFFFFFFFF where one is not in the table"
  (declare (type (unsigned-byte 32) k))
  (let ((r 0))
    (declare (type (unsigned-byte 64) r))
    (model-cases k (lambda (m) (if (every #'feat-index (words (fourth m)))
                                   `(setq r ,(logior (feat-mask *v1*) (feat-mask (fourth m))))
                                   `(setq r #xFFFFFFFFFFFFFFFF))))
    r))

(defun msg-model-unknown-feat (k)
  "the first feature model K lists that the table does not have"
  (declare (type (unsigned-byte 32) k))
  (model-cases k (lambda (m) (let ((w (find-if-not #'feat-index (words (fourth m)))))
                               (if w `(msg-lit ,w) nil)))))

;;; ---- the host's CPU (CPUID, and /proc/cpuinfo fallback on Linux without <cpuid.h>) ----------------------

(defun proc-flag-mask (off len)
  "feature bitmask for the /proc/cpuinfo flag word of LEN bytes at +IO+ + OFF, 0 if unknown"
  (declare (type (unsigned-byte 32) off len))
  (macrolet ((by-len ()
               (let ((groups '()))
                 (loop for f in *feats* for k from 0
                       do (let* ((pname (proc-flag-name (first f)))
                                 (plen (length pname))
                                 (cell (assoc plen groups)))
                            (if cell
                                (push (cons pname k) (cdr cell))
                                (push (list plen (cons pname k)) groups))))
                 (setq groups (sort groups #'< :key #'car))
                 `(case len
                    ,@(loop for (plen . items) in groups
                            collect `((,plen)
                                      (cond ,@(loop for (pname . k) in (reverse items)
                                                    collect `((and ,@(loop for c across pname for j from 0
                                                                           collect `(= (mem-read 8 (+ +io+ off ,j))
                                                                                       ,(char-code c))))
                                                              ,(ash 1 k)))
                                            (t 0))))
                    (t 0)))))
    (by-len)))

(defmacro io-key-is (pos klen text)
  `(and (= ,klen ,(length text))
        ,@(loop for c across text for j from 0
                collect `(= (mem-read 8 (+ +io+ ,pos ,j)) ,(char-code c)))))

(defun io-parse-udec (pos end)
  "unsigned decimal integer in +IO+ from POS to END"
  (declare (type (unsigned-byte 32) pos end))
  (let ((v 0) (p pos))
    (declare (type (unsigned-byte 32) v p))
    (loop while (< p end)
          do (let ((c (mem-read 8 (+ +io+ p))))
               (declare (type (unsigned-byte 32) c))
               (if (and (>= c 48) (<= c 57))
                   (setq v (+ (* v 10) (- c 48)) p (+ p 1))
                   (setq p end))))
    v))

(defun probe-proc-cpuinfo ()
  "fallback x86 CPU probe from Linux /proc/cpuinfo when host-cpuid-ok is 0 (e.g. xcc built without
   <cpuid.h>, Q1) -> 1 when vendor_id and flags of processor 0 were read, 0 otherwise"
  (let ((s (tx nscr)))
    (declare (type (unsigned-byte 32) s))
    (scr-lit "/proc/cpuinfo")
    (let ((ok-stage (scr-to-stage s 13)))
      (declare (type (unsigned-byte 32) ok-stage))
      (setf (tx nscr) s)
      (when (= ok-stage 0) (return-from probe-proc-cpuinfo 0)))
    (let ((h (lib::host-file-open +stage+ 13)))
      (declare (type (signed-byte 32) h))
      (when (< h 0) (return-from probe-proc-cpuinfo 0))
      (let ((got (lib::host-file-read h 0 +io+ 8192)))
        (declare (type (signed-byte 64) got))
        (lib::host-file-close h)
        (when (<= got 0) (return-from probe-proc-cpuinfo 0))
        (let ((n (ldb (byte 32 0) got)) (pos 0) (got-vendor 0) (got-flags 0) (done 0))
          (declare (type (unsigned-byte 32) n pos) (type (unsigned-byte 8) got-vendor got-flags done))
          (setf (cpu feat) 0)
          (loop while (and (= done 0) (< pos n))
                do (let ((eol pos))
                     (declare (type (unsigned-byte 32) eol))
                     (loop while (and (< eol n) (/= (mem-read 8 (+ +io+ eol)) 10)) do (setq eol (+ eol 1)))
                     (let ((le (if (and (> eol pos) (= (mem-read 8 (+ +io+ eol -1)) 13)) (- eol 1) eol)))
                       (declare (type (unsigned-byte 32) le))
                       (if (= le pos)
                           (when (or (= got-vendor 1) (= got-flags 1)) (setq done 1))
                           (let ((col pos))
                             (declare (type (unsigned-byte 32) col))
                             (loop while (and (< col le) (/= (mem-read 8 (+ +io+ col)) 58)) do (setq col (+ col 1)))
                             (when (< col le)
                               (let ((kend col) (val (+ col 1)))
                                 (declare (type (unsigned-byte 32) kend val))
                                 (loop while (and (> kend pos)
                                                  (let ((c (mem-read 8 (+ +io+ kend -1))))
                                                    (declare (type (unsigned-byte 32) c))
                                                    (or (= c 32) (= c 9))))
                                       do (setq kend (- kend 1)))
                                 (loop while (and (< val le)
                                                  (let ((c (mem-read 8 (+ +io+ val))))
                                                    (declare (type (unsigned-byte 32) c))
                                                    (or (= c 32) (= c 9))))
                                       do (setq val (+ val 1)))
                                 (let ((klen (- kend pos)))
                                   (declare (type (unsigned-byte 32) klen))
                                   (cond
                                     ((io-key-is pos klen "vendor_id")
                                      (let ((vlen (min 12 (- le val))))
                                        (declare (type (unsigned-byte 32) vlen))
                                        (dotimes (k 16) (setf (cpu vendor k) 0))
                                        (dotimes (k vlen) (setf (cpu vendor k) (mem-read 8 (+ +io+ val k))))
                                        (when (> vlen 0) (setq got-vendor 1))))
                                     ((io-key-is pos klen "cpu family")
                                      (setf (cpu family) (io-parse-udec val le)))
                                     ((io-key-is pos klen "model")
                                      (setf (cpu model) (io-parse-udec val le)))
                                     ((io-key-is pos klen "flags")
                                      (let ((p val))
                                        (declare (type (unsigned-byte 32) p))
                                        (loop while (< p le)
                                              do (loop while (and (< p le)
                                                                  (let ((c (mem-read 8 (+ +io+ p))))
                                                                    (declare (type (unsigned-byte 32) c))
                                                                    (or (= c 32) (= c 9))))
                                                       do (setq p (+ p 1)))
                                                 (let ((w0 p))
                                                   (declare (type (unsigned-byte 32) w0))
                                                   (loop while (and (< p le)
                                                                    (let ((c (mem-read 8 (+ +io+ p))))
                                                                      (declare (type (unsigned-byte 32) c))
                                                                      (and (/= c 32) (/= c 9))))
                                                         do (setq p (+ p 1)))
                                                   (when (> p w0)
                                                     (setf (cpu feat)
                                                           (logior (cpu feat) (proc-flag-mask w0 (- p w0))))))))
                                      (setq got-flags 1)))))))))
                     (setq pos (if (< eol n) (+ eol 1) n))))
          (if (and (= got-vendor 1) (= got-flags 1)) 1 0))))))

(defun probe ()
  "the CPU this runs on into *cpu* (cpu.c's probe) -> 1, or 0 where the host cannot read CPUID or /proc/cpuinfo"
  (if (and (= +no-cpuid+ 0) (/= (lib:host-cpuid-ok) 0))
      (let* ((max (lib:host-cpuid 0 0 0)) (maxx (lib:host-cpuid #x80000000 0 0)) (l1a (lib:host-cpuid 1 0 0))
             (l1c (lib:host-cpuid 1 0 2)) (x 0) (ymm 0) (zmm 0))
        (declare (type (unsigned-byte 32) max maxx l1a l1c ymm zmm) (type (unsigned-byte 64) x))
        (dotimes (k 4)
          (setf (cpu vendor k) (ldb (byte 8 (* 8 k)) (lib:host-cpuid 0 0 1))
                (cpu vendor (+ k 4)) (ldb (byte 8 (* 8 k)) (lib:host-cpuid 0 0 3))
                (cpu vendor (+ k 8)) (ldb (byte 8 (* 8 k)) (lib:host-cpuid 0 0 2))))
        ;; the family and the model with their extended fields ([SDM] Vol. 2A, CPUID, Figure 3-6)
        (setf (cpu family) (logand (ash l1a -8) 15) (cpu model) (logand (ash l1a -4) 15))
        (when (= (cpu family) 15) (setf (cpu family) (+ (cpu family) (logand (ash l1a -20) 255))))
        (when (or (= (cpu family) 6) (>= (cpu family) 15))
          (setf (cpu model) (logior (cpu model) (ash (logand (ash l1a -16) 15) 4))))
        (when (= (logand (ash l1c -27) 1) 1) (setq x (lib:host-xgetbv0)))
        (setq ymm (if (= (logand x 6) 6) 1 0) zmm (if (and (= ymm 1) (= (logand x #xE0) #xE0)) 1 0))
        (setf (cpu feat) 0)
        (macrolet ((each ()
                     `(progn
                        ,@(loop for (nil leaf sub reg bit state) in *feats* for k from 0
                                collect `(when (and ,(if (>= leaf #x80000000) `(<= ,leaf maxx) `(<= ,leaf max))
                                                    (= (logand (ash (lib:host-cpuid ,leaf ,sub ,reg) ,(- bit)) 1) 1)
                                                    ,(case state (1 `(= ymm 1)) (2 `(= zmm 1)) (t t)))
                                           (setf (cpu feat) (logior (cpu feat) ,(ash 1 k))))))))
          (each))
        1)
      (probe-proc-cpuinfo)))

(defun level-met (feat)
  "the highest x86-64 level whose features FEAT holds, else the highest IA-32 name's -> its index + 1, 0 for
   none (cpu.c's level_met)"
  (declare (type (unsigned-byte 64) feat))
  (let ((lm 0) (ia 0))
    (declare (type (unsigned-byte 32) lm ia))
    (macrolet ((each ()
                 `(progn
                    ,@(loop for (name nil feats) in *levels* for k from 0
                            unless (string= name "k8-sse3")
                              collect `(when (= (logand ,(feat-mask feats) (logxor feat #xFFFFFFFFFFFFFFFF)) 0)
                                         ,(if (and (>= (length name) 6) (string= (subseq name 0 6) "x86-64"))
                                              `(setq lm ,(+ k 1))
                                              `(setq ia ,(+ k 1))))))))
      (each))
    (if (/= lm 0) lm ia)))

(defmacro vendor-is (text)
  `(and ,@(loop for c across text for k from 0 collect `(= (cpu vendor ,k) ,(char-code c)))))

(defun core-of ()
  "the core of the probed CPU -> a new string, 0 for none in the table (cpu.c's core_of)"
  (let ((r 0) (done 0))
    (declare (type (unsigned-byte 32) r) (type (unsigned-byte 8) done))
    (macrolet ((each ()
                 `(progn
                    ,@(loop for (vendor family lo hi need name) in *cores*
                            collect `(when (and (= done 0) (vendor-is ,vendor) (= (cpu family) ,family)
                                                (>= (cpu model) ,lo) (<= (cpu model) ,hi)
                                                ,(if need `(/= (logand (cpu feat) ,(ash 1 (feat-index need))) 0) t))
                                       (setq done 1 r (st-lit ,name)))))))
      (each))
    r))

(defun st-level-name (k)
  "level K's name (an index) as a new string"
  (declare (type (unsigned-byte 32) k))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (macrolet ((each () `(case k ,@(loop for l in *levels* for i from 0 collect `((,i) (setq r (st-lit ,(first l))))))))
      (each))
    r))

(defun level-find (h)
  "the level string H names -> its index + 1, 0 for none"
  (declare (type (unsigned-byte 32) h))
  (macrolet ((each () `(cond ,@(loop for l in *levels* for i from 0 collect `((st-is h ,(first l)) ,(+ i 1))) (t 0))))
    (each)))

(defun level-lm (k) (declare (type (unsigned-byte 32) k))
  (macrolet ((each () `(case k ,@(loop for l in *levels* for i from 0 collect `((,i) ,(second l))) (t 0)))) (each)))

(defun level-feat (k) (declare (type (unsigned-byte 32) k))
  (macrolet ((each () `(case k ,@(loop for l in *levels* for i from 0 collect `((,i) ,(feat-mask (third l)))) (t 0))))
    (each)))

(defun cpu-clear ()
  (setf (cpu name) 0 (cpu core) 0 (cpu family) 0 (cpu model) 0 (cpu feat) 0 (cpu level) 0 (cpu native) 0)
  (dotimes (k 16) (setf (cpu vendor k) 0)))

(defun cpu-resolve (march tg)
  "-march=MARCH (a string) for target TG into *cpu* -> 1, or 0 with the reason after the message's (cpu.c's
   cc_cpu_resolve)"
  (declare (type (unsigned-byte 32) march tg))
  (cpu-clear)
  (block resolve
    (when (tg-aarch64-p tg)
      ;; Q2: cbcaot_a64 lowers for the ARMv8.0-A baseline
      (when (or (st-is march "native") (st-is march "armv8-a"))
        (setf (cpu native) (if (st-is march "native") 1 0) (cpu name) (st-lit "armv8-a"))
        (return-from resolve 1))
      (msg-lit "-march=") (msg-st march)
      (msg-lit ": for ") (msg-target-name tg)
      (msg-lit ", xcc takes native and armv8-a (cbcaot_a64 lowers for ARMv8.0)")
      (return-from resolve 0))
    (when (= (tg-x86 tg) 0)
      (msg-lit "-march=") (msg-st march) (msg-lit ": xcc knows the CPUs of the x86 and AArch64 targets only, and the target is ")
      (msg-target-name tg)
      (return-from resolve 0))
    (when (st-is march "native")
      (when (= (probe) 0)
        (cpu-clear)
        (msg-lit "-march=native: this xcc cannot read CPUID (the C compiler that built it has no <cpuid.h>): name a level (x86-64, x86-64-v2 to v4, or an IA-32 name)")
        (return-from resolve 0))
      (setf (cpu native) 1 (cpu core) (core-of) (cpu level) (level-met (cpu feat)))
      (setf (cpu name) (cond ((/= (cpu core) 0) (cpu core))
                             ((/= (cpu level) 0) (st-level-name (- (cpu level) 1)))
                             (t (st-lit "i386"))))
      (return-from resolve 1))
    (let ((k (level-find march)))
      (declare (type (unsigned-byte 32) k))
      (when (/= k 0)
        (when (and (= (tg-x86 tg) 64) (= (level-lm (- k 1)) 0))
          (msg-lit "-march=") (msg-st march)
          (msg-lit ": that CPU has no long mode, and the target ") (msg-target-name tg)
          (msg-lit " is of 64 bits (-m32 chooses i386-sysv)")
          (return-from resolve 0))
        (setf (cpu level) k (cpu name) march)
        ;; LAHF and SAHF are always there out of long mode; CPUID says so for long mode only ([SDM] Vol. 2A, LAHF)
        (setf (cpu feat) (logior (level-feat (- k 1)) (if (= (tg-x86 tg) 32) #.(feat-mask "sahf") 0)))
        (return-from resolve 1)))
    ;; a core: the features its cost model lists, over the x86-64 baseline, where the model is named for it
    (let ((m (model-find march #.(isa-id "x86"))))
      (declare (type (unsigned-byte 32) m))
      (when (and (/= m 0) (model-alias-is (- m 1) march) (model-isa-x86 (- m 1)))
        (when (= (tg-x86 tg) 32)
          (msg-lit "-march=") (msg-st march) (msg-lit ": a core of long mode, and the target ") (msg-target-name tg)
          (msg-lit " is of 32 bits")
          (return-from resolve 0))
        (let ((f (model-feat (- m 1))))
          (declare (type (unsigned-byte 64) f))
          (when (= f #xFFFFFFFFFFFFFFFF)
            (msg-lit "-march=") (msg-st march) (msg-lit ": its cost model ") (msg-model-name (- m 1))
            (msg-lit " lists the feature ") (msg-model-unknown-feat (- m 1))
            (msg-lit ", which xcc's table (tools/xcc/src/cpu.lisp) does not have")
            (return-from resolve 0))
          (setf (cpu feat) f (cpu name) march (cpu core) march (cpu level) (level-met f))
          (return-from resolve 1)))
      (when (/= m 0)
        (msg-lit "-march=") (msg-st march) (msg-lit ": its cost model is ") (msg-model-name (- m 1))
        (msg-lit " (cmake/costauto.cmake), which does not give this core's features: give -march a level or the core of a model (")
        (msg-model-names #.(isa-id "x86") 0) (msg-lit "), and -mtune=") (msg-st march)
        (return-from resolve 0)))
    (msg-lit "-march=") (msg-st march)
    (msg-lit ": xcc does not know this CPU. It takes native, x86-64, x86-64-v2, x86-64-v3, x86-64-v4, i386, i486, pentium, pentium-mmx, pentiumpro, pentium2, pentium3, k8-sse3 and the cores of the cost models (src/isa/x86/cost): ")
    (msg-model-names #.(isa-id "x86") 0)
    0))

(defun tune-resolve (mtune isa)
  "the core of -mtune=MTUNE (0: none given) for *cpu* and ISA -> a string (cpu.c's cc_tune_resolve)"
  (declare (type (unsigned-byte 32) mtune isa))
  (cond ((= mtune 0) (if (/= (cpu core) 0) (cpu core) (st-lit "generic")))
        ((st-is mtune "native")
         (cond ((= (cpu native) 1) (if (/= (cpu core) 0) (cpu core) (st-lit "generic")))
               ((/= isa #.(isa-id "x86")) (st-lit "generic"))
               (t
                ;; a probe of its own, *cpu* kept
                (let ((name (cpu name)) (core (cpu core)) (family (cpu family)) (model (cpu model)) (feat (cpu feat))
                      (level (cpu level)) (r 0)
                      (vendor (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
                  (declare (type (unsigned-byte 32) name core family model level r) (type (unsigned-byte 64) feat))
                  (dotimes (k 16) (setf (aref vendor k) (cpu vendor k)))
                  (cpu-clear)
                  (when (= (probe) 1) (setq r (core-of)))
                  (setf (cpu name) name (cpu core) core (cpu family) family (cpu model) model (cpu feat) feat
                        (cpu level) level (cpu native) 0)
                  (dotimes (k 16) (setf (cpu vendor k) (aref vendor k)))
                  (if (/= r 0) r (st-lit "generic"))))))
        (t mtune)))

(defun tune-model (mtune isa)
  "the cost model of -mtune=MTUNE (0: none given) for *cpu* and ISA -> its index + 1, or 0 with the reason
   after the message's (cpu.c's cc_tune_model)"
  (declare (type (unsigned-byte 32) mtune isa))
  (let* ((core (tune-resolve mtune isa)) (m 0))
    (declare (type (unsigned-byte 32) core m))
    (block tune
      ;; a level is no core, as GCC's -mtune says ([GCC16])
      (when (and (/= isa 0) (or (not (st-starts core "x86-64")) (= mtune 0)))
        (setq m (model-find core isa))
        (when (/= m 0) (return-from tune m)))
      (when (or (= mtune 0) (st-is mtune "native")) (return-from tune #.(+ 1 (model-find-ct "generic-cpu" 0))))
      (when (and (= isa #.(isa-id "x86")) (/= (level-find mtune) 0) (not (st-starts mtune "x86-64")))
        (return-from tune #.(+ 1 (model-find-ct "generic-cpu" 0))))
      (cond ((= isa 0)
             (msg-lit "-mtune=") (msg-st mtune)
             (macrolet ((isas-msg () `(msg-lit ,(format nil ": xcc knows cost models for ~A targets only" *cc-model-isas-text*))))
               (isas-msg)))
            (t (msg-lit "-mtune=") (msg-st mtune) (msg-lit ": no cost model's core of that name. xcc takes native, ")
               (msg-model-names isa 1)
               (when (= isa #.(isa-id "x86")) (msg-lit " and an IA-32 name"))))
      0)))

(defun cd-core-macros (h)
  "\"__NAME 1\" and \"__NAME__ 1\" of string H, '-' as '_', as GCC writes them for a core"
  (declare (type (unsigned-byte 32) h))
  (dotimes (k 2)
    (cd-lit "#define __")
    (dotimes (j (st-length h)) (let ((c (st-at h j))) (cd-byte (if (= c 45) 95 c))))
    (if (= k 1) (cd-lit "__ 1") (cd-lit " 1"))
    (cd-byte 10)))

(defun cpu-defines (tg)
  "the macros of *cpu* (GCC's names) as #define lines after (CPU DEFS) (cpu.c's cc_cpu_defines)"
  (declare (type (unsigned-byte 32) tg))
  (when (tg-aarch64-p tg)
    ;; ARMv8.0-A baseline macros (GCC 16 / ARM ACLE for -march=armv8-a)
    (cd-lit "#define __AARCH64EL__ 1
#define __ARM_64BIT_STATE 1
#define __ARM_ARCH 8
#define __ARM_ARCH_8A 1
#define __ARM_ARCH_ISA_A64 1
#define __ARM_ARCH_PROFILE 'A'
#define __ARM_PCS_AAPCS64 1
#define __ARM_FP 14
#define __ARM_NEON 1
#define __ARM_NEON_FP 14
#define __ARM_FEATURE_CLZ 1
#define __ARM_FEATURE_DIRECTED_ROUNDING 1
#define __ARM_FEATURE_FMA 1
#define __ARM_FEATURE_IDIV 1
#define __ARM_FEATURE_NUMERIC_MAXMIN 1
#define __ARM_FEATURE_UNALIGNED 1
")
    (return-from cpu-defines nil))
  (cond ((/= (cpu core) 0) (cd-core-macros (cpu core)))
        ((/= (cpu level) 0)
         (macrolet ((each () `(case (- (cpu level) 1)
                                ,@(loop for l in *levels* for i from 0 collect `((,i) (cd-macros ,(fourth l)))))))
           (each))))
  (macrolet ((each ()
               `(progn ,@(loop for f in *feats* for k from 0
                               collect `(when (/= (logand (cpu feat) ,(ash 1 k)) 0) (cd-macros ,(seventh f)))))))
    (each))
  ;; the floating operations of a 64-bit target are SSE's (the psABI); IA-32's are the x87's ([GCC16])
  (when (= (tg-x86 tg) 64)
    (when (/= (logand (cpu feat) #.(feat-mask "sse")) 0) (cd-lit "#define __SSE_MATH__ 1") (cd-byte 10))
    (when (/= (logand (cpu feat) #.(feat-mask "sse2")) 0) (cd-lit "#define __SSE2_MATH__ 1") (cd-byte 10))))

(defmacro cpu-features-to (emit)
  "the features of *cpu*, a ',' between two (cpu.c's cc_cpu_features), each byte by (EMIT byte)"
  `(let ((first 1))
     (declare (type (unsigned-byte 8) first))
     ,@(loop for f in *feats* for k from 0
             collect `(when (/= (logand (cpu feat) ,(ash 1 k)) 0)
                        (when (= first 0) (,emit 44))
                        ,@(loop for c across (first f) collect `(,emit ,(char-code c)))
                        (setq first 0)))))

(defun cpu-host ()
  "xcc --host-cpu: this CPU as cmake/hostcpu.c writes it, after the output's -> 1, 0 where xcc cannot read
   CPUID (cpu.c's cc_cpu_host)"
  (cpu-clear)
  (if (= (probe) 0)
      0
      (progn
        (out-lit "vendor ")
        (dotimes (k 12) (when (/= (cpu vendor k) 0) (out-byte (cpu vendor k))))
        (out-lit "
family ") (out-udec (cpu family)) (out-lit "
model ") (out-udec (cpu model)) (out-byte 10)
        (macrolet ((each ()
                     `(progn
                        ,@(loop for f in *feats* for k from 0
                                ;; the features hostcpu.c does not write
                                unless (member (first f) '("mmx" "fxsr" "sahf" "3dnow" "3dnow-a")
                                               :test #'string=)
                                  collect `(when (/= (logand (cpu feat) ,(ash 1 k)) 0)
                                             (out-lit ,(format nil "feature ~A~%" (first f))))))))
          (each))
        1)))
