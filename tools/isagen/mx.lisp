;;;; mx.lisp - the Maxwell GPU's class tables as src/isa/sm53/gen/*.lisp (was tools/mxgen)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: part (methods, formats, qmd, tex, sph or gmmu), root (the open-gpu-doc tree, or for gmmu the nvgpu
;;;; tree), version (its commit), specs (ENGINE=HEADER[:PREFIX] apart by ','; each HEADER relative to root; the
;;;; file names each HEADER and the version, not root, which is a path of this machine), and optionally model
;;;; (NAME, with part methods or qmd) and name (the output's file name, with model).
;;;;
;;;; It reads NVIDIA's open-gpu-doc class headers ([OPENGPUDOC] in docs/refs.md, MIT) and writes the forms that
;;;; src/isa/sm53 reads:
;;;;
;;;;   part methods (gen/methods.lisp; defmx.lisp reads them):
;;;;     (define-mx-class ENGINE #xCLASS "NAME" "HEADER"
;;;;       (METHOD INDEX (STRIDE...) ((FIELD HI LO (VALUE N) ...) ...))
;;;;       ...)
;;;;   One form for each header, its methods in the header's order. INDEX is the method's number (its byte offset
;;;;   in the header divided by 4), and each STRIDE is in methods too: (j) of NVB197_SET_COLOR_TARGET_A(j) is (16),
;;;;   the (i,j) of a method with two indices is (I-STRIDE J-STRIDE). A FIELD is a bit range HI:LO of the method's
;;;;   value, with the values the header names for it.
;;;;
;;;;   The header's lines, as NVIDIA's sw_header.pl writes them:
;;;;     #define NVB197_NAME           0x0114 | (0x00000114) | (0x0800+(j)*64) | (0x2800+(i)*128+(j)*4)  a method
;;;;     #define NVB197_NAME_FIELD     31:0                                                             a field
;;;;     #define NVB197_NAME_FIELD_VAL 0x00000001 | (0x00000001)                                       a value
;;;;   A value belongs to the last field when its name starts with the field's name and it fits the field; a field
;;;;   belongs to the last method when its name starts with the method's. Other lines (the include guard, the
;;;;   class's own number) are not the class's: they are read and dropped. A field or a value with no owner stops
;;;;   the generator, as a header that is not in this form does.
;;;;
;;;;   Names are Lisp's: lower case, '_' as '-', without the class's prefix (NVB197_SET_COLOR_TARGET_A is
;;;;   set-color-target-a, its field V is v). A name that starts with a digit gets a 'v' in front (a Lisp reader
;;;;   takes 1E5 as a number).
;;;;
;;;;   part formats (gen/formats.lisp; format.lisp reads them):
;;;;     (define-mx-formats KIND "HEADER" "PREFIX" (FORMAT #xCODE WIDTH HEIGHT BITS) ...)
;;;;   each define PREFIX<FORMAT> with a number, as a block of WIDTH by HEIGHT texels in BITS bits (mx-format-block:
;;;;   from the format's name, and for the compressed formats from a table of the Vulkan registry's blocks).
;;;;
;;;;   part qmd (gen/qmd.lisp; compute.lisp reads them): (define-mx-qmd ENGINE "HEADER" "PREFIX"
;;;;     (FIELD HI LO (STRIDE...) (VALUE #xN) ...) ...), each define PREFIX<FIELD> MW(HI:LO), a bit range of the
;;;;   QMD's words (bit 32 w + b is bit b of word w), or MW((HI+(i)*S):(LO+(i)*S)), field i of an array S bits
;;;;   apart (HI and LO then of i 0, STRIDE (S)), with the values the header names for it. A field must lie in one
;;;;   32-bit word.
;;;;
;;;;   part tex (gen/tex.lisp; tic.lisp reads them): the texture header (TIC) and sampler (TSC) fields in the same
;;;;   form, define-mx-tex. A header's fields are MW(HI:LO) as above. A sampler's (a KIND that starts with tsc) are
;;;;   PREFIX<W>_<FIELD> HI:LO, bits of its word W (0 to 7): bit 32 W + HI and LO here.
;;;;
;;;;   part sph (gen/sph.lisp; sph.lisp reads them): the shader program header's fields in the same form,
;;;;   define-mx-sph, from cla097sph.h (version 3) and clc797sph.h (version 4), one form for each type of header
;;;;   (1 the vertex, tessellation and geometry programs', 2 the pixel programs') of each version.
;;;;
;;;;   part gmmu (gen/gmmu.lisp; mmu.lisp reads them): the GMMU's page directory and page table entries, from
;;;;   nvgpu's hw_gmmu_<chip>.h ([NVGPU], MIT):
;;;;     (defptentry CHIP-pde (FIELD HI LO [:values ((:VALUE N) ...)]) ...)
;;;;     (defptentry CHIP-pte ...)
;;;;   The header's functions, as NVIDIA writes them:
;;;;     static inline u32 gmmu_pte_kind_w(void) { return 1U; }                 the field's 32-bit word
;;;;     static inline u32 gmmu_pte_kind_f(u32 v) { return (v & 0xffU) << 4U; } its bits in the word
;;;;     static inline u32 gmmu_pte_kind_invalid_v(void) { return 0x000000ffU; } a value
;;;;     static inline u32 gmmu_pte_vol_true_f(void) { return 0x1U; }           a value in place
;;;;     static inline u32 gmmu_pte_comptagline_s(void) { return 17U; }          the field's width
;;;;   A field is a name with a _w function. Its bits come from its _f(v) mask and shift, else from its values in
;;;;   place (the lowest to the highest bit they set) and its _s width. A field whose values are all 0 and that has
;;;;   no _f(v) cannot be placed: it is named in a comment. The _vid address fields go: the T210's GPU has no video
;;;;   memory, and they lie over the _sys address fields. A function of no field (address_shift_v, _size_v) is a
;;;;   constant.
;;;;
;;;; With model NAME, the class tables or the QMD of the GPU model NAME (src/dev/gpu/nvgpu/model/NAME.lisp), whose file
;;;; is not the Switch's (gen/ga10f.lisp, gen/qmd3.lisp: the Switch 2's GA10F): the file's first line names the
;;;; file and the model, and its text names the test maxwell_<name>_regen. Without it the output is the Switch's
;;;; GM20B.

(in-package :isagen)

(defun mx-digit-p (c &optional (radix 10)) (and c (digit-char-p c radix)))

(defun mx-ch (s i) (and (< -1 i (length s)) (char s i)))

(defun mx-ws-p (c) (and c (find c '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11)))))

(defun mx-strtoul (s p radix)
  "strtoul of S from P in RADIX (0: C's prefixes): the value and the index after it; the index P when no digits"
  (let ((q p))
    (loop while (mx-ws-p (mx-ch s q)) do (incf q))
    (when (and (member radix '(0 16)) (eql (mx-ch s q) #\0) (member (mx-ch s (1+ q)) '(#\x #\X))
               (mx-digit-p (mx-ch s (+ q 2)) 16))
      (setq radix 16 q (+ q 2)))
    (when (zerop radix) (setq radix (if (eql (mx-ch s q) #\0) 8 10)))
    (let ((start q))
      (loop while (mx-digit-p (mx-ch s q) radix) do (incf q))
      (if (= q start)
          (values 0 p)
          (values (parse-integer s :start start :end q :radix radix) q)))))

(defun mx-emit-name (name)
  "NAME as a Lisp symbol: lower case, '_' as '-', a 'v' in front of a digit"
  (when (mx-digit-p (mx-ch name 0)) (emit "v"))
  (emit "~A" (map 'string (lambda (c) (if (char= c #\_) #\- (char-downcase c))) name)))

(defun mx-parse-hex (v)
  "\"0x1F\" or \"(0x1F)\": its value, or NIL"
  (let* ((paren (eql (mx-ch v 0) #\())
         (p (if paren 1 0)))
    (when (and (eql (mx-ch v p) #\0) (member (mx-ch v (1+ p)) '(#\x #\X)) (mx-digit-p (mx-ch v (+ p 2)) 16))
      (multiple-value-bind (x end) (mx-strtoul v p 16)
        (when paren
          (unless (eql (mx-ch v end) #\)) (return-from mx-parse-hex nil))
          (incf end))
        (and (= end (length v)) x)))))

(defun mx-parse-range (v)
  "\"31:0\": (HI LO), or NIL"
  (when (mx-digit-p (mx-ch v 0))
    (multiple-value-bind (hi e) (mx-strtoul v 0 10)
      (when (and (eql (mx-ch v e) #\:) (mx-digit-p (mx-ch v (1+ e))))
        (multiple-value-bind (lo e2) (mx-strtoul v (1+ e) 10)
          (and (= e2 (length v)) (>= hi lo) (< hi 32) (list hi lo)))))))

(defun mx-parse-array (v)
  "\"(0x0800+(j)*64)\" or \"(0x2800+(i)*128+(j)*4)\": (BASE STRIDES) in bytes, or NIL"
  (when (and (eql (mx-ch v 0) #\() (eql (mx-ch v 1) #\0) (eql (mx-ch v 2) #\x))
    (multiple-value-bind (base p) (mx-strtoul v 1 16)
      (let ((strides nil))
        (loop while (and (eql (mx-ch v p) #\+) (eql (mx-ch v (1+ p)) #\()
                         (let ((c (mx-ch v (+ p 2)))) (and c (lower-case-p c)))
                         (eql (mx-ch v (+ p 3)) #\)) (eql (mx-ch v (+ p 4)) #\*))
              do (when (= (length strides) 2) (return-from mx-parse-array nil))
                 (multiple-value-bind (x e) (mx-strtoul v (+ p 5) 10)
                   (setq strides (append strides (list x)) p e)))
        (and strides (eql (mx-ch v p) #\)) (= (1+ p) (length v)) (list base strides))))))

(defun mx-match (v pat)
  "V against PAT, all of it, each #\\% of PAT a decimal number: the numbers, or NIL"
  (let ((p 0) (out nil))
    (loop for c across pat
          do (if (char= c #\%)
                 (multiple-value-bind (x e) (mx-strtoul v p 10)
                   (when (= e p) (return-from mx-match nil))
                   (push x out)
                   (setq p e))
                 (if (eql (mx-ch v p) c) (incf p) (return-from mx-match nil))))
    (and (= p (length v)) (nreverse out))))

(defun mx-parse-mw (v)
  "\"MW(62:32)\" or \"MW((959+(i)*64):(928+(i)*64))\": (HI LO STRIDE), the stride 0 for no array, or NIL"
  (let ((a (mx-match v "MW(%:%)")))
    (if a
        (and (>= (first a) (second a)) (list (first a) (second a) 0))
        (let ((b (mx-match v "MW((%+(i)*%):(%+(i)*%))")))
          (destructuring-bind (&optional hi s lo s2) b
            (and b (>= hi lo) (= s s2) (plusp s) (list hi lo s)))))))

(defun mx-define (line)
  "the two words after #define of LINE, as sscanf \" #define %s %s\" reads them: (NAME VALUE), or NIL"
  (let ((p 0) (n (length line)))
    (loop while (mx-ws-p (mx-ch line p)) do (incf p))
    (when (and (<= (+ p 7) n) (string= "#define" line :start2 p :end2 (+ p 7)))
      (incf p 7)
      (flet ((word ()
               (loop while (mx-ws-p (mx-ch line p)) do (incf p))
               (let ((s p))
                 (loop while (and (< p n) (not (mx-ws-p (char line p))) (< (- p s) 127)) do (incf p))
                 (and (> p s) (subseq line s p)))))
        (let* ((name (word)) (value (and name (word))))
          (and value (list name value)))))))

(defun mx-lines (root header)
  (split (file-string (format nil "~A/~A" root header)) (string #\Newline) :keep-empty t))

(defun mx-cut-index (name)
  "NAME(j) -> NAME: its index is in the value"
  (let ((k (position #\( name))) (if k (subseq name 0 k) name)))

(defun mx-emit-copyright (root header)
  "HEADER's name and its copyright line, as the header has it"
  (let ((c (loop for line in (mx-lines root header)
                 for k = (search "Copyright (c)" line)
                 when k return (string-right-trim '(#\Return) (subseq line k)))))
    (unless c (die "~A has no copyright line" header))
    (emit ";;;;   ~A: ~A~%" header c)))

(defun mx-read-class (root engine header)
  (let ((prefix nil) (method "") (field "") (fhi 0) (flo 0) (in-method nil) (in-field nil) (lineno 0) (cls nil))
    (dolist (line (mx-lines root header))
      (incf lineno)
      (let ((d (mx-define line)))
        (when d
          (let* ((name (mx-cut-index (first d))) (value (second d)) (hex (mx-parse-hex value)))
            (cond
              ;; the class's own number: "#define MAXWELL_B 0xB197", the first define that is a number
              ((and (not cls) hex (> hex #xFF) (<= hex #xFFFF) (not (prefixp "NV" name)))
               (setq cls hex prefix (format nil "NV~4,'0X_" hex))
               (emit "~%(define-mx-class :~A #x~4,'0X \"~A\" \"~A\"" engine hex name header))
              ((or (not cls) (not (prefixp prefix name))))
              (t
               (let* ((n (subseq name (length prefix))) (fl (length field)) (ml (length method))
                      (range (mx-parse-range value)))
                 (cond
                   ((and in-field hex (prefixp field n) (eql (mx-ch n fl) #\_)
                         (or (= (- fhi flo) 31) (< hex (ash 1 (1+ (- fhi flo))))))
                    (emit " (")
                    (mx-emit-name (subseq n (1+ fl)))
                    (emit " #x~X)" hex))
                   (range
                    (unless (and in-method (prefixp method n) (eql (mx-ch n ml) #\_))
                      (die "~A:~D: the field ~A has no method" header lineno name))
                    (emit (if in-field ")~%    (" "("))
                    (mx-emit-name (subseq n (1+ ml)))
                    (emit " ~D ~D" (first range) (second range))
                    (setq field n fhi (first range) flo (second range) in-field t))
                   (t
                    (let* ((arr (and (not hex) (mx-parse-array value)))
                           (base (or hex (first arr)))
                           (strides (and arr (second arr))))
                      (unless base (die "~A:~D: ~A is neither a method, a field nor a value" header lineno name))
                      (unless (zerop (mod base 4)) (die "~A:~D: the method ~A is not at a multiple of 4" header lineno name))
                      (when in-method (emit (if in-field ")))" "))")))
                      (emit "~%  (")
                      (mx-emit-name n)
                      (emit " #x~X (" (floor base 4))
                      (loop for s in strides for k from 0
                            do (unless (zerop (mod s 4)) (die "~A:~D: a stride of ~A is not a multiple of 4" header lineno name))
                               (emit "~A~D" (if (plusp k) " " "") (floor s 4)))
                      (emit ") (")
                      (setq method n field "" in-method t in-field nil)))))))))))
    (unless cls (die "~A names no class" header))
    (when in-method (emit (if in-field ")))" "))")))
    (emit-line ")")))

;;; ---- the formats

(defparameter *mx-blocks*
  ;; The block-compressed formats: a block's texels across and down, and its bits. The headers name these formats
  ;; but not their blocks; the blocks are the Vulkan registry's for the same codecs ([VKXML] <format> blockSize and
  ;; blockExtent: BC1 to BC7, ETC2, EAC, ASTC)
  '(("DXT1" 4 4 64) ("DXT23" 4 4 128) ("DXT45" 4 4 128) ("DXN1" 4 4 64) ("DXN2" 4 4 128) ("BC6H_SF16" 4 4 128)
    ("BC6H_UF16" 4 4 128) ("BC7U" 4 4 128) ("ETC2_RGB" 4 4 64) ("ETC2_RGB_PTA" 4 4 64) ("ETC2_RGBA" 4 4 128)
    ("EAC" 4 4 64) ("EACX2" 4 4 128)))

(defun mx-format-block (name)
  "a format's block (W H BITS) from its name, or NIL: a compressed one from *MX-BLOCKS*, ASTC_2D_WxH a block of W by
   H texels in 128 bits, any other the sum of the widths in its name (each letter group followed by digits:
   RF32_GF32 is 64 bits, A2B10G10R10 is 32), up to the \"__\" that names a coverage format's other part; a name that
   has a colour component twice (G8B8G8R8, the 4:2:2 formats) is a block of 2 texels across"
  (let ((b (assoc name *mx-blocks* :test #'string=)))
    (when b (return-from mx-format-block (rest b))))
  (when (prefixp "ASTC_2D_" name)
    (multiple-value-bind (w e) (mx-strtoul name 8 10)
      (when (and (> e 8) (eql (mx-ch name e) #\X))
        (multiple-value-bind (h e2) (mx-strtoul name (1+ e) 10)
          (when (> e2 (1+ e)) (return-from mx-format-block (list w h 128)))))))
  (let ((p 0) (n (length name)) (seen nil) (twice nil) (bits 0))
    (loop while (and (< p n) (not (and (char= (char name p) #\_) (eql (mx-ch name (1+ p)) #\_))))
          do (let ((start p))
               (if (not (upper-case-p (char name p)))
                   (incf p)
                   (progn
                     (loop while (and (< p n) (upper-case-p (char name p))) do (incf p))
                     (when (mx-digit-p (mx-ch name p))
                       (when (find (char name start) "RGB")
                         (when (member (char name start) seen) (setq twice t))
                         (push (char name start) seen))
                       (multiple-value-bind (x e) (mx-strtoul name p 10)
                         (incf bits x)
                         (setq p e)))))))
    (and (plusp bits) (list (if twice 2 1) 1 bits))))

(defun mx-split-spec (spec)
  "HEADER:PREFIX -> (HEADER PREFIX)"
  (let ((colon (or (position #\: spec) (die "bad table ~A" spec))))
    (list (subseq spec 0 colon) (subseq spec (1+ colon)))))

(defun mx-read-formats (root kind spec)
  (destructuring-bind (header prefix) (mx-split-spec spec)
    (let ((lineno 0) (n 0))
      (emit "~%(define-mx-formats :~A \"~A\" \"~A\"" kind header prefix)
      (dolist (line (mx-lines root header))
        (incf lineno)
        (let ((d (mx-define line)))
          (when (and d (prefixp prefix (first d)))
            (let ((code (mx-parse-hex (second d)))
                  (f (subseq (first d) (length prefix))))
              ;; not the field itself (6:0, MW(6:0)), the field's width marker or a target's "none"
              (when (and code (string/= f "CS_BITFIELD_SIZE") (string/= f "DISABLED"))
                (let ((b (or (mx-format-block f)
                             (die "~A:~D: the format ~A has no size in its name and is not in the block table"
                                  header lineno (first d)))))
                  (emit "~%  (")
                  (mx-emit-name f)
                  (emit " #x~2,'0X ~D ~D ~D)" code (first b) (second b) (third b))
                  (incf n)))))))
      (when (zerop n) (die "~A has no ~A formats" header prefix))
      (emit-line ")"))))

;;; ---- the launch descriptor, the texture header and sampler, the shader program header

(defun mx-read-fields (root form engine spec words)
  "the fields of PREFIX in HEADER as (FORM ENGINE ...). With WORDS, a name of the form PREFIX<W>_<FIELD> with HI:LO
   is bits HI:LO of word W (the sampler's TEXSAMP0_ADDRESS_U)"
  (destructuring-bind (header prefix) (mx-split-spec spec)
    (let ((field "") (fhi 0) (flo 0) (in-field nil) (lineno 0) (n 0))
      (emit "~%(~A :~A \"~A\" \"~A\"" form engine header prefix)
      (dolist (line (mx-lines root header))
        (incf lineno)
        (let ((d (mx-define line)))
          (when (and d (prefixp prefix (first d)))
            (let* ((name (mx-cut-index (first d)))
                   (value (second d))
                   (nm (subseq name (length prefix)))
                   (fl (length field))
                   (word 0)
                   (hex (mx-parse-hex value)))
              (when words
                (unless (and (mx-digit-p (mx-ch nm 0)) (eql (mx-ch nm 1) #\_)) (die "~A:~D: ~A has no word" header lineno name))
                (setq word (digit-char-p (char nm 0)) nm (subseq nm 2)))
              (if (and in-field hex (prefixp field nm) (eql (mx-ch nm fl) #\_)
                       (or (= (- fhi flo) 31) (< hex (ash 1 (1+ (- fhi flo))))))
                  (progn
                    (emit " (")
                    (mx-emit-name (subseq nm (1+ fl)))
                    (emit " #x~X)" hex))
                  (let ((r (if words
                               (let ((x (mx-parse-range value)))
                                 (and x (list (+ (first x) (* 32 word)) (+ (second x) (* 32 word)) 0)))
                               (mx-parse-mw value))))
                    (unless r (die "~A:~D: ~A is neither a field nor a value" header lineno name))
                    (destructuring-bind (hi lo stride) r
                      (when (or (/= (floor hi 32) (floor lo 32)) (> (- hi lo) 31))
                        (die "~A:~D: the field ~A is not in one word" header lineno name))
                      (when in-field (emit ")"))
                      (emit "~%  (")
                      (mx-emit-name nm)
                      (emit " ~D ~D (" hi lo)
                      (when (plusp stride) (emit "~D" stride))
                      (emit ")")
                      (setq field nm fhi hi flo lo in-field t)
                      (incf n))))))))
      (when (zerop n) (die "~A has no ~A fields" header prefix))
      (emit-line "))"))))

;;; ---- the GMMU's entries
;;; a function: (name arg expr), the name without "gmmu_", ARG true for (u32 v)

(defun mx-read-gfuncs (root header)
  "the header's \"static inline u32 NAME(ARGS) { return EXPR; }\" functions, in order"
  (let ((out nil) (g nil) (key "static inline u32 gmmu_"))
    (dolist (line (mx-lines root header))
      (cond ((prefixp key line)
             (let ((open (or (position #\( line) (die "~A: a function the generator cannot read: ~A" header line))))
               (setq g (list (subseq line (length key) open) (and (search "u32 v" line :start2 open) t) ""))
               (push g out)))
            ((and g (search "return " line))
             (let* ((p (+ (search "return " line) 7))
                    (end (or (position #\; line :start p) (die "~A: ~A has no ';'" header (first g)))))
               (setf (third g) (subseq line p end))
               (setq g nil)))))
    (unless out (die "~A has no gmmu_ functions" header))
    (coerce (nreverse out) 'simple-vector)))

(defun mx-parse-const (e)
  "\"0x1fU\", \"17U\": the value, or NIL"
  (multiple-value-bind (v end) (mx-strtoul e 0 0)
    (when (= end 0) (return-from mx-parse-const nil))
    (when (member (mx-ch e end) '(#\U #\u)) (incf end))
    (and (= end (length e)) v)))

(defun mx-parse-mask-shift (e)
  "\"(v & 0xffU) << 4U\": (MASK SHIFT), or NIL"
  (when (prefixp "(v & " e)
    (multiple-value-bind (mask p) (mx-strtoul e 5 0)
      (when (eql (mx-ch e p) #\U) (incf p))
      (when (and (<= (+ p 5) (length e)) (string= ") << " e :start2 p :end2 (+ p 5)))
        (multiple-value-bind (shift q) (mx-strtoul e (+ p 5) 0)
          (when (eql (mx-ch e q) #\U) (incf q))
          (and (= q (length e)) (list mask shift)))))))

(defun mx-suffixp (suffix s)
  (and (>= (length s) (length suffix)) (string= suffix s :start2 (- (length s) (length suffix)))))

(defun mx-emit-gmmu-entry (fs chip entry)
  "the fields of one entry, ENTRY \"pde\" or \"pte\", as (defptentry CHIP-ENTRY ...)"
  (let ((prefix (format nil "~A_" entry)))
    (emit "~%(defptentry ~A-~A" chip entry)
    (loop for g across fs
          do (let ((n (first g)))
               (when (and (prefixp prefix n) (>= (length n) 2) (mx-suffixp "_w" n))
                 (let* ((field (subseq n (length prefix) (- (length n) 2)))
                        (word (mx-parse-const (third g)))
                        (pl (+ (length prefix) (length field)))
                        (mask 0) (shift 0) (ored 0) (width 0) (has-f nil) (has-s nil) (lo 0) (hi 0))
                   (unless (and word (<= word 1)) (die "~A: the word of ~A is not 0 or 1" entry field))
                   (flet ((of-field (m) (and (prefixp prefix m) (prefixp field (subseq m (length prefix)))
                                             (eql (mx-ch m pl) #\_))))
                     (block one
                       (when (and (> (length field) 4) (mx-suffixp "_vid" field))
                         (emit "~%  ;; ")
                         (mx-emit-name field)
                         (emit ": dropped, video memory's address (the T210 has none; it lies over the _sys address)")
                         (return-from one))
                       ;; its bits
                       (loop for h across fs
                             do (let ((m (first h)))
                                  (when (of-field m)
                                    (let ((rest (subseq m pl)))
                                      (cond ((and (string= rest "_f") (second h))
                                             (let ((ms (or (mx-parse-mask-shift (third h))
                                                           (die "~A: ~A's _f(v) is not (v & M) << S" entry field))))
                                               (setq mask (first ms) shift (second ms) has-f t)))
                                            ((string= rest "_s")
                                             (setq width (or (mx-parse-const (third h)) (die "~A: ~A's _s" entry field))
                                                   has-s t))
                                            ((and (> (length rest) 2) (mx-suffixp "_f" m) (not (second h)))
                                             (setq ored (logior ored (or (mx-parse-const (third h))
                                                                         (die "~A: a value of ~A" entry field))))))))))
                       (cond (has-f
                              (let ((w 0))
                                (loop while (logbitp w mask) do (incf w))
                                (unless (zerop (ash mask (- w))) (die "~A: the mask of ~A has a hole" entry field))
                                (setq lo shift hi (+ shift w -1))))
                             ((plusp ored)
                              (setq lo (1- (integer-length (logand ored (- ored))))
                                    hi (if has-s (+ lo width -1) (1- (integer-length ored)))))
                             (t
                              (emit "~%  ;; ")
                              (mx-emit-name field)
                              (emit " (word ~D): not placed: the header gives it no mask, and its values are all 0" word)
                              (return-from one)))
                       (when (and has-s (/= (1+ (- hi lo)) width))
                         (die "~A: ~A's _s ~D and its bits ~D:~D differ" entry field width hi lo))
                       (emit "~%  (")
                       (mx-emit-name field)
                       (emit " ~D ~D" (+ (* word 32) hi) (+ (* word 32) lo))
                       ;; its values: VALUE_f in place, VALUE_v as numbers
                       (let ((nv 0))
                         (loop for h across fs
                               do (let* ((m (first h)) (ml (length m)))
                                    (when (and (not (second h)) (of-field m) (>= ml (+ pl 3))
                                               (or (mx-suffixp "_f" m) (mx-suffixp "_v" m))
                                               ;; not a value of a longer field (vol_small is not a value of vol)
                                               (notany (lambda (o)
                                                         (let* ((o (first o)) (ol (length o)))
                                                           (and (> ol 2) (mx-suffixp "_w" o) (> (- ol 2) pl)
                                                                (prefixp (subseq o 0 (- ol 2)) m)
                                                                (eql (mx-ch m (- ol 2)) #\_))))
                                                       fs))
                                      (let ((value (subseq m (1+ pl) (- ml 2)))
                                            (v (mx-parse-const (third h))))
                                        (unless v (die "~A: the value ~A of ~A" entry value field))
                                        (when (mx-suffixp "_f" m) (setq v (ash v (- lo))))
                                        (emit (if (plusp nv) " (:" " :values ((:"))
                                        (incf nv)
                                        (mx-emit-name value)
                                        (emit " ~D)" v)))))
                         (when (plusp nv) (emit ")")))
                       (emit ")")))))))
    (emit-line ")")))

(defun mx-read-gmmu (root chip header)
  (let ((fs (mx-read-gfuncs root header)))
    (mx-emit-gmmu-entry fs chip "pde")
    (mx-emit-gmmu-entry fs chip "pte")
    ;; the functions of no field: constants
    (loop for g across fs
          do (let* ((n (first g)) (nl (length n)))
               (when (and (not (second g)) (>= nl 3) (mx-suffixp "_v" n)
                          (or (search "address_shift" n) (search "__size" n)))
                 (let ((v (or (mx-parse-const (third g)) (die "the constant ~A" n))))
                   (emit "(defconstant +~A-" chip)
                   (mx-emit-name (with-output-to-string (s)
                                   (loop for k from 0 below (- nl 2)
                                         do (unless (and (char= (char n k) #\_) (char= (char n (1+ k)) #\_))
                                              (write-char (char n k) s)))))
                   (emit "+ ~D)~%" v)))))))

;;; ---- the file

(defun mx-licence ()
  (dolist (l '("whose licence is MIT:"
               "  Permission is hereby granted, free of charge, to any person obtaining a copy of this software and"
               "  associated documentation files (the \"Software\"), to deal in the Software without restriction,"
               "  including without limitation the rights to use, copy, modify, merge, publish, distribute,"
               "  sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is"
               "  furnished to do so, subject to the following conditions:"
               "  The above copyright notice and this permission notice shall be included in all copies or"
               "  substantial portions of the Software."
               "  THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT"
               "  NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND"
               "  NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES"
               "  OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN"
               "  CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE."
               ""))
    (emit-line (if (string= l "") ";;;;" (format nil ";;;; ~A" l)))))

(defun mx ()
  (let* ((part (need-setting "part"))
         (root (need-setting "root"))
         (version (need-setting "version"))
         (model (setting "model"))
         (specs (split (need-setting "specs") ","))
         (base (and model (need-setting "name")))
         (test (and model (format nil "maxwell_~A_regen" (subseq base 0 (max 0 (- (length base) 5))))))
         (by "generated by tools/isagen (mx.lisp): do not edit."))
    (unless (member part '("methods" "formats" "qmd" "tex" "sph" "gmmu") :test #'string=)
      (die "part ~A is not methods, formats, qmd, tex, sph or gmmu" part))
    (when (and model (not (member part '("methods" "qmd") :test #'string=)))
      (die "model goes with the class tables or the QMD only"))
    (when (and model (or (< (length base) 6) (> (length base) 40) (not (mx-suffixp ".lisp" base))))
      (die "model writes NAME.lisp, not ~A" base))
    (when (null specs) (die "no specs"))
    (cond ((and model (string= part "qmd"))
           (emit ";;;; ~A - the ~A GPU's compute class's launch descriptor, ~A~%" base model by))
          (model (emit ";;;; ~A - the ~A GPU's classes' methods, ~A~%" base model by))
          (t (emit ";;;; ~A~A~%"
                   (cdr (assoc part '(("sph" . "sph.lisp - the Maxwell shader program header's fields, ")
                                      ("gmmu" . "gmmu.lisp - the GM20B GMMU's page directory and page table entries, ")
                                      ("tex" . "tex.lisp - the Maxwell texture header's and sampler's fields, ")
                                      ("qmd" . "qmd.lisp - the Maxwell compute class's launch descriptor, ")
                                      ("formats" . "formats.lisp - the Maxwell GPU's formats and their blocks, ")
                                      ("methods" . "methods.lisp - the Maxwell classes' methods, "))
                               :test #'string=))
                   by)))
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (if (string= part "gmmu")
        (emit ";;;; From NVIDIA's nvgpu ([NVGPU]), commit ~A, whose file's copyright line is:~%" version)
        (emit ";;;; From NVIDIA's open-gpu-doc ([OPENGPUDOC]), commit ~A, whose files' copyright lines are:~%" version))
    (let ((seen nil) (colon (member part '("formats" "qmd" "tex" "sph") :test #'string=)))
      (dolist (spec specs)
        (let* ((h (subseq spec (1+ (or (position #\= spec) (die "bad spec ~A" spec)))))
               (header (if (and colon (position #\: h)) (subseq h 0 (position #\: h)) h)))
          (unless (some (lambda (o) (prefixp header o)) seen)
            (mx-emit-copyright root header))
          (push h seen))))
    (mx-licence)
    (flet ((made (test) (emit ";;;; Made again with the target maxwell_gen (XSPE_REGEN); the test ~A checks this file" test)))
      (cond ((string= part "sph")
             (made "maxwell_sph_regen") (emit-line "")
             (emit-line ";;;; against a fresh run. src/isa/sm53/sph.lisp reads the forms: (define-mx-sph KIND HEADER PREFIX")
             (emit-line ";;;; (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of the header's words (bit 32 w + b is bit b of")
             (emit-line ";;;; word w), the stride in bits.")
             (emit-line))
            ((string= part "gmmu")
             (made "maxwell_gmmu_regen") (emit-line "")
             (emit-line ";;;; against a fresh run. src/dev/gpu/nvgpu/mmu.lisp gives the fields their classes (src/core/pt.lisp):")
             (emit-line ";;;; (defptentry ENTRY (FIELD HI LO [:values ((:VALUE N)...)])...), bits of the 64-bit entry, LSB-0.")
             (emit-line))
            ((string= part "tex")
             (made "maxwell_tex_regen") (emit-line "")
             (emit-line ";;;; against a fresh run. src/isa/sm53/tic.lisp reads the forms: (define-mx-tex KIND HEADER PREFIX")
             (emit-line ";;;; (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of the descriptor's words (bit 32 w + b is bit b")
             (emit-line ";;;; of word w).")
             (emit-line))
            ((string= part "qmd")
             (made (or test "maxwell_qmd_regen")) (emit-line "")
             (emit-line ";;;; against a fresh run. src/isa/sm53/compute.lisp reads the forms: (define-mx-qmd ENGINE HEADER")
             (emit-line ";;;; PREFIX (FIELD HI LO (STRIDE...) (VALUE N)...)...): bits of its words, the stride in bits.")
             (emit-line))
            ((string= part "formats")
             (emit-line ";;;; The blocks of the compressed formats are the Vulkan registry's for the same codecs ([VKXML]).")
             (emit-line ";;;;")
             (made "maxwell_formats_regen") (emit-line "")
             (emit-line ";;;; against a fresh run. src/dev/gpu/nvgpu/format.lisp reads the forms: (define-mx-formats KIND HEADER")
             (emit-line ";;;; PREFIX (FORMAT CODE WIDTH HEIGHT BITS)...): a block of WIDTH by HEIGHT texels in BITS bits.")
             (emit-line))
            (t
             (made (or test "maxwell_regen")) (emit-line " against a")
             (emit-line ";;;; fresh run. src/isa/sm53/defmx.lisp reads the forms: (define-mx-class ENGINE CLASS NAME HEADER")
             (emit-line ";;;; (METHOD INDEX (STRIDE...) ((FIELD HI LO (VALUE N)...)...))...), indices and strides in methods.")
             (emit-line))))
    (emit-line (if (or (string= part "gmmu") (string= part "formats")) "(in-package :dev.gpu.nvgpu)" "(in-package :isa.sm53)"))
    (dolist (spec specs)
      (let* ((eq (position #\= spec))
             (engine (subseq spec 0 eq))
             (rest (subseq spec (1+ eq))))
        (when (or (zerop (length engine)) (>= (length engine) 32)) (die "bad class ~A" spec))
        (cond ((string= part "sph") (mx-read-fields root "define-mx-sph" engine rest nil))
              ((string= part "gmmu") (mx-read-gmmu root engine rest))
              ((string= part "tex") (mx-read-fields root "define-mx-tex" engine rest (prefixp "tsc" engine)))
              ((string= part "qmd") (mx-read-fields root "define-mx-qmd" engine rest nil))
              ((string= part "formats") (mx-read-formats root engine rest))
              (t (mx-read-class root engine rest)))))))

(mx)
