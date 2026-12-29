;;;; syntax.lisp - the vocabulary of the media formats' descriptions: bitstream syntax as data.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/media.md, "Format descriptions". Each covered codec's bitstream (its packetisation, headers, parameter
;;;; sets and tables) is described here as the specifications write their syntax tables, as data: no decoder is
;;;; written by hand. A build-time generator derives what a build needs from them (tools/isagen/mfmt.lisp: C
;;;; parsers, checked against FFmpeg by tests/media/fmt.c); later the solver derives decoders and encoders from
;;;; the same descriptions (docs/media.md, "Deriving codecs"). Not loaded in the kit: only the generators load
;;;; them, after src/lib/package.lisp.
;;;;
;;;; A syntax (DEFMEDIASYNTAX NAME (PROPS...) ITEMS...) is read in order, as a spec's syntax table is:
;;;;   (FIELD TYPE &key :equal :min :max :doc :local)   a syntax element. TYPE:
;;;;       (u N)    N bits, most significant first, unsigned (the specs' u(n), f(n), bslbf, uimsbf; N <= 32)
;;;;       (ul N)   N bits as N/8 bytes, least significant first (a RIFF file's words), byte-aligned
;;;;       (ue)     Exp-Golomb, unsigned ([H264] 9.1: leading zero bits Z, a 1, Z bits; 2^Z - 1 + those)
;;;;       (se)     Exp-Golomb, signed ([H264] 9.1.1: codeNum k as (-1)^(k+1) Ceil(k / 2))
;;;;       (leb128) unsigned LEB128 ([AV1] 4.10.5: up to 8 bytes, value <= 2^32 - 1)
;;;;       (uvlc)   unsigned variable-length code ([AV1] 4.10.3)
;;;;       (ns N)   non-symmetric unsigned integer in [0, N - 1] ([AV1] 4.10.7)
;;;;       (su N)   signed two's-complement N-bit integer ([AV1] 4.10.6; N <= 32)
;;;;     :equal V the value it must have (a marker, a reserved field); :min/:max its range; :local not kept
;;;;   (:when EXPR ITEMS...)              the items when EXPR is not 0
;;;;   (:repeat (VAR COUNT :max M) ITEMS...)  the items COUNT times, VAR from 0; M bounds COUNT (the arrays)
;;;;   (:while EXPR ITEMS...)             the items while EXPR is not 0
;;;;   (:let VAR EXPR [:keep t])          a value derived from the fields (kept in the result with :keep)
;;;;   (:set VAR EXPR)                    a :let's variable changed
;;;;   (:sub NAME ARGS...)                another syntax, its :params bound to ARGS
;;;;   (:align)                           to the next byte
;;;;   (:check EXPR)                      the stream is refused unless EXPR is not 0
;;;; Expressions: integers, the fields and variables read so far, (+ - * floor mod logand logior ash), (= /= < <=
;;;; > >=), (and or not), (if C A B), (member X V...), (:table NAME I...), (:ceil-log2 X), (:bit-pos) (the bits
;;;; read so far), (:bits-left) (the bits the syntax's
;;;; buffer has left), (:more-rbsp-data) ([H264] 7.2 more_rbsp_data()). A field inside one :repeat is kept as
;;;; an array; deeper ones, and a :sub's, are read and not kept.
;;;; PROPS: :spec (the clause it transcribes), :params (VAR...), :root t (a parser of its own in the output),
;;;; :layer (:rbsp, the escaped payload of [H264] 7.4.1's NAL unit, or :bytes).
;;;;
;;;; (DEFMEDIATABLE NAME :spec S :dims (D...) :values (...)): a table of a spec's, row-major.
;;;; (DEFMEDIAFRAMING NAME PROPS): how a stream is cut into units: :start-code (Annex B), :sync (a frame
;;;; header's sync word and the length its fields give), :markers (JPEG's segments).

(in-package :lib)

(defvar *media-syntaxes* nil "((name props . items) ...), in the order defined")
(defvar *media-tables* nil "((name . plist) ...)")
(defvar *media-framings* nil "((name . plist) ...)")

(defmacro defmediasyntax (name props &rest items)
  `(progn (setq *media-syntaxes*
                (append (remove ',name *media-syntaxes* :key #'car) (list (list* ',name ',props ',items))))
          ',name))

(defmacro defmediatable (name &rest props)
  `(progn (setq *media-tables* (append (remove ',name *media-tables* :key #'car) (list (cons ',name ',props))))
          ',name))

(defmacro defmediaframing (name &rest props)
  `(progn (setq *media-framings* (append (remove ',name *media-framings* :key #'car) (list (cons ',name ',props))))
          ',name))

(defun media-syntax (name)
  (or (assoc name *media-syntaxes*) (error "no media syntax ~A (defmediasyntax)" name)))

(defun media-table (name)
  (or (cdr (assoc name *media-tables*)) (error "no media table ~A (defmediatable)" name)))
