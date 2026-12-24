;;;; fenv.lisp - <fenv.h> ([C23] 7.6) of an environment with no exception flags and one rounding direction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The arithmetic xcc targets rounds to nearest, ties to even, and keeps no exception flags. ISO C defines a
;;;; flag's macro only where the flag is supported, so <fenv.h> defines none, FE_ALL_EXCEPT is 0 and of the
;;;; rounding directions it defines FE_TONEAREST (0) alone. A request for anything else fails, as the clauses say.
;;;; The types of an environment, a mode and saved flags are one byte that is always 0.

(in-package :libc)

(defmacro fe-excepts (name)
  "a function of a set of exceptions: it succeeds for the empty set, the only one there is"
  `(deflibc ,name ((excepts :int)) :int (:clause "7.6.4")
     (when (= excepts 0) (ret 0))
     (ret 1)))

(fe-excepts "feclearexcept")
(fe-excepts "feraiseexcept")
(fe-excepts "fesetexcept")

(deflibc "fegetexceptflag" ((flagp :obj) (excepts :int)) :int (:clause "7.6.4.2")
  (set-uc flagp 0 0)
  (when (= excepts 0) (ret 0))
  (ret 1))

(deflibc "fesetexceptflag" ((flagp :obj) (excepts :int)) :int (:clause "7.6.4.5")
  (when (= excepts 0) (ret 0))
  (ret 1))

(deflibc "fetestexceptflag" ((flagp :obj) (excepts :int)) :int (:clause "7.6.4.6")
  (ret 0))

(deflibc "fetestexcept" ((excepts :int)) :int (:clause "7.6.4.7")
  (ret 0))

(deflibc "fegetround" () :int (:clause "7.6.5.3")
  (ret 0))

(deflibc "fesetround" ((round :int)) :int (:clause "7.6.5.6")
  (when (= round 0) (ret 0))
  (ret 1))

(defmacro fe-save (name clause)
  `(deflibc ,name ((to :obj)) :int (:clause ,clause)
     (set-uc to 0 0)
     (ret 0)))

(defmacro fe-restore (name clause)
  `(deflibc ,name ((from :obj)) :int (:clause ,clause)
     (ret 0)))

(fe-save "fegetmode" "7.6.5.1")
(fe-save "fegetenv" "7.6.6.1")
(fe-save "feholdexcept" "7.6.6.2")
(fe-restore "fesetmode" "7.6.5.5")
(fe-restore "fesetenv" "7.6.6.3")
(fe-restore "feupdateenv" "7.6.6.4")
