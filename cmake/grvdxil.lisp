;;;; grvdxil.lisp - print grv's plans and fusions on DXIL's forms (src/isel/grvrules.lisp; cmake/isplans.cmake runs it).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)
(grv-dump-host-plans :dxil (isel-host :dxil-grv) 'define-grvdxil-plans)
