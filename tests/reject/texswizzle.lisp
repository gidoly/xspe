;; SPDX-License-Identifier: GPL-3.0-or-later
;; a host format with a field outside R G B A D S: texfmt-swizzle names the field and the format
(in-package :core)
(deftexfmt reject-guest (:code #x1FF90 :usage (:texture) :props (:endian :little)) (8 (r 8 unorm)))
(deftexfmt reject-host (:code #x1FF91 :usage (:texture) :host t) (8 (x 8 unorm)))
(defmacro check-bad ()
  (let* ((g (texfmt-find 'reject-guest))
         (h (texfmt-find 'reject-host))
         (p (list :host h :transform :repack :assignment '((r . x)) :inexact 0)))
    `',(texfmt-swizzle g p)))
(define-entry main "main" () (check-bad) nil)
