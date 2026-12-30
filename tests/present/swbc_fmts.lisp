;;;; swbc_fmts.lisp - test texture format registrations for BC4, BC5 and BC7 in present_sw_bc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt swbc-bc4       (:code #x1F004 :usage (:texture) :codec "BC4"       :block (4 4 8)  :channels (r 0 0 1)))
(deftexfmt swbc-bc4-snorm (:code #x1F005 :usage (:texture) :codec "BC4_SNORM" :block (4 4 8)  :channels (r 0 0 1)))
(deftexfmt swbc-bc5       (:code #x1F006 :usage (:texture) :codec "BC5"       :block (4 4 16) :channels (r g 0 1)))
(deftexfmt swbc-bc5-snorm (:code #x1F007 :usage (:texture) :codec "BC5_SNORM" :block (4 4 16) :channels (r g 0 1)))
(deftexfmt swbc-bc7       (:code #x1F008 :usage (:texture) :codec "BC7"       :block (4 4 16)))
