;;;; tex.lisp - SM89 (Ada Lovelace) texture and surface instruction refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bound/bindless texture and surface header descriptor tables are not yet
;;;; modeled in SM89's guest state, so all texture/surface operations refuse
;;;; cleanly with :not-described (+exc-refused+) instead of raising :illegal.

(in-package :isa.sm89)

(defsm89 tex    (:doc "TEX (texture fetch)")             (raise :not-described))
(defsm89 tex-b  (:doc "TEX.B (texture fetch, bound)")    (raise :not-described))
(defsm89 tex-u  (:doc "TEX (uniform handle)")            (raise :not-described))
(defsm89 tld    (:doc "TLD (texel load)")                (raise :not-described))
(defsm89 tld-u  (:doc "TLD (uniform handle)")            (raise :not-described))
(defsm89 tld4   (:doc "TLD4 (gather4)")                 (raise :not-described))
(defsm89 tld4-b (:doc "TLD4.B (gather4, bound)")         (raise :not-described))
(defsm89 tld4-u (:doc "TLD4 (uniform handle)")           (raise :not-described))
(defsm89 tmml   (:doc "TMML (mipmap level query)")       (raise :not-described))
(defsm89 txd    (:doc "TXD (texture fetch, gradients)")  (raise :not-described))
(defsm89 txd-u  (:doc "TXD (uniform handle)")            (raise :not-described))
(defsm89 txq    (:doc "TXQ (texture query)")             (raise :not-described))
(defsm89 txq-b  (:doc "TXQ.B (texture query, bound)")    (raise :not-described))
(defsm89 txq-u  (:doc "TXQ (uniform handle)")            (raise :not-described))
(defsm89 suld-p (:doc "SULD.P (surface load)")           (raise :not-described))
(defsm89 sust-p (:doc "SUST.P (surface store)")          (raise :not-described))
(defsm89 sured  (:doc "SURED (surface reduction)")       (raise :not-described))
(defsm89 suatom (:doc "SUATOM (surface atomic)")         (raise :not-described))
