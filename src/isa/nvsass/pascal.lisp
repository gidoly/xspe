;;;; pascal.lisp - what Pascal (SM60, SM61) adds to Maxwell's instructions (sm53-*.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Pascal's shader words are Maxwell's: 64 bits, three to a scheduling word, each form at the same place
;;;; (nvsass_sm60_sidl and nvsass_sm61_sidl compare SM53's encodings with NVIDIA's tables for the two, gen/sidl-sm6*.lisp).
;;;; So sm60 and sm61 are models of SM53's files, and this one, loaded after their encodings and before their
;;;; semantics, holds what is new: SM61's integer dot product, and two encodings with the fields that a card needs
;;;; written and that SM53's leave unnamed.

(in-package :isa.nvsass)

;;; NVIDIA's table names the byte mask of MOV32I (12-15) and, above BAR's mode, the rest of a predicate that is PT
;;; (39-41). An assembled kernel has to have them; the operations are SM53's. (NOP's condition: sm53-flow.lisp.)
(defsm53enc mov32i "000000010000 imm32:32 pred-not:1 pred:3 mask:4 .... rd:8" :sail "execute_MOV32I" :form 0)
(defsm53enc bar "1111000010101... pd:3 count-imm:1 bar-imm:1 b42:1 pa:3 .. rop:2 . bop-hi:1 bop-lo:1 count:12 pred-not:1 pred:3 ra:8 rd:8"
  :sail "execute_BAR" :form 0)

(nvsass-model-case
 (:sm61
  (defsm53enc idp-r "0101001111111 mode-hi:1 a-signed:1 mode-lo:1 b-signed:1 rc:8 ........... rb:8 pred-not:1 pred:3 ra:8 rd:8")
  (defsm53enc idp-c "0101001111011 mode-hi:1 a-signed:1 mode-lo:1 b-signed:1 rc:8 cbuf-bank:5 cbuf-offset:14 pred-not:1 pred:3 ra:8 rd:8")

  ;; IDP.4A (mode 0): the four byte products of Ra and Rb, added to Rc. IDP.2A (2 .H0, 3 .H1): Ra's two halves by
  ;; two bytes of Rb, its low or its high ones. A signed Ra or Rb reads its bytes (and halves) signed. .4A on a
  ;; GTX 1050 (nvrm_sm61_hw). HYPOTHESIS: .2A, from the names of NVIDIA's table; mode 1 is not described
  (defmacro idp-term (a a-width b b-pos)
    `(* (if (= a-signed 1) (sext ,a-width ,a) ,a)
        (if (= b-signed 1) (sext 8 (bit-field ,b ,b-pos 8)) (bit-field ,b ,b-pos 8))))

  (defmacro idp-body (b-form)
    `(let ((a (reg gpr ra)) (b ,b-form) (mode (logior (ash mode-hi 1) mode-lo)))
       (if (= mode 1)
           (raise :not-described)
           (set-reg gpr rd
                    (wrap 32 (+ (reg gpr rc)
                                (if (= mode 0)
                                    (+ (idp-term (bit-field a 0 8) 8 b 0) (idp-term (bit-field a 8 8) 8 b 8)
                                       (idp-term (bit-field a 16 8) 8 b 16) (idp-term (bit-field a 24 8) 8 b 24))
                                    (let ((h (if (= mode 3) 16 0)))
                                      (+ (idp-term (bit-field a 0 16) 16 b h)
                                         (idp-term (bit-field a 16 16) 16 b (+ h 8)))))))))))

  (defsm53 idp-r (:doc "IDP_R: an integer dot product") (idp-body (b-reg)))
  (defsm53 idp-c (:doc "IDP_C: an integer dot product") (idp-body (b-cbuf)))))
