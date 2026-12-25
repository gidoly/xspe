;;;; compare.lisp - <compare>: the comparison categories, their concepts and the comparison algorithms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Written from memory of [N4950], then checked against its LaTeX source (tag n4950): the categories' members,
;;;; the concepts, the traits, the six customisation points' steps and the clauses; compare_three_way against
;;;; [comparisons.three.way]. Not checked: the semantic requirements;
;;;; that each customisation point's noexcept and constexpr follow "expression-equivalent" in each step.

(in-package :libcxx)

(defcxx "compare" (:clause "[cmp]" :uses ("type_traits" "concepts"))
  (:namespace "std"
    ;; what a comparison with the literal 0 converts it to
    (:class "__zero" (:clause "[cmp.categories.pre]" :key :struct)
      (:ctor ((literal (:ptr "__zero"))) (:consteval t :noexcept t) (progn)))
    (:class "partial_ordering" (:clause "[cmp.partialord]")
      (:private
       ;; less -1, equal 0, greater 1, unordered 2
       (:field "value_" :signed-char)
       (:ctor ((v :int)) (:explicit t :constexpr t :noexcept t) (:init ("value_" (cast :signed-char v)))))
      (:public
       (:variable "less" "partial_ordering" (:static t :constexpr t :inline t) (make "partial_ordering" -1))
       (:variable "equivalent" "partial_ordering" (:static t :constexpr t :inline t) (make "partial_ordering" 0))
       (:variable "greater" "partial_ordering" (:static t :constexpr t :inline t) (make "partial_ordering" 1))
       (:variable "unordered" "partial_ordering" (:static t :constexpr t :inline t) (make "partial_ordering" 2))
       (:friend (:function "operator==" ((v "partial_ordering") (w "partial_ordering")) :bool
           (:constexpr t :noexcept t :defaulted t)))
       (:friend (:function "operator==" ((v "partial_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 0))))
       (:friend (:function "operator<" ((v "partial_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<" ((z "__zero") (v "partial_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((v "partial_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((z "__zero") (v "partial_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<=" ((v "partial_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=" ((z "__zero") (v "partial_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((v "partial_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((z "__zero") (v "partial_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=>" ((v "partial_ordering") (z "__zero")) "partial_ordering"
           (:constexpr t :noexcept t)
                  (ret v)))
       (:friend (:function "operator<=>" ((z "__zero") (v "partial_ordering")) "partial_ordering"
           (:constexpr t :noexcept t)
                  (ret (if (= (field v "value_") -1) "partial_ordering::greater"
                      (if (= (field v "value_") 1) "partial_ordering::less" v)))))))
    (:class "weak_ordering" (:clause "[cmp.weakord]")
      (:private
       ;; less -1, equal 0, greater 1, unordered 2
       (:field "value_" :signed-char)
       (:ctor ((v :int)) (:explicit t :constexpr t :noexcept t) (:init ("value_" (cast :signed-char v)))))
      (:public
       (:variable "less" "weak_ordering" (:static t :constexpr t :inline t) (make "weak_ordering" -1))
       (:variable "equivalent" "weak_ordering" (:static t :constexpr t :inline t) (make "weak_ordering" 0))
       (:variable "greater" "weak_ordering" (:static t :constexpr t :inline t) (make "weak_ordering" 1))
       (:method "operator partial_ordering" () "partial_ordering" (:constexpr t :const t :noexcept t)
         (ret (if (= (@ "value_") -1) "partial_ordering::less"
             (if (= (@ "value_") 1) "partial_ordering::greater" "partial_ordering::equivalent"))))
       (:friend (:function "operator==" ((v "weak_ordering") (w "weak_ordering")) :bool
           (:constexpr t :noexcept t :defaulted t)))
       (:friend (:function "operator==" ((v "weak_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 0))))
       (:friend (:function "operator<" ((v "weak_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<" ((z "__zero") (v "weak_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((v "weak_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((z "__zero") (v "weak_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<=" ((v "weak_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=" ((z "__zero") (v "weak_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((v "weak_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((z "__zero") (v "weak_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=>" ((v "weak_ordering") (z "__zero")) "weak_ordering" (:constexpr t :noexcept t)
                  (ret v)))
       (:friend (:function "operator<=>" ((z "__zero") (v "weak_ordering")) "weak_ordering" (:constexpr t :noexcept t)
                  (ret (if (= (field v "value_") -1) "weak_ordering::greater"
                      (if (= (field v "value_") 1) "weak_ordering::less" v)))))))
    (:class "strong_ordering" (:clause "[cmp.strongord]")
      (:private
       ;; less -1, equal 0, greater 1, unordered 2
       (:field "value_" :signed-char)
       (:ctor ((v :int)) (:explicit t :constexpr t :noexcept t) (:init ("value_" (cast :signed-char v)))))
      (:public
       (:variable "less" "strong_ordering" (:static t :constexpr t :inline t) (make "strong_ordering" -1))
       (:variable "equal" "strong_ordering" (:static t :constexpr t :inline t) (make "strong_ordering" 0))
       (:variable "equivalent" "strong_ordering" (:static t :constexpr t :inline t) (make "strong_ordering" 0))
       (:variable "greater" "strong_ordering" (:static t :constexpr t :inline t) (make "strong_ordering" 1))
       (:method "operator partial_ordering" () "partial_ordering" (:constexpr t :const t :noexcept t)
         (ret (if (= (@ "value_") -1) "partial_ordering::less"
             (if (= (@ "value_") 1) "partial_ordering::greater" "partial_ordering::equivalent"))))
       (:method "operator weak_ordering" () "weak_ordering" (:constexpr t :const t :noexcept t)
         (ret (if (= (@ "value_") -1) "weak_ordering::less"
             (if (= (@ "value_") 1) "weak_ordering::greater" "weak_ordering::equivalent"))))
       (:friend (:function "operator==" ((v "strong_ordering") (w "strong_ordering")) :bool
           (:constexpr t :noexcept t :defaulted t)))
       (:friend (:function "operator==" ((v "strong_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 0))))
       (:friend (:function "operator<" ((v "strong_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<" ((z "__zero") (v "strong_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((v "strong_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") 1))))
       (:friend (:function "operator>" ((z "__zero") (v "strong_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (= (field v "value_") -1))))
       (:friend (:function "operator<=" ((v "strong_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=" ((z "__zero") (v "strong_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((v "strong_ordering") (z "__zero")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") 1) (= (field v "value_") 0)))))
       (:friend (:function "operator>=" ((z "__zero") (v "strong_ordering")) :bool (:constexpr t :noexcept t)
                  (ret (or (= (field v "value_") -1) (= (field v "value_") 0)))))
       (:friend (:function "operator<=>" ((v "strong_ordering") (z "__zero")) "strong_ordering"
           (:constexpr t :noexcept t)
                  (ret v)))
       (:friend (:function "operator<=>" ((z "__zero") (v "strong_ordering")) "strong_ordering"
           (:constexpr t :noexcept t)
                  (ret (if (= (field v "value_") -1) "strong_ordering::greater"
                      (if (= (field v "value_") 1) "strong_ordering::less" v)))))))
    (:function "is_eq" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op "==" cmp 0)))
    (:function "is_neq" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op "!=" cmp 0)))
    (:function "is_lt" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op "<" cmp 0)))
    (:function "is_lteq" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op "<=" cmp 0)))
    (:function "is_gt" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op ">" cmp 0)))
    (:function "is_gteq" ((cmp "partial_ordering")) :bool (:clause "[compare.syn]" :constexpr t :noexcept t)
      (ret (op ">=" cmp 0)))
    ;; void if a type is no category, else the weakest of them
    (:function "__common_category" () :auto (:clause "[cmp.common]" :template ((:pack Ts)) :consteval t)
      (if-constexpr
        (not (fold "&&"
            (or ("is_same_v" Ts "partial_ordering") ("is_same_v" Ts "weak_ordering")
              ("is_same_v" Ts "strong_ordering"))))
        (ret)
        (if-constexpr (fold "||" ("is_same_v" Ts "partial_ordering"))
          (ret "partial_ordering::equivalent")
          (if-constexpr (fold "||" ("is_same_v" Ts "weak_ordering"))
            (ret "weak_ordering::equivalent")
            (ret "strong_ordering::equal")))))
    (:class "common_comparison_category" (:clause "[cmp.common]" :template ((:pack Ts)) :key :struct)
      (:alias "type" () (:decltype (tcall "__common_category" ((:pack Ts))))))
    (:alias "common_comparison_category_t" (:clause "[compare.syn]" :template ((:pack Ts)))
      (:dep ("common_comparison_category" (:pack Ts)) "type"))
    (:concept "__compares_as" (:clause "[cmp.concept]" :template ((:type T) (:type Cat)))
      ("same_as" ("common_comparison_category_t" T Cat) Cat))
    (:concept "three_way_comparable"
      (:clause "[cmp.concept]" :template ((:type T) (:type Cat :default "partial_ordering")))
      (and ("__weakly_equality_comparable_with" T T)
           ("__partially_ordered_with" T T)
           (requires ((a (:ref (:const ("remove_reference_t" T)))) (b (:ref (:const ("remove_reference_t" T)))))
             (:expr (op "<=>" a b) :returns ("__compares_as" Cat)))))
    (:concept "three_way_comparable_with"
      (:clause "[cmp.concept]" :template ((:type T) (:type U) (:type Cat :default "partial_ordering")))
      (and ("three_way_comparable" T Cat)
           ("three_way_comparable" U Cat)
           ("__comparison_common_type_with" T U)
           ("three_way_comparable"
             ("common_reference_t" (:ref (:const ("remove_reference_t" T)))
               (:ref (:const ("remove_reference_t" U)))) Cat)
           ("__weakly_equality_comparable_with" T U)
           ("__partially_ordered_with" T U)
           (requires ((t (:ref (:const ("remove_reference_t" T)))) (u (:ref (:const ("remove_reference_t" U)))))
             (:expr (op "<=>" t u) :returns ("__compares_as" Cat))
             (:expr (op "<=>" u t) :returns ("__compares_as" Cat)))))
    (:class "compare_three_way_result" (:clause "[cmp.result]" :template ((:type T) (:type U :default T))))
    (:class "compare_three_way_result" (:clause "[cmp.result]" :template ((:type T) (:type U)) :specializes (T U)
                                        :requires
                                          (requires ()
                                          (:expr (op "<=>"
                                              (tcall "__declval" ((:ref (:const ("remove_reference_t" T)))))
                                              (tcall "__declval" ((:ref (:const ("remove_reference_t" U)))))))))
      (:alias "type" ()
        (:decltype
          (op "<=>" (tcall "__declval" ((:ref (:const ("remove_reference_t" T)))))
            (tcall "__declval" ((:ref (:const ("remove_reference_t" U)))))))))
    (:alias "compare_three_way_result_t" (:clause "[compare.syn]" :template ((:type T) (:type U :default T)))
      (:dep ("compare_three_way_result" T U) "type"))
    (:class "compare_three_way" (:clause "[comparisons.three.way]" :key :struct)
      (:method "operator()" ((a (:rref T)) (b (:rref U))) :auto
        (:template ((:type T) (:type U)) :constexpr t :const t
         :requires ("three_way_comparable_with" T U))
        (if-constexpr (intrinsic :builtin-pointer-comparison (op "<=>" (cast (:rref T) a) (cast (:rref U) b)))
          (ret (if (intrinsic :pointer-precedes (cast (:rref T) a) (cast (:rref U) b))
                   "strong_ordering::less"
                   (if (intrinsic :pointer-precedes (cast (:rref U) b) (cast (:rref T) a))
                       "strong_ordering::greater"
                       "strong_ordering::equal")))
          (ret (op "<=>" (cast (:rref T) a) (cast (:rref U) b)))))
      (:alias "is_transparent" () :void))
    (:object "strong_order" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F)))
             (:expr (cast "strong_ordering" (adl "strong_order" () (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept (noexcept-p (cast "strong_ordering" (adl "strong_order" () (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "strong_ordering" (adl "strong_order" () (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "strong_ordering" (adl "strong_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               ("is_floating_point_v" ("decay_t" E)))
         :noexcept
           (noexcept-p (cast "strong_ordering" (intrinsic :total-order (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "strong_ordering" (intrinsic :total-order (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "strong_ordering" (adl "strong_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               (not ("is_floating_point_v" ("decay_t" E)))
               (requires ((a (:rref E)) (b (:rref F)))
                 (:expr (cast "strong_ordering"
                     (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept
           (noexcept-p
           (cast "strong_ordering"
             (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "strong_ordering"
            (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
    (:object "weak_order" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F)))
             (:expr (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept (noexcept-p (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               ("is_floating_point_v" ("decay_t" E)))
         :noexcept (noexcept-p (cast "weak_ordering" (intrinsic :weak-order (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "weak_ordering" (intrinsic :weak-order (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               (not ("is_floating_point_v" ("decay_t" E)))
               (requires ((a (:rref E)) (b (:rref F)))
                 (:expr (cast "weak_ordering"
                     (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept
           (noexcept-p
           (cast "weak_ordering"
             (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "weak_ordering"
            (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "weak_ordering" (adl "weak_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               (not ("is_floating_point_v" ("decay_t" E)))
               (not (requires ((a (:rref E)) (b (:rref F)))
                   (:expr (cast "weak_ordering"
                       (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
                       (requires ((a (:rref E)) (b (:rref F)))
                         (:expr (cast "weak_ordering" ("strong_order" (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept (noexcept-p (cast "weak_ordering" ("strong_order" (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "weak_ordering" ("strong_order" (cast (:rref E) a) (cast (:rref F) b))))))
    (:object "partial_order" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F)))
             (:expr (cast "partial_ordering" (adl "partial_order" () (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept
           (noexcept-p (cast "partial_ordering" (adl "partial_order" () (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "partial_ordering" (adl "partial_order" () (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "partial_ordering" (adl "partial_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               (requires ((a (:rref E)) (b (:rref F)))
                 (:expr (cast "partial_ordering"
                     (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept
           (noexcept-p
           (cast "partial_ordering"
             (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "partial_ordering"
            (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b)))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr (cast "partial_ordering" (adl "partial_order" () (cast (:rref E) a) (cast (:rref F) b))))))
               (not (requires ((a (:rref E)) (b (:rref F)))
                   (:expr (cast "partial_ordering"
                       (mcall (make "compare_three_way") "operator()" (cast (:rref E) a) (cast (:rref F) b))))))
                       (requires ((a (:rref E)) (b (:rref F)))
                         (:expr (cast "partial_ordering" ("weak_order" (cast (:rref E) a) (cast (:rref F) b))))))
         :noexcept (noexcept-p (cast "partial_ordering" ("weak_order" (cast (:rref E) a) (cast (:rref F) b)))))
        (ret (cast "partial_ordering" ("weak_order" (cast (:rref E) a) (cast (:rref F) b))))))
    (:object "compare_strong_order_fallback" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F))) (:expr ("strong_order" (cast (:rref E) a) (cast (:rref F) b)))))
         :noexcept (noexcept-p ("strong_order" (cast (:rref E) a) (cast (:rref F) b))))
        (ret ("strong_order" (cast (:rref E) a) (cast (:rref F) b))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr ("strong_order" (cast (:rref E) a) (cast (:rref F) b)))))
               (requires ((a (:rref E)) (b (:rref F))) (:expr (op "==" a b) :returns "__boolean_testable")
                 (:expr (op "<" a b) :returns "__boolean_testable")))
         :noexcept
           (noexcept-p
           (if (op "==" a b) "strong_ordering::equal"
             (if (op "<" a b) "strong_ordering::less" "strong_ordering::greater"))))
        (ret (if (op "==" a b) "strong_ordering::equal"
            (if (op "<" a b) "strong_ordering::less" "strong_ordering::greater")))))
    (:object "compare_weak_order_fallback" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F))) (:expr ("weak_order" (cast (:rref E) a) (cast (:rref F) b)))))
         :noexcept (noexcept-p ("weak_order" (cast (:rref E) a) (cast (:rref F) b))))
        (ret ("weak_order" (cast (:rref E) a) (cast (:rref F) b))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F))) (:expr ("weak_order" (cast (:rref E) a) (cast (:rref F) b)))))
           (requires ((a (:rref E)) (b (:rref F))) (:expr (op "==" a b) :returns "__boolean_testable")
                 (:expr (op "<" a b) :returns "__boolean_testable")))
         :noexcept
           (noexcept-p
           (if (op "==" a b) "weak_ordering::equivalent"
             (if (op "<" a b) "weak_ordering::less" "weak_ordering::greater"))))
        (ret (if (op "==" a b) "weak_ordering::equivalent"
            (if (op "<" a b) "weak_ordering::less" "weak_ordering::greater")))))
    (:object "compare_partial_order_fallback" (:clause "[cmp.alg]")
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (requires ((a (:rref E)) (b (:rref F))) (:expr ("partial_order" (cast (:rref E) a) (cast (:rref F) b)))))
         :noexcept (noexcept-p ("partial_order" (cast (:rref E) a) (cast (:rref F) b))))
        (ret ("partial_order" (cast (:rref E) a) (cast (:rref F) b))))
      (:call ((a (:rref E)) (b (:rref F))) :auto
        (:template ((:type E) (:type F)) :constexpr t
         :requires
           (and ("is_same_v" ("decay_t" E) ("decay_t" F))
           (not (requires ((a (:rref E)) (b (:rref F)))
               (:expr ("partial_order" (cast (:rref E) a) (cast (:rref F) b)))))
               (requires ((a (:rref E)) (b (:rref F))) (:expr (op "==" a b) :returns "__boolean_testable")
                 (:expr (op "<" a b) :returns "__boolean_testable")
                 (:expr (op "<" b a))))
         :noexcept
           (noexcept-p
           (if (op "==" a b) "partial_ordering::equivalent"
             (if (op "<" a b) "partial_ordering::less"
               (if (op "<" b a) "partial_ordering::greater" "partial_ordering::unordered")))))
        (ret (if (op "==" a b) "partial_ordering::equivalent"
            (if (op "<" a b) "partial_ordering::less"
              (if (op "<" b a) "partial_ordering::greater" "partial_ordering::unordered"))))))))
