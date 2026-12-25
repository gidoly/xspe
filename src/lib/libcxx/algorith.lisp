;;;; algorith.lisp - <algorithm>: the algorithms of std and the algorithm objects of std::ranges.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The names with two underscores are this library's own steps: the heap, the selection and the merge in place
;;;; that the sorting algorithms share. sort is a heapsort, stable_sort a merge sort that needs no storage, and
;;;; nth_element a quickselect in three parts; the draft states effects and complexity, not the method.
;;;;
;;;; Checked against N4950. [algorithm.syn], each overload of std and std::ranges: template parameters and their
;;;; order, constraints of the synopsis, parameter and result types, default arguments, constexpr and presence.
;;;; [algorithms.results]: members and conversions. [alg.fold], [alg.find.last], [alg.random.sample], [alg.shift]
;;;; and the returns of [alg.unique]: the bodies against the text. Other bodies: read for what they return and
;;;; change, against the text only where that was in doubt; they were not compared clause by clause.
;;;; Not checked: complexity bounds (some forms may skip the shortcut that a bound asks), stability, preconditions
;;;; and [algorithms.parallel] beyond the constraint on ExecutionPolicy. The form has
;;;; no [[no_unique_address]] for the result types.

(in-package :libcxx)

(defcxx "algorithm"
    (:clause "[algorithms]"
     :uses ("concepts" "type_traits" "iterator" "ranges" "utility" "optional" "initializer_list" "random" "compare"))
  (:namespace "std"
    (:needs :class "strong_ordering" (:header "compare" :clause "[cmp.strongord]"))
    (:needs :class "compare_three_way" (:header "compare" :clause "[comparisons.three.way]"))
    (:needs :class "uniform_int_distribution" (:header "random" :arity 1 :clause "[rand.dist.uni.int]"))
    (:needs :variable "is_execution_policy_v" (:header "execution" :arity 1 :clause "[execpol.type]"))
    (:function "all_of" ((first I) (last I) (pred Pred)) :bool
      (:clause "[alg.all.of]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (unless (op "invoke" pred (deref first)) (ret nil))
        (op "++" first))
      (ret t))
    (:function "all_of" ((exec (:rref EP)) (first I) (last I) (pred Pred)) :bool
      (:clause "[alg.all.of]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::all_of" first last pred))))
    (:function "any_of" ((first I) (last I) (pred Pred)) :bool
      (:clause "[alg.any.of]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (when (op "invoke" pred (deref first)) (ret t))
        (op "++" first))
      (ret nil))
    (:function "any_of" ((exec (:rref EP)) (first I) (last I) (pred Pred)) :bool
      (:clause "[alg.any.of]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::any_of" first last pred))))
    (:function "none_of" ((first I) (last I) (pred Pred)) :bool
      (:clause "[alg.none.of]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (when (op "invoke" pred (deref first)) (ret nil))
        (op "++" first))
      (ret t))
    (:function "none_of" ((exec (:rref EP)) (first I) (last I) (pred Pred)) :bool
      (:clause "[alg.none.of]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::none_of" first last pred))))
    (:function "for_each" ((first I) (last I) (f F)) F
      (:clause "[alg.foreach]" :template ((:type I) (:type F)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "invoke" f (deref first))
        (op "++" first))
      (ret ("std::move" f)))
    (:function "for_each" ((exec (:rref EP)) (first I) (last I) (f F)) :void
      (:clause "[alg.foreach]" :template ((:type EP) (:type I) (:type F)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::for_each" first last f)))
    (:function "for_each_n" ((first I) (n Size) (f F)) I
      (:clause "[alg.foreach]" :template ((:type I) (:type Size) (:type F)) :constexpr t :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (loop while (op ">" n 0) do
        (op "invoke" f (deref first))
        (op "++" first)
        (op "--" n))
      (ret first))
    (:function "for_each_n" ((exec (:rref EP)) (first I) (n Size) (f F)) I
      (:clause "[alg.foreach]" :template ((:type EP) (:type I) (:type Size) (:type F)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (terminate-on-throw (ret ("std::for_each_n" first n f))))
    (:function "find" ((first I) (last I) (value (:ref (:const T)))) I
      (:clause "[alg.find]" :template ((:type I) (:type T)) :constexpr t)
      (loop while (and (op "!=" first last) (not (op "==" (deref first) value))) do (op "++" first))
      (ret first))
    (:function "find" ((exec (:rref EP)) (first I) (last I) (value (:ref (:const T)))) I
      (:clause "[alg.find]" :template ((:type EP) (:type I) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find" first last value))))
    (:function "find_if" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.find]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first last) (not (op "invoke" pred (deref first)))) do (op "++" first))
      (ret first))
    (:function "find_if" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.find]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_if" first last pred))))
    (:function "find_if_not" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.find]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first last) (op "invoke" pred (deref first))) do (op "++" first))
      (ret first))
    (:function "find_if_not" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.find]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_if_not" first last pred))))
    (:function "find_end" ((first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.find.end]" :template ((:type I) (:type I2)) :constexpr t)
      (when (op "==" s_first s_last) (ret last))
      (let ((result last))
        (declare (type I result))
        (loop while t do
          (op "=" first ("std::search" first last s_first s_last))
          (when (op "==" first last) (ret result))
          (op "=" result first)
          (op "++" first))))
    (:function "find_end" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.find.end]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_end" first last s_first s_last))))
    (:function "find_end" ((first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.find.end]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (when (op "==" s_first s_last) (ret last))
      (let ((result last))
        (declare (type I result))
        (loop while t do
          (op "=" first ("std::search" first last s_first s_last pred))
          (when (op "==" first last) (ret result))
          (op "=" result first)
          (op "++" first))))
    (:function "find_end" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.find.end]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_end" first last s_first s_last pred))))
    (:function "find_first_of" ((first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.find.first.of]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (op "!=" first last) do
        (let ((j s_first))
          (declare (type I2 j))
          (loop while (op "!=" j s_last) do
            (when (op "==" (deref first) (deref j)) (ret first))
            (op "++" j)))
        (op "++" first))
      (ret first))
    (:function "find_first_of" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.find.first.of]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_first_of" first last s_first s_last))))
    (:function "find_first_of" ((first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.find.first.of]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (let ((j s_first))
          (declare (type I2 j))
          (loop while (op "!=" j s_last) do
            (when (op "invoke" pred (deref first) (deref j)) (ret first))
            (op "++" j)))
        (op "++" first))
      (ret first))
    (:function "find_first_of" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.find.first.of]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::find_first_of" first last s_first s_last pred))))
    (:function "adjacent_find" ((first I) (last I)) I
      (:clause "[alg.adjacent.find]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((after first))
        (declare (type I after))
        (op "++" after)
        (loop while (op "!=" after last) do
          (when (op "==" (deref first) (deref after)) (ret first))
          (op "++" first)
          (op "++" after))
        (ret after)))
    (:function "adjacent_find" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[alg.adjacent.find]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::adjacent_find" first last))))
    (:function "adjacent_find" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.adjacent.find]" :template ((:type I) (:type Pred)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((after first))
        (declare (type I after))
        (op "++" after)
        (loop while (op "!=" after last) do
          (when (op "invoke" pred (deref first) (deref after)) (ret first))
          (op "++" first)
          (op "++" after))
        (ret after)))
    (:function "adjacent_find" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.adjacent.find]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::adjacent_find" first last pred))))
    (:function "count" ((first I) (last I) (value (:ref (:const T)))) (:dep ("iterator_traits" I) "difference_type")
      (:clause "[alg.count]" :template ((:type I) (:type T)) :constexpr t)
      (let ((n 0))
        (declare (type ("iter_difference_t" I) n))
        (loop while (op "!=" first last) do
          (when (op "==" (deref first) value) (op "++" n))
          (op "++" first))
        (ret n)))
    (:function "count" ((exec (:rref EP)) (first I) (last I) (value (:ref (:const T))))
      (:dep ("iterator_traits" I) "difference_type")
      (:clause "[alg.count]" :template ((:type EP) (:type I) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::count" first last value))))
    (:function "count_if" ((first I) (last I) (pred Pred)) (:dep ("iterator_traits" I) "difference_type")
      (:clause "[alg.count]" :template ((:type I) (:type Pred)) :constexpr t)
      (let ((n 0))
        (declare (type ("iter_difference_t" I) n))
        (loop while (op "!=" first last) do
          (when (op "invoke" pred (deref first)) (op "++" n))
          (op "++" first))
        (ret n)))
    (:function "count_if" ((exec (:rref EP)) (first I) (last I) (pred Pred))
      (:dep ("iterator_traits" I) "difference_type")
      (:clause "[alg.count]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::count_if" first last pred))))
    (:function "mismatch" ((first1 I) (last1 I) (first2 I2)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "==" (deref first1) (deref first2))) do
        (op "++" first1)
        (op "++" first2))
      (ret (make ("pair" I I2) first1 first2)))
    (:function "mismatch" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::mismatch" first1 last1 first2))))
    (:function "mismatch" ((first1 I) (last1 I) (first2 I2) (pred Pred)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "invoke" pred (deref first1) (deref first2))) do
        (op "++" first1)
        (op "++" first2))
      (ret (make ("pair" I I2) first1 first2)))
    (:function "mismatch" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (pred Pred)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::mismatch" first1 last1 first2 pred))))
    (:function "mismatch" ((first1 I) (last1 I) (first2 I2) (last2 I2)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2) (op "==" (deref first1) (deref first2))) do
        (op "++" first1)
        (op "++" first2))
      (ret (make ("pair" I I2) first1 first2)))
    (:function "mismatch" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::mismatch" first1 last1 first2 last2))))
    (:function "mismatch" ((first1 I) (last1 I) (first2 I2) (last2 I2) (pred Pred)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2) (op "invoke" pred (deref first1) (deref first2)))
        do
        (op "++" first1)
        (op "++" first2))
      (ret (make ("pair" I I2) first1 first2)))
    (:function "mismatch" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (pred Pred)) ("pair" I I2)
      (:clause "[mismatch]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::mismatch" first1 last1 first2 last2 pred))))
    (:function "equal" ((first1 I) (last1 I) (first2 I2)) :bool
      (:clause "[alg.equal]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (op "!=" first1 last1) do
        (unless (op "==" (deref first1) (deref first2)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret t))
    (:function "equal" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2)) :bool
      (:clause "[alg.equal]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::equal" first1 last1 first2))))
    (:function "equal" ((first1 I) (last1 I) (first2 I2) (pred Pred)) :bool
      (:clause "[alg.equal]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while (op "!=" first1 last1) do
        (unless (op "invoke" pred (deref first1) (deref first2)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret t))
    (:function "equal" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (pred Pred)) :bool
      (:clause "[alg.equal]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::equal" first1 last1 first2 pred))))
    (:function "equal" ((first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[alg.equal]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (unless (op "==" (deref first1) (deref first2)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret (and (op "==" first1 last1) (op "==" first2 last2))))
    (:function "equal" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[alg.equal]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::equal" first1 last1 first2 last2))))
    (:function "equal" ((first1 I) (last1 I) (first2 I2) (last2 I2) (pred Pred)) :bool
      (:clause "[alg.equal]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (unless (op "invoke" pred (deref first1) (deref first2)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret (and (op "==" first1 last1) (op "==" first2 last2))))
    (:function "equal" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (pred Pred)) :bool
      (:clause "[alg.equal]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::equal" first1 last1 first2 last2 pred))))
    (:function "is_permutation" ((first1 I) (last1 I) (first2 I2)) :bool
      (:clause "[alg.is.permutation]" :template ((:type I) (:type I2)) :constexpr t :mandates ("is_same_v" ("std::iter_value_t" I) ("std::iter_value_t" I2)))
      (let ((last2 first2))
        (declare (type I2 last2))
        ("std::advance" last2 ("std::distance" first1 last1))
        (ret ("std::is_permutation" first1 last1 first2 last2))))
    (:function "is_permutation" ((first1 I) (last1 I) (first2 I2) (pred Pred)) :bool
      (:clause "[alg.is.permutation]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t :mandates ("is_same_v" ("std::iter_value_t" I) ("std::iter_value_t" I2)))
      (let ((last2 first2))
        (declare (type I2 last2))
        ("std::advance" last2 ("std::distance" first1 last1))
        (ret ("std::is_permutation" first1 last1 first2 last2 pred))))
    (:function "is_permutation" ((first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[alg.is.permutation]" :template ((:type I) (:type I2)) :constexpr t :mandates ("is_same_v" ("std::iter_value_t" I) ("std::iter_value_t" I2)))
      (when (op "!=" ("std::distance" first1 last1) ("std::distance" first2 last2)) (ret nil))
      (let ((i first1))
        (declare (type I i))
        (loop while (op "!=" i last1) do
          ;; each value is counted once, where it first stands
          (let ((j first1) (seen nil))
            (declare (type I j) (type :bool seen))
            (loop while (and (not seen) (op "!=" j i)) do
              (when (op "==" (deref i) (deref j)) (setq seen t))
              (op "++" j))
            (unless seen
              (let ((k first2) (other 0) (here 0))
                (declare (type I2 k) (type ("iter_difference_t" I) other here))
                (loop while (op "!=" k last2) do
                  (when (op "==" (deref i) (deref k)) (op "++" other))
                  (op "++" k))
                (when (= other 0) (ret nil))
                (op "=" j i)
                (loop while (op "!=" j last1) do
                  (when (op "==" (deref i) (deref j)) (op "++" here))
                  (op "++" j))
                (when (/= here other) (ret nil)))))
          (op "++" i)))
      (ret t))
    (:function "is_permutation" ((first1 I) (last1 I) (first2 I2) (last2 I2) (pred Pred)) :bool
      (:clause "[alg.is.permutation]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t :mandates ("is_same_v" ("std::iter_value_t" I) ("std::iter_value_t" I2)))
      (when (op "!=" ("std::distance" first1 last1) ("std::distance" first2 last2)) (ret nil))
      (let ((i first1))
        (declare (type I i))
        (loop while (op "!=" i last1) do
          ;; each value is counted once, where it first stands
          (let ((j first1) (seen nil))
            (declare (type I j) (type :bool seen))
            (loop while (and (not seen) (op "!=" j i)) do
              (when (op "invoke" pred (deref i) (deref j)) (setq seen t))
              (op "++" j))
            (unless seen
              (let ((k first2) (other 0) (here 0))
                (declare (type I2 k) (type ("iter_difference_t" I) other here))
                (loop while (op "!=" k last2) do
                  (when (op "invoke" pred (deref i) (deref k)) (op "++" other))
                  (op "++" k))
                (when (= other 0) (ret nil))
                (op "=" j i)
                (loop while (op "!=" j last1) do
                  (when (op "invoke" pred (deref i) (deref j)) (op "++" here))
                  (op "++" j))
                (when (/= here other) (ret nil)))))
          (op "++" i)))
      (ret t))
    (:function "search" ((first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.search]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while t do
        (let ((i first) (j s_first))
          (declare (type I i) (type I2 j))
          (loop while (and (op "!=" j s_last) (op "!=" i last) (op "==" (deref i) (deref j))) do
            (op "++" i)
            (op "++" j))
          (when (op "==" j s_last) (ret first))
          (when (op "==" i last) (ret i))
          (op "++" first))))
    (:function "search" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2)) I
      (:clause "[alg.search]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::search" first last s_first s_last))))
    (:function "search" ((first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.search]" :template ((:type I) (:type I2) (:type Pred)) :constexpr t)
      (loop while t do
        (let ((i first) (j s_first))
          (declare (type I i) (type I2 j))
          (loop while (and (op "!=" j s_last) (op "!=" i last) (op "invoke" pred (deref i) (deref j))) do
            (op "++" i)
            (op "++" j))
          (when (op "==" j s_last) (ret first))
          (when (op "==" i last) (ret i))
          (op "++" first))))
    (:function "search" ((exec (:rref EP)) (first I) (last I) (s_first I2) (s_last I2) (pred Pred)) I
      (:clause "[alg.search]" :template ((:type EP) (:type I) (:type I2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::search" first last s_first s_last pred))))
    (:function "search" ((first I) (last I) (searcher (:ref (:const Searcher)))) I
      (:clause "[alg.search]" :template ((:type I) (:type Searcher)) :constexpr t)
      (ret (field (op "invoke" searcher first last) "first")))
    (:function "search_n" ((first I) (last I) (count Size) (value (:ref (:const T)))) I
      (:clause "[alg.search]" :template ((:type I) (:type Size) (:type T)) :constexpr t :mandates (requires () (:expr (op "+" count) :returns "integral")))
      (when (op "<=" count 0) (ret first))
      (loop while (op "!=" first last) do
        (let ((i first) (n 0))
          (declare (type I i) (type Size n))
          (loop while (and (op "<" n count) (op "!=" i last) (op "==" (deref i) value)) do
            (op "++" i)
            (op "++" n))
          (when (op "==" n count) (ret first))
          (when (op "==" i last) (ret i))
          (op "=" first i)
          (op "++" first)))
      (ret first))
    (:function "search_n" ((exec (:rref EP)) (first I) (last I) (count Size) (value (:ref (:const T)))) I
      (:clause "[alg.search]" :template ((:type EP) (:type I) (:type Size) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "+" count) :returns "integral")))
      (terminate-on-throw (ret ("std::search_n" first last count value))))
    (:function "search_n" ((first I) (last I) (count Size) (value (:ref (:const T))) (pred Pred)) I
      (:clause "[alg.search]" :template ((:type I) (:type Size) (:type T) (:type Pred)) :constexpr t :mandates (requires () (:expr (op "+" count) :returns "integral")))
      (when (op "<=" count 0) (ret first))
      (loop while (op "!=" first last) do
        (let ((i first) (n 0))
          (declare (type I i) (type Size n))
          (loop while (and (op "<" n count) (op "!=" i last) (op "invoke" pred (deref i) value)) do
            (op "++" i)
            (op "++" n))
          (when (op "==" n count) (ret first))
          (when (op "==" i last) (ret i))
          (op "=" first i)
          (op "++" first)))
      (ret first))
    (:function "search_n" ((exec (:rref EP)) (first I) (last I) (count Size) (value (:ref (:const T))) (pred Pred)) I
      (:clause "[alg.search]" :template ((:type EP) (:type I) (:type Size) (:type T) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "+" count) :returns "integral")))
      (terminate-on-throw (ret ("std::search_n" first last count value pred))))
    (:function "copy" ((first I) (last I) (result O)) O
      (:clause "[alg.copy]" :template ((:type I) (:type O)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "=" (deref result) (deref first))
        (op "++" first)
        (op "++" result))
      (ret result))
    (:function "copy" ((exec (:rref EP)) (first I) (last I) (result O)) O
      (:clause "[alg.copy]" :template ((:type EP) (:type I) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::copy" first last result))))
    (:function "copy_n" ((first I) (n Size) (result O)) O
      (:clause "[alg.copy]" :template ((:type I) (:type Size) (:type O)) :constexpr t :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (loop while (op ">" n 0) do
        (op "=" (deref result) (deref first))
        (op "++" result)
        (op "--" n)
        ;; an input iterator is not advanced past the last element read
        (when (op ">" n 0) (op "++" first)))
      (ret result))
    (:function "copy_n" ((exec (:rref EP)) (first I) (n Size) (result O)) O
      (:clause "[alg.copy]" :template ((:type EP) (:type I) (:type Size) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (terminate-on-throw (ret ("std::copy_n" first n result))))
    (:function "copy_if" ((first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.copy]" :template ((:type I) (:type O) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (when (op "invoke" pred (deref first))
          (op "=" (deref result) (deref first))
          (op "++" result))
        (op "++" first))
      (ret result))
    (:function "copy_if" ((exec (:rref EP)) (first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.copy]" :template ((:type EP) (:type I) (:type O) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::copy_if" first last result pred))))
    (:function "copy_backward" ((first I) (last I) (result O)) O
      (:clause "[alg.copy]" :template ((:type I) (:type O)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "--" last)
        (op "--" result)
        (op "=" (deref result) (deref last)))
      (ret result))
    (:function "move" ((first I) (last I) (result O)) O
      (:clause "[alg.move]" :template ((:type I) (:type O)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "=" (deref result) ("std::move" (deref first)))
        (op "++" first)
        (op "++" result))
      (ret result))
    (:function "move" ((exec (:rref EP)) (first I) (last I) (result O)) O
      (:clause "[alg.move]" :template ((:type EP) (:type I) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::move" first last result))))
    (:function "move_backward" ((first I) (last I) (result O)) O
      (:clause "[alg.move]" :template ((:type I) (:type O)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "--" last)
        (op "--" result)
        (op "=" (deref result) ("std::move" (deref last))))
      (ret result))
    (:function "swap_ranges" ((first1 I) (last1 I) (first2 I2)) I2
      (:clause "[alg.swap]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (op "!=" first1 last1) do
        ("std::iter_swap" first1 first2)
        (op "++" first1)
        (op "++" first2))
      (ret first2))
    (:function "swap_ranges" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2)) I2
      (:clause "[alg.swap]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::swap_ranges" first1 last1 first2))))
    (:function "iter_swap" ((a I) (b I2)) :void
      (:clause "[alg.swap]" :template ((:type I) (:type I2)) :constexpr t)
      (adl "swap" (:using "std::swap") (deref a) (deref b)))
    (:function "transform" ((first I) (last I) (result O) (op F)) O
      (:clause "[alg.transform]" :template ((:type I) (:type O) (:type F)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "=" (deref result) (op "invoke" op (deref first)))
        (op "++" first)
        (op "++" result))
      (ret result))
    (:function "transform" ((exec (:rref EP)) (first I) (last I) (result O) (op F)) O
      (:clause "[alg.transform]" :template ((:type EP) (:type I) (:type O) (:type F)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::transform" first last result op))))
    (:function "transform" ((first1 I) (last1 I) (first2 I2) (result O) (binary_op F)) O
      (:clause "[alg.transform]" :template ((:type I) (:type I2) (:type O) (:type F)) :constexpr t)
      (loop while (op "!=" first1 last1) do
        (op "=" (deref result) (op "invoke" binary_op (deref first1) (deref first2)))
        (op "++" first1)
        (op "++" first2)
        (op "++" result))
      (ret result))
    (:function "transform" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (result O) (binary_op F)) O
      (:clause "[alg.transform]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type F)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::transform" first1 last1 first2 result binary_op))))
    (:function "replace" ((first I) (last I) (old_value (:ref (:const T))) (new_value (:ref (:const T)))) :void
      (:clause "[alg.replace]" :template ((:type I) (:type T)) :constexpr t :mandates (requires () (:expr (op "=" (deref first) new_value))))
      (loop while (op "!=" first last) do
        (when (op "==" (deref first) old_value) (op "=" (deref first) new_value))
        (op "++" first)))
    (:function "replace" ((exec (:rref EP)) (first I) (last I) (old_value (:ref (:const T)))
             (new_value (:ref (:const T)))) :void
      (:clause "[alg.replace]" :template ((:type EP) (:type I) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref first) new_value))))
      (terminate-on-throw ("std::replace" first last old_value new_value)))
    (:function "replace_if" ((first I) (last I) (pred Pred) (new_value (:ref (:const T)))) :void
      (:clause "[alg.replace]" :template ((:type I) (:type Pred) (:type T)) :constexpr t)
      (loop while (op "!=" first last) do
        (when (op "invoke" pred (deref first)) (op "=" (deref first) new_value))
        (op "++" first)))
    (:function "replace_if" ((exec (:rref EP)) (first I) (last I) (pred Pred) (new_value (:ref (:const T)))) :void
      (:clause "[alg.replace]" :template ((:type EP) (:type I) (:type Pred) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::replace_if" first last pred new_value)))
    (:function "replace_copy" ((first I) (last I) (result O) (old_value (:ref (:const T)))
             (new_value (:ref (:const T)))) O
      (:clause "[alg.replace]" :template ((:type I) (:type O) (:type T)) :constexpr t :mandates (requires () (:expr (op "=" (deref result) (deref first))) (:expr (op "=" (deref result) new_value))))
      (loop while (op "!=" first last) do
        (if (op "==" (deref first) old_value)
            (op "=" (deref result) new_value)
            (op "=" (deref result) (deref first)))
        (op "++" first)
        (op "++" result))
      (ret result))
    (:function "replace_copy" ((exec (:rref EP)) (first I) (last I) (result O) (old_value (:ref (:const T)))
             (new_value (:ref (:const T)))) O
      (:clause "[alg.replace]" :template ((:type EP) (:type I) (:type O) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref result) (deref first))) (:expr (op "=" (deref result) new_value))))
      (terminate-on-throw (ret ("std::replace_copy" first last result old_value new_value))))
    (:function "replace_copy_if" ((first I) (last I) (result O) (pred Pred) (new_value (:ref (:const T)))) O
      (:clause "[alg.replace]" :template ((:type I) (:type O) (:type Pred) (:type T)) :constexpr t)
      (loop while (op "!=" first last) do
        (if (op "invoke" pred (deref first))
            (op "=" (deref result) new_value)
            (op "=" (deref result) (deref first)))
        (op "++" first)
        (op "++" result))
      (ret result))
    (:function "replace_copy_if" ((exec (:rref EP)) (first I) (last I) (result O) (pred Pred)
             (new_value (:ref (:const T)))) O
      (:clause "[alg.replace]" :template ((:type EP) (:type I) (:type O) (:type Pred) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::replace_copy_if" first last result pred new_value))))
    (:function "fill" ((first I) (last I) (value (:ref (:const T)))) :void
      (:clause "[alg.fill]" :template ((:type I) (:type T)) :constexpr t :mandates (requires () (:expr (op "=" (deref first) value))))
      (loop while (op "!=" first last) do
        (op "=" (deref first) value)
        (op "++" first)))
    (:function "fill" ((exec (:rref EP)) (first I) (last I) (value (:ref (:const T)))) :void
      (:clause "[alg.fill]" :template ((:type EP) (:type I) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref first) value))))
      (terminate-on-throw ("std::fill" first last value)))
    (:function "fill_n" ((first O) (n Size) (value (:ref (:const T)))) O
      (:clause "[alg.fill]" :template ((:type O) (:type Size) (:type T)) :constexpr t :mandates (and (requires () (:expr (op "=" (deref first) value))) (requires () (:expr (op "+" n) :returns "integral"))))
      (loop while (op ">" n 0) do
        (op "=" (deref first) value)
        (op "++" first)
        (op "--" n))
      (ret first))
    (:function "fill_n" ((exec (:rref EP)) (first O) (n Size) (value (:ref (:const T)))) O
      (:clause "[alg.fill]" :template ((:type EP) (:type O) (:type Size) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (and (requires () (:expr (op "=" (deref first) value))) (requires () (:expr (op "+" n) :returns "integral"))))
      (terminate-on-throw (ret ("std::fill_n" first n value))))
    (:function "generate" ((first I) (last I) (gen G)) :void
      (:clause "[alg.generate]" :template ((:type I) (:type G)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "=" (deref first) (op "invoke" gen))
        (op "++" first)))
    (:function "generate" ((exec (:rref EP)) (first I) (last I) (gen G)) :void
      (:clause "[alg.generate]" :template ((:type EP) (:type I) (:type G)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::generate" first last gen)))
    (:function "generate_n" ((first O) (n Size) (gen G)) O
      (:clause "[alg.generate]" :template ((:type O) (:type Size) (:type G)) :constexpr t :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (loop while (op ">" n 0) do
        (op "=" (deref first) (op "invoke" gen))
        (op "++" first)
        (op "--" n))
      (ret first))
    (:function "generate_n" ((exec (:rref EP)) (first O) (n Size) (gen G)) O
      (:clause "[alg.generate]" :template ((:type EP) (:type O) (:type Size) (:type G)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "+" n) :returns "integral")))
      (terminate-on-throw (ret ("std::generate_n" first n gen))))
    (:function "remove" ((first I) (last I) (value (:ref (:const T)))) I
      (:clause "[alg.remove]" :template ((:type I) (:type T)) :constexpr t)
      (loop while (and (op "!=" first last) (not (op "==" (deref first) value))) do (op "++" first))
      (when (op "==" first last) (ret first))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (loop while (op "!=" i last) do
          (unless (op "==" (deref i) value)
            (op "=" (deref first) ("std::move" (deref i)))
            (op "++" first))
          (op "++" i))
        (ret first)))
    (:function "remove" ((exec (:rref EP)) (first I) (last I) (value (:ref (:const T)))) I
      (:clause "[alg.remove]" :template ((:type EP) (:type I) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::remove" first last value))))
    (:function "remove_if" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.remove]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first last) (not (op "invoke" pred (deref first)))) do (op "++" first))
      (when (op "==" first last) (ret first))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (loop while (op "!=" i last) do
          (unless (op "invoke" pred (deref i))
            (op "=" (deref first) ("std::move" (deref i)))
            (op "++" first))
          (op "++" i))
        (ret first)))
    (:function "remove_if" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.remove]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::remove_if" first last pred))))
    (:function "remove_copy" ((first I) (last I) (result O) (value (:ref (:const T)))) O
      (:clause "[alg.remove]" :template ((:type I) (:type O) (:type T)) :constexpr t :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (loop while (op "!=" first last) do
        (unless (op "==" (deref first) value)
          (op "=" (deref result) (deref first))
          (op "++" result))
        (op "++" first))
      (ret result))
    (:function "remove_copy" ((exec (:rref EP)) (first I) (last I) (result O) (value (:ref (:const T)))) O
      (:clause "[alg.remove]" :template ((:type EP) (:type I) (:type O) (:type T)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (terminate-on-throw (ret ("std::remove_copy" first last result value))))
    (:function "remove_copy_if" ((first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.remove]" :template ((:type I) (:type O) (:type Pred)) :constexpr t)
      (loop while (op "!=" first last) do
        (unless (op "invoke" pred (deref first))
          (op "=" (deref result) (deref first))
          (op "++" result))
        (op "++" first))
      (ret result))
    (:function "remove_copy_if" ((exec (:rref EP)) (first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.remove]" :template ((:type EP) (:type I) (:type O) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::remove_copy_if" first last result pred))))
    (:function "unique" ((first I) (last I)) I
      (:clause "[alg.unique]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((result first))
        (declare (type I result))
        (op "++" first)
        (loop while (op "!=" first last) do
          (unless (op "==" (deref result) (deref first))
            (op "++" result)
            (when (op "!=" result first) (op "=" (deref result) ("std::move" (deref first)))))
          (op "++" first))
        (op "++" result)
        (ret result)))
    (:function "unique" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[alg.unique]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::unique" first last))))
    (:function "unique" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.unique]" :template ((:type I) (:type Pred)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((result first))
        (declare (type I result))
        (op "++" first)
        (loop while (op "!=" first last) do
          (unless (op "invoke" pred (deref result) (deref first))
            (op "++" result)
            (when (op "!=" result first) (op "=" (deref result) ("std::move" (deref first)))))
          (op "++" first))
        (op "++" result)
        (ret result)))
    (:function "unique" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.unique]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::unique" first last pred))))
    (:function "unique_copy" ((first I) (last I) (result O)) O
      (:clause "[alg.unique]" :template ((:type I) (:type O)) :constexpr t :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (when (op "==" first last) (ret result))
      (if-constexpr ("forward_iterator" I)
        (let ((held first))
          (declare (type I held))
          (op "=" (deref result) (deref held))
          (op "++" result)
          (op "++" first)
          (loop while (op "!=" first last) do
            (unless (op "==" (deref held) (deref first))
              (op "=" held first)
              (op "=" (deref result) (deref held))
              (op "++" result))
            (op "++" first))
          (ret result))
        (if-constexpr (requires () (:nested ("forward_iterator" O))
                       (:nested ("same_as" ("iter_value_t" I) ("iter_value_t" O))))
          (progn
            (op "=" (deref result) (deref first))
            (op "++" first)
            (loop while (op "!=" first last) do
              (unless (op "==" (deref result) (deref first))
                (op "++" result)
                (op "=" (deref result) (deref first)))
              (op "++" first))
            (op "++" result)
            (ret result))
          (let ((held (deref first)))
            (declare (type ("iter_value_t" I) held))
            (op "=" (deref result) held)
            (op "++" result)
            (op "++" first)
            (loop while (op "!=" first last) do
              (unless (op "==" held (deref first))
                (op "=" held (deref first))
                (op "=" (deref result) held)
                (op "++" result))
              (op "++" first))
            (ret result)))))
    (:function "unique_copy" ((exec (:rref EP)) (first I) (last I) (result O)) O
      (:clause "[alg.unique]" :template ((:type EP) (:type I) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (terminate-on-throw (ret ("std::unique_copy" first last result))))
    (:function "unique_copy" ((first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.unique]" :template ((:type I) (:type O) (:type Pred)) :constexpr t :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (when (op "==" first last) (ret result))
      (if-constexpr ("forward_iterator" I)
        (let ((held first))
          (declare (type I held))
          (op "=" (deref result) (deref held))
          (op "++" result)
          (op "++" first)
          (loop while (op "!=" first last) do
            (unless (op "invoke" pred (deref held) (deref first))
              (op "=" held first)
              (op "=" (deref result) (deref held))
              (op "++" result))
            (op "++" first))
          (ret result))
        (if-constexpr (requires () (:nested ("forward_iterator" O))
                       (:nested ("same_as" ("iter_value_t" I) ("iter_value_t" O))))
          (progn
            (op "=" (deref result) (deref first))
            (op "++" first)
            (loop while (op "!=" first last) do
              (unless (op "invoke" pred (deref result) (deref first))
                (op "++" result)
                (op "=" (deref result) (deref first)))
              (op "++" first))
            (op "++" result)
            (ret result))
          (let ((held (deref first)))
            (declare (type ("iter_value_t" I) held))
            (op "=" (deref result) held)
            (op "++" result)
            (op "++" first)
            (loop while (op "!=" first last) do
              (unless (op "invoke" pred held (deref first))
                (op "=" held (deref first))
                (op "=" (deref result) held)
                (op "++" result))
              (op "++" first))
            (ret result)))))
    (:function "unique_copy" ((exec (:rref EP)) (first I) (last I) (result O) (pred Pred)) O
      (:clause "[alg.unique]" :template ((:type EP) (:type I) (:type O) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref result) (deref first)))))
      (terminate-on-throw (ret ("std::unique_copy" first last result pred))))
    (:function "reverse" ((first I) (last I)) :void
      (:clause "[alg.reverse]" :template ((:type I)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "--" last)
        (when (op "==" first last) (ret))
        ("std::iter_swap" first last)
        (op "++" first)))
    (:function "reverse" ((exec (:rref EP)) (first I) (last I)) :void
      (:clause "[alg.reverse]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::reverse" first last)))
    (:function "reverse_copy" ((first I) (last I) (result O)) O
      (:clause "[alg.reverse]" :template ((:type I) (:type O)) :constexpr t)
      (loop while (op "!=" first last) do
        (op "--" last)
        (op "=" (deref result) (deref last))
        (op "++" result))
      (ret result))
    (:function "reverse_copy" ((exec (:rref EP)) (first I) (last I) (result O)) O
      (:clause "[alg.reverse]" :template ((:type EP) (:type I) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::reverse_copy" first last result))))
    (:function "rotate" ((first I) (middle I) (last I)) I
      (:clause "[alg.rotate]" :template ((:type I)) :constexpr t)
      (when (op "==" first middle) (ret last))
      (when (op "==" middle last) (ret first))
      (let ((write first) (read middle) (next first))
        (declare (type I write read next))
        (loop while (op "!=" read last) do
          (when (op "==" write next) (op "=" next read))
          ("std::iter_swap" write read)
          (op "++" write)
          (op "++" read))
        (when (op "!=" write next) ("std::rotate" write next last))
        (ret write)))
    (:function "rotate" ((exec (:rref EP)) (first I) (middle I) (last I)) I
      (:clause "[alg.rotate]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::rotate" first middle last))))
    (:function "rotate_copy" ((first I) (middle I) (last I) (result O)) O
      (:clause "[alg.rotate]" :template ((:type I) (:type O)) :constexpr t)
      (ret ("std::copy" first middle ("std::copy" middle last result))))
    (:function "rotate_copy" ((exec (:rref EP)) (first I) (middle I) (last I) (result O)) O
      (:clause "[alg.rotate]" :template ((:type EP) (:type I) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::rotate_copy" first middle last result))))
    (:function "sample" ((first I) (last I) (out O) (n Distance) (g (:rref G))) O
      (:clause "[alg.random.sample]" :template ((:type I) (:type O) (:type Distance) (:type G)) :mandates (and ("is_integral_v" Distance) (requires () (:expr (op "=" (deref out) (deref first))))))
      (if-constexpr ("forward_iterator" I)
        ;; selection sampling: each element is taken with probability needed/left, so the order is kept
        (let ((left ("std::distance" first last)) (needed n))
          (declare (type ("iter_difference_t" I) left) (type Distance needed))
          (loop while (and (op ">" needed 0) (> left 0)) do
            (let ((pick (make ("uniform_int_distribution" ("iter_difference_t" I)) 0 (- left 1))))
              (declare (type ("uniform_int_distribution" ("iter_difference_t" I)) pick))
              (when (op "<" (op "invoke" pick g) needed)
                (op "=" (deref out) (deref first))
                (op "++" out)
                (op "--" needed)))
            (op "++" first)
            (setq left (- left 1)))
          (ret out))
        ;; a reservoir, which needs a random access output
        (let ((seen 0))
          (declare (type Distance seen))
          (loop while (and (op "!=" first last) (op "<" seen n)) do
            (op "=" (op "[]" out seen) (deref first))
            (op "++" first)
            (op "++" seen))
          (let ((total seen))
            (declare (type Distance total))
            (loop while (op "!=" first last) do
              (let ((pick (make ("uniform_int_distribution" Distance) 0 total)))
                (declare (type ("uniform_int_distribution" Distance) pick))
                (let ((at (op "invoke" pick g)))
                  (declare (type Distance at))
                  (when (op "<" at n) (op "=" (op "[]" out at) (deref first)))))
              (op "++" first)
              (op "++" total)))
          (ret (op "+" out seen)))))
    (:function "shuffle" ((first I) (last I) (g (:rref G))) :void
      (:clause "[alg.random.shuffle]" :template ((:type I) (:type G)))
      (let ((count (op "-" last first)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 1) do
          (setq count (- count 1))
          (let ((pick (make ("uniform_int_distribution" ("iter_difference_t" I)) 0 count)))
            (declare (type ("uniform_int_distribution" ("iter_difference_t" I)) pick))
            ("std::iter_swap" (op "+" first count) (op "+" first (op "invoke" pick g)))))))
    (:function "shift_left" ((first I) (last I) (n (:dep ("iterator_traits" I) "difference_type"))) I
      (:clause "[alg.shift]" :template ((:type I)) :constexpr t)
      (when (= n 0) (ret last))
      (let ((middle first) (k n))
        (declare (type I middle) (type ("iter_difference_t" I) k))
        (loop while (> k 0) do
          (when (op "==" middle last) (ret first))
          (op "++" middle)
          (setq k (- k 1)))
        (ret ("std::move" middle last first))))
    (:function "shift_left" ((exec (:rref EP)) (first I) (last I) (n (:dep ("iterator_traits" I) "difference_type")))
      I
      (:clause "[alg.shift]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::shift_left" first last n))))
    (:function "shift_right" ((first I) (last I) (n (:dep ("iterator_traits" I) "difference_type"))) I
      (:clause "[alg.shift]" :template ((:type I)) :constexpr t)
      (when (= n 0) (ret first))
      (if-constexpr ("derived_from" (:dep ("iterator_traits" I) "iterator_category") "bidirectional_iterator_tag")
        (let ((middle last) (k n))
          (declare (type I middle) (type (:dep ("iterator_traits" I) "difference_type") k))
          (loop while (> k 0) do
            (when (op "==" middle first) (ret last))
            (op "--" middle)
            (setq k (- k 1)))
          (ret ("std::move_backward" first middle last)))
        (let ((middle first) (k n))
          (declare (type I middle) (type (:dep ("iterator_traits" I) "difference_type") k))
          (loop while (> k 0) do
            (when (op "==" middle last) (ret last))
            (op "++" middle)
            (setq k (- k 1)))
          ;; [first, middle) holds the elements that wait for their places, n of them
          (let ((at middle))
            (declare (type I at))
            (loop while (op "!=" at last) do
              (let ((held first))
                (declare (type I held))
                (loop while (and (op "!=" held middle) (op "!=" at last)) do
                  ("std::iter_swap" held at)
                  (op "++" held)
                  (op "++" at))))
            (ret middle)))))
    (:function "shift_right" ((exec (:rref EP)) (first I) (last I) (n (:dep ("iterator_traits" I) "difference_type")))
      I
      (:clause "[alg.shift]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::shift_right" first last n))))
    (:function "__sift_down" ((first I) (count ("iter_difference_t" I)) (hole ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (loop while t do
        (let ((child (+ (* 2 hole) 1)))
          (declare (type ("iter_difference_t" I) child))
          (when (>= child count) (ret))
          (when (and (< (+ child 1) count)
                     (op "<" (op "[]" first child) (op "[]" first (+ child 1))))
            (setq child (+ child 1)))
          (unless (op "<" (op "[]" first hole) (op "[]" first child)) (ret))
          ("std::iter_swap" (op "+" first hole) (op "+" first child))
          (setq hole child))))
    (:function "__sift_down" ((first I) (count ("iter_difference_t" I)) (hole ("iter_difference_t" I))
            (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (loop while t do
        (let ((child (+ (* 2 hole) 1)))
          (declare (type ("iter_difference_t" I) child))
          (when (>= child count) (ret))
          (when (and (< (+ child 1) count)
                     (op "invoke" comp (op "[]" first child) (op "[]" first (+ child 1))))
            (setq child (+ child 1)))
          (unless (op "invoke" comp (op "[]" first hole) (op "[]" first child)) (ret))
          ("std::iter_swap" (op "+" first hole) (op "+" first child))
          (setq hole child))))
    (:function "__push_heap" ((first I) (count ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (let ((i (op "-" count 1)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (let ((parent (truncate (- i 1) 2)))
            (declare (type ("iter_difference_t" I) parent))
            (unless (op "<" (op "[]" first parent) (op "[]" first i)) (ret))
            ("std::iter_swap" (op "+" first parent) (op "+" first i))
            (setq i parent)))))
    (:function "__push_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((i (op "-" count 1)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (let ((parent (truncate (- i 1) 2)))
            (declare (type ("iter_difference_t" I) parent))
            (unless (op "invoke" comp (op "[]" first parent) (op "[]" first i)) (ret))
            ("std::iter_swap" (op "+" first parent) (op "+" first i))
            (setq i parent)))))
    (:function "__make_heap" ((first I) (count ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (let ((i (truncate count 2)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (setq i (- i 1))
          ("std::__sift_down" first count i ))))
    (:function "__make_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((i (truncate count 2)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (setq i (- i 1))
          ("std::__sift_down" first count i comp))))
    (:function "__pop_heap" ((first I) (count ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (when (> count 1)
        ("std::iter_swap" first (op "+" first (- count 1)))
        ("std::__sift_down" first (- count 1) 0 )))
    (:function "__pop_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (> count 1)
        ("std::iter_swap" first (op "+" first (- count 1)))
        ("std::__sift_down" first (- count 1) 0 comp)))
    (:function "__sort_heap" ((first I) (count ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (loop while (> count 1) do
        ("std::__pop_heap" first count )
        (setq count (- count 1))))
    (:function "__sort_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (loop while (> count 1) do
        ("std::__pop_heap" first count comp)
        (setq count (- count 1))))
    (:function "__select" ((first I) (nth I) (last I)) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (loop while (> (op "-" last first) 1) do
        (let ((pivot (op "-" last 1)) (low first) (i first) (high (op "-" last 1)))
          (declare (type I pivot low i high))
          ;; the middle element, which a sorted range does not defeat, waits at the end
          ("std::iter_swap" (op "+" first (truncate (op "-" last first) 2)) pivot)
          (loop while (op "<" i high) do
            (cond ((op "<" (deref i) (deref pivot))
                   ("std::iter_swap" low i)
                   (op "++" low)
                   (op "++" i))
                  ((op "<" (deref pivot) (deref i))
                   (op "--" high)
                   ("std::iter_swap" i high))
                  (t (op "++" i))))
          ("std::iter_swap" high pivot)
          (cond ((op "<" nth low) (setq last low))
                ((op "<" high nth) (setq first high) (op "++" first))
                (t (ret))))))
    (:function "__select" ((first I) (nth I) (last I) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (loop while (> (op "-" last first) 1) do
        (let ((pivot (op "-" last 1)) (low first) (i first) (high (op "-" last 1)))
          (declare (type I pivot low i high))
          ;; the middle element, which a sorted range does not defeat, waits at the end
          ("std::iter_swap" (op "+" first (truncate (op "-" last first) 2)) pivot)
          (loop while (op "<" i high) do
            (cond ((op "invoke" comp (deref i) (deref pivot))
                   ("std::iter_swap" low i)
                   (op "++" low)
                   (op "++" i))
                  ((op "invoke" comp (deref pivot) (deref i))
                   (op "--" high)
                   ("std::iter_swap" i high))
                  (t (op "++" i))))
          ("std::iter_swap" high pivot)
          (cond ((op "<" nth low) (setq last low))
                ((op "<" high nth) (setq first high) (op "++" first))
                (t (ret))))))
    (:function "__merge_in_place" ((first I) (middle I) (last I) (len1 ("iter_difference_t" I))
            (len2 ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (when (or (= len1 0) (= len2 0)) (ret))
      (when (= (+ len1 len2) 2)
        (when (op "<" (deref middle) (deref first)) ("std::iter_swap" first middle))
        (ret))
      (let ((cut1 first) (cut2 middle) (len11 0) (len22 0))
        (declare (type I cut1 cut2) (type ("iter_difference_t" I) len11 len22))
        (if (> len1 len2)
            (progn
              (setq len11 (truncate len1 2))
              ("std::advance" cut1 len11)
              (op "=" cut2 ("std::lower_bound" middle last (deref cut1)))
              (setq len22 ("std::distance" middle cut2)))
            (progn
              (setq len22 (truncate len2 2))
              ("std::advance" cut2 len22)
              (op "=" cut1 ("std::upper_bound" first middle (deref cut2)))
              (setq len11 ("std::distance" first cut1))))
        (let ((mid ("std::rotate" cut1 middle cut2)))
          (declare (type I mid))
          ("std::__merge_in_place" first cut1 mid len11 len22 )
          ("std::__merge_in_place" mid cut2 last (- len1 len11) (- len2 len22) ))))
    (:function "__merge_in_place" ((first I) (middle I) (last I) (len1 ("iter_difference_t" I))
            (len2 ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (or (= len1 0) (= len2 0)) (ret))
      (when (= (+ len1 len2) 2)
        (when (op "invoke" comp (deref middle) (deref first)) ("std::iter_swap" first middle))
        (ret))
      (let ((cut1 first) (cut2 middle) (len11 0) (len22 0))
        (declare (type I cut1 cut2) (type ("iter_difference_t" I) len11 len22))
        (if (> len1 len2)
            (progn
              (setq len11 (truncate len1 2))
              ("std::advance" cut1 len11)
              (op "=" cut2 ("std::lower_bound" middle last (deref cut1) comp))
              (setq len22 ("std::distance" middle cut2)))
            (progn
              (setq len22 (truncate len2 2))
              ("std::advance" cut2 len22)
              (op "=" cut1 ("std::upper_bound" first middle (deref cut2) comp))
              (setq len11 ("std::distance" first cut1))))
        (let ((mid ("std::rotate" cut1 middle cut2)))
          (declare (type I mid))
          ("std::__merge_in_place" first cut1 mid len11 len22 comp)
          ("std::__merge_in_place" mid cut2 last (- len1 len11) (- len2 len22) comp))))
    (:function "__stable_sort" ((first I) (count ("iter_difference_t" I))) :void
      (:clause "[alg.sorting]" :template ((:type I)) :constexpr t)
      (when (< count 2) (ret))
      (let ((half (truncate count 2)) (middle first) (last first))
        (declare (type ("iter_difference_t" I) half) (type I middle last))
        ("std::advance" middle half)
        ("std::advance" last count)
        ("std::__stable_sort" first half )
        ("std::__stable_sort" middle (- count half) )
        ("std::__merge_in_place" first middle last half (- count half) )))
    (:function "__stable_sort" ((first I) (count ("iter_difference_t" I)) (comp (:ref Compare))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (< count 2) (ret))
      (let ((half (truncate count 2)) (middle first) (last first))
        (declare (type ("iter_difference_t" I) half) (type I middle last))
        ("std::advance" middle half)
        ("std::advance" last count)
        ("std::__stable_sort" first half comp)
        ("std::__stable_sort" middle (- count half) comp)
        ("std::__merge_in_place" first middle last half (- count half) comp)))
    (:function "sort" ((first I) (last I)) :void
      (:clause "[sort]" :template ((:type I)) :constexpr t)
      (let ((count (op "-" last first)))
        (declare (type ("iter_difference_t" I) count))
        ("std::__make_heap" first count)
        ("std::__sort_heap" first count)))
    (:function "sort" ((exec (:rref EP)) (first I) (last I)) :void
      (:clause "[sort]" :template ((:type EP) (:type I)) :requires ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::sort" first last)))
    (:function "sort" ((first I) (last I) (comp Compare)) :void
      (:clause "[sort]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((count (op "-" last first)))
        (declare (type ("iter_difference_t" I) count))
        ("std::__make_heap" first count comp)
        ("std::__sort_heap" first count comp)))
    (:function "sort" ((exec (:rref EP)) (first I) (last I) (comp Compare)) :void
      (:clause "[sort]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::sort" first last comp)))
    (:function "stable_sort" ((first I) (last I)) :void
      (:clause "[stable.sort]" :template ((:type I)))
      ("std::__stable_sort" first (op "-" last first)))
    (:function "stable_sort" ((exec (:rref EP)) (first I) (last I)) :void
      (:clause "[stable.sort]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::stable_sort" first last)))
    (:function "stable_sort" ((first I) (last I) (comp Compare)) :void
      (:clause "[stable.sort]" :template ((:type I) (:type Compare)))
      ("std::__stable_sort" first (op "-" last first) comp))
    (:function "stable_sort" ((exec (:rref EP)) (first I) (last I) (comp Compare)) :void
      (:clause "[stable.sort]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::stable_sort" first last comp)))
    (:function "partial_sort" ((first I) (middle I) (last I)) :void
      (:clause "[partial.sort]" :template ((:type I)) :constexpr t)
      (let ((count (op "-" middle first)) (i middle))
        (declare (type ("iter_difference_t" I) count) (type I i))
        (when (= count 0) (ret))
        ("std::__make_heap" first count)
        (loop while (op "!=" i last) do
          (when (op "<" (deref i) (deref first))
            ("std::iter_swap" i first)
            ("std::__sift_down" first count 0))
          (op "++" i))
        ("std::__sort_heap" first count)))
    (:function "partial_sort" ((exec (:rref EP)) (first I) (middle I) (last I)) :void
      (:clause "[partial.sort]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::partial_sort" first middle last)))
    (:function "partial_sort" ((first I) (middle I) (last I) (comp Compare)) :void
      (:clause "[partial.sort]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((count (op "-" middle first)) (i middle))
        (declare (type ("iter_difference_t" I) count) (type I i))
        (when (= count 0) (ret))
        ("std::__make_heap" first count comp)
        (loop while (op "!=" i last) do
          (when (op "invoke" comp (deref i) (deref first))
            ("std::iter_swap" i first)
            ("std::__sift_down" first count 0 comp))
          (op "++" i))
        ("std::__sort_heap" first count comp)))
    (:function "partial_sort" ((exec (:rref EP)) (first I) (middle I) (last I) (comp Compare)) :void
      (:clause "[partial.sort]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::partial_sort" first middle last comp)))
    (:function "partial_sort_copy" ((first I) (last I) (out I2) (out_last I2)) I2
      (:clause "[partial.sort.copy]" :template ((:type I) (:type I2)) :constexpr t :mandates (requires () (:expr (op "=" (deref out) (deref first)))))
      (let ((count 0) (room (op "-" out_last out)))
        (declare (type ("iter_difference_t" I2) count room))
        (when (= room 0) (ret out))
        (loop while (and (op "!=" first last) (< count room)) do
          (op "=" (op "[]" out count) (deref first))
          (op "++" first)
          (setq count (+ count 1)))
        ("std::__make_heap" out count)
        (loop while (op "!=" first last) do
          (when (op "<" (deref first) (deref out))
            (op "=" (deref out) (deref first))
            ("std::__sift_down" out count 0))
          (op "++" first))
        ("std::__sort_heap" out count)
        (ret (op "+" out count))))
    (:function "partial_sort_copy" ((exec (:rref EP)) (first I) (last I) (out I2) (out_last I2)) I2
      (:clause "[partial.sort.copy]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref out) (deref first)))))
      (terminate-on-throw (ret ("std::partial_sort_copy" first last out out_last))))
    (:function "partial_sort_copy" ((first I) (last I) (out I2) (out_last I2) (comp Compare)) I2
      (:clause "[partial.sort.copy]" :template ((:type I) (:type I2) (:type Compare)) :constexpr t :mandates (requires () (:expr (op "=" (deref out) (deref first)))))
      (let ((count 0) (room (op "-" out_last out)))
        (declare (type ("iter_difference_t" I2) count room))
        (when (= room 0) (ret out))
        (loop while (and (op "!=" first last) (< count room)) do
          (op "=" (op "[]" out count) (deref first))
          (op "++" first)
          (setq count (+ count 1)))
        ("std::__make_heap" out count comp)
        (loop while (op "!=" first last) do
          (when (op "invoke" comp (deref first) (deref out))
            (op "=" (deref out) (deref first))
            ("std::__sift_down" out count 0 comp))
          (op "++" first))
        ("std::__sort_heap" out count comp)
        (ret (op "+" out count))))
    (:function "partial_sort_copy" ((exec (:rref EP)) (first I) (last I) (out I2) (out_last I2) (comp Compare)) I2
      (:clause "[partial.sort.copy]" :template ((:type EP) (:type I) (:type I2) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref out) (deref first)))))
      (terminate-on-throw (ret ("std::partial_sort_copy" first last out out_last comp))))
    (:function "is_sorted" ((first I) (last I)) :bool
      (:clause "[is.sorted]" :template ((:type I)) :constexpr t)
      (ret (op "==" ("std::is_sorted_until" first last) last)))
    (:function "is_sorted" ((exec (:rref EP)) (first I) (last I)) :bool
      (:clause "[is.sorted]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_sorted" first last))))
    (:function "is_sorted" ((first I) (last I) (comp Compare)) :bool
      (:clause "[is.sorted]" :template ((:type I) (:type Compare)) :constexpr t)
      (ret (op "==" ("std::is_sorted_until" first last comp) last)))
    (:function "is_sorted" ((exec (:rref EP)) (first I) (last I) (comp Compare)) :bool
      (:clause "[is.sorted]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_sorted" first last comp))))
    (:function "is_sorted_until" ((first I) (last I)) I
      (:clause "[is.sorted]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((after first))
        (declare (type I after))
        (op "++" after)
        (loop while (op "!=" after last) do
          (when (op "<" (deref after) (deref first)) (ret after))
          (op "=" first after)
          (op "++" after))
        (ret after)))
    (:function "is_sorted_until" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[is.sorted]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_sorted_until" first last))))
    (:function "is_sorted_until" ((first I) (last I) (comp Compare)) I
      (:clause "[is.sorted]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((after first))
        (declare (type I after))
        (op "++" after)
        (loop while (op "!=" after last) do
          (when (op "invoke" comp (deref after) (deref first)) (ret after))
          (op "=" first after)
          (op "++" after))
        (ret after)))
    (:function "is_sorted_until" ((exec (:rref EP)) (first I) (last I) (comp Compare)) I
      (:clause "[is.sorted]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_sorted_until" first last comp))))
    (:function "nth_element" ((first I) (nth I) (last I)) :void
      (:clause "[alg.nth.element]" :template ((:type I)) :constexpr t)
      (unless (op "==" nth last) ("std::__select" first nth last)))
    (:function "nth_element" ((exec (:rref EP)) (first I) (nth I) (last I)) :void
      (:clause "[alg.nth.element]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::nth_element" first nth last)))
    (:function "nth_element" ((first I) (nth I) (last I) (comp Compare)) :void
      (:clause "[alg.nth.element]" :template ((:type I) (:type Compare)) :constexpr t)
      (unless (op "==" nth last) ("std::__select" first nth last comp)))
    (:function "nth_element" ((exec (:rref EP)) (first I) (nth I) (last I) (comp Compare)) :void
      (:clause "[alg.nth.element]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::nth_element" first nth last comp)))
    (:function "lower_bound" ((first I) (last I) (value (:ref (:const T)))) I
      (:clause "[lower.bound]" :template ((:type I) (:type T)) :constexpr t)
      (let ((count ("std::distance" first last)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 0) do
          (let ((it first) (step (truncate count 2)))
            (declare (type I it) (type ("iter_difference_t" I) step))
            ("std::advance" it step)
            (if (op "<" (deref it) value)
                (progn
                  (op "++" it)
                  (op "=" first it)
                  (setq count (- count (+ step 1))))
                (setq count step))))
        (ret first)))
    (:function "lower_bound" ((first I) (last I) (value (:ref (:const T))) (comp Compare)) I
      (:clause "[lower.bound]" :template ((:type I) (:type T) (:type Compare)) :constexpr t)
      (let ((count ("std::distance" first last)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 0) do
          (let ((it first) (step (truncate count 2)))
            (declare (type I it) (type ("iter_difference_t" I) step))
            ("std::advance" it step)
            (if (op "invoke" comp (deref it) value)
                (progn
                  (op "++" it)
                  (op "=" first it)
                  (setq count (- count (+ step 1))))
                (setq count step))))
        (ret first)))
    (:function "upper_bound" ((first I) (last I) (value (:ref (:const T)))) I
      (:clause "[upper.bound]" :template ((:type I) (:type T)) :constexpr t)
      (let ((count ("std::distance" first last)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 0) do
          (let ((it first) (step (truncate count 2)))
            (declare (type I it) (type ("iter_difference_t" I) step))
            ("std::advance" it step)
            (if (op "<" value (deref it))
                (setq count step)
                (progn
                  (op "++" it)
                  (op "=" first it)
                  (setq count (- count (+ step 1)))))))
        (ret first)))
    (:function "upper_bound" ((first I) (last I) (value (:ref (:const T))) (comp Compare)) I
      (:clause "[upper.bound]" :template ((:type I) (:type T) (:type Compare)) :constexpr t)
      (let ((count ("std::distance" first last)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 0) do
          (let ((it first) (step (truncate count 2)))
            (declare (type I it) (type ("iter_difference_t" I) step))
            ("std::advance" it step)
            (if (op "invoke" comp value (deref it))
                (setq count step)
                (progn
                  (op "++" it)
                  (op "=" first it)
                  (setq count (- count (+ step 1)))))))
        (ret first)))
    (:function "equal_range" ((first I) (last I) (value (:ref (:const T)))) ("pair" I I)
      (:clause "[equal.range]" :template ((:type I) (:type T)) :constexpr t)
      (ret (make ("pair" I I)
                 ("std::lower_bound" first last value)
                 ("std::upper_bound" first last value))))
    (:function "equal_range" ((first I) (last I) (value (:ref (:const T))) (comp Compare)) ("pair" I I)
      (:clause "[equal.range]" :template ((:type I) (:type T) (:type Compare)) :constexpr t)
      (ret (make ("pair" I I)
                 ("std::lower_bound" first last value comp)
                 ("std::upper_bound" first last value comp))))
    (:function "binary_search" ((first I) (last I) (value (:ref (:const T)))) :bool
      (:clause "[binary.search]" :template ((:type I) (:type T)) :constexpr t)
      (op "=" first ("std::lower_bound" first last value))
      (ret (and (op "!=" first last) (not (op "<" value (deref first))))))
    (:function "binary_search" ((first I) (last I) (value (:ref (:const T))) (comp Compare)) :bool
      (:clause "[binary.search]" :template ((:type I) (:type T) (:type Compare)) :constexpr t)
      (op "=" first ("std::lower_bound" first last value comp))
      (ret (and (op "!=" first last) (not (op "invoke" comp value (deref first))))))
    (:function "is_partitioned" ((first I) (last I) (pred Pred)) :bool
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first last) (op "invoke" pred (deref first))) do (op "++" first))
      (loop while (op "!=" first last) do
        (when (op "invoke" pred (deref first)) (ret nil))
        (op "++" first))
      (ret t))
    (:function "is_partitioned" ((exec (:rref EP)) (first I) (last I) (pred Pred)) :bool
      (:clause "[alg.partitions]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_partitioned" first last pred))))
    (:function "partition" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred)) :constexpr t)
      (loop while (and (op "!=" first last) (op "invoke" pred (deref first))) do (op "++" first))
      (when (op "==" first last) (ret first))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (loop while (op "!=" i last) do
          (when (op "invoke" pred (deref i))
            ("std::iter_swap" i first)
            (op "++" first))
          (op "++" i))
        (ret first)))
    (:function "partition" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.partitions]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::partition" first last pred))))
    (:function "__stable_partition" ((first I) (count ("iter_difference_t" I)) (pred (:ref Pred))) I
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred)) :constexpr t)
      (when (= count 1)
        (when (op "invoke" pred (deref first)) (op "++" first))
        (ret first))
      (let ((half (truncate count 2)) (middle first))
        (declare (type ("iter_difference_t" I) half) (type I middle))
        ("std::advance" middle half)
        (let ((left ("std::__stable_partition" first half pred))
              (right ("std::__stable_partition" middle (- count half) pred)))
          (declare (type I left right))
          (ret ("std::rotate" left middle right)))))
    (:function "stable_partition" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred)))
      (when (op "==" first last) (ret first))
      (ret ("std::__stable_partition" first ("std::distance" first last) pred)))
    (:function "stable_partition" ((exec (:rref EP)) (first I) (last I) (pred Pred)) I
      (:clause "[alg.partitions]" :template ((:type EP) (:type I) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::stable_partition" first last pred))))
    (:function "partition_copy" ((first I) (last I) (out_true O) (out_false O2) (pred Pred)) ("pair" O O2)
      (:clause "[alg.partitions]" :template ((:type I) (:type O) (:type O2) (:type Pred)) :constexpr t :mandates (requires () (:expr (op "=" (deref out_true) (deref first))) (:expr (op "=" (deref out_false) (deref first)))))
      (loop while (op "!=" first last) do
        (if (op "invoke" pred (deref first))
            (progn (op "=" (deref out_true) (deref first)) (op "++" out_true))
            (progn (op "=" (deref out_false) (deref first)) (op "++" out_false)))
        (op "++" first))
      (ret (make ("pair" O O2) out_true out_false)))
    (:function "partition_copy" ((exec (:rref EP)) (first I) (last I) (out_true O) (out_false O2) (pred Pred))
      ("pair" O O2)
      (:clause "[alg.partitions]" :template ((:type EP) (:type I) (:type O) (:type O2) (:type Pred)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)) :mandates (requires () (:expr (op "=" (deref out_true) (deref first))) (:expr (op "=" (deref out_false) (deref first)))))
      (terminate-on-throw (ret ("std::partition_copy" first last out_true out_false pred))))
    (:function "partition_point" ((first I) (last I) (pred Pred)) I
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred)) :constexpr t)
      (let ((count ("std::distance" first last)))
        (declare (type ("iter_difference_t" I) count))
        (loop while (> count 0) do
          (let ((it first) (step (truncate count 2)))
            (declare (type I it) (type ("iter_difference_t" I) step))
            ("std::advance" it step)
            (if (op "invoke" pred (deref it))
                (progn
                  (op "++" it)
                  (op "=" first it)
                  (setq count (- count (+ step 1))))
                (setq count step))))
        (ret first)))
    (:function "merge" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[alg.merge]" :template ((:type I) (:type I2) (:type O)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (if (op "<" (deref first2) (deref first1))
            (progn (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
            (progn (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "merge" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[alg.merge]" :template ((:type EP) (:type I) (:type I2) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::merge" first1 last1 first2 last2 result))))
    (:function "merge" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[alg.merge]" :template ((:type I) (:type I2) (:type O) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (if (op "invoke" comp (deref first2) (deref first1))
            (progn (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
            (progn (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "merge" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[alg.merge]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::merge" first1 last1 first2 last2 result comp))))
    (:function "inplace_merge" ((first I) (middle I) (last I)) :void
      (:clause "[alg.merge]" :template ((:type I)))
      ("std::__merge_in_place" first middle last ("std::distance" first middle) ("std::distance" middle last)))
    (:function "inplace_merge" ((exec (:rref EP)) (first I) (middle I) (last I)) :void
      (:clause "[alg.merge]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::inplace_merge" first middle last)))
    (:function "inplace_merge" ((first I) (middle I) (last I) (comp Compare)) :void
      (:clause "[alg.merge]" :template ((:type I) (:type Compare)))
      ("std::__merge_in_place" first middle last ("std::distance" first middle) ("std::distance" middle last) comp))
    (:function "inplace_merge" ((exec (:rref EP)) (first I) (middle I) (last I) (comp Compare)) :void
      (:clause "[alg.merge]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw ("std::inplace_merge" first middle last comp)))
    (:function "includes" ((first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[includes]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (op "!=" first2 last2) do
        (when (or (op "==" first1 last1) (op "<" (deref first2) (deref first1))) (ret nil))
        (unless (op "<" (deref first1) (deref first2)) (op "++" first2))
        (op "++" first1))
      (ret t))
    (:function "includes" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[includes]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::includes" first1 last1 first2 last2))))
    (:function "includes" ((first1 I) (last1 I) (first2 I2) (last2 I2) (comp Compare)) :bool
      (:clause "[includes]" :template ((:type I) (:type I2) (:type Compare)) :constexpr t)
      (loop while (op "!=" first2 last2) do
        (when (or (op "==" first1 last1) (op "invoke" comp (deref first2) (deref first1))) (ret nil))
        (unless (op "invoke" comp (deref first1) (deref first2)) (op "++" first2))
        (op "++" first1))
      (ret t))
    (:function "includes" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (comp Compare)) :bool
      (:clause "[includes]" :template ((:type EP) (:type I) (:type I2) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::includes" first1 last1 first2 last2 comp))))
    (:function "set_union" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.union]" :template ((:type I) (:type I2) (:type O)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "<" (deref first1) (deref first2)) (progn (op "=" (deref result) (deref first1)) (op "++" result))
                (op "++" first1))
              ((op "<" (deref first2) (deref first1)) (progn (op "=" (deref result) (deref first2)) (op "++" result))
                (op "++" first2))
              (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "set_union" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.union]" :template ((:type EP) (:type I) (:type I2) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_union" first1 last1 first2 last2 result))))
    (:function "set_union" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[set.union]" :template ((:type I) (:type I2) (:type O) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "invoke" comp (deref first1) (deref first2))
                (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
              ((op "invoke" comp (deref first2) (deref first1))
                (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
              (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "set_union" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare))
      O
      (:clause "[set.union]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_union" first1 last1 first2 last2 result comp))))
    (:function "set_intersection" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.intersection]" :template ((:type I) (:type I2) (:type O)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "<" (deref first1) (deref first2)) (progn) (op "++" first1))
              ((op "<" (deref first2) (deref first1)) (progn) (op "++" first2))
              (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1) (op "++" first2))))
      (ret result))
    (:function "set_intersection" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.intersection]" :template ((:type EP) (:type I) (:type I2) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_intersection" first1 last1 first2 last2 result))))
    (:function "set_intersection" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[set.intersection]" :template ((:type I) (:type I2) (:type O) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "invoke" comp (deref first1) (deref first2)) (progn) (op "++" first1))
              ((op "invoke" comp (deref first2) (deref first1)) (progn) (op "++" first2))
              (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1) (op "++" first2))))
      (ret result))
    (:function "set_intersection" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)
             (comp Compare)) O
      (:clause "[set.intersection]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_intersection" first1 last1 first2 last2 result comp))))
    (:function "set_difference" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.difference]" :template ((:type I) (:type I2) (:type O)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "<" (deref first1) (deref first2)) (progn (op "=" (deref result) (deref first1)) (op "++" result))
                (op "++" first1))
              ((op "<" (deref first2) (deref first1)) (progn) (op "++" first2))
              (t (progn) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (ret result))
    (:function "set_difference" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.difference]" :template ((:type EP) (:type I) (:type I2) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_difference" first1 last1 first2 last2 result))))
    (:function "set_difference" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[set.difference]" :template ((:type I) (:type I2) (:type O) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "invoke" comp (deref first1) (deref first2))
                (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
              ((op "invoke" comp (deref first2) (deref first1)) (progn) (op "++" first2))
              (t (progn) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (ret result))
    (:function "set_difference" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)
             (comp Compare)) O
      (:clause "[set.difference]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_difference" first1 last1 first2 last2 result comp))))
    (:function "set_symmetric_difference" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O)) O
      (:clause "[set.symmetric.difference]" :template ((:type I) (:type I2) (:type O)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "<" (deref first1) (deref first2)) (progn (op "=" (deref result) (deref first1)) (op "++" result))
                (op "++" first1))
              ((op "<" (deref first2) (deref first1)) (progn (op "=" (deref result) (deref first2)) (op "++" result))
                (op "++" first2))
              (t (progn) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "set_symmetric_difference" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O))
      O
      (:clause "[set.symmetric.difference]" :template ((:type EP) (:type I) (:type I2) (:type O)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_symmetric_difference" first1 last1 first2 last2 result))))
    (:function "set_symmetric_difference" ((first1 I) (last1 I) (first2 I2) (last2 I2) (result O) (comp Compare)) O
      (:clause "[set.symmetric.difference]" :template ((:type I) (:type I2) (:type O) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (cond ((op "invoke" comp (deref first1) (deref first2))
                (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
              ((op "invoke" comp (deref first2) (deref first1))
                (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
              (t (progn) (op "++" first1) (op "++" first2))))
      (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
        (op "++" first1))
      (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
        (op "++" first2))
      (ret result))
    (:function "set_symmetric_difference" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (result O)
             (comp Compare)) O
      (:clause "[set.symmetric.difference]" :template ((:type EP) (:type I) (:type I2) (:type O) (:type Compare))
       :requires ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::set_symmetric_difference" first1 last1 first2 last2 result comp))))
    (:function "push_heap" ((first I) (last I)) :void
      (:clause "[push.heap]" :template ((:type I)) :constexpr t)
      ("std::__push_heap" first (op "-" last first)))
    (:function "push_heap" ((first I) (last I) (comp Compare)) :void
      (:clause "[push.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      ("std::__push_heap" first (op "-" last first) comp))
    (:function "pop_heap" ((first I) (last I)) :void
      (:clause "[pop.heap]" :template ((:type I)) :constexpr t)
      ("std::__pop_heap" first (op "-" last first)))
    (:function "pop_heap" ((first I) (last I) (comp Compare)) :void
      (:clause "[pop.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      ("std::__pop_heap" first (op "-" last first) comp))
    (:function "make_heap" ((first I) (last I)) :void
      (:clause "[make.heap]" :template ((:type I)) :constexpr t)
      ("std::__make_heap" first (op "-" last first)))
    (:function "make_heap" ((first I) (last I) (comp Compare)) :void
      (:clause "[make.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      ("std::__make_heap" first (op "-" last first) comp))
    (:function "sort_heap" ((first I) (last I)) :void
      (:clause "[sort.heap]" :template ((:type I)) :constexpr t)
      ("std::__sort_heap" first (op "-" last first)))
    (:function "sort_heap" ((first I) (last I) (comp Compare)) :void
      (:clause "[sort.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      ("std::__sort_heap" first (op "-" last first) comp))
    (:function "is_heap" ((first I) (last I)) :bool
      (:clause "[is.heap]" :template ((:type I)) :constexpr t)
      (ret (op "==" ("std::is_heap_until" first last) last)))
    (:function "is_heap" ((exec (:rref EP)) (first I) (last I)) :bool
      (:clause "[is.heap]" :template ((:type EP) (:type I)) :requires ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_heap" first last))))
    (:function "is_heap" ((first I) (last I) (comp Compare)) :bool
      (:clause "[is.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      (ret (op "==" ("std::is_heap_until" first last comp) last)))
    (:function "is_heap" ((exec (:rref EP)) (first I) (last I) (comp Compare)) :bool
      (:clause "[is.heap]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_heap" first last comp))))
    (:function "is_heap_until" ((first I) (last I)) I
      (:clause "[is.heap]" :template ((:type I)) :constexpr t)
      (let ((count (op "-" last first)) (i 1))
        (declare (type ("iter_difference_t" I) count i))
        (loop while (< i count) do
          (when (op "<" (op "[]" first (truncate (- i 1) 2)) (op "[]" first i)) (ret (op "+" first i)))
          (setq i (+ i 1)))
        (ret last)))
    (:function "is_heap_until" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[is.heap]" :template ((:type EP) (:type I)) :requires ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_heap_until" first last))))
    (:function "is_heap_until" ((first I) (last I) (comp Compare)) I
      (:clause "[is.heap]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((count (op "-" last first)) (i 1))
        (declare (type ("iter_difference_t" I) count i))
        (loop while (< i count) do
          (when (op "invoke" comp (op "[]" first (truncate (- i 1) 2)) (op "[]" first i)) (ret (op "+" first i)))
          (setq i (+ i 1)))
        (ret last)))
    (:function "is_heap_until" ((exec (:rref EP)) (first I) (last I) (comp Compare)) I
      (:clause "[is.heap]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::is_heap_until" first last comp))))
    (:function "min" ((a (:ref (:const T))) (b (:ref (:const T)))) (:ref (:const T))
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (if (op "<" b a) (ret b) (ret a)))
    (:function "min" ((a (:ref (:const T))) (b (:ref (:const T))) (comp Compare)) (:ref (:const T))
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (if (op "invoke" comp b a) (ret b) (ret a)))
    (:function "max" ((a (:ref (:const T))) (b (:ref (:const T)))) (:ref (:const T))
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (if (op "<" a b) (ret b) (ret a)))
    (:function "max" ((a (:ref (:const T))) (b (:ref (:const T))) (comp Compare)) (:ref (:const T))
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (if (op "invoke" comp a b) (ret b) (ret a)))
    (:function "minmax" ((a (:ref (:const T))) (b (:ref (:const T)))) ("pair" (:ref (:const T)) (:ref (:const T)))
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (if (op "<" b a)
          (ret (make ("pair" (:ref (:const T)) (:ref (:const T))) b a))
          (ret (make ("pair" (:ref (:const T)) (:ref (:const T))) a b))))
    (:function "minmax" ((a (:ref (:const T))) (b (:ref (:const T))) (comp Compare))
      ("pair" (:ref (:const T)) (:ref (:const T)))
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (if (op "invoke" comp b a)
          (ret (make ("pair" (:ref (:const T)) (:ref (:const T))) b a))
          (ret (make ("pair" (:ref (:const T)) (:ref (:const T))) a b))))
    (:function "min" ((r ("initializer_list" T))) T
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (ret (deref ("std::min_element" (mcall r "begin") (mcall r "end")))))
    (:function "min" ((r ("initializer_list" T)) (comp Compare)) T
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (ret (deref ("std::min_element" (mcall r "begin") (mcall r "end") comp))))
    (:function "max" ((r ("initializer_list" T))) T
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (ret (deref ("std::max_element" (mcall r "begin") (mcall r "end")))))
    (:function "max" ((r ("initializer_list" T)) (comp Compare)) T
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (ret (deref ("std::max_element" (mcall r "begin") (mcall r "end") comp))))
    (:function "minmax" ((r ("initializer_list" T))) ("pair" T T)
      (:clause "[alg.min.max]" :template ((:type T)) :constexpr t)
      (let ((found ("std::minmax_element" (mcall r "begin") (mcall r "end"))))
        (declare (type ("pair" (:ptr (:const T)) (:ptr (:const T))) found))
        (ret (make ("pair" T T) (deref (field found "first")) (deref (field found "second"))))))
    (:function "minmax" ((r ("initializer_list" T)) (comp Compare)) ("pair" T T)
      (:clause "[alg.min.max]" :template ((:type T) (:type Compare)) :constexpr t)
      (let ((found ("std::minmax_element" (mcall r "begin") (mcall r "end") comp)))
        (declare (type ("pair" (:ptr (:const T)) (:ptr (:const T))) found))
        (ret (make ("pair" T T) (deref (field found "first")) (deref (field found "second"))))))
    (:function "min_element" ((first I) (last I)) I
      (:clause "[alg.min.max]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((best first))
        (declare (type I best))
        (op "++" first)
        (loop while (op "!=" first last) do
          (when (op "<" (deref first) (deref best)) (op "=" best first))
          (op "++" first))
        (ret best)))
    (:function "min_element" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[alg.min.max]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::min_element" first last))))
    (:function "min_element" ((first I) (last I) (comp Compare)) I
      (:clause "[alg.min.max]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((best first))
        (declare (type I best))
        (op "++" first)
        (loop while (op "!=" first last) do
          (when (op "invoke" comp (deref first) (deref best)) (op "=" best first))
          (op "++" first))
        (ret best)))
    (:function "min_element" ((exec (:rref EP)) (first I) (last I) (comp Compare)) I
      (:clause "[alg.min.max]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::min_element" first last comp))))
    (:function "max_element" ((first I) (last I)) I
      (:clause "[alg.min.max]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((best first))
        (declare (type I best))
        (op "++" first)
        (loop while (op "!=" first last) do
          (when (op "<" (deref best) (deref first)) (op "=" best first))
          (op "++" first))
        (ret best)))
    (:function "max_element" ((exec (:rref EP)) (first I) (last I)) I
      (:clause "[alg.min.max]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::max_element" first last))))
    (:function "max_element" ((first I) (last I) (comp Compare)) I
      (:clause "[alg.min.max]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (op "==" first last) (ret first))
      (let ((best first))
        (declare (type I best))
        (op "++" first)
        (loop while (op "!=" first last) do
          (when (op "invoke" comp (deref best) (deref first)) (op "=" best first))
          (op "++" first))
        (ret best)))
    (:function "max_element" ((exec (:rref EP)) (first I) (last I) (comp Compare)) I
      (:clause "[alg.min.max]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::max_element" first last comp))))
    (:function "minmax_element" ((first I) (last I)) ("pair" I I)
      (:clause "[alg.min.max]" :template ((:type I)) :constexpr t)
      (let ((low first) (high first))
        (declare (type I low high))
        (when (op "!=" first last) (op "++" first))
        (loop while (op "!=" first last) do
          (let ((i first))
            (declare (type I i))
            (op "++" first)
            (if (op "==" first last)
                (cond ((op "<" (deref i) (deref low)) (op "=" low i))
                      ((not (op "<" (deref i) (deref high))) (op "=" high i)))
                (progn
                  (if (op "<" (deref first) (deref i))
                      (progn
                        (when (op "<" (deref first) (deref low)) (op "=" low first))
                        (unless (op "<" (deref i) (deref high)) (op "=" high i)))
                      (progn
                        (when (op "<" (deref i) (deref low)) (op "=" low i))
                        (unless (op "<" (deref first) (deref high)) (op "=" high first))))
                  (op "++" first)))))
        (ret (make ("pair" I I) low high))))
    (:function "minmax_element" ((exec (:rref EP)) (first I) (last I)) ("pair" I I)
      (:clause "[alg.min.max]" :template ((:type EP) (:type I)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::minmax_element" first last))))
    (:function "minmax_element" ((first I) (last I) (comp Compare)) ("pair" I I)
      (:clause "[alg.min.max]" :template ((:type I) (:type Compare)) :constexpr t)
      (let ((low first) (high first))
        (declare (type I low high))
        (when (op "!=" first last) (op "++" first))
        (loop while (op "!=" first last) do
          (let ((i first))
            (declare (type I i))
            (op "++" first)
            (if (op "==" first last)
                (cond ((op "invoke" comp (deref i) (deref low)) (op "=" low i))
                      ((not (op "invoke" comp (deref i) (deref high))) (op "=" high i)))
                (progn
                  (if (op "invoke" comp (deref first) (deref i))
                      (progn
                        (when (op "invoke" comp (deref first) (deref low)) (op "=" low first))
                        (unless (op "invoke" comp (deref i) (deref high)) (op "=" high i)))
                      (progn
                        (when (op "invoke" comp (deref i) (deref low)) (op "=" low i))
                        (unless (op "invoke" comp (deref first) (deref high)) (op "=" high first))))
                  (op "++" first)))))
        (ret (make ("pair" I I) low high))))
    (:function "minmax_element" ((exec (:rref EP)) (first I) (last I) (comp Compare)) ("pair" I I)
      (:clause "[alg.min.max]" :template ((:type EP) (:type I) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::minmax_element" first last comp))))
    (:function "clamp" ((v (:ref (:const T))) (lo (:ref (:const T))) (hi (:ref (:const T)))) (:ref (:const T))
      (:clause "[alg.clamp]" :template ((:type T)) :constexpr t)
      (cond ((op "<" v lo) (ret lo))
            ((op "<" hi v) (ret hi))
            (t (ret v))))
    (:function "clamp" ((v (:ref (:const T))) (lo (:ref (:const T))) (hi (:ref (:const T))) (comp Compare))
      (:ref (:const T))
      (:clause "[alg.clamp]" :template ((:type T) (:type Compare)) :constexpr t)
      (cond ((op "invoke" comp v lo) (ret lo))
            ((op "invoke" comp hi v) (ret hi))
            (t (ret v))))
    (:function "lexicographical_compare" ((first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[alg.lex.comparison]" :template ((:type I) (:type I2)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (when (op "<" (deref first1) (deref first2)) (ret t))
        (when (op "<" (deref first2) (deref first1)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret (and (op "==" first1 last1) (op "!=" first2 last2))))
    (:function "lexicographical_compare" ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2)) :bool
      (:clause "[alg.lex.comparison]" :template ((:type EP) (:type I) (:type I2)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::lexicographical_compare" first1 last1 first2 last2))))
    (:function "lexicographical_compare" ((first1 I) (last1 I) (first2 I2) (last2 I2) (comp Compare)) :bool
      (:clause "[alg.lex.comparison]" :template ((:type I) (:type I2) (:type Compare)) :constexpr t)
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (when (op "invoke" comp (deref first1) (deref first2)) (ret t))
        (when (op "invoke" comp (deref first2) (deref first1)) (ret nil))
        (op "++" first1)
        (op "++" first2))
      (ret (and (op "==" first1 last1) (op "!=" first2 last2))))
    (:function "lexicographical_compare"
      ((exec (:rref EP)) (first1 I) (last1 I) (first2 I2) (last2 I2) (comp Compare))
      :bool
      (:clause "[alg.lex.comparison]" :template ((:type EP) (:type I) (:type I2) (:type Compare)) :requires
       ("is_execution_policy_v" ("remove_cvref_t" EP)))
      (terminate-on-throw (ret ("std::lexicographical_compare" first1 last1 first2 last2 comp))))
    (:function "lexicographical_compare_three_way" ((first1 I) (last1 I) (first2 I2) (last2 I2) (comp Cmp))
      (:decltype (op "invoke" comp (deref first1) (deref first2)))
      (:clause "[alg.three.way]" :template ((:type I) (:type I2) (:type Cmp)) :constexpr t :mandates (and (not ("is_void_v" (:decltype (op "invoke" comp (deref first1) (deref first2))))) ("is_same_v" (:decltype (op "invoke" comp (deref first1) (deref first2))) ("common_comparison_category_t" (:decltype (op "invoke" comp (deref first1) (deref first2)))))))
      (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
        (let ((order (op "invoke" comp (deref first1) (deref first2))))
          (declare (type :auto order))
          (when (op "!=" order 0) (ret order)))
        (op "++" first1)
        (op "++" first2))
      (cond ((op "!=" first1 last1) (ret "std::strong_ordering::greater"))
            ((op "!=" first2 last2) (ret "std::strong_ordering::less"))
            (t (ret "std::strong_ordering::equal"))))
    (:function "lexicographical_compare_three_way" ((first1 I) (last1 I) (first2 I2) (last2 I2)) :auto
      (:clause "[alg.three.way]" :template ((:type I) (:type I2)) :constexpr t)
      (ret ("std::lexicographical_compare_three_way" first1 last1 first2 last2 (make "compare_three_way"))))
    (:function "next_permutation" ((first I) (last I)) :bool
      (:clause "[alg.permutation.generators]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret nil))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (when (op "==" i last) (ret nil))
        (op "=" i last)
        (op "--" i)
        (loop while t do
          (let ((after i))
            (declare (type I after))
            (op "--" i)
            (when (op "<" (deref i) (deref after))
              (let ((j last))
                (declare (type I j))
                (op "--" j)
                (loop while (not (op "<" (deref i) (deref j))) do (op "--" j))
                ("std::iter_swap" i j)
                ("std::reverse" after last)
                (ret t)))
            (when (op "==" i first)
              ("std::reverse" first last)
              (ret nil))))))
    (:function "next_permutation" ((first I) (last I) (comp Compare)) :bool
      (:clause "[alg.permutation.generators]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (op "==" first last) (ret nil))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (when (op "==" i last) (ret nil))
        (op "=" i last)
        (op "--" i)
        (loop while t do
          (let ((after i))
            (declare (type I after))
            (op "--" i)
            (when (op "invoke" comp (deref i) (deref after))
              (let ((j last))
                (declare (type I j))
                (op "--" j)
                (loop while (not (op "invoke" comp (deref i) (deref j))) do (op "--" j))
                ("std::iter_swap" i j)
                ("std::reverse" after last)
                (ret t)))
            (when (op "==" i first)
              ("std::reverse" first last)
              (ret nil))))))
    (:function "prev_permutation" ((first I) (last I)) :bool
      (:clause "[alg.permutation.generators]" :template ((:type I)) :constexpr t)
      (when (op "==" first last) (ret nil))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (when (op "==" i last) (ret nil))
        (op "=" i last)
        (op "--" i)
        (loop while t do
          (let ((after i))
            (declare (type I after))
            (op "--" i)
            (when (op "<" (deref after) (deref i))
              (let ((j last))
                (declare (type I j))
                (op "--" j)
                (loop while (not (op "<" (deref j) (deref i))) do (op "--" j))
                ("std::iter_swap" i j)
                ("std::reverse" after last)
                (ret t)))
            (when (op "==" i first)
              ("std::reverse" first last)
              (ret nil))))))
    (:function "prev_permutation" ((first I) (last I) (comp Compare)) :bool
      (:clause "[alg.permutation.generators]" :template ((:type I) (:type Compare)) :constexpr t)
      (when (op "==" first last) (ret nil))
      (let ((i first))
        (declare (type I i))
        (op "++" i)
        (when (op "==" i last) (ret nil))
        (op "=" i last)
        (op "--" i)
        (loop while t do
          (let ((after i))
            (declare (type I after))
            (op "--" i)
            (when (op "invoke" comp (deref after) (deref i))
              (let ((j last))
                (declare (type I j))
                (op "--" j)
                (loop while (not (op "invoke" comp (deref j) (deref i))) do (op "--" j))
                ("std::iter_swap" i j)
                ("std::reverse" after last)
                (ret t)))
            (when (op "==" i first)
              ("std::reverse" first last)
              (ret nil))))))
    (:namespace "ranges"
      (:needs :class "equal_to" (:header "functional" :clause "[range.cmp]"))
      (:needs :alias "range_value_t" (:header "ranges" :arity 1 :clause "[ranges.syn]"))
      (:needs :class "subrange" (:header "ranges" :clause "[range.subrange]"))
      (:needs :alias "borrowed_subrange_t" (:header "ranges" :arity 1 :clause "[range.dangling]"))
      (:class "in_fun_result" (:clause "[algorithms.results]" :template ((:type I) (:type F)) :key :struct)
        (:field "in" I)
        (:field "fun" F)
        (:method "operator in_fun_result" () ("in_fun_result" I2 F2)
          (:template ((:type I2) (:type F2)) :requires
            (and ("convertible_to" (:ref (:const I)) I2) ("convertible_to" (:ref (:const F)) F2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_fun_result" I2 F2) (@ "in") (@ "fun"))))
        (:method "operator in_fun_result" () ("in_fun_result" I2 F2)
          (:template ((:type I2) (:type F2)) :requires (and ("convertible_to" I I2) ("convertible_to" F F2))
           :constexpr t :ref :rvalue)
          (ret (make ("in_fun_result" I2 F2) ("std::move" (@ "in")) ("std::move" (@ "fun"))))))
      (:class "in_in_result" (:clause "[algorithms.results]" :template ((:type I1) (:type I2)) :key :struct)
        (:field "in1" I1)
        (:field "in2" I2)
        (:method "operator in_in_result" () ("in_in_result" II1 II2)
          (:template ((:type II1) (:type II2)) :requires
            (and ("convertible_to" (:ref (:const I1)) II1) ("convertible_to" (:ref (:const I2)) II2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_in_result" II1 II2) (@ "in1") (@ "in2"))))
        (:method "operator in_in_result" () ("in_in_result" II1 II2)
          (:template ((:type II1) (:type II2)) :requires (and ("convertible_to" I1 II1) ("convertible_to" I2 II2))
           :constexpr t :ref :rvalue)
          (ret (make ("in_in_result" II1 II2) ("std::move" (@ "in1")) ("std::move" (@ "in2"))))))
      (:class "in_out_result" (:clause "[algorithms.results]" :template ((:type I) (:type O)) :key :struct)
        (:field "in" I)
        (:field "out" O)
        (:method "operator in_out_result" () ("in_out_result" I2 O2)
          (:template ((:type I2) (:type O2)) :requires
            (and ("convertible_to" (:ref (:const I)) I2) ("convertible_to" (:ref (:const O)) O2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_out_result" I2 O2) (@ "in") (@ "out"))))
        (:method "operator in_out_result" () ("in_out_result" I2 O2)
          (:template ((:type I2) (:type O2)) :requires (and ("convertible_to" I I2) ("convertible_to" O O2))
           :constexpr t :ref :rvalue)
          (ret (make ("in_out_result" I2 O2) ("std::move" (@ "in")) ("std::move" (@ "out"))))))
      (:class "in_in_out_result"
        (:clause "[algorithms.results]" :template ((:type I1) (:type I2) (:type O)) :key :struct)
        (:field "in1" I1)
        (:field "in2" I2)
        (:field "out" O)
        (:method "operator in_in_out_result" () ("in_in_out_result" II1 II2 OO)
          (:template ((:type II1) (:type II2) (:type OO)) :requires
            (and ("convertible_to" (:ref (:const I1)) II1) ("convertible_to" (:ref (:const I2)) II2)
              ("convertible_to" (:ref (:const O)) OO))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_in_out_result" II1 II2 OO) (@ "in1") (@ "in2") (@ "out"))))
        (:method "operator in_in_out_result" () ("in_in_out_result" II1 II2 OO)
          (:template ((:type II1) (:type II2) (:type OO)) :requires
            (and ("convertible_to" I1 II1) ("convertible_to" I2 II2) ("convertible_to" O OO))
           :constexpr t :ref :rvalue)
          (ret (make ("in_in_out_result" II1 II2 OO) ("std::move" (@ "in1")) ("std::move" (@ "in2"))
            ("std::move" (@ "out"))))))
      (:class "in_out_out_result"
        (:clause "[algorithms.results]" :template ((:type I) (:type O1) (:type O2)) :key :struct)
        (:field "in" I)
        (:field "out1" O1)
        (:field "out2" O2)
        (:method "operator in_out_out_result" () ("in_out_out_result" II OO1 OO2)
          (:template ((:type II) (:type OO1) (:type OO2)) :requires
            (and ("convertible_to" (:ref (:const I)) II) ("convertible_to" (:ref (:const O1)) OO1)
              ("convertible_to" (:ref (:const O2)) OO2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_out_out_result" II OO1 OO2) (@ "in") (@ "out1") (@ "out2"))))
        (:method "operator in_out_out_result" () ("in_out_out_result" II OO1 OO2)
          (:template ((:type II) (:type OO1) (:type OO2)) :requires
            (and ("convertible_to" I II) ("convertible_to" O1 OO1) ("convertible_to" O2 OO2))
           :constexpr t :ref :rvalue)
          (ret (make ("in_out_out_result" II OO1 OO2) ("std::move" (@ "in")) ("std::move" (@ "out1"))
            ("std::move" (@ "out2"))))))
      (:class "min_max_result" (:clause "[algorithms.results]" :template ((:type T)) :key :struct)
        (:field "min" T)
        (:field "max" T)
        (:method "operator min_max_result" () ("min_max_result" T2)
          (:template ((:type T2)) :requires ("convertible_to" (:ref (:const T)) T2)
           :constexpr t :const t :ref :lvalue)
          (ret (make ("min_max_result" T2) (@ "min") (@ "max"))))
        (:method "operator min_max_result" () ("min_max_result" T2)
          (:template ((:type T2)) :requires ("convertible_to" T T2)
           :constexpr t :ref :rvalue)
          (ret (make ("min_max_result" T2) ("std::move" (@ "min")) ("std::move" (@ "max"))))))
      (:class "in_found_result" (:clause "[algorithms.results]" :template ((:type I)) :key :struct)
        (:field "in" I)
        (:field "found" :bool)
        (:method "operator in_found_result" () ("in_found_result" I2)
          (:template ((:type I2)) :requires ("convertible_to" (:ref (:const I)) I2)
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_found_result" I2) (@ "in") (@ "found"))))
        (:method "operator in_found_result" () ("in_found_result" I2)
          (:template ((:type I2)) :requires ("convertible_to" I I2)
           :constexpr t :ref :rvalue)
          (ret (make ("in_found_result" I2) ("std::move" (@ "in")) (@ "found")))))
      (:class "in_value_result" (:clause "[algorithms.results]" :template ((:type I) (:type T)) :key :struct)
        (:field "in" I)
        (:field "value" T)
        (:method "operator in_value_result" () ("in_value_result" I2 T2)
          (:template ((:type I2) (:type T2)) :requires
            (and ("convertible_to" (:ref (:const I)) I2) ("convertible_to" (:ref (:const T)) T2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("in_value_result" I2 T2) (@ "in") (@ "value"))))
        (:method "operator in_value_result" () ("in_value_result" I2 T2)
          (:template ((:type I2) (:type T2)) :requires (and ("convertible_to" I I2) ("convertible_to" T T2))
           :constexpr t :ref :rvalue)
          (ret (make ("in_value_result" I2 T2) ("std::move" (@ "in")) ("std::move" (@ "value"))))))
      (:class "out_value_result" (:clause "[algorithms.results]" :template ((:type O) (:type T)) :key :struct)
        (:field "out" O)
        (:field "value" T)
        (:method "operator out_value_result" () ("out_value_result" O2 T2)
          (:template ((:type O2) (:type T2)) :requires
            (and ("convertible_to" (:ref (:const O)) O2) ("convertible_to" (:ref (:const T)) T2))
           :constexpr t :const t :ref :lvalue)
          (ret (make ("out_value_result" O2 T2) (@ "out") (@ "value"))))
        (:method "operator out_value_result" () ("out_value_result" O2 T2)
          (:template ((:type O2) (:type T2)) :requires (and ("convertible_to" O O2) ("convertible_to" T T2))
           :constexpr t :ref :rvalue)
          (ret (make ("out_value_result" O2 T2) ("std::move" (@ "out")) ("std::move" (@ "value"))))))
      (:alias "fold_left_with_iter_result" (:clause "[algorithm.syn]" :template ((:type I) (:type T)))
        ("in_value_result" I T))
      (:alias "fold_left_first_with_iter_result" (:clause "[algorithm.syn]" :template ((:type I) (:type T)))
        ("in_value_result" I T))
      (:alias "for_each_result" (:clause "[algorithm.syn]" :template ((:type I) (:type F)))
        ("in_fun_result" I F))
      (:alias "for_each_n_result" (:clause "[algorithm.syn]" :template ((:type I) (:type F)))
        ("in_fun_result" I F))
      (:alias "mismatch_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2)))
        ("in_in_result" I1 I2))
      (:alias "swap_ranges_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2)))
        ("in_in_result" I1 I2))
      (:alias "copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "copy_n_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "copy_if_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "copy_backward_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "move_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "move_backward_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "unary_transform_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "replace_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "replace_copy_if_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "remove_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "remove_copy_if_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "unique_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "reverse_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "rotate_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "partial_sort_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "set_difference_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O)))
        ("in_out_result" I O))
      (:alias "binary_transform_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2) (:type O)))
        ("in_in_out_result" I1 I2 O))
      (:alias "merge_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2) (:type O)))
        ("in_in_out_result" I1 I2 O))
      (:alias "set_union_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2) (:type O)))
        ("in_in_out_result" I1 I2 O))
      (:alias "set_intersection_result" (:clause "[algorithm.syn]" :template ((:type I1) (:type I2) (:type O)))
        ("in_in_out_result" I1 I2 O))
      (:alias "set_symmetric_difference_result" (:clause "[algorithm.syn]" :template
              ((:type I1) (:type I2) (:type O)))
        ("in_in_out_result" I1 I2 O))
      (:alias "partition_copy_result" (:clause "[algorithm.syn]" :template ((:type I) (:type O1) (:type O2)))
        ("in_out_out_result" I O1 O2))
      (:alias "minmax_result" (:clause "[algorithm.syn]" :template ((:type T)))
        ("min_max_result" T))
      (:alias "minmax_element_result" (:clause "[algorithm.syn]" :template ((:type I)))
        ("min_max_result" I))
      (:alias "next_permutation_result" (:clause "[algorithm.syn]" :template ((:type I)))
        ("in_found_result" I))
      (:alias "prev_permutation_result" (:clause "[algorithm.syn]" :template ((:type I)))
        ("in_found_result" I))
    (:function "__sift_down" ((first I) (count ("iter_difference_t" I)) (hole ("iter_difference_t" I))
            (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (loop while t do
        (let ((child (+ (* 2 hole) 1)))
          (declare (type ("iter_difference_t" I) child))
          (when (>= child count) (ret))
          (when (and (< (+ child 1) count)
                     (op "invoke" comp (op "invoke" proj (op "[]" first child))
                       (op "invoke" proj (op "[]" first (+ child 1)))))
            (setq child (+ child 1)))
          (unless (op "invoke" comp (op "invoke" proj (op "[]" first hole)) (op "invoke" proj (op "[]" first child)))
            (ret))
          ("ranges::iter_swap" (op "+" first hole) (op "+" first child))
          (setq hole child))))
    (:function "__push_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (let ((i (op "-" count 1)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (let ((parent (truncate (- i 1) 2)))
            (declare (type ("iter_difference_t" I) parent))
            (unless (op "invoke" comp (op "invoke" proj (op "[]" first parent)) (op "invoke" proj (op "[]" first i)))
              (ret))
            ("ranges::iter_swap" (op "+" first parent) (op "+" first i))
            (setq i parent)))))
    (:function "__make_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (let ((i (truncate count 2)))
        (declare (type ("iter_difference_t" I) i))
        (loop while (> i 0) do
          (setq i (- i 1))
          ("ranges::__sift_down" first count i comp proj))))
    (:function "__pop_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (when (> count 1)
        ("ranges::iter_swap" first (op "+" first (- count 1)))
        ("ranges::__sift_down" first (- count 1) 0 comp proj)))
    (:function "__sort_heap" ((first I) (count ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (loop while (> count 1) do
        ("ranges::__pop_heap" first count comp proj)
        (setq count (- count 1))))
    (:function "__select" ((first I) (nth I) (last I) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (loop while (> (op "-" last first) 1) do
        (let ((pivot (op "-" last 1)) (low first) (i first) (high (op "-" last 1)))
          (declare (type I pivot low i high))
          ;; the middle element, which a sorted range does not defeat, waits at the end
          ("ranges::iter_swap" (op "+" first (truncate (op "-" last first) 2)) pivot)
          (loop while (op "<" i high) do
            (cond ((op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref pivot)))
                   ("ranges::iter_swap" low i)
                   (op "++" low)
                   (op "++" i))
                  ((op "invoke" comp (op "invoke" proj (deref pivot)) (op "invoke" proj (deref i)))
                   (op "--" high)
                   ("ranges::iter_swap" i high))
                  (t (op "++" i))))
          ("ranges::iter_swap" high pivot)
          (cond ((op "<" nth low) (setq last low))
                ((op "<" high nth) (setq first high) (op "++" first))
                (t (ret))))))
    (:function "__merge_in_place" ((first I) (middle I) (last I) (len1 ("iter_difference_t" I))
            (len2 ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (when (or (= len1 0) (= len2 0)) (ret))
      (when (= (+ len1 len2) 2)
        (when (op "invoke" comp (op "invoke" proj (deref middle)) (op "invoke" proj (deref first)))
          ("ranges::iter_swap" first middle))
        (ret))
      (let ((cut1 first) (cut2 middle) (len11 0) (len22 0))
        (declare (type I cut1 cut2) (type ("iter_difference_t" I) len11 len22))
        (if (> len1 len2)
            (progn
              (setq len11 (truncate len1 2))
              ("ranges::advance" cut1 len11)
              (op "=" cut2 ("ranges::lower_bound" middle last (op "invoke" proj (deref cut1)) comp proj))
              (setq len22 ("ranges::distance" middle cut2)))
            (progn
              (setq len22 (truncate len2 2))
              ("ranges::advance" cut2 len22)
              (op "=" cut1 ("ranges::upper_bound" first middle (op "invoke" proj (deref cut2)) comp proj))
              (setq len11 ("ranges::distance" first cut1))))
        (let ((mid (mcall ("ranges::rotate" cut1 middle cut2) "begin")))
          (declare (type I mid))
          ("ranges::__merge_in_place" first cut1 mid len11 len22 comp proj)
          ("ranges::__merge_in_place" mid cut2 last (- len1 len11) (- len2 len22) comp proj))))
    (:function "__stable_sort" ((first I) (count ("iter_difference_t" I)) (comp (:ref Comp)) (proj (:ref Proj))) :void
      (:clause "[alg.sorting]" :template ((:type I) (:type Comp) (:type Proj)) :constexpr t)
      (when (< count 2) (ret))
      (let ((half (truncate count 2)) (middle first) (last first))
        (declare (type ("iter_difference_t" I) half) (type I middle last))
        ("ranges::advance" middle half)
        ("ranges::advance" last count)
        ("ranges::__stable_sort" first half comp proj)
        ("ranges::__stable_sort" middle (- count half) comp proj)
        ("ranges::__merge_in_place" first middle last half (- count half) comp proj)))
      (:object "all_of" (:clause "[alg.all.of]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (op "!=" first last) do
            (unless (op "invoke" pred (op "invoke" proj (deref first))) (ret nil))
            (op "++" first))
          (ret t))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::all_of" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "any_of" (:clause "[alg.any.of]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (op "!=" first last) do
            (when (op "invoke" pred (op "invoke" proj (deref first))) (ret t))
            (op "++" first))
          (ret nil))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::any_of" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "none_of" (:clause "[alg.none.of]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (op "!=" first last) do
            (when (op "invoke" pred (op "invoke" proj (deref first))) (ret nil))
            (op "++" first))
          (ret t))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::none_of" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "for_each" (:clause "[alg.foreach]")
        (:call ((first I) (last S) (f Fun) (proj Proj :default (make Proj))) ("for_each_result" I Fun)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Fun :is ("indirectly_unary_invocable" ("projected" I Proj)))) :constexpr t)
          (loop while (op "!=" first last) do
            (op "invoke" f (op "invoke" proj (deref first)))
            (op "++" first))
          (ret (make ("for_each_result" I Fun) ("std::move" first) ("std::move" f))))
        (:call ((r (:rref R)) (f Fun) (proj Proj :default (make Proj)))
          ("for_each_result" ("borrowed_iterator_t" R) Fun)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Fun :is ("indirectly_unary_invocable" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::for_each" ("ranges::begin" r) ("ranges::end" r) f proj))))
      (:object "for_each_n" (:clause "[alg.foreach]")
        (:call ((first I) (n ("iter_difference_t" I)) (f Fun) (proj Proj :default (make Proj)))
          ("for_each_n_result" I Fun)
          (:template ((:type I :is "input_iterator") (:type Proj :default "identity")
                  (:type Fun :is ("indirectly_unary_invocable" ("projected" I Proj)))) :constexpr t)
          (loop while (> n 0) do
            (op "invoke" f (op "invoke" proj (deref first)))
            (op "++" first)
            (setq n (- n 1)))
          (ret (make ("for_each_n_result" I Fun) ("std::move" first) ("std::move" f)))))
      (:object "find" (:clause "[alg.find]")
        (:call ((first I) (last S) (value (:ref (:const T))) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T))))
          (loop while (and (op "!=" first last) (not (op "==" (op "invoke" proj (deref first)) value))) do
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "input_range") (:type T) (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T))))
          (ret ("ranges::find" ("ranges::begin" r) ("ranges::end" r) value proj))))
      (:object "find_if" (:clause "[alg.find]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (and (op "!=" first last) (not (op "invoke" pred (op "invoke" proj (deref first))))) do
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::find_if" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "find_if_not" (:clause "[alg.find]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (and (op "!=" first last) (op "invoke" pred (op "invoke" proj (deref first)))) do
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::find_if_not" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "count" (:clause "[alg.count]")
        (:call ((first I) (last S) (value (:ref (:const T))) (proj Proj :default (make Proj)))
          ("iter_difference_t" I)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T))))
          (let ((n 0))
            (declare (type ("iter_difference_t" I) n))
            (loop while (op "!=" first last) do
              (when (op "==" (op "invoke" proj (deref first)) value) (op "++" n))
              (op "++" first))
            (ret n)))
        (:call ((r (:rref R)) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("range_difference_t" R)
          (:template ((:type R :is "input_range") (:type T) (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T))))
          (ret ("ranges::count" ("ranges::begin" r) ("ranges::end" r) value proj))))
      (:object "count_if" (:clause "[alg.count]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) ("iter_difference_t" I)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (let ((n 0))
            (declare (type ("iter_difference_t" I) n))
            (loop while (op "!=" first last) do
              (when (op "invoke" pred (op "invoke" proj (deref first))) (op "++" n))
              (op "++" first))
            (ret n)))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("range_difference_t" R)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::count_if" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "adjacent_find" (:clause "[alg.adjacent.find]")
        (:call ((first I) (last S) (pred Pred :default (make Pred)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Pred :is ("indirect_binary_predicate" ("projected" I Proj) ("projected" I Proj)) :default
                    "ranges::equal_to"))
           :constexpr t)
          (when (op "==" first last) (ret first))
          (let ((after first))
            (declare (type I after))
            (op "++" after)
            (loop while (op "!=" after last) do
              (when (op "invoke" pred (op "invoke" proj (deref first)) (op "invoke" proj (deref after))) (ret first))
              (op "++" first)
              (op "++" after))
            (ret after)))
        (:call ((r (:rref R)) (pred Pred :default (make Pred)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Pred :is
                    ("indirect_binary_predicate" ("projected" ("iterator_t" R) Proj)
                      ("projected" ("iterator_t" R) Proj)) :default "ranges::equal_to"))
           :constexpr t)
          (ret ("ranges::adjacent_find" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "mismatch" (:clause "[mismatch]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) ("mismatch_result" I1 I2)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)
                  (op "invoke" pred (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))) do
            (op "++" first1)
            (op "++" first2))
          (ret (make ("mismatch_result" I1 I2) first1 first2)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2)))
          ("mismatch_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2))
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::mismatch" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 pred proj1 proj2))))
      (:object "equal" (:clause "[alg.equal]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          ;; sizes that are known and differ answer without a call of pred
          (if-constexpr (and ("sized_sentinel_for" S1 I1) ("sized_sentinel_for" S2 I2))
            (when (op "!=" (op "-" last1 first1) (op "-" last2 first2)) (ret nil)))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (unless (op "invoke" pred (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))
              (ret nil))
            (op "++" first1)
            (op "++" first2))
          (ret (and (op "==" first1 last1) (op "==" first2 last2))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (if-constexpr (and ("sized_range" R1) ("sized_range" R2))
            (when (op "!=" ("ranges::distance" r1) ("ranges::distance" r2)) (ret nil)))
          (ret ("ranges::equal" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2) pred
                 proj1 proj2))))
      (:object "is_permutation" (:clause "[alg.is.permutation]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "forward_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "forward_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")
                  (:type Pred :is ("indirect_equivalence_relation" ("projected" I1 Proj1) ("projected" I2 Proj2))
                    :default "ranges::equal_to"))
           :constexpr t)
          (when (op "!=" ("ranges::distance" first1 last1) ("ranges::distance" first2 last2)) (ret nil))
          (let ((i first1))
            (declare (type I1 i))
            (loop while (op "!=" i last1) do
              ;; each value is counted once, where it first stands
              (let ((j first1) (seen nil))
                (declare (type I1 j) (type :bool seen))
                (loop while (and (not seen) (op "!=" j i)) do
                  (when (op "invoke" pred (op "invoke" proj1 (deref i)) (op "invoke" proj1 (deref j))) (setq seen t))
                  (op "++" j))
                (unless seen
                  (let ((k first2) (other 0) (here 0))
                    (declare (type I2 k) (type ("iter_difference_t" I1) other here))
                    (loop while (op "!=" k last2) do
                      (when (op "invoke" pred (op "invoke" proj1 (deref i)) (op "invoke" proj2 (deref k)))
                        (op "++" other))
                      (op "++" k))
                    (when (= other 0) (ret nil))
                    (op "=" j i)
                    (loop while (op "!=" j last1) do
                      (when (op "invoke" pred (op "invoke" proj1 (deref i)) (op "invoke" proj1 (deref j)))
                        (op "++" here))
                      (op "++" j))
                    (when (/= here other) (ret nil)))))
              (op "++" i)))
          (ret t))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "forward_range") (:type R2 :is "forward_range") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")
                  (:type Pred :is
                    ("indirect_equivalence_relation" ("projected" ("iterator_t" R1) Proj1)
                      ("projected" ("iterator_t" R2) Proj2)) :default "ranges::equal_to"))
           :constexpr t)
          (ret ("ranges::is_permutation" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) pred proj1 proj2))))
      (:object "search" (:clause "[alg.search]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) ("subrange" I1)
          (:template ((:type I1 :is "forward_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "forward_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (loop while t do
            (let ((i first1) (j first2))
              (declare (type I1 i) (type I2 j))
              (loop while (and (op "!=" j last2) (op "!=" i last1)
                      (op "invoke" pred (op "invoke" proj1 (deref i)) (op "invoke" proj2 (deref j)))) do
                (op "++" i)
                (op "++" j))
              (when (op "==" j last2) (ret (make ("subrange" I1) first1 i)))
              (when (op "==" i last1) (ret (make ("subrange" I1) i i)))
              (op "++" first1))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) ("borrowed_subrange_t" R1)
          (:template ((:type R1 :is "forward_range") (:type R2 :is "forward_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::search" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2) pred
                 proj1 proj2))))
      (:object "find_last" (:clause "[alg.find.last]")
        (:call ((first I) (last S) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type T) (:type Proj :default "identity")) :constexpr t
            :requires ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T))))
          (let ((found first) (any nil))
            (declare (type I found) (type :bool any))
            (loop while (op "!=" first last) do
              (when (op "==" (op "invoke" proj (deref first)) value)
                (op "=" found first)
                (setq any t))
              (op "++" first))
            (if any
                (ret (make ("subrange" I) found first))
                (ret (make ("subrange" I) first first)))))
        (:call ((r (:rref R)) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")) :constexpr t
            :requires ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj)
              (:ptr (:const T))))
          (ret ("ranges::find_last" ("ranges::begin" r) ("ranges::end" r) value proj))))
      (:object "find_last_if" (:clause "[alg.find.last]")
        (:call ((first I) (last S) (pred Pred :default (make Pred)) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                    (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (let ((found first) (any nil))
            (declare (type I found) (type :bool any))
            (loop while (op "!=" first last) do
              (when (op "invoke" pred (op "invoke" proj (deref first)))
                (op "=" found first)
                (setq any t))
              (op "++" first))
            (if any
                (ret (make ("subrange" I) found first))
                (ret (make ("subrange" I) first first)))))
        (:call ((r (:rref R)) (pred Pred :default (make Pred)) (proj Proj :default (make Proj)))
          ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
            (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::find_last_if" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "find_last_if_not" (:clause "[alg.find.last]")
        (:call ((first I) (last S) (pred Pred :default (make Pred)) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                    (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (let ((found first) (any nil))
            (declare (type I found) (type :bool any))
            (loop while (op "!=" first last) do
              (when (not (op "invoke" pred (op "invoke" proj (deref first))))
                (op "=" found first)
                (setq any t))
              (op "++" first))
            (if any
                (ret (make ("subrange" I) found first))
                (ret (make ("subrange" I) first first)))))
        (:call ((r (:rref R)) (pred Pred :default (make Pred)) (proj Proj :default (make Proj)))
          ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
            (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::find_last_if_not" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "find_end" (:clause "[alg.find.end]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) ("subrange" I1)
          (:template ((:type I1 :is "forward_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "forward_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (let ((end ("ranges::next" first1 last1)))
            (declare (type I1 end))
            (let ((from end) (to end))
              (declare (type I1 from to))
              (unless (op "==" first2 last2)
                (loop while t do
                  (let ((found ("ranges::search" first1 end first2 last2 pred proj1 proj2)))
                    (declare (type ("subrange" I1) found))
                    (when (mcall found "empty") (ret (make ("subrange" I1) from to)))
                    (op "=" from (mcall found "begin"))
                    (op "=" to (mcall found "end"))
                    (op "=" first1 from)
                    (op "++" first1))))
              (ret (make ("subrange" I1) from to)))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) ("borrowed_subrange_t" R1)
          (:template ((:type R1 :is "forward_range") (:type R2 :is "forward_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::find_end" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 pred proj1 proj2))))
      (:object "find_first_of" (:clause "[alg.find.first.of]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) I1
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "forward_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (loop while (op "!=" first1 last1) do
            (let ((j first2))
              (declare (type I2 j))
              (loop while (op "!=" j last2) do
                (when (op "invoke" pred (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref j)))
                  (ret first1))
                (op "++" j)))
            (op "++" first1))
          (ret first1))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) ("borrowed_iterator_t" R1)
          (:template ((:type R1 :is "input_range") (:type R2 :is "forward_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::find_first_of" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) pred proj1 proj2))))
      (:object "search_n" (:clause "[alg.search]")
        (:call ((first I) (last S) (count ("iter_difference_t" I)) (value (:ref (:const T)))
                 (pred Pred :default (make Pred)) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Pred :default "ranges::equal_to") (:type Proj :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I (:ptr (:const T)) Pred Proj))
          (when (<= count 0) (ret (make ("subrange" I) first first)))
          (loop while (op "!=" first last) do
            (let ((i first) (n 0))
              (declare (type I i) (type ("iter_difference_t" I) n))
              (loop while (and (< n count) (op "!=" i last) (op "invoke" pred (op "invoke" proj (deref i)) value)) do
                (op "++" i)
                (setq n (+ n 1)))
              (when (= n count) (ret (make ("subrange" I) first i)))
              (when (op "==" i last) (ret (make ("subrange" I) i i)))
              (op "=" first i)
              (op "++" first)))
          (ret (make ("subrange" I) first first)))
        (:call ((r (:rref R)) (count ("range_difference_t" R)) (value (:ref (:const T)))
                 (pred Pred :default (make Pred)) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Pred :default "ranges::equal_to")
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R) (:ptr (:const T)) Pred Proj))
          (ret ("ranges::search_n" ("ranges::begin" r) ("ranges::end" r) count value pred proj))))
      (:object "contains" (:clause "[alg.contains]")
        (:call ((first I) (last S) (value (:ref (:const T))) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T))))
          (ret (op "!=" ("ranges::find" first last value proj) last)))
        (:call ((r (:rref R)) (value (:ref (:const T))) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "input_range") (:type T) (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T))))
          (ret ("ranges::contains" ("ranges::begin" r) ("ranges::end" r) value proj))))
      (:object "contains_subrange" (:clause "[alg.contains]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "forward_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "forward_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (when (op "==" first2 last2) (ret t))
          (ret (not (mcall ("ranges::search" first1 last1 first2 last2 pred proj1 proj2) "empty"))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "forward_range") (:type R2 :is "forward_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::contains_subrange" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) pred proj1 proj2))))
      (:object "starts_with" (:clause "[alg.starts.with]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" I1 I2 Pred Proj1 Proj2))
          (ret (op "==" (field ("ranges::mismatch" first1 last1 first2 last2 pred proj1 proj2) "in2") last2)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2))
          (ret ("ranges::starts_with" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 pred proj1 proj2))))
      (:object "ends_with" (:clause "[alg.ends.with]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (pred Pred :default (make Pred))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           (and (or ("forward_iterator" I1) ("sized_sentinel_for" S1 I1))
             (or ("forward_iterator" I2) ("sized_sentinel_for" S2 I2))
               ("indirectly_comparable" I1 I2 Pred Proj1 Proj2)))
          (let ((n1 ("ranges::distance" first1 last1)) (n2 ("ranges::distance" first2 last2)))
            (declare (type ("iter_difference_t" I1) n1) (type ("iter_difference_t" I2) n2))
            (when (< n1 n2) (ret nil))
            ("ranges::advance" first1 (- n1 n2))
            (ret ("ranges::equal" first1 last1 first2 last2 pred proj1 proj2))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (pred Pred :default (make Pred)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range")
                  (:type Pred :default "ranges::equal_to") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           (and (or ("forward_range" R1) ("sized_range" R1)) (or ("forward_range" R2) ("sized_range" R2))
             ("indirectly_comparable" ("iterator_t" R1) ("iterator_t" R2) Pred Proj1 Proj2)))
          (ret ("ranges::ends_with" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 pred proj1 proj2))))
      (:class "flipped" (:clause "[alg.fold]" :template ((:type F)))
        (:field "f" F)
        (:public
         (:method "operator()" ((a (:rref T)) (b (:rref U))) ("invoke_result_t" (:ref F) U T)
           (:template ((:type T) (:type U)) :requires ("invocable" (:ref F) U T) :unevaluated t))))
      (:concept "indirectly-binary-left-foldable-impl"
        (:clause "[alg.fold]" :template ((:type F) (:type T) (:type I) (:type U)))
        (and ("movable" T) ("movable" U) ("convertible_to" T U)
             ("invocable" (:ref F) U ("iter_reference_t" I))
             ("assignable_from" (:ref U) ("invoke_result_t" (:ref F) U ("iter_reference_t" I)))))
      (:concept "indirectly-binary-left-foldable"
        (:clause "[alg.fold]" :template ((:type F) (:type T) (:type I)))
        (and ("copy_constructible" F) ("indirectly_readable" I)
             ("invocable" (:ref F) T ("iter_reference_t" I))
             ("convertible_to" ("invoke_result_t" (:ref F) T ("iter_reference_t" I))
              ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I))))
             ("indirectly-binary-left-foldable-impl" F T I
              ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I))))))
      (:concept "indirectly-binary-right-foldable"
        (:clause "[alg.fold]" :template ((:type F) (:type T) (:type I)))
        ("indirectly-binary-left-foldable" ("flipped" F) T I))
      (:object "fold_left" (:clause "[alg.fold]")
        (:call ((first I) (last S) (init T) (f F)) :auto
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type F :is ("indirectly-binary-left-foldable" T I))) :constexpr t)
          (ret (field ("ranges::fold_left_with_iter" ("std::move" first) last ("std::move" init) f) "value")))
        (:call ((r (:rref R)) (init T) (f F)) :auto
          (:template ((:type R :is "input_range") (:type T)
                  (:type F :is ("indirectly-binary-left-foldable" T ("iterator_t" R)))) :constexpr t)
          (ret ("ranges::fold_left" ("ranges::begin" r) ("ranges::end" r) ("std::move" init) f))))
      (:object "fold_left_first" (:clause "[alg.fold]")
        (:call ((first I) (last S) (f F)) :auto
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type F :is ("indirectly-binary-left-foldable" ("iter_value_t" I) I))) :constexpr t :requires
           ("constructible_from" ("iter_value_t" I) ("iter_reference_t" I)))
          (ret (field ("ranges::fold_left_first_with_iter" ("std::move" first) last f) "value")))
        (:call ((r (:rref R)) (f F)) :auto
          (:template ((:type R :is "input_range")
                  (:type F :is ("indirectly-binary-left-foldable" ("range_value_t" R) ("iterator_t" R)))) :constexpr t
           :requires ("constructible_from" ("range_value_t" R) ("range_reference_t" R)))
          (ret ("ranges::fold_left_first" ("ranges::begin" r) ("ranges::end" r) f))))
      (:object "fold_right" (:clause "[alg.fold]")
        (:call ((first I) (last S) (init T) (f F)) :auto
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type F :is ("indirectly-binary-right-foldable" T I))) :constexpr t)
          (when (op "==" first last)
            (ret (make ("decay_t" ("invoke_result_t" (:ref F) ("iter_reference_t" I) T)) ("std::move" init))))
          (let ((tail ("ranges::next" first last)))
            (declare (type I tail))
            (op "--" tail)
            (let ((accum
              (make ("decay_t" ("invoke_result_t" (:ref F) ("iter_reference_t" I) T))
                (op "invoke" f (deref tail) ("std::move" init)))))
              (declare (type ("decay_t" ("invoke_result_t" (:ref F) ("iter_reference_t" I) T)) accum))
              (loop while (op "!=" first tail) do
                (op "--" tail)
                (op "=" accum (op "invoke" f (deref tail) ("std::move" accum))))
              (ret accum))))
        (:call ((r (:rref R)) (init T) (f F)) :auto
          (:template ((:type R :is "bidirectional_range") (:type T)
                  (:type F :is ("indirectly-binary-right-foldable" T ("iterator_t" R)))) :constexpr t)
          (ret ("ranges::fold_right" ("ranges::begin" r) ("ranges::end" r) ("std::move" init) f))))
      (:object "fold_right_last" (:clause "[alg.fold]")
        (:call ((first I) (last S) (f F)) :auto
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type F :is ("indirectly-binary-right-foldable" ("iter_value_t" I) I))) :constexpr t :requires
           ("constructible_from" ("iter_value_t" I) ("iter_reference_t" I)))
          (when (op "==" first last) (ret (make ("optional" (:decltype ("ranges::fold_right" first last
                        (make ("iter_value_t" I) (deref first)) f))))))
          (let ((tail ("ranges::prev" ("ranges::next" first ("std::move" last)))))
            (declare (type I tail))
            (ret (make ("optional" (:decltype ("ranges::fold_right" first last
                        (make ("iter_value_t" I) (deref first)) f)))
                       "std::in_place"
                       ("ranges::fold_right" ("std::move" first) tail (make ("iter_value_t" I) (deref tail))
                         ("std::move" f))))))
        (:call ((r (:rref R)) (f F)) :auto
          (:template ((:type R :is "bidirectional_range")
                  (:type F :is ("indirectly-binary-right-foldable" ("range_value_t" R) ("iterator_t" R))))
           :constexpr t :requires ("constructible_from" ("range_value_t" R) ("range_reference_t" R)))
          (ret ("ranges::fold_right_last" ("ranges::begin" r) ("ranges::end" r) f))))
      (:object "fold_left_with_iter" (:clause "[alg.fold]")
        (:call ((first I) (last S) (init T) (f F)) :auto
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type F :is ("indirectly-binary-left-foldable" T I))) :constexpr t)
          (when (op "==" first last)
            (ret (make ("fold_left_with_iter_result" I
              ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I)))) ("std::move" first)
                       (make ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I))) ("std::move" init)))))
          (let ((accum
            (make ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I)))
              (op "invoke" f ("std::move" init) (deref first)))))
            (declare (type ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I))) accum))
            (op "++" first)
            (loop while (op "!=" first last) do
              (op "=" accum (op "invoke" f ("std::move" accum) (deref first)))
              (op "++" first))
            (ret (make ("fold_left_with_iter_result" I
              ("decay_t" ("invoke_result_t" (:ref F) T ("iter_reference_t" I)))) ("std::move" first)
                ("std::move" accum))))))
      (:object "fold_left_first_with_iter" (:clause "[alg.fold]")
        (:call ((first I) (last S) (f F)) :auto
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type F :is ("indirectly-binary-left-foldable" ("iter_value_t" I) I))) :constexpr t :requires
           ("constructible_from" ("iter_value_t" I) ("iter_reference_t" I)))
          (when (op "==" first last)
            (ret (make ("fold_left_first_with_iter_result" I
            ("optional"
              (:decltype ("ranges::fold_left" ("std::move" first) last (make ("iter_value_t" I) (deref first)) f))))
                ("std::move" first)
                       (make ("optional"
                         (:decltype ("ranges::fold_left" ("std::move" first) last
                           (make ("iter_value_t" I) (deref first)) f)))))))
          (let ((init
            (make ("optional"
              (:decltype ("ranges::fold_left" ("std::move" first) last (make ("iter_value_t" I) (deref first)) f)))
                "std::in_place" (deref first))))
            (declare (type
              ("optional"
                (:decltype ("ranges::fold_left" ("std::move" first) last (make ("iter_value_t" I) (deref first))
                  f))) init))
            (op "++" first)
            (loop while (op "!=" first last) do
              (op "=" (deref init) (op "invoke" f ("std::move" (deref init)) (deref first)))
              (op "++" first))
            (ret (make ("fold_left_first_with_iter_result" I
            ("optional"
              (:decltype ("ranges::fold_left" ("std::move" first) last (make ("iter_value_t" I) (deref first)) f))))
                ("std::move" first) ("std::move" init))))))
      (:object "copy" (:clause "[alg.copy]")
        (:call ((first I) (last S) (result O)) ("copy_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable")) :constexpr t :requires ("indirectly_copyable" I O))
          (loop while (op "!=" first last) do
            (op "=" (deref result) (deref first))
            (op "++" result)
            (op "++" first))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O)) ("copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")) :constexpr t :requires
           ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::copy" ("ranges::begin" r) ("ranges::end" r) result))))
      (:object "copy_if" (:clause "[alg.copy]")
        (:call ((first I) (last S) (result O) (pred Pred) (proj Proj :default (make Proj))) ("copy_if_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t :requires
           ("indirectly_copyable" I O))
          (loop while (op "!=" first last) do
            (when (op "invoke" pred (op "invoke" proj (deref first)))
              (op "=" (deref result) (deref first))
              (op "++" result))
            (op "++" first))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O) (pred Pred) (proj Proj :default (make Proj)))
          ("copy_if_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::copy_if" ("ranges::begin" r) ("ranges::end" r) result pred proj))))
      (:object "copy_n" (:clause "[alg.copy]")
        (:call ((first I) (n ("iter_difference_t" I)) (result O)) ("copy_n_result" I O)
          (:template ((:type I :is "input_iterator") (:type O :is "weakly_incrementable")) :constexpr t :requires
           ("indirectly_copyable" I O))
          (loop while (> n 0) do
            (op "=" (deref result) (deref first))
            (op "++" result)
            (op "++" first)
            (setq n (- n 1)))
          (ret (make ("in_out_result" I O) first result))))
      (:object "copy_backward" (:clause "[alg.copy]")
        (:call ((first I1) (last S1) (result I2)) ("copy_backward_result" I1 I2)
          (:template ((:type I1 :is "bidirectional_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "bidirectional_iterator")) :constexpr t :requires ("indirectly_copyable" I1 I2))
          (let ((end ("ranges::next" first last)) (i ("ranges::next" first last)))
            (declare (type I1 end i))
            (loop while (op "!=" i first) do
              (op "--" i)
              (op "--" result)
              (op "=" (deref result) (deref i)))
            (ret (make ("in_out_result" I1 I2) end result))))
        (:call ((r (:rref R)) (result I)) ("copy_backward_result" ("borrowed_iterator_t" R) I)
          (:template ((:type R :is "bidirectional_range") (:type I :is "bidirectional_iterator")) :constexpr t
           :requires ("indirectly_copyable" ("iterator_t" R) I))
          (ret ("ranges::copy_backward" ("ranges::begin" r) ("ranges::end" r) result))))
      (:object "move" (:clause "[alg.move]")
        (:call ((first I) (last S) (result O)) ("move_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable")) :constexpr t :requires ("indirectly_movable" I O))
          (loop while (op "!=" first last) do
            (op "=" (deref result) ("ranges::iter_move" first))
            (op "++" result)
            (op "++" first))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O)) ("move_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")) :constexpr t :requires
           ("indirectly_movable" ("iterator_t" R) O))
          (ret ("ranges::move" ("ranges::begin" r) ("ranges::end" r) result))))
      (:object "move_backward" (:clause "[alg.move]")
        (:call ((first I1) (last S1) (result I2)) ("move_backward_result" I1 I2)
          (:template ((:type I1 :is "bidirectional_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "bidirectional_iterator")) :constexpr t :requires ("indirectly_movable" I1 I2))
          (let ((end ("ranges::next" first last)) (i ("ranges::next" first last)))
            (declare (type I1 end i))
            (loop while (op "!=" i first) do
              (op "--" i)
              (op "--" result)
              (op "=" (deref result) ("ranges::iter_move" i)))
            (ret (make ("in_out_result" I1 I2) end result))))
        (:call ((r (:rref R)) (result I)) ("move_backward_result" ("borrowed_iterator_t" R) I)
          (:template ((:type R :is "bidirectional_range") (:type I :is "bidirectional_iterator")) :constexpr t
           :requires ("indirectly_movable" ("iterator_t" R) I))
          (ret ("ranges::move_backward" ("ranges::begin" r) ("ranges::end" r) result))))
      (:object "swap_ranges" (:clause "[alg.swap]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2)) ("swap_ranges_result" I1 I2)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))) :constexpr t :requires
           ("indirectly_swappable" I1 I2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            ("ranges::iter_swap" first1 first2)
            (op "++" first1)
            (op "++" first2))
          (ret (make ("swap_ranges_result" I1 I2) first1 first2)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)))
          ("swap_ranges_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2))
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range")) :constexpr t :requires
           ("indirectly_swappable" ("iterator_t" R1) ("iterator_t" R2)))
          (ret ("ranges::swap_ranges" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2)))))
      (:object "transform" (:clause "[alg.transform]")
        (:call ((first1 I) (last1 S) (result O) (op F) (proj Proj :default (make Proj)))
          ("unary_transform_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type F :is "copy_constructible")
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirectly_writable" O ("indirect_result_t" (:ref F) ("projected" I Proj))))
          (loop while (op "!=" first1 last1) do
            (op "=" (deref result) (op "invoke" op (op "invoke" proj (deref first1))))
            (op "++" result)
            (op "++" first1))
          (ret (make ("in_out_result" I O) first1 result)))
        (:call ((r (:rref R)) (result O) (op F) (proj Proj :default (make Proj)))
          ("unary_transform_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")
                  (:type F :is "copy_constructible") (:type Proj :default "identity")) :constexpr t :requires
           ("indirectly_writable" O ("indirect_result_t" (:ref F) ("projected" ("iterator_t" R) Proj))))
          (ret ("ranges::transform" ("ranges::begin" r) ("ranges::end" r) result op proj)))
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (binary_op F)
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("binary_transform_result" I1 I2 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type F :is "copy_constructible")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_writable" O ("indirect_result_t" (:ref F) ("projected" I1 Proj1) ("projected" I2 Proj2))))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (op "=" (deref result) (op "invoke" binary_op (op "invoke" proj1 (deref first1))
                    (op "invoke" proj2 (deref first2))))
            (op "++" first1)
            (op "++" first2)
            (op "++" result))
          (ret (make ("in_in_out_result" I1 I2 O) first1 first2 result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (binary_op F) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2)))
          ("binary_transform_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type F :is "copy_constructible") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("indirectly_writable" O
             ("indirect_result_t" (:ref F) ("projected" ("iterator_t" R1) Proj1)
               ("projected" ("iterator_t" R2) Proj2))))
          (ret ("ranges::transform" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 result binary_op proj1 proj2))))
      (:object "replace" (:clause "[alg.replace]")
        (:call ((first I) (last S) (old_value (:ref (:const T1))) (new_value (:ref (:const T2)))
                 (proj Proj :default (make Proj))) I
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T1) (:type T2)
                  (:type Proj :default "identity")) :constexpr t :requires
           (and ("indirectly_writable" I (:ref (:const T2)))
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T1)))))
          (loop while (op "!=" first last) do
            (when (op "==" (op "invoke" proj (deref first)) old_value) (op "=" (deref first) new_value))
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (old_value (:ref (:const T1))) (new_value (:ref (:const T2)))
                 (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "input_range") (:type T1) (:type T2) (:type Proj :default "identity")) :constexpr t
           :requires
           (and ("indirectly_writable" ("iterator_t" R) (:ref (:const T2)))
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T1)))))
          (ret ("ranges::replace" ("ranges::begin" r) ("ranges::end" r) old_value new_value proj))))
      (:object "replace_if" (:clause "[alg.replace]")
        (:call ((first I) (last S) (pred Pred) (new_value (:ref (:const T))) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity") (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj))))
           :constexpr t :requires ("indirectly_writable" I (:ref (:const T))))
          (loop while (op "!=" first last) do
            (when (op "invoke" pred (op "invoke" proj (deref first))) (op "=" (deref first) new_value))
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (pred Pred) (new_value (:ref (:const T))) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "input_range") (:type T) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("indirectly_writable" ("iterator_t" R) (:ref (:const T))))
          (ret ("ranges::replace_if" ("ranges::begin" r) ("ranges::end" r) pred new_value proj))))
      (:object "replace_copy" (:clause "[alg.replace]")
        (:call ((first I) (last S) (result O) (old_value (:ref (:const T1))) (new_value (:ref (:const T2)))
                 (proj Proj :default (make Proj))) ("replace_copy_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T1) (:type T2)
                  (:type O :is ("output_iterator" (:ref (:const T2)))) (:type Proj :default "identity")) :constexpr t
           :requires
           (and ("indirectly_copyable" I O)
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T1)))))
          (loop while (op "!=" first last) do
            (if (op "==" (op "invoke" proj (deref first)) old_value)
                (op "=" (deref result) new_value)
                (op "=" (deref result) (deref first)))
            (op "++" first)
            (op "++" result))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O) (old_value (:ref (:const T1))) (new_value (:ref (:const T2)))
                 (proj Proj :default (make Proj))) ("replace_copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type T1) (:type T2)
                  (:type O :is ("output_iterator" (:ref (:const T2)))) (:type Proj :default "identity")) :constexpr t
           :requires
           (and ("indirectly_copyable" ("iterator_t" R) O)
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T1)))))
          (ret ("ranges::replace_copy" ("ranges::begin" r) ("ranges::end" r) result old_value new_value proj))))
      (:object "replace_copy_if" (:clause "[alg.replace]")
        (:call ((first I) (last S) (result O) (pred Pred) (new_value (:ref (:const T)))
                 (proj Proj :default (make Proj))) ("replace_copy_if_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type O :is ("output_iterator" (:ref (:const T)))) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t :requires
           ("indirectly_copyable" I O))
          (loop while (op "!=" first last) do
            (if (op "invoke" pred (op "invoke" proj (deref first)))
                (op "=" (deref result) new_value)
                (op "=" (deref result) (deref first)))
            (op "++" first)
            (op "++" result))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O) (pred Pred) (new_value (:ref (:const T))) (proj Proj :default (make Proj)))
          ("replace_copy_if_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type T) (:type O :is ("output_iterator" (:ref (:const T))))
                  (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::replace_copy_if" ("ranges::begin" r) ("ranges::end" r) result pred new_value proj))))
      (:object "fill" (:clause "[alg.fill]")
        (:call ((first O) (last S) (value (:ref (:const T)))) O
          (:template ((:type T) (:type O :is ("output_iterator" (:ref (:const T)))) (:type S :is ("sentinel_for" O)))
           :constexpr t)
          (loop while (op "!=" first last) do
            (op "=" (deref first) value)
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (value (:ref (:const T)))) ("borrowed_iterator_t" R)
          (:template ((:type T) (:type R :is ("output_range" (:ref (:const T))))) :constexpr t)
          (ret ("ranges::fill" ("ranges::begin" r) ("ranges::end" r) value))))
      (:object "fill_n" (:clause "[alg.fill]")
        (:call ((first O) (n ("iter_difference_t" O)) (value (:ref (:const T)))) O
          (:template ((:type T) (:type O :is ("output_iterator" (:ref (:const T))))) :constexpr t)
          (loop while (> n 0) do
            (op "=" (deref first) value)
            (op "++" first)
            (setq n (- n 1)))
          (ret first)))
      (:object "generate" (:clause "[alg.generate]")
        (:call ((first O) (last S) (gen F)) O
          (:template ((:type O :is "input_or_output_iterator") (:type S :is ("sentinel_for" O))
                  (:type F :is "copy_constructible")) :constexpr t :requires
           (and ("invocable" (:ref F)) ("indirectly_writable" O ("invoke_result_t" (:ref F)))))
          (loop while (op "!=" first last) do
            (op "=" (deref first) (op "invoke" gen))
            (op "++" first))
          (ret first))
        (:call ((r (:rref R)) (gen F)) ("borrowed_iterator_t" R)
          (:template ((:type R) (:type F :is "copy_constructible")) :constexpr t :requires
           (and ("invocable" (:ref F)) ("output_range" R ("invoke_result_t" (:ref F)))))
          (ret ("ranges::generate" ("ranges::begin" r) ("ranges::end" r) gen))))
      (:object "generate_n" (:clause "[alg.generate]")
        (:call ((first O) (n ("iter_difference_t" O)) (gen F)) O
          (:template ((:type O :is "input_or_output_iterator") (:type F :is "copy_constructible")) :constexpr t
           :requires (and ("invocable" (:ref F)) ("indirectly_writable" O ("invoke_result_t" (:ref F)))))
          (loop while (> n 0) do
            (op "=" (deref first) (op "invoke" gen))
            (op "++" first)
            (setq n (- n 1)))
          (ret first)))
      (:object "remove" (:clause "[alg.remove]")
        (:call ((first I) (last S) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")) :constexpr t :requires
           ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T))))
          (loop while (and (op "!=" first last) (not (op "==" (op "invoke" proj (deref first)) value))) do
            (op "++" first))
          (when (op "==" first last) (ret (make ("subrange" I) first first)))
          (let ((i first))
            (declare (type I i))
            (op "++" i)
            (loop while (op "!=" i last) do
              (unless (op "==" (op "invoke" proj (deref i)) value)
                (op "=" (deref first) ("ranges::iter_move" i))
                (op "++" first))
              (op "++" i))
            (ret (make ("subrange" I) first i))))
        (:call ((r (:rref R)) (value (:ref (:const T))) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")) :constexpr t :requires
           (and ("permutable" ("iterator_t" R))
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T)))))
          (ret ("ranges::remove" ("ranges::begin" r) ("ranges::end" r) value proj))))
      (:object "remove_if" (:clause "[alg.remove]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (and (op "!=" first last) (not (op "invoke" pred (op "invoke" proj (deref first))))) do
            (op "++" first))
          (when (op "==" first last) (ret (make ("subrange" I) first first)))
          (let ((i first))
            (declare (type I i))
            (op "++" i)
            (loop while (op "!=" i last) do
              (unless (op "invoke" pred (op "invoke" proj (deref i)))
                (op "=" (deref first) ("ranges::iter_move" i))
                (op "++" first))
              (op "++" i))
            (ret (make ("subrange" I) first i))))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::remove_if" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "remove_copy" (:clause "[alg.remove]")
        (:call ((first I) (last S) (result O) (value (:ref (:const T))) (proj Proj :default (make Proj)))
          ("remove_copy_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type T) (:type Proj :default "identity")) :constexpr t
           :requires
           (and ("indirectly_copyable" I O)
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" I Proj) (:ptr (:const T)))))
          (loop while (op "!=" first last) do
            (when (not (op "==" (op "invoke" proj (deref first)) value))
              (op "=" (deref result) (deref first))
              (op "++" result))
            (op "++" first))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O) (value (:ref (:const T))) (proj Proj :default (make Proj)))
          ("remove_copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable") (:type T)
                  (:type Proj :default "identity")) :constexpr t :requires
           (and ("indirectly_copyable" ("iterator_t" R) O)
             ("indirect_binary_predicate" "ranges::equal_to" ("projected" ("iterator_t" R) Proj) (:ptr (:const T)))))
          (ret ("ranges::remove_copy" ("ranges::begin" r) ("ranges::end" r) result value proj))))
      (:object "remove_copy_if" (:clause "[alg.remove]")
        (:call ((first I) (last S) (result O) (pred Pred) (proj Proj :default (make Proj)))
          ("remove_copy_if_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t :requires
           ("indirectly_copyable" I O))
          (loop while (op "!=" first last) do
            (when (not (op "invoke" pred (op "invoke" proj (deref first))))
              (op "=" (deref result) (deref first))
              (op "++" result))
            (op "++" first))
          (ret (make ("in_out_result" I O) first result)))
        (:call ((r (:rref R)) (result O) (pred Pred) (proj Proj :default (make Proj)))
          ("remove_copy_if_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::remove_copy_if" ("ranges::begin" r) ("ranges::end" r) result pred proj))))
      (:object "unique" (:clause "[alg.unique]")
        (:call ((first I) (last S) (comp C :default (make C)) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type C :is ("indirect_equivalence_relation" ("projected" I Proj)) :default "ranges::equal_to"))
           :constexpr t)
          (when (op "==" first last) (ret (make ("subrange" I) first first)))
          (let ((result first))
            (declare (type I result))
            (op "++" first)
            (loop while (op "!=" first last) do
              (unless (op "invoke" comp (op "invoke" proj (deref result)) (op "invoke" proj (deref first)))
                (op "++" result)
                (when (op "!=" result first) (op "=" (deref result) ("ranges::iter_move" first))))
              (op "++" first))
            (op "++" result)
            (ret (make ("subrange" I) result first))))
        (:call ((r (:rref R)) (comp C :default (make C)) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type C :is ("indirect_equivalence_relation" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::equal_to"))
           :constexpr t :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::unique" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "unique_copy" (:clause "[alg.unique]")
        (:call ((first I) (last S) (result O) (comp C :default (make C)) (proj Proj :default (make Proj)))
          ("unique_copy_result" I O)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type Proj :default "identity")
                  (:type C :is ("indirect_equivalence_relation" ("projected" I Proj)) :default "ranges::equal_to"))
           :constexpr t :requires
           (and ("indirectly_copyable" I O)
             (or ("forward_iterator" I) (and ("input_iterator" O) ("same_as" ("iter_value_t" I) ("iter_value_t" O)))
               ("indirectly_copyable_storable" I O))))
          (when (op "==" first last) (ret (make ("in_out_result" I O) first result)))
          (if-constexpr ("forward_iterator" I)
            (let ((held first))
              (declare (type I held))
              (op "=" (deref result) (deref held))
              (op "++" result)
              (op "++" first)
              (loop while (op "!=" first last) do
                (unless (op "invoke" comp (op "invoke" proj (deref held)) (op "invoke" proj (deref first)))
                  (op "=" held first)
                  (op "=" (deref result) (deref held))
                  (op "++" result))
                (op "++" first))
              (ret (make ("in_out_result" I O) first result)))
            (if-constexpr (and ("input_iterator" O) ("same_as" ("iter_value_t" I) ("iter_value_t" O)))
              (progn
                (op "=" (deref result) (deref first))
                (op "++" first)
                (loop while (op "!=" first last) do
                  (unless (op "invoke" comp (op "invoke" proj (deref result)) (op "invoke" proj (deref first)))
                    (op "++" result)
                    (op "=" (deref result) (deref first)))
                  (op "++" first))
                (op "++" result)
                (ret (make ("in_out_result" I O) first result)))
              (let ((held (deref first)))
                (declare (type ("iter_value_t" I) held))
                (op "=" (deref result) held)
                (op "++" result)
                (op "++" first)
                (loop while (op "!=" first last) do
                  (unless (op "invoke" comp (op "invoke" proj held) (op "invoke" proj (deref first)))
                    (op "=" held (deref first))
                    (op "=" (deref result) held)
                    (op "++" result))
                  (op "++" first))
                (ret (make ("in_out_result" I O) first result))))))
        (:call ((r (:rref R)) (result O) (comp C :default (make C)) (proj Proj :default (make Proj)))
          ("unique_copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Proj :default "identity")
                  (:type C :is ("indirect_equivalence_relation" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::equal_to"))
           :constexpr t :requires
           (and ("indirectly_copyable" ("iterator_t" R) O)
             (or ("forward_iterator" ("iterator_t" R))
               (and ("input_iterator" O) ("same_as" ("range_value_t" R) ("iter_value_t" O)))
                 ("indirectly_copyable_storable" ("iterator_t" R) O))))
          (ret ("ranges::unique_copy" ("ranges::begin" r) ("ranges::end" r) result comp proj))))
      (:object "reverse" (:clause "[alg.reverse]")
        (:call ((first I) (last S)) I
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))) :constexpr t :requires
           ("permutable" I))
          (let ((end ("ranges::next" first last)) (tail ("ranges::next" first last)))
            (declare (type I end tail))
            (loop while (op "!=" first tail) do
              (op "--" tail)
              (when (op "==" first tail) (ret end))
              ("ranges::iter_swap" first tail)
              (op "++" first))
            (ret end)))
        (:call ((r (:rref R))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "bidirectional_range")) :constexpr t :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::reverse" ("ranges::begin" r) ("ranges::end" r)))))
      (:object "reverse_copy" (:clause "[alg.reverse]")
        (:call ((first I) (last S) (result O)) ("reverse_copy_result" I O)
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable")) :constexpr t :requires ("indirectly_copyable" I O))
          (let ((end ("ranges::next" first last)) (i ("ranges::next" first last)))
            (declare (type I end i))
            (loop while (op "!=" i first) do
              (op "--" i)
              (op "=" (deref result) (deref i))
              (op "++" result))
            (ret (make ("in_out_result" I O) end result))))
        (:call ((r (:rref R)) (result O)) ("reverse_copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "bidirectional_range") (:type O :is "weakly_incrementable")) :constexpr t :requires
           ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::reverse_copy" ("ranges::begin" r) ("ranges::end" r) result))))
      (:object "rotate" (:clause "[alg.rotate]")
        (:call ((first I) (middle I) (last S)) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I))) :constexpr t)
          (when (op "==" first middle)
            (let ((end ("ranges::next" first last)))
              (declare (type I end))
              (ret (make ("subrange" I) end end))))
          (when (op "==" middle last) (ret (make ("subrange" I) first ("std::move" middle))))
          (let ((write first) (read middle) (next first))
            (declare (type I write read next))
            (loop while (op "!=" read last) do
              (when (op "==" write next) (op "=" next read))
              ("ranges::iter_swap" write read)
              (op "++" write)
              (op "++" read))
            (when (op "!=" write next) ("ranges::rotate" write next last))
            (ret (make ("subrange" I) write read))))
        (:call ((r (:rref R)) (middle ("iterator_t" R))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range")) :constexpr t :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::rotate" ("ranges::begin" r) ("std::move" middle) ("ranges::end" r)))))
      (:object "rotate_copy" (:clause "[alg.rotate]")
        (:call ((first I) (middle I) (last S) (result O)) ("rotate_copy_result" I O)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable")) :constexpr t :requires ("indirectly_copyable" I O))
          (let ((a ("ranges::copy" middle last ("std::move" result))))
            (declare (type ("in_out_result" I O) a))
            (let ((b ("ranges::copy" first middle (field a "out"))))
              (declare (type ("in_out_result" I O) b))
              (ret (make ("in_out_result" I O) (field a "in") (field b "out"))))))
        (:call ((r (:rref R)) (middle ("iterator_t" R)) (result O))
          ("rotate_copy_result" ("borrowed_iterator_t" R) O)
          (:template ((:type R :is "forward_range") (:type O :is "weakly_incrementable")) :constexpr t :requires
           ("indirectly_copyable" ("iterator_t" R) O))
          (ret ("ranges::rotate_copy" ("ranges::begin" r) ("std::move" middle) ("ranges::end" r)
                 ("std::move" result)))))
      (:object "sample" (:clause "[alg.random.sample]")
        (:call ((first I) (last S) (out O) (n ("iter_difference_t" I)) (g (:rref Gen))) O
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O :is "weakly_incrementable") (:type Gen)) :requires
           (and (or ("forward_iterator" I) ("random_access_iterator" O)) ("indirectly_copyable" I O)
             ("uniform_random_bit_generator" ("remove_reference_t" Gen))))
          (if-constexpr ("forward_iterator" I)
            ;; selection sampling: each element is taken with probability needed/left, so the order is kept
            (let ((left ("ranges::distance" first last)) (needed n))
              (declare (type ("iter_difference_t" I) left needed))
              (loop while (and (> needed 0) (> left 0)) do
                (let ((pick (make ("uniform_int_distribution" ("iter_difference_t" I)) 0 (- left 1))))
                  (declare (type ("uniform_int_distribution" ("iter_difference_t" I)) pick))
                  (when (op "<" (op "invoke" pick g) needed)
                    (op "=" (deref out) (deref first))
                    (op "++" out)
                    (setq needed (- needed 1))))
                (op "++" first)
                (setq left (- left 1)))
              (ret out))
            ;; a reservoir, which needs a random access output
            (let ((seen 0))
              (declare (type ("iter_difference_t" I) seen))
              (loop while (and (op "!=" first last) (< seen n)) do
                (op "=" (op "[]" out seen) (deref first))
                (op "++" first)
                (setq seen (+ seen 1)))
              (let ((total seen))
                (declare (type ("iter_difference_t" I) total))
                (loop while (op "!=" first last) do
                  (let ((pick (make ("uniform_int_distribution" ("iter_difference_t" I)) 0 total)))
                    (declare (type ("uniform_int_distribution" ("iter_difference_t" I)) pick))
                    (let ((at (op "invoke" pick g)))
                      (declare (type ("iter_difference_t" I) at))
                      (when (< at n) (op "=" (op "[]" out at) (deref first)))))
                  (op "++" first)
                  (setq total (+ total 1))))
              (ret (op "+" out seen)))))
        (:call ((r (:rref R)) (out O) (n ("range_difference_t" R)) (g (:rref Gen))) O
          (:template ((:type R :is "input_range") (:type O :is "weakly_incrementable") (:type Gen)) :requires
           (and (or ("forward_range" R) ("random_access_iterator" O)) ("indirectly_copyable" ("iterator_t" R) O)
             ("uniform_random_bit_generator" ("remove_reference_t" Gen))))
          (ret ("ranges::sample" ("ranges::begin" r) ("ranges::end" r) out n g))))
      (:object "shuffle" (:clause "[alg.random.shuffle]")
        (:call ((first I) (last S) (g (:rref Gen))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I)) (:type Gen)) :requires
           (and ("permutable" I) ("uniform_random_bit_generator" ("remove_reference_t" Gen))))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (let ((count (op "-" end first)))
              (declare (type ("iter_difference_t" I) count))
              (loop while (> count 1) do
                (setq count (- count 1))
                (let ((pick (make ("uniform_int_distribution" ("iter_difference_t" I)) 0 count)))
                  (declare (type ("uniform_int_distribution" ("iter_difference_t" I)) pick))
                  ("ranges::iter_swap" (op "+" first count) (op "+" first (op "invoke" pick g))))))
            (ret end)))
        (:call ((r (:rref R)) (g (:rref Gen))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Gen)) :requires
           (and ("permutable" ("iterator_t" R)) ("uniform_random_bit_generator" ("remove_reference_t" Gen))))
          (ret ("ranges::shuffle" ("ranges::begin" r) ("ranges::end" r) g))))
      (:object "shift_left" (:clause "[alg.shift]")
        (:call ((first I) (last S) (n ("iter_difference_t" I))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I))) :constexpr t)
          (when (= n 0) (ret (make ("subrange" I) first ("ranges::next" first last))))
          (let ((middle first) (k n))
            (declare (type I middle) (type ("iter_difference_t" I) k))
            (loop while (> k 0) do
              (when (op "==" middle last) (ret (make ("subrange" I) first first)))
              (op "++" middle)
              (setq k (- k 1)))
            (ret (make ("subrange" I) first (field ("ranges::move" middle last first) "out")))))
        (:call ((r (:rref R)) (n ("range_difference_t" R))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range")) :constexpr t :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::shift_left" ("ranges::begin" r) ("ranges::end" r) n))))
      (:object "shift_right" (:clause "[alg.shift]")
        (:call ((first I) (last S) (n ("iter_difference_t" I))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I))) :constexpr t)
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (when (= n 0) (ret (make ("subrange" I) first end)))
            (if-constexpr ("bidirectional_iterator" I)
              (let ((middle end) (k n))
                (declare (type I middle) (type ("iter_difference_t" I) k))
                (loop while (> k 0) do
                  (when (op "==" middle first) (ret (make ("subrange" I) end end)))
                  (op "--" middle)
                  (setq k (- k 1)))
                (ret (make ("subrange" I) (field ("ranges::move_backward" first middle end) "out") end)))
              (let ((middle first) (k n))
                (declare (type I middle) (type ("iter_difference_t" I) k))
                (loop while (> k 0) do
                  (when (op "==" middle end) (ret (make ("subrange" I) end end)))
                  (op "++" middle)
                  (setq k (- k 1)))
                ;; [first, middle) holds the elements that wait for their places, n of them
                (let ((at middle))
                  (declare (type I at))
                  (loop while (op "!=" at end) do
                    (let ((held first))
                      (declare (type I held))
                      (loop while (and (op "!=" held middle) (op "!=" at end)) do
                        ("ranges::iter_swap" held at)
                        (op "++" held)
                        (op "++" at))))
                  (ret (make ("subrange" I) middle end)))))))
        (:call ((r (:rref R)) (n ("range_difference_t" R))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range")) :constexpr t :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::shift_right" ("ranges::begin" r) ("ranges::end" r) n))))
      (:object "sort" (:clause "[sort]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__make_heap" first (op "-" end first) comp proj)
            ("ranges::__sort_heap" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::sort" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "stable_sort" (:clause "[stable.sort]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__stable_sort" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::stable_sort" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "partial_sort" (:clause "[partial.sort]")
        (:call ((first I) (middle I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (let ((count (op "-" middle first)) (i middle))
              (declare (type ("iter_difference_t" I) count) (type I i))
              (unless (= count 0)
                ("ranges::__make_heap" first count comp proj)
                (loop while (op "!=" i end) do
                  (when (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref first)))
                    ("ranges::iter_swap" i first)
                    ("ranges::__sift_down" first count 0 comp proj))
                  (op "++" i))
                ("ranges::__sort_heap" first count comp proj)))
            (ret end)))
        (:call ((r (:rref R)) (middle ("iterator_t" R)) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::partial_sort" ("ranges::begin" r) ("std::move" middle) ("ranges::end" r) comp proj))))
      (:object "partial_sort_copy" (:clause "[partial.sort.copy]")
        (:call ((first I1) (last S1) (result_first I2) (result_last S2) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("partial_sort_copy_result" I1 I2)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "random_access_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           (and ("indirectly_copyable" I1 I2) ("sortable" I2 Comp Proj2)
             ("indirect_strict_weak_order" Comp ("projected" I1 Proj1) ("projected" I2 Proj2))))
          (let ((room ("ranges::distance" result_first result_last)) (count 0))
            (declare (type ("iter_difference_t" I2) room count))
            (when (= room 0) (ret (make ("partial_sort_copy_result" I1 I2) ("ranges::next" first last) result_first)))
            (loop while (and (op "!=" first last) (< count room)) do
              (op "=" (op "[]" result_first count) (deref first))
              (op "++" first)
              (setq count (+ count 1)))
            ("ranges::__make_heap" result_first count comp proj2)
            (loop while (op "!=" first last) do
              (when (op "invoke" comp (op "invoke" proj1 (deref first)) (op "invoke" proj2 (deref result_first)))
                (op "=" (deref result_first) (deref first))
                ("ranges::__sift_down" result_first count 0 comp proj2))
              (op "++" first))
            ("ranges::__sort_heap" result_first count comp proj2)
            (ret (make ("partial_sort_copy_result" I1 I2) first (op "+" result_first count)))))
        (:call ((r (:rref R1)) (result_r (:rref R2)) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("partial_sort_copy_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2))
          (:template ((:type R1 :is "input_range") (:type R2 :is "random_access_range")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           (and ("indirectly_copyable" ("iterator_t" R1) ("iterator_t" R2))
             ("sortable" ("iterator_t" R2) Comp Proj2)
               ("indirect_strict_weak_order" Comp ("projected" ("iterator_t" R1) Proj1)
                 ("projected" ("iterator_t" R2) Proj2))))
          (ret ("ranges::partial_sort_copy" ("ranges::begin" r) ("ranges::end" r) ("ranges::begin" result_r)
                 ("ranges::end" result_r) comp proj1 proj2))))
      (:object "is_sorted" (:clause "[is.sorted]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (ret (op "==" ("ranges::is_sorted_until" first last comp proj) last)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::is_sorted" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "is_sorted_until" (:clause "[is.sorted]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (when (op "==" first last) (ret first))
          (let ((after first))
            (declare (type I after))
            (op "++" after)
            (loop while (op "!=" after last) do
              (when (op "invoke" comp (op "invoke" proj (deref after)) (op "invoke" proj (deref first))) (ret after))
              (op "=" first after)
              (op "++" after))
            (ret after)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::is_sorted_until" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "nth_element" (:clause "[alg.nth.element]")
        (:call ((first I) (nth I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (unless (op "==" nth end) ("ranges::__select" first nth end comp proj))
            (ret end)))
        (:call ((r (:rref R)) (nth ("iterator_t" R)) (comp Comp :default (make Comp))
          (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::nth_element" ("ranges::begin" r) ("std::move" nth) ("ranges::end" r) comp proj))))
      (:object "lower_bound" (:clause "[lower.bound]")
        (:call ((first I) (last S) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" I Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (let ((count ("ranges::distance" first last)))
            (declare (type ("iter_difference_t" I) count))
            (loop while (> count 0) do
              (let ((it first) (step (truncate count 2)))
                (declare (type I it) (type ("iter_difference_t" I) step))
                ("ranges::advance" it step)
                (if (op "invoke" comp (op "invoke" proj (deref it)) value)
                    (progn
                      (op "++" it)
                      (op "=" first it)
                      (setq count (- count (+ step 1))))
                    (setq count step))))
            (ret first)))
        (:call ((r (:rref R)) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" ("iterator_t" R) Proj)) :default
                      "ranges::less"))
           :constexpr t)
          (ret ("ranges::lower_bound" ("ranges::begin" r) ("ranges::end" r) value comp proj))))
      (:object "upper_bound" (:clause "[upper.bound]")
        (:call ((first I) (last S) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" I Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (let ((count ("ranges::distance" first last)))
            (declare (type ("iter_difference_t" I) count))
            (loop while (> count 0) do
              (let ((it first) (step (truncate count 2)))
                (declare (type I it) (type ("iter_difference_t" I) step))
                ("ranges::advance" it step)
                (if (op "invoke" comp value (op "invoke" proj (deref it)))
                    (setq count step)
                    (progn
                      (op "++" it)
                      (op "=" first it)
                      (setq count (- count (+ step 1)))))))
            (ret first)))
        (:call ((r (:rref R)) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" ("iterator_t" R) Proj)) :default
                      "ranges::less"))
           :constexpr t)
          (ret ("ranges::upper_bound" ("ranges::begin" r) ("ranges::end" r) value comp proj))))
      (:object "equal_range" (:clause "[equal.range]")
        (:call ((first I) (last S) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" I Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret (make ("subrange" I)
                     ("ranges::lower_bound" first last value comp proj)
                     ("ranges::upper_bound" first last value comp proj))))
        (:call ((r (:rref R)) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" ("iterator_t" R) Proj)) :default
                      "ranges::less"))
           :constexpr t)
          (ret ("ranges::equal_range" ("ranges::begin" r) ("ranges::end" r) value comp proj))))
      (:object "binary_search" (:clause "[binary.search]")
        (:call ((first I) (last S) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I)) (:type T)
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" I Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (op "=" first ("ranges::lower_bound" first last value comp proj))
          (ret (and (op "!=" first last) (not (op "invoke" comp value (op "invoke" proj (deref first)))))))
        (:call ((r (:rref R)) (value (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "forward_range") (:type T) (:type Proj :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" (:ptr (:const T)) ("projected" ("iterator_t" R) Proj)) :default
                      "ranges::less"))
           :constexpr t)
          (ret ("ranges::binary_search" ("ranges::begin" r) ("ranges::end" r) value comp proj))))
      (:object "is_partitioned" (:clause "[alg.partitions]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (and (op "!=" first last) (op "invoke" pred (op "invoke" proj (deref first)))) do
            (op "++" first))
          (loop while (op "!=" first last) do
            (when (op "invoke" pred (op "invoke" proj (deref first))) (ret nil))
            (op "++" first))
          (ret t))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::is_partitioned" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "partition" (:clause "[alg.partitions]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "permutable") (:type S :is ("sentinel_for" I)) (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj)))) :constexpr t)
          (loop while (and (op "!=" first last) (op "invoke" pred (op "invoke" proj (deref first)))) do
            (op "++" first))
          (when (op "==" first last) (ret (make ("subrange" I) first first)))
          (let ((i first))
            (declare (type I i))
            (op "++" i)
            (loop while (op "!=" i last) do
              (when (op "invoke" pred (op "invoke" proj (deref i)))
                ("ranges::iter_swap" i first)
                (op "++" first))
              (op "++" i))
            (ret (make ("subrange" I) first i))))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires ("permutable" ("iterator_t" R)))
          (ret ("ranges::partition" ("ranges::begin" r) ("ranges::end" r) pred proj))))
    (:function "__stable_partition" ((first I) (count ("iter_difference_t" I)) (pred (:ref Pred)) (proj (:ref Proj)))
      I
      (:clause "[alg.partitions]" :template ((:type I) (:type Pred) (:type Proj)) :constexpr t)
      (when (= count 1)
        (when (op "invoke" pred (op "invoke" proj (deref first))) (op "++" first))
        (ret first))
      (let ((half (truncate count 2)) (middle first))
        (declare (type ("iter_difference_t" I) half) (type I middle))
        ("ranges::advance" middle half)
        (let ((left ("ranges::__stable_partition" first half pred proj))
              (right ("ranges::__stable_partition" middle (- count half) pred proj)))
          (declare (type I left right))
          (ret (mcall ("ranges::rotate" left middle right) "begin")))))
      (:object "stable_partition" (:clause "[alg.partitions]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) ("subrange" I)
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity") (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj))))
           :requires ("permutable" I))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (when (op "==" first end) (ret (make ("subrange" I) first end)))
            (ret (make ("subrange" I) ("ranges::__stable_partition" first ("ranges::distance" first end) pred proj)
                   end))))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_subrange_t" R)
          (:template ((:type R :is "bidirectional_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :requires
           ("permutable" ("iterator_t" R)))
          (ret ("ranges::stable_partition" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "partition_copy" (:clause "[alg.partitions]")
        (:call ((first I) (last S) (out_true O1) (out_false O2) (pred Pred) (proj Proj :default (make Proj)))
          ("partition_copy_result" I O1 O2)
          (:template ((:type I :is "input_iterator") (:type S :is ("sentinel_for" I))
                  (:type O1 :is "weakly_incrementable") (:type O2 :is "weakly_incrementable")
                  (:type Proj :default "identity") (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj))))
           :constexpr t :requires (and ("indirectly_copyable" I O1) ("indirectly_copyable" I O2)))
          (loop while (op "!=" first last) do
            (if (op "invoke" pred (op "invoke" proj (deref first)))
                (progn (op "=" (deref out_true) (deref first)) (op "++" out_true))
                (progn (op "=" (deref out_false) (deref first)) (op "++" out_false)))
            (op "++" first))
          (ret (make ("partition_copy_result" I O1 O2) first out_true out_false)))
        (:call ((r (:rref R)) (out_true O1) (out_false O2) (pred Pred) (proj Proj :default (make Proj)))
          ("partition_copy_result" ("borrowed_iterator_t" R) O1 O2)
          (:template ((:type R :is "input_range") (:type O1 :is "weakly_incrementable")
                  (:type O2 :is "weakly_incrementable") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t
           :requires (and ("indirectly_copyable" ("iterator_t" R) O1) ("indirectly_copyable" ("iterator_t" R) O2)))
          (ret ("ranges::partition_copy" ("ranges::begin" r) ("ranges::end" r) out_true out_false pred proj))))
      (:object "partition_point" (:clause "[alg.partitions]")
        (:call ((first I) (last S) (pred Pred) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity") (:type Pred :is ("indirect_unary_predicate" ("projected" I Proj))))
           :constexpr t)
          (let ((count ("ranges::distance" first last)))
            (declare (type ("iter_difference_t" I) count))
            (loop while (> count 0) do
              (let ((it first) (step (truncate count 2)))
                (declare (type I it) (type ("iter_difference_t" I) step))
                ("ranges::advance" it step)
                (if (op "invoke" pred (op "invoke" proj (deref it)))
                    (progn
                      (op "++" it)
                      (op "=" first it)
                      (setq count (- count (+ step 1))))
                    (setq count step))))
            (ret first)))
        (:call ((r (:rref R)) (pred Pred) (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Pred :is ("indirect_unary_predicate" ("projected" ("iterator_t" R) Proj)))) :constexpr t)
          (ret ("ranges::partition_point" ("ranges::begin" r) ("ranges::end" r) pred proj))))
      (:object "merge" (:clause "[alg.merge]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) ("merge_result" I1 I2 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type Comp :default "ranges::less")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" I1 I2 O Comp Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (if (op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1)))
                (progn (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
                (progn (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))))
          (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
            (op "++" first1))
          (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
            (op "++" first2))
          (ret (make ("in_in_out_result" I1 I2 O) first1 first2 result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("merge_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" ("iterator_t" R1) ("iterator_t" R2) O Comp Proj1 Proj2))
          (ret ("ranges::merge" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2) result
                 comp proj1 proj2))))
      (:object "set_union" (:clause "[set.union]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_union_result" I1 I2 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type Comp :default "ranges::less")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" I1 I2 O Comp Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (cond ((op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))
                    (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
                  ((op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1)))
                    (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
                  (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1)
                    (op "++" first2))))
          (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
            (op "++" first1))
          (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
            (op "++" first2))
          (ret (make ("in_in_out_result" I1 I2 O) first1 first2 result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_union_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" ("iterator_t" R1) ("iterator_t" R2) O Comp Proj1 Proj2))
          (ret ("ranges::set_union" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 result comp proj1 proj2))))
      (:object "set_intersection" (:clause "[set.intersection]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_intersection_result" I1 I2 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type Comp :default "ranges::less")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" I1 I2 O Comp Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (cond ((op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2))) (progn)
                    (op "++" first1))
                  ((op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1))) (progn)
                    (op "++" first2))
                  (t (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1)
                    (op "++" first2))))
          (ret (make ("in_in_out_result" I1 I2 O) ("ranges::next" first1 last1) ("ranges::next" first2 last2)
            result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_intersection_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" ("iterator_t" R1) ("iterator_t" R2) O Comp Proj1 Proj2))
          (ret ("ranges::set_intersection" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) result comp proj1 proj2))))
      (:object "set_difference" (:clause "[set.difference]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_difference_result" I1 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type Comp :default "ranges::less")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" I1 I2 O Comp Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (cond ((op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))
                    (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
                  ((op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1))) (progn)
                    (op "++" first2))
                  (t (progn) (op "++" first1) (op "++" first2))))
          (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
            (op "++" first1))
          (ret (make ("in_out_result" I1 O) first1 result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_difference_result" ("borrowed_iterator_t" R1) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" ("iterator_t" R1) ("iterator_t" R2) O Comp Proj1 Proj2))
          (ret ("ranges::set_difference" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) result comp proj1 proj2))))
      (:object "set_symmetric_difference" (:clause "[set.symmetric.difference]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_symmetric_difference_result" I1 I2 O)
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2))
                  (:type O :is "weakly_incrementable") (:type Comp :default "ranges::less")
                  (:type Proj1 :default "identity") (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" I1 I2 O Comp Proj1 Proj2))
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (cond ((op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))
                    (progn (op "=" (deref result) (deref first1)) (op "++" result)) (op "++" first1))
                  ((op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1)))
                    (progn (op "=" (deref result) (deref first2)) (op "++" result)) (op "++" first2))
                  (t (progn) (op "++" first1) (op "++" first2))))
          (loop while (op "!=" first1 last1) do (progn (op "=" (deref result) (deref first1)) (op "++" result))
            (op "++" first1))
          (loop while (op "!=" first2 last2) do (progn (op "=" (deref result) (deref first2)) (op "++" result))
            (op "++" first2))
          (ret (make ("in_in_out_result" I1 I2 O) first1 first2 result)))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (result O) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2)))
          ("set_symmetric_difference_result" ("borrowed_iterator_t" R1) ("borrowed_iterator_t" R2) O)
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type O :is "weakly_incrementable")
                  (:type Comp :default "ranges::less") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")) :constexpr t :requires
           ("mergeable" ("iterator_t" R1) ("iterator_t" R2) O Comp Proj1 Proj2))
          (ret ("ranges::set_symmetric_difference" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) result comp proj1 proj2))))
      (:object "includes" (:clause "[includes]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2)) (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I1 Proj1) ("projected" I2 Proj2))
                    :default "ranges::less"))
           :constexpr t)
          (loop while (op "!=" first2 last2) do
            (when (or (op "==" first1 last1) (op "invoke" comp (op "invoke" proj2 (deref first2))
                    (op "invoke" proj1 (deref first1)))) (ret nil))
            (unless (op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2)))
              (op "++" first2))
            (op "++" first1))
          (ret t))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (comp Comp :default (make Comp)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" ("projected" ("iterator_t" R1) Proj1)
                      ("projected" ("iterator_t" R2) Proj2)) :default "ranges::less"))
           :constexpr t)
          (ret ("ranges::includes" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2) ("ranges::end" r2)
                 comp proj1 proj2))))
      (:object "inplace_merge" (:clause "[alg.merge]")
        (:call ((first I) (middle I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__merge_in_place" first middle end ("ranges::distance" first middle)
              ("ranges::distance" middle end)
                                        comp proj)
            (ret end)))
        (:call ((r (:rref R)) (middle ("iterator_t" R)) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("borrowed_iterator_t" R)
          (:template ((:type R :is "bidirectional_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::inplace_merge" ("ranges::begin" r) ("std::move" middle) ("ranges::end" r) comp proj))))
      (:object "push_heap" (:clause "[push.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__push_heap" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::push_heap" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "pop_heap" (:clause "[pop.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__pop_heap" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::pop_heap" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "make_heap" (:clause "[make.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__make_heap" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::make_heap" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "sort_heap" (:clause "[sort.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            ("ranges::__sort_heap" first (op "-" end first) comp proj)
            (ret end)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::sort_heap" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "is_heap" (:clause "[is.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) :bool
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (ret (op "==" ("ranges::is_heap_until" first last comp proj) ("ranges::next" first last))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) :bool
          (:template ((:type R :is "random_access_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::is_heap" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "is_heap_until" (:clause "[is.heap]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "random_access_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (let ((count ("ranges::distance" first last)) (i 1))
            (declare (type ("iter_difference_t" I) count i))
            (loop while (< i count) do
              (when (op "invoke" comp (op "invoke" proj (op "[]" first (truncate (- i 1) 2)))
                      (op "invoke" proj (op "[]" first i))) (ret (op "+" first i)))
              (setq i (+ i 1)))
            (ret ("ranges::next" first last))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "random_access_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::is_heap_until" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "min" (:clause "[alg.min.max]")
        (:call ((a (:ref (:const T))) (b (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) (:ref (:const T))
          (:template ((:type T) (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (if (op "invoke" comp (op "invoke" proj b) (op "invoke" proj a)) (ret b) (ret a)))
        (:call ((r ("initializer_list" T)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) T
          (:template ((:type T :is "copyable") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret (deref ("ranges::min_element" (mcall r "begin") (mcall r "end") comp proj))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) ("range_value_t" R)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t :requires ("indirectly_copyable_storable" ("iterator_t" R) (:ptr ("range_value_t" R))))
          (let ((i ("ranges::begin" r)) (end ("ranges::end" r)))
            (declare (type ("iterator_t" R) i) (type ("sentinel_t" R) end))
            (let ((best (make ("range_value_t" R) (deref i))))
              (declare (type ("range_value_t" R) best))
              (op "++" i)
              (loop while (op "!=" i end) do
                (when (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj best))
                  (op "=" best (deref i)))
                (op "++" i))
              (ret best)))))
      (:object "max" (:clause "[alg.min.max]")
        (:call ((a (:ref (:const T))) (b (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) (:ref (:const T))
          (:template ((:type T) (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (if (op "invoke" comp (op "invoke" proj a) (op "invoke" proj b)) (ret b) (ret a)))
        (:call ((r ("initializer_list" T)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) T
          (:template ((:type T :is "copyable") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret (deref ("ranges::max_element" (mcall r "begin") (mcall r "end") comp proj))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) ("range_value_t" R)
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t :requires ("indirectly_copyable_storable" ("iterator_t" R) (:ptr ("range_value_t" R))))
          (let ((i ("ranges::begin" r)) (end ("ranges::end" r)))
            (declare (type ("iterator_t" R) i) (type ("sentinel_t" R) end))
            (let ((best (make ("range_value_t" R) (deref i))))
              (declare (type ("range_value_t" R) best))
              (op "++" i)
              (loop while (op "!=" i end) do
                (when (op "invoke" comp (op "invoke" proj best) (op "invoke" proj (deref i)))
                  (op "=" best (deref i)))
                (op "++" i))
              (ret best)))))
      (:object "minmax" (:clause "[alg.min.max]")
        (:call ((a (:ref (:const T))) (b (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) ("minmax_result" (:ref (:const T)))
          (:template ((:type T) (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (if (op "invoke" comp (op "invoke" proj b) (op "invoke" proj a))
              (ret (make ("minmax_result" (:ref (:const T))) b a))
              (ret (make ("minmax_result" (:ref (:const T))) a b))))
        (:call ((r ("initializer_list" T)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("minmax_result" T)
          (:template ((:type T :is "copyable") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (let ((found ("ranges::minmax_element" (mcall r "begin") (mcall r "end") comp proj)))
            (declare (type ("minmax_element_result" (:ptr (:const T))) found))
            (ret (make ("minmax_result" T) (deref (field found "min")) (deref (field found "max"))))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("minmax_result" ("range_value_t" R))
          (:template ((:type R :is "input_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t :requires ("indirectly_copyable_storable" ("iterator_t" R) (:ptr ("range_value_t" R))))
          (let ((i ("ranges::begin" r)) (end ("ranges::end" r)))
            (declare (type ("iterator_t" R) i) (type ("sentinel_t" R) end))
            (let ((low (make ("range_value_t" R) (deref i))))
              (declare (type ("range_value_t" R) low))
              (let ((high (make ("range_value_t" R) low)))
                (declare (type ("range_value_t" R) high))
                (op "++" i)
                ;; elements are taken in pairs, which keeps to three comparisons for two elements
                (loop while (op "!=" i end) do
                  (let ((a (make ("range_value_t" R) (deref i))))
                    (declare (type ("range_value_t" R) a))
                    (op "++" i)
                    (if (op "==" i end)
                        (cond ((op "invoke" comp (op "invoke" proj a) (op "invoke" proj low)) (op "=" low a))
                              ((not (op "invoke" comp (op "invoke" proj a) (op "invoke" proj high))) (op "=" high a)))
                        (let ((b (make ("range_value_t" R) (deref i))))
                          (declare (type ("range_value_t" R) b))
                          (op "++" i)
                          (if (op "invoke" comp (op "invoke" proj b) (op "invoke" proj a))
                              (progn
                                (when (op "invoke" comp (op "invoke" proj b) (op "invoke" proj low)) (op "=" low b))
                                (unless (op "invoke" comp (op "invoke" proj a) (op "invoke" proj high))
                                  (op "=" high a)))
                              (progn
                                (when (op "invoke" comp (op "invoke" proj a) (op "invoke" proj low)) (op "=" low a))
                                (unless (op "invoke" comp (op "invoke" proj b) (op "invoke" proj high))
                                  (op "=" high b))))))))
                (ret (make ("minmax_result" ("range_value_t" R)) ("std::move" low) ("std::move" high))))))))
      (:object "min_element" (:clause "[alg.min.max]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (when (op "==" first last) (ret first))
          (let ((best first))
            (declare (type I best))
            (op "++" first)
            (loop while (op "!=" first last) do
              (when (op "invoke" comp (op "invoke" proj (deref first)) (op "invoke" proj (deref best)))
                (op "=" best first))
              (op "++" first))
            (ret best)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::min_element" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "max_element" (:clause "[alg.min.max]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj))) I
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (when (op "==" first last) (ret first))
          (let ((best first))
            (declare (type I best))
            (op "++" first)
            (loop while (op "!=" first last) do
              (when (op "invoke" comp (op "invoke" proj (deref best)) (op "invoke" proj (deref first)))
                (op "=" best first))
              (op "++" first))
            (ret best)))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("borrowed_iterator_t" R)
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::max_element" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "minmax_element" (:clause "[alg.min.max]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("minmax_element_result" I)
          (:template ((:type I :is "forward_iterator") (:type S :is ("sentinel_for" I))
                  (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I Proj)) :default "ranges::less"))
           :constexpr t)
          (let ((low first) (high first))
            (declare (type I low high))
            (when (op "!=" first last) (op "++" first))
            (loop while (op "!=" first last) do
              (let ((i first))
                (declare (type I i))
                (op "++" first)
                (if (op "==" first last)
                    (cond ((op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref low)))
                            (op "=" low i))
                          ((not (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref high))))
                            (op "=" high i)))
                    (progn
                      (if (op "invoke" comp (op "invoke" proj (deref first)) (op "invoke" proj (deref i)))
                          (progn
                            (when (op "invoke" comp (op "invoke" proj (deref first)) (op "invoke" proj (deref low)))
                              (op "=" low first))
                            (unless (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref high)))
                              (op "=" high i)))
                          (progn
                            (when (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref low)))
                              (op "=" low i))
                            (unless (op "invoke" comp (op "invoke" proj (deref first))
                                    (op "invoke" proj (deref high))) (op "=" high first))))
                      (op "++" first)))))
            (ret (make ("minmax_element_result" I) low high))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("minmax_element_result" ("borrowed_iterator_t" R))
          (:template ((:type R :is "forward_range") (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" ("iterator_t" R) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (ret ("ranges::minmax_element" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "clamp" (:clause "[alg.clamp]")
        (:call ((v (:ref (:const T))) (lo (:ref (:const T))) (hi (:ref (:const T))) (comp Comp :default (make Comp))
                 (proj Proj :default (make Proj))) (:ref (:const T))
          (:template ((:type T) (:type Proj :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" (:ptr (:const T)) Proj)) :default
                    "ranges::less"))
           :constexpr t)
          (cond ((op "invoke" comp (op "invoke" proj v) (op "invoke" proj lo)) (ret lo))
                ((op "invoke" comp (op "invoke" proj hi) (op "invoke" proj v)) (ret hi))
                (t (ret v)))))
      (:object "lexicographical_compare" (:clause "[alg.lex.comparison]")
        (:call ((first1 I1) (last1 S1) (first2 I2) (last2 S2) (comp Comp :default (make Comp))
                 (proj1 Proj1 :default (make Proj1)) (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type I1 :is "input_iterator") (:type S1 :is ("sentinel_for" I1))
                  (:type I2 :is "input_iterator") (:type S2 :is ("sentinel_for" I2)) (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")
                  (:type Comp :is ("indirect_strict_weak_order" ("projected" I1 Proj1) ("projected" I2 Proj2))
                    :default "ranges::less"))
           :constexpr t)
          (loop while (and (op "!=" first1 last1) (op "!=" first2 last2)) do
            (when (op "invoke" comp (op "invoke" proj1 (deref first1)) (op "invoke" proj2 (deref first2))) (ret t))
            (when (op "invoke" comp (op "invoke" proj2 (deref first2)) (op "invoke" proj1 (deref first1))) (ret nil))
            (op "++" first1)
            (op "++" first2))
          (ret (and (op "==" first1 last1) (op "!=" first2 last2))))
        (:call ((r1 (:rref R1)) (r2 (:rref R2)) (comp Comp :default (make Comp)) (proj1 Proj1 :default (make Proj1))
                 (proj2 Proj2 :default (make Proj2))) :bool
          (:template ((:type R1 :is "input_range") (:type R2 :is "input_range") (:type Proj1 :default "identity")
                  (:type Proj2 :default "identity")
                  (:type Comp :is
                    ("indirect_strict_weak_order" ("projected" ("iterator_t" R1) Proj1)
                      ("projected" ("iterator_t" R2) Proj2)) :default "ranges::less"))
           :constexpr t)
          (ret ("ranges::lexicographical_compare" ("ranges::begin" r1) ("ranges::end" r1) ("ranges::begin" r2)
                 ("ranges::end" r2) comp proj1 proj2))))
      (:object "next_permutation" (:clause "[alg.permutation.generators]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("next_permutation_result" I)
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (when (op "==" first last) (ret (make ("next_permutation_result" I) end nil)))
            (let ((i first))
              (declare (type I i))
              (op "++" i)
              (when (op "==" i last) (ret (make ("next_permutation_result" I) end nil)))
              (op "=" i end)
              (op "--" i)
              (loop while t do
                (let ((after i))
                  (declare (type I after))
                  (op "--" i)
                  (when (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref after)))
                    (let ((j end))
                      (declare (type I j))
                      (op "--" j)
                      (loop while (not (op "invoke" comp (op "invoke" proj (deref i)) (op "invoke" proj (deref j))))
                        do (op "--" j))
                      ("ranges::iter_swap" i j)
                      ("ranges::reverse" after end)
                      (ret (make ("next_permutation_result" I) end t))))
                  (when (op "==" i first)
                    ("ranges::reverse" first end)
                    (ret (make ("next_permutation_result" I) end nil))))))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("next_permutation_result" ("borrowed_iterator_t" R))
          (:template ((:type R :is "bidirectional_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::next_permutation" ("ranges::begin" r) ("ranges::end" r) comp proj))))
      (:object "prev_permutation" (:clause "[alg.permutation.generators]")
        (:call ((first I) (last S) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("prev_permutation_result" I)
          (:template ((:type I :is "bidirectional_iterator") (:type S :is ("sentinel_for" I))
                  (:type Comp :default "ranges::less") (:type Proj :default "identity")) :constexpr t :requires
           ("sortable" I Comp Proj))
          (let ((end ("ranges::next" first last)))
            (declare (type I end))
            (when (op "==" first last) (ret (make ("prev_permutation_result" I) end nil)))
            (let ((i first))
              (declare (type I i))
              (op "++" i)
              (when (op "==" i last) (ret (make ("prev_permutation_result" I) end nil)))
              (op "=" i end)
              (op "--" i)
              (loop while t do
                (let ((after i))
                  (declare (type I after))
                  (op "--" i)
                  (when (op "invoke" comp (op "invoke" proj (deref after)) (op "invoke" proj (deref i)))
                    (let ((j end))
                      (declare (type I j))
                      (op "--" j)
                      (loop while (not (op "invoke" comp (op "invoke" proj (deref j)) (op "invoke" proj (deref i))))
                        do (op "--" j))
                      ("ranges::iter_swap" i j)
                      ("ranges::reverse" after end)
                      (ret (make ("prev_permutation_result" I) end t))))
                  (when (op "==" i first)
                    ("ranges::reverse" first end)
                    (ret (make ("prev_permutation_result" I) end nil))))))))
        (:call ((r (:rref R)) (comp Comp :default (make Comp)) (proj Proj :default (make Proj)))
          ("prev_permutation_result" ("borrowed_iterator_t" R))
          (:template ((:type R :is "bidirectional_range") (:type Comp :default "ranges::less")
                  (:type Proj :default "identity")) :constexpr t :requires ("sortable" ("iterator_t" R) Comp Proj))
          (ret ("ranges::prev_permutation" ("ranges::begin" r) ("ranges::end" r) comp proj)))))))
