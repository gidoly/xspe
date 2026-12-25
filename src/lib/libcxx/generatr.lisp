;;;; generatr.lisp - <generator>: the coroutine generator; what suspends and resumes is the compiler's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Checked against [N4950] ranges.tex, all of [coro.generator]: the synopsis, the class, its members, the
;;;; promise type and the iterator. std::ranges::elements_of is <ranges>' (ranges.lisp).
;;;; Not written, because the form has no coroutine (no co_yield, no awaiter type): final_suspend, the three
;;;; yield_value that answer an awaiter. unhandled_exception, operator* and ++ of the iterator need the stack of the
;;;; generator from inside the coroutine, which the draft gives no member for. The allocation functions of the
;;;; promise are declared and not written.

(in-package :libcxx)

(defcxx "generator" (:clause "[coro.generator]"
                     :uses ("type_traits" "concepts" "utility" "iterator" "ranges" "coroutine" "memory" "stack"
                            "exception" "cstddef" "memory_resource"))
  (:namespace "std"
    (:class "generator" (:clause "[coro.generator.class]"
                         :template ((:type Ref) (:type V :default :void) (:type Allocator :default :void))
                         :bases ((:public ("ranges::view_interface" ("generator" Ref V Allocator)))) :mandates (and (or ("is_void_v" Allocator) ("is_pointer_v" (:dep ("allocator_traits" Allocator) "pointer"))) ("is_object_v" "value") (not ("is_const_v" "value")) (not ("is_volatile_v" "value")) (or ("is_reference_v" "reference") (and ("is_object_v" "reference") (not ("is_const_v" "reference")) (not ("is_volatile_v" "reference")) ("copy_constructible" "reference"))) ("common_reference_with" (:rref "reference") (:ref "value")) ("common_reference_with" (:rref "reference") (:rref ("conditional_t" ("is_reference_v" "reference") (:rref ("remove_reference_t" "reference")) "reference"))) ("common_reference_with" (:rref ("conditional_t" ("is_reference_v" "reference") (:rref ("remove_reference_t" "reference")) "reference")) (:ref (:const "value")))))
      (:private
       (:alias "value" () ("conditional_t" ("is_void_v" V) ("remove_cvref_t" Ref) V))
       (:alias "reference" () ("conditional_t" ("is_void_v" V) (:rref Ref) Ref)))
      (:public
       (:alias "yielded" () ("conditional_t" ("is_reference_v" "reference") "reference" (:ref (:const "reference"))))
       (:class "promise_type" (:clause "[coro.generator.promise]")
         (:private
          (:field "value_" ("add_pointer_t" "yielded") :default (null-ptr))
          (:field "except_" "exception_ptr"))
         (:public
          (:method "get_return_object" () "generator" (:noexcept t)
            (ret (make "generator" (scall ("coroutine_handle" "promise_type") "from_promise" (deref this))
                       (tcall "make_unique" (("stack" ("coroutine_handle")))))))
          (:method "initial_suspend" () "suspend_always" (:const t :noexcept t) (ret (make "suspend_always")))
          (:method "final_suspend" () :auto (:noexcept t :refused "the form has no awaiter"))
          (:method "yield_value" ((val "yielded")) "suspend_always" (:noexcept t)
            (op "=" (@ "value_") ("std::addressof" val))
            (ret (make "suspend_always")))
          (:method "yield_value" ((lval (:ref (:const ("remove_reference_t" "yielded"))))) :auto
            (:requires (and ("is_rvalue_reference_v" "yielded")
                            ("constructible_from" ("remove_cvref_t" "yielded")
                                                  (:ref (:const ("remove_reference_t" "yielded")))))
             :refused "the awaiter that holds the copy"))
          (:method "yield_value" ((g ("ranges::elements_of" (:rref ("generator" R2 V2 Alloc2)) Unused))) :auto
            (:template ((:type R2) (:type V2) (:type Alloc2) (:type Unused)) :noexcept t
             :requires ("same_as" (:dep ("generator" R2 V2 Alloc2) "yielded") "yielded")
             :refused "the awaiter that runs the nested generator"))
          (:method "yield_value" ((r ("ranges::elements_of" R Alloc))) :auto
            (:template ((:type R :is "ranges::input_range") (:type Alloc))
             :requires ("convertible_to" ("ranges::range_reference_t" R) "yielded")
             :refused "a nested coroutine that yields each element"))
          (:method "await_transform" () :void (:deleted t))
          (:method "return_void" () :void (:const t :noexcept t) (progn))
          (:method "unhandled_exception" () :void
            (:refused "whether this is the only handle of the generator's stack, which the promise does not hold"))
          (:method "operator new" ((size :size)) (:ptr :void)
            (:static t :requires (or ("same_as" Allocator :void) ("default_initializable" Allocator))
             :refused "the frame and the copy of the allocator behind it"))
          (:method "operator new" ((size :size) (tag "allocator_arg_t") (alloc (:ref (:const Alloc)))
                                   (args (:pack (:ref (:const Args))))) (:ptr :void)
            (:static t :template ((:type Alloc) (:pack Args))
             :requires (or ("same_as" Allocator :void) ("convertible_to" (:ref (:const Alloc)) Allocator))
             :refused "the frame and the copy of the allocator behind it"))
          (:method "operator new" ((size :size) (self (:ref (:const This))) (tag "allocator_arg_t")
                                   (alloc (:ref (:const Alloc))) (args (:pack (:ref (:const Args))))) (:ptr :void)
            (:static t :template ((:type This) (:type Alloc) (:pack Args))
             :requires (or ("same_as" Allocator :void) ("convertible_to" (:ref (:const Alloc)) Allocator))
             :refused "the frame and the copy of the allocator behind it"))
          (:method "operator delete" ((pointer (:ptr :void)) (size :size)) :void
            (:static t :noexcept t :refused "the frame and the copy of the allocator behind it"))))
       (:class "iterator" (:clause "[coro.generator.iterator]")
         (:private
          (:field "coroutine_" ("coroutine_handle" "promise_type"))
          (:ctor ((coroutine ("coroutine_handle" "promise_type"))) (:explicit t :noexcept t)
            (:init ("coroutine_" coroutine))))
         (:public
          (:alias "value_type" () "value")
          (:alias "difference_type" () :ptrdiff)
          (:ctor ((other (:rref "iterator"))) (:noexcept t)
            (:init ("coroutine_" ("std::exchange" (field other "coroutine_")
                                                  (make ("coroutine_handle" "promise_type"))))))
          (:method "operator=" ((other (:rref "iterator"))) (:ref "iterator") (:noexcept t)
            (op "=" (@ "coroutine_") ("std::exchange" (field other "coroutine_")
                                                      (make ("coroutine_handle" "promise_type"))))
            (ret (deref this)))
          (:method "operator*" () "reference"
            (:const t :noexcept ("is_nothrow_copy_constructible_v" "reference")
             :refused "the value of the innermost coroutine, on a stack that the iterator does not hold"))
          (:method "operator++" () (:ref "iterator")
            (:refused "resumes the innermost coroutine, on a stack that the iterator does not hold"))
          (:method "operator++" ((post :int)) :void () (op "++" (deref this)))
          (:friend
           (:function "operator==" ((i (:ref (:const "iterator"))) (s "default_sentinel_t")) :bool ()
             (ret (mcall (field i "coroutine_") "done")))))))
      (:public
       (:ctor ((other (:ref (:const "generator")))) (:deleted t))
       (:ctor ((other (:rref "generator"))) (:noexcept t)
         (:init ("coroutine_" ("std::exchange" (field other "coroutine_")
                                               (make ("coroutine_handle" "promise_type"))))
                ("active_" ("std::exchange" (field other "active_") (null-ptr)))))
       (:dtor ()
         (when (mcall (@ "coroutine_") "operator bool") (mcall (@ "coroutine_") "destroy")))
       (:method "operator=" ((other "generator")) (:ref "generator") (:noexcept t)
         (adl "swap" (:using "std::swap") (@ "coroutine_") (field other "coroutine_"))
         (adl "swap" (:using "std::swap") (@ "active_") (field other "active_"))
         (ret (deref this)))
       (:method "begin" () "iterator" ()
         (mcall (deref (@ "active_")) "push" (@ "coroutine_"))
         (mcall (@ "coroutine_") "resume")
         (ret (make "iterator" (@ "coroutine_"))))
       (:method "end" () "default_sentinel_t" (:const t :noexcept t) (ret "default_sentinel")))
      (:private
       (:field "coroutine_" ("coroutine_handle" "promise_type") :default (null-ptr))
       (:field "active_" ("unique_ptr" ("stack" ("coroutine_handle"))))
       (:ctor ((coroutine ("coroutine_handle" "promise_type"))
               (active ("unique_ptr" ("stack" ("coroutine_handle")))))
         (:explicit t)
         (:init ("coroutine_" coroutine) ("active_" ("std::move" active))))))

    (:namespace "pmr"
      (:alias "generator" (:clause "[generator.syn]" :template ((:type Ref) (:type V :default :void)))
        ("std::generator" Ref V ("std::pmr::polymorphic_allocator"))))))
