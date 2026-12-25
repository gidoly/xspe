# src/lib/libcxx - the C++23 library, declared once

Package `LIBCXX` (uses `CL`, `CORE`, `LIBC`). One `defcxx` form for each header says what [N4950] declares and
what each function does. It is the C++ half of [libc/README.md](../libc/README.md), and the same rules hold: a
declaration names no ISA, host, word size, byte order or representation and has no variant for a target. A limit
comes from the ABI, a policy from a choice. libstdc++, libc++ and MSVC's library are other libraries with their own
layouts: they belong to `src/os`, not here.

The forms are constants. A compiler that is built with these files reads them when it is built; it reads no file
when it runs. Nothing compiles them yet (no C++ front end exists): the checker (`check.lisp`) is what holds them
together. It is not a type checker. A declaration that passes it can still be wrong C++.

| File | Contents |
|---|---|
| `form.lisp` | `defcxx`, the fundamental types, attributes, operators, intrinsics and standard headers |
| `clauses.lisp` | the stable clause names of [N4950] |
| `check.lisp` | `(cxx-check)`: the refusals as strings, and the number of names still promised; `(cxx-count)` |
| `choices.lisp` | the choices of xcc's library (`libc-choose`, names `:cxx-...`) |
| `files.cmake` | `XSPE_LIBCXX`, the files in load order, one line for each group |
| `typetrt concepts except new initlist cstddef cstdint climits cfloat limits version stdfloat compare corout typeinfo srcloc ratio` | group 1: language support and meta |
| `tuple utility memory optional bit variant any expected function memres scopedal typeidx syserr charconv` | group 2: utilities and memory |
| `iterator ranges algorith numeric execpol generatr numbers cmath complex random valarray` | group 3: iterators, ranges, algorithms, numerics |
| `array vector deque list fwdlist map set umap uset flatmap flatset stack queue bitset span mdspan strview string format cstring cctype cwchar cwctype cuchar cstdlib` | group 4: containers and text |
| `thread mutex shrmutex condvar future semaphor latch barrier stoptokn atomic chrono` | group 5: threads and time |
| `iosfwd ios streambf istream ostream iostream iomanip sstream fstream spanstrm syncstrm strstrm filesys locale codecvt regex print stacktrc` | group 5: streams and text of the system |
| `cstdio clocale ctime cinttype cassert cerrno cfenv csetjmp csignal cstdarg` | group 5: the C headers that are left |

Every header of [headers] has a file, and each is partial. A declaration that the draft makes can still be missing,
and many functions have `:refused` and its reason in place of a body: the system, the atomics, the ABI or the form
cannot say them yet. `lib_libcxx` counts the declarations and the refusals. A file's header comment says what was
checked against the text of [N4950] and what was not; a file that says nothing was not checked.

Test: `lib_libcxx` (`tests/lib/libcxx.lisp`) checks the headers and the planted faults. It has not run under ECL.

## The form

```lisp
(defcxx "header" (:clause "[stable.name]" :uses ("header" ...))
  (:namespace "std" declaration...)      ; one name a form; nest for std::ranges
  declaration...)                        ; the global namespace (operator new)
```

A name of the library is a string; a template parameter, parameter or variable is a symbol. `:uses` is what the
header can name, itself included, through the headers it uses.

| Declaration | Shape |
|---|---|
| function | `(:function name params result attributes body...)` |
| class | `(:class name attributes member...)`; `:key` `:struct`, `:class` or `:union` |
| concept | `(:concept name attributes constraint)` |
| variable | `(:variable name type attributes value)` |
| alias | `(:alias name attributes type)` |
| enumeration | `(:enum name attributes enumerator...)`; an enumerator is `"name"` or `("name" value)` |
| deduction guide | `(:guide class params result attributes)` |
| macro | `(:macro name params attributes body...)`, outside every namespace; `params` is `:constant` or names |
| function object (customisation point, algorithm object, adaptor) | `(:object name attributes (:call params result attributes body...)...)` |
| a libc function in `std` | `(:using-c name attributes)`; libc must declare it |
| a promise of another header | `(:needs kind name (:header h :arity n :clause c))` |

Class members: `(:field name type [:default e])`, `(:ctor params attributes body...)`, `(:dtor attributes
body...)`, `(:method name params result attributes body...)`, `(:friend declaration)`, any declaration above, and
the groups `(:public member...)`, `(:private ...)`, `(:protected ...)`. An operator's name is `"operator="`,
`"operator bool"`. Bases: `:bases ((:public type) ...)`.

`params` are `((name type [:default e]) ...)`, which `:ellipsis` can end; a pack is `(args (:pack (:rref Args)))`. The reader folds case, so
`args` and `Args` are one symbol; types and values are looked up apart. A variable cannot have the name of a value
parameter: in a template over `N`, an `n` would be that `N`.

Attributes: `:clause` (each entity of a namespace has one; a member can take its class's), `:template`,
`:requires`, `:mandates` (a constant expression that the
program is ill-formed without, a static assertion: it takes no part in overload resolution), `:constexpr`, `:consteval`, `:noexcept` (`t` or a constant expression), `:explicit` (the same),
`:throws` (the types that the body throws itself), `:nodiscard`, `:noreturn`, `:static`, `:const`, `:volatile` (`t`, or `:both` for a member declared
without and with it), `:ref` (`:lvalue`,
`:rvalue`), `:virtual`, `:override`, `:inline`, `:specializes` (the arguments of a partial or full
specialisation), `:adaptor` (usable with `|`). A function has a body or exactly one of `:defaulted`, `:deleted`,
`:pure`, `:unevaluated` (never defined: `declval`), `:intrinsic name`, `:refused "reason"`. Use `:refused` for what
the form or the drafting cannot say yet, and name the reason. A concept, alias or guide can be `:refused` and have
no definition. Two specialisations differ by their arguments, parameters or `:requires`.

Template parameters: `(:type T [:is concept] [:default type])`, `(:pack Ts)`, `(:value N type [:default e])`,
`(:value-pack Is type)`, `(:template-template TT parameters)`. `:is "c"` or `:is ("c" type...)` is a type constraint.

Types: a keyword (`:void :bool :char :int :size :ptrdiff :auto :decltype-auto` and the rest of
`*cxx-fundamental*`), a parameter, `"name"`, `("template" argument...)`, `(:const x)`, `(:volatile x)`,
`(:ptr x)`, `(:member-ptr class x)`, `(:ref x)`, `(:rref x)`, `(:array x [n])`, `(:fn result argument...)`, `(:pack x)`,
`(:dep x "name" [argument...])` for `typename X::name` of a dependent `X`, `(:decltype e)`,
`(TT argument...)` of a template template parameter.

## Bodies and constraints

One language, in the static subset: no conses, closures, `flet` or strings as values.

* libc's words (`uc set-uc to-uc p+ p- p= null-ptr nullp allocate ret`, its `lc-` functions), and `let`, `let*`
  (each variable with a `declare`d type), `setq` (a local), `(loop while test do ...)`, `when unless if cond and or
  not progn`, `+ - * truncate rem < <= > >= = /=` on built-in types.
* `(op "==" a b)` for an operator that overload resolution finds, assignment to anything but a local included
  (`(op "=" (@ "size_") n)`); `(op "invoke" f a)`; `(fold "&&" e)`.
* `(adl "name" (option...) argument...)` is an unqualified call that argument-dependent lookup resolves; the name
  need not be declared. Every other call is qualified, as [contents] asks. The options say what else is a
  candidate. Use the form that the clause names:

  | The draft says | Write |
  |---|---|
  | found "by argument-dependent lookup only" (`ranges::begin`, `iter_move`, `strong_order`, `make_error_code`) | `(adl "begin" () r)` |
  | swappable values: `using std::swap; swap(a, b)` ([swappable.requirements]) | `(adl "swap" (:using "std::swap") a b)` |
  | "a context that includes the declaration `... = delete`" (`ranges::swap`, `ranges::iter_swap`) | `(adl "swap" (:template ((:type X)) :deleted ((:ref X) (:ref X))) a b)` |

  A customisation point tries its steps in the draft's order: each `:call` says in `:requires` that the earlier
  ones do not apply (`ranges::swap` in `concepts.lisp`). A function that only ADL finds is a `(:friend ...)`.
* `("name" argument...)` calls a function or an object, or applies a concept or variable template to types.
  `(tcall "name" (targument...) argument...)` gives template arguments.
* `this`, `(deref p)`, `(addr x)`, `(@ "member")` of `*this`, `(field object "name")`, `(mcall object "name"
  argument...)`, `(mtcall object "name" (targument...) argument...)` of a member template, `(call f argument...)`.
* `(make type argument...)`, `(cast type x)`, `(bit-cast type x)`, `(new-at p type argument...)`, `(destroy! p)`,
  `(allocate-aligned n a)`, `(deallocate p)`, `(expand pattern)`.
* `(throw x)`, `(rethrow)`, `(on-unwind body cleanup...)`: the cleanup runs when the body leaves by an exception,
  which goes on.
* `(try body (:catch (name type) form...)... (:catch :all form...))` handles an exception; the body is one form.
  `(terminate-on-throw form...)` calls `std::terminate` when an exception leaves the forms ([algorithms.parallel]).
* `(static type "name")` is a static data member and `(scall type "name" argument...)` a call of a static member
  function, of a dependent type too. Do not construct an object to reach a static member.
* `(draft n)` is a number over 255 that the clause states itself. A limit of the target still comes from the ABI.
  `(decimal "3.25" type)` is a floating literal and `(character "a" type)` a character literal.
* `(dynamic-cast type x)`, `(const-cast type x)`, `(reinterpret-cast type x)`, `(typeid x)`, `(unreachable)`, `(sizeof-pack Ts)` of a pack, `(pack-element i Pack)` for element I
  of a value pack.
* `(if-constexpr c a b)`, `(constant-evaluated-p)`, `(noexcept-p e)`, `(requires params (:expr e [:returns
  concept])... (:type t)... (:nested e)...)`, `(sizeof t)`, `(alignof t)`, `(max-of t)`, `(min-of t)`,
  `(sizeof-pack args)`, `(choice :name)`, `(intrinsic :name argument...)`, `(text "...")`.
* A constructor's initialisers are a first form `(:init (member argument...) (:base type argument...)
  ("(delegate)" argument...))`.

The checker refuses: an unknown kind, attribute, type, name, operator, variable, member of `this` or of `@`, libc
function, choice or intrinsic; a name that the header does not use; a wrong number of template arguments; a missing
or ill-formed clause, or one whose name is not in `clauses.lisp`; a duplicate (an overload set differs by parameters, template, constraint or qualifiers); no
definition and no reason, or both; `noexcept` with a `throw` of its own; a `throw` that `:throws` does not list; a
number over 255 outside `draft`; a promise that its definition does not keep. It cannot check `(field object ...)`, `(mcall
object ...)` on another object, `(:dep ...)` or an overload's choice.

`:mandates` states the draft's Mandates. Left out, because no expression here says them: properties that only
a compiler knows (an implicit-lifetime type), a choice over every element of a pack by index (`visit`,
`operator==` of tuple with a tuple-like), an unnamed type pack (`tuple_cat`), "not odr-used" (`declval`),
"a unique best expression" (`clock_cast`), the size of a multidimensional index space (the mdspan layouts),
what an alias or a type trait with no class here would carry (`make_integer_sequence`, `aligned_storage`), and
`piecewise_linear_distribution`'s iterator constructor, whose clause names a parameter it does not have.
"Convertible to an integral type" is read as unary `+` giving one.

## Drafting in parallel

Five groups, each after the ones above it. A group writes its own headers, one file each (8 characters), adds them
to its line of `files.cmake` and accepts its own lines of `tests/golden/lib_libcxx.out`. It names what a header
of any group owes with `:needs` (and the header in `:uses` once a file declares it), so no group waits. A name is
declared in one header; extend the partial files that are in your group, and do not redeclare another group's.

| Group | Headers | May assume |
|---|---|---|
| 1. language support, meta | `cstddef cstdint climits cfloat limits version stdfloat initializer_list compare coroutine new typeinfo source_location exception stdexcept concepts type_traits ratio` | libc's words and the intrinsics only. An intrinsic that is missing is added to `*cxx-intrinsics*`, with its reason |
| 2. utilities, memory | `utility tuple variant optional any expected bit functional memory memory_resource scoped_allocator typeindex system_error charconv` | group 1. Promises `std::string` (group 4) and the iterator forms (group 3) |
| 3. iterators, ranges, algorithms, numerics | `iterator ranges algorithm numeric execution generator numbers cmath complex random valarray` | groups 1 and 2: `forward`, `move`, `pair`, `tuple`, `optional`, `addressof`, `construct_at`, function objects |
| 4. containers, text | `array vector deque list forward_list map set unordered_map unordered_set flat_map flat_set stack queue bitset span mdspan string_view string format cstring cctype cwchar cwctype cuchar cstdlib` | groups 1 to 3: the allocator, the iterator and range concepts, the algorithms |
| 5. system, streams | `chrono atomic thread mutex shared_mutex condition_variable future semaphore latch barrier stop_token iosfwd ios streambuf istream ostream iostream iomanip fstream sstream spanstream syncstream strstream filesystem locale codecvt regex print stacktrace cstdio clocale ctime cinttypes cassert cerrno cfenv csetjmp csignal cstdarg` | groups 1 to 4 |

A `<c...>` header takes each function from libc with `:using-c`. libc declares only `<string.h>` now: a function it
lacks is added to `src/lib/libc`, not written here.
