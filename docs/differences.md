# What Differs from the Book

[_Let Over Lambda_][BOOK] explains the operators this library takes from it,
and the whole book is free to read online, as [HTML][TOC] and as a
[PDF][PDF]. The operators that came later, such as `if-match` and `defun!`,
are covered under [Names Added Since the Book](#names-added-since-the-book)
and in the [API reference](api-reference.md).
This page covers only where the library differs from the code in the book,
so that the book's explanations and examples can be used with it.

Two versions of Doug Hoyte's code are compared here:

- **The book's code:** [`lol-orig.lisp`][ORIG], the code printed in the
  book, from the book's site.
- **The production code:** his later version of the same code, with bug
  fixes and additions, which he shipped as `bundled/lol.lisp` in
  [Antiweb](https://github.com/hoytech/antiweb). The book's site links to
  this repository as the production code, and it was imported here in 2013.

Each difference below says which of the two it is measured against, and
where it came from. The [changelog](https://github.com/thephoeron/let-over-lambda/blob/master/CHANGELOG.md)
lists each fault fixed in version 1.2.0 in more detail.

| Section | Covers |
|---|---|
| [The Named Readtable](#the-named-readtable) | `lol:lol-syntax` in place of changes to the global readtable |
| [Behaviour That Changed](#behaviour-that-changed) | What works differently from the book's code |
| [Faults Fixed](#faults-fixed) | Where the book's code misbehaved and the library doesn't |
| [Names Added Since the Book](#names-added-since-the-book) | Exports the book doesn't define |
| [What the Library Leaves Out](#what-the-library-leaves-out) | The parts of the book's code that aren't here |
| [LispWorks 8.1.2](#lispworks-812) | A compiler fault that affects `dlambda` |

The examples run in order in the package `lol-user` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

## The Named Readtable

**Against both versions; since 2014.** Loading the book's code installs its
read macros, `#"`, `#>`, `#~`, <code>#`</code> and `#f`, in whatever readtable is
current at the time. The library changes no readtable when it loads.
Instead, it defines a named readtable with the
[named-readtables](https://github.com/melisgl/named-readtables) library,
which holds the standard syntax and the five read macros. Select it in each
file that uses them:

```lisp
(named-readtables:in-readtable lol:lol-syntax)
```

The readtable has two names, `lol:lol-syntax` and `:lol-syntax`; version
1.1.0 gave it only the keyword, and 1.2.0 restored the symbol.

**Since 2023.** The readtable's backquote is
[fare-quasiquote](https://github.com/fare/fare-quasiquote)'s, not the
Lisp's own. A Lisp's backquote may read into forms that hide the symbols
after a comma, and `defmacro/g!`, `defmacro!` and `defun!` must find the
`g!` symbols there. With fare-quasiquote, a backquoted template reads the
same on every Lisp. On SBCL, `flatten` also looks inside SBCL's own comma
objects (since 2014), for code read without this readtable.

The read-macro functions themselves are exported, under the names the
book's code gives them: `|#"-reader|`, `|#~-reader|` and
<code>|#`-reader|</code>. The book's `#f` read macro is an anonymous
function; the library names it `|#f-reader|`. The `#>` reader is in the
readtable but its function isn't exported.

## Behaviour That Changed

**`#~m` returns strings, not positions.** *Against both versions; since
2015.* In the book, `#~m/regex/` reads as a function that calls
`cl-ppcre:scan`, which returns the positions of a match. In the library it
calls `cl-ppcre:scan-to-strings` instead, which returns the matched text
and a vector of the captured groups:

```lisp
(funcall #~m/b(.)/ "abc")
;; => "bc", #("c")
```

`if-match` is built on these two values.

**`#~m` takes modifiers.** *Against the book's code; from the production
code.* Letters right after the closing delimiter are
[CL-PPCRE](https://edicl.github.io/cl-ppcre/) modifiers, such as `i` for a
match that ignores case:

```lisp
(funcall #~m/B/i "abc")
;; => "b", #()
```

**`#"` nests.** *Against the book's code; from the production code.* In the
book, `#"` reads a string that ends at the first `"#`. In the library, a
`#"` inside the string opens a nested one, which a later `"#` closes, and
both stay in the text:

```lisp
#"a #"b"# c"#
;; => "a #\"b\"# c"
```

**`defmacro/g!` and `defmacro!` take docstrings and declarations.** *Against
the book's code; since 2015.* A docstring and `declare` forms at the start
of the body stay where `defmacro` expects them:

```lisp
(defmacro! twice (o!x)
  "A list of X twice, X evaluated once."
  `(list ,g!x ,g!x))
;; => TWICE
(documentation 'twice 'function)
;; => "A list of X twice, X evaluated once."
```

**`o!` parameters can be anywhere in the lambda list.** *Against the book's
code; since 2015.* The book's `defmacro!` finds `o!` parameters only at the
top level of the lambda list. The library's finds them in destructuring
patterns too:

```lisp
(defmacro! pair-of ((o!a o!b))
  `(list ,g!a ,g!b ,g!a))
;; => PAIR-OF
(let ((n 0))
  (pair-of ((incf n) (incf n))))
;; => (1 2 1)
```

**`with-pandoric` is a plain macro.** *Against the book's code; from the
production code.* The book defines it with `defmacro!`; the production code
writes out the same expansion with `defmacro` and its own gensym. It
evaluates its box once, as the book's does.

## Faults Fixed

*Against the book's code, which has each fault; version 1.2.0.* Each fix
keeps what the book's code returns for every call that worked before.

- **`fformat`:** the book's compiler macro called a `formatter` function
  with the destination as its stream, so a compiled call with destination
  `t`, a string, or a variable that is `nil` at run time didn't do what
  `format` does. A compiled call now does.
- **`fact` and `choose`:** the book's `fact` never returns for an argument
  that isn't a non-negative integer, nor `choose` when R is greater than N.
  Both now signal a `type-error`:

  ```lisp
  (fact 5)
  ;; => 120
  (fact -1)
  ;; signals type-error
  (choose 3 4)
  ;; signals type-error
  ```

- **`defmacro/g!`:** a macro body that only quoted a `g!` symbol, or used
  it as a function name, drew an unused-variable warning. The gensyms are
  now declared ignorable.
- **`#>`:** in a file with CR LF line endings, the terminator kept the CR
  and reading went on to the end of the file. The CR is now dropped.
- **`nlet-tail`:** it bound a loop variable it never used. It no longer
  does.
- **`sortf`:** its template used `#1=` labels, which stopped the source
  loading on CLISP. The expansion is the same as the book's.

*Against the production code, which has each fault; version 1.2.0.*

- **`#~m` and `#~s`** signalled end of file when the text ended right after
  the expression, while looking for modifiers.
- **`prune-if-match-bodies-from-sub-lexical-scope`** kept the bodies of
  nested `if-match` and `when-match` forms and dropped their match forms;
  it now does the reverse
  ([issue 3](https://github.com/thephoeron/let-over-lambda/issues/3)).

## Names Added Since the Book

These exports aren't in the book's code. Each has an entry in the
[API reference](api-reference.md).

- **From the production code:** `if-match` and `when-match` (rewritten in
  2015 to bind `$1`, `$2` and so on as symbol macros), `dollar-symbol-p`, and
  `prune-if-match-bodies-from-sub-lexical-scope`, which the 2015 rewrite no
  longer calls.
- **Since 2015:** `defun!`, a `defun` that binds `g!` symbols to gensyms on
  each call, for functions that build code; and the anaphors `it`, `this`
  and `self`, exported so that code in other packages can refer to them.
- **Since 2014:** the readtable `lol-syntax`, and the name `|#f-reader|`.

## What the Library Leaves Out

The library holds the general-purpose operators of the book's code, the
56 names the [API reference](api-reference.md) lists. The book's code
defines many more, mostly in chapters 2 to 8: examples, benchmarks and
drafts the book builds on, and operators such as `nlet`, `nif`,
`defunits`, `sublet`, `with-fast-stack`, the cons pools and the Forth
system of chapter 8. Load them from [`lol-orig.lisp`][ORIG] if you need
them. The production code also adds `deflex` and `lmakunbound`, which the
library doesn't have.

## LispWorks 8.1.2

LispWorks 8.1.2's compiler binds a `&rest` variable to the first argument
alone when a `lambda` form wrapped in a `let` is called where it is
written: compiled there, `(funcall (let () (lambda (&rest args) args)) :b 2)`
returns `:B`, not `(:B 2)`. `dlambda` expands to such a form, so a compiled
`(funcall (dlambda ...) key argument)` gets the wrong arguments on that
version. Evaluated code is right, and so is a call that doesn't sit where
the form is written. Keep the closure in a global variable, or call it
through a function declared `notinline`:

```lisp
(defparameter *counter*
  (let ((count 0))
    (dlambda (:inc () (incf count))
             (:reset () (setf count 0)))))
;; => *COUNTER*
(funcall *counter* :inc)
;; => 1
```

The library's test suite passes on LispWorks 8.1.2 with this workaround in
its one test that called a `dlambda` in place.

---

Copyright &copy; 2008&ndash;2026, the [LET-OVER-LAMBDA Authors](https://github.com/thephoeron/let-over-lambda#authors-and-contributors). Released under the BSD License (BSD Simplified).

Back to the [LET-OVER-LAMBDA User Manual](index.md)

[BOOK]: https://letoverlambda.com/
[TOC]: https://letoverlambda.com/index.cl/toc
[PDF]: https://letoverlambda.com/lol.pdf
[ORIG]: https://letoverlambda.com/lol-orig.lisp
