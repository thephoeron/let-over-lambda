# LET-OVER-LAMBDA

[![CI](https://github.com/thephoeron/let-over-lambda/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/let-over-lambda/actions/workflows/ci.yml)
[![Quicklisp](https://quickdocs.org/badge/let-over-lambda.svg)](https://quickdocs.org/let-over-lambda)
[![BSD Simplified License](https://img.shields.io/badge/license-BSD%20Simplified-blue.svg)](./LICENSE)
[![Join the chat at https://gitter.im/thephoeron/let-over-lambda](https://badges.gitter.im/Join%20Chat.svg)](https://gitter.im/thephoeron/let-over-lambda?utm_source=badge&utm_medium=badge&utm_campaign=pr-badge&utm_content=badge)

Doug Hoyte's "Production" version of macros from Let Over Lambda, including community updates; available from Quicklisp.

Read more about the book and code at: http://letoverlambda.com

Doug Hoyte has made the whole book free to read online, as [HTML](https://letoverlambda.com/index.cl/toc) and as a [PDF](https://letoverlambda.com/lol.pdf).

## Installing

LET-OVER-LAMBDA is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "let-over-lambda")
```

To use it in a system of your own, add `"let-over-lambda"` to the system's `:depends-on`, and `"named-readtables"` too if your files use its reader syntax (see [The reader syntax](#the-reader-syntax)).

Quicklisp's dist of 2026-12-26 ships version 1.1.0 (its archive of 2023-10-21). Version 1.2.0 fixes the readtable name the next section uses and restores `fact`, `choose` and the `if-match` pruner, among other things (see the [changelog](CHANGELOG.md)). Until a Quicklisp dist has 1.2.0, clone this repository into `~/quicklisp/local-projects/`, and the same form loads your copy instead.

## Usage

The examples run in a package that uses LET-OVER-LAMBDA, whose nickname is `LOL`:

```lisp
(defpackage #:lol-user
  (:use #:cl #:let-over-lambda))
(in-package #:lol-user)
(named-readtables:in-readtable lol:lol-syntax)
```

**Lists.** `flatten` gives the atoms of a tree, and `group` splits a list into sublists:

```lisp
(flatten '((A . B) (C . D) (E . (F G H (I . J) . K))))
;; => (A B C D E F G H I J K)
(group '(1 2 3 4 5) 2)
;; => ((1 2) (3 4) (5))
```

**Macros without capture.** In a macro defined with `defmacro!`, each `g!` symbol is a fresh gensym, and the argument of each `o!` parameter is evaluated once, its value bound to the matching `g!` symbol:

```lisp
(defmacro! square (o!x)
  `(* ,g!x ,g!x))

(let ((x 3))
  (list (square (incf x)) x))
;; => (16 4)
```

`defmacro/g!` gives the gensyms alone, and `defun!` gives them to a function that builds code.

**Closures.** `dlambda` dispatches on a keyword, `alambda` lets a function call itself as `self`, and `aif` binds the value of its test to `it`:

```lisp
(defparameter *counter*
  (let ((count 0))
    (dlambda (:inc () (incf count))
             (:reset () (setf count 0)))))
(funcall *counter* :inc)   ; => 1
(funcall *counter* :inc)   ; => 2

(funcall (alambda (n) (if (< n 2) 1 (* n (self (1- n))))) 5)
;; => 120
(aif (position #\a "banana") (list :found it) :none)
;; => (:FOUND 1)
```

On LispWorks 8.1.2, compiled code that calls a `dlambda` form where it is written, as in `(funcall (dlambda (:a () 1)) :b 2)`, passes the wrong arguments. The compiler binds a `&rest` variable to the first argument alone when a `lambda` form wrapped in a `let` is called in place, and `dlambda` expands to one: compiled, `(funcall (let () (lambda (&rest args) args)) :b 2)` returns `:B` there, not `(:B 2)`. Evaluated code is right, and so is a call that doesn't sit where the form is written. To stay clear of it, keep the closure in a global variable, as `*counter*` does above, or pass it to a function declared `notinline` that calls it.

**Pandoric closures.** A closure made with `pandoriclet` lets `get-pandoric` read and set its variables from outside:

```lisp
(defparameter *acc*
  (pandoriclet ((total 0))
    (lambda (n) (incf total n))))
(funcall *acc* 10)                       ; => 10
(get-pandoric *acc* 'total)              ; => 10
(setf (get-pandoric *acc* 'total) 100)   ; => 100
(funcall *acc* 1)                        ; => 101
```

**Loops in constant stack.** `nlet-tail` is a named `let` whose name may only be called in tail position:

```lisp
(nlet-tail sum ((i 0) (acc 0))
  (if (> i 100) acc (sum (1+ i) (+ acc i))))
;; => 5050
```

### The reader syntax

LET-OVER-LAMBDA uses the [named-readtables](https://github.com/melisgl/named-readtables) library instead of changing the global readtable. To use its reader macros in a file, add `"named-readtables"` to your system's dependencies and put this line after the file's `in-package`:

```lisp
(named-readtables:in-readtable lol:lol-syntax)
```

The readtable is also named `:lol-syntax`, the name version 1.1.0 gave it; both names select the same syntax. Its backquote is [fare-quasiquote](https://github.com/fare/fare-quasiquote)'s, which reads the same on every Lisp, so `defmacro!` and its relatives can find the `g!` symbols in their templates. Its reader macros:

```lisp
(funcall #~s/a/o/ "banana")
;; => "bonono", T
(if-match (#~m/(\w+)@(\w+)/ "mail to ada@example")
  (list $1 $2)
  :no-match)
;; => ("ada" "example")
(mapcar #`(,a1 . ,(* a1 a1)) '(1 2 3))
;; => ((1 . 1) (2 . 4) (3 . 9))
'(lambda (x) #f (* x x))
;; => (LAMBDA (X) (DECLARE (OPTIMIZE (SPEED 3) (SAFETY 0))) (* X X))
#"He said "hi" and left."#
;; => "He said \"hi\" and left."
```

`#~m` reads a function that matches a regular expression and `#~s` one that replaces it, both through [CL-PPCRE](https://edicl.github.io/cl-ppcre/). `if-match` binds `$1`, `$2` and so on to the captures. <code>#`</code> reads a lambda of `a1` to `aN` that fills in a backquote template, `#f` reads a declaration for speed, and `#"`…`"#` reads a string with no escape characters. `#>` reads a here-document: the rest of its line names a terminator, and the string runs from the next line to that terminator.

## Tests

The tests use [cl-falsify](https://github.com/thephoeron/cl-falsify), which is in Quicklisp:

```lisp
(asdf:test-system "let-over-lambda")
```

They check every exported operator against known answers (including each check of the 1.1.0 Prove suite), test claims about them on drawn inputs, and test misuse. Each test states a claim that a run could show to be false, and a pass corroborates the claim, never proves it. The tests read the same whether a checkout has LF or CR LF line endings.

GitHub Actions runs them on Linux for every push and pull request that changes Lisp source, a system definition or the CI, on the most recent binary release of each implementation below. Only SBCL decides whether a run passes; the others show their own results. The SBCL job also loads the Quicklisp systems that depend on LET-OVER-LAMBDA (flute, http2, illusion and perlre).

| Implementation | Version | Result |
|---|---|---|
| SBCL | 2.6.11 (sbcl.org binary) | passes |
| Clozure CL | 1.14 (GitHub release) | passes |
| ECL | 21.2.1 (Ubuntu 24.04 package) | passes |
| ABCL | 1.9.2 (abcl.org binary) | passes |
| Clasp | 3.0.1-432 (developers' nightly package) | passes |
| CLISP | 2.49.93+ (Ubuntu 24.04 package) | passes |
| CMUCL | 21f | not tested: named-readtables doesn't load on it ([issue 21](https://github.com/thephoeron/let-over-lambda/issues/21)) |
| LispWorks | 8.1.2 (64-bit Windows) | passes, run by hand on 2026-12-28, not in CI; see the note on `dlambda` under [Usage](#usage) |

## News

The changes in each version are in the [changelog](CHANGELOG.md).

## Authors and Contributors

- [Doug Hoyte](https://github.com/hoytech)
- ["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron)
- [Jorge Gajon](https://github.com/gajon)
- [André Miranda](https://github.com/EuAndreh/)

Release 1.2.0 was prepared by Claude (Anthropic's AI model): it reviewed the code against Doug Hoyte's code for the book and his production code, restored the three exported functions that had no definition, fixed the faults listed in the [changelog](CHANGELOG.md), and wrote the docstrings, the cl-falsify test suite, the CI and the sections of this README on installing, usage and tests. It was orchestrated by "the Phoeron" Colin J.E. Lupton, who maintains LET-OVER-LAMBDA.

## License

Copyright &copy; 2008&ndash;2026, the Authors. Released under the BSD License
(BSD Simplified). Please see [`LICENSE`](./LICENSE) for details.
