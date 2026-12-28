# LET-OVER-LAMBDA

[![CI](https://github.com/thephoeron/let-over-lambda/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/let-over-lambda/actions/workflows/ci.yml)
[![Quicklisp](https://quickdocs.org/badge/let-over-lambda.svg)](https://quickdocs.org/let-over-lambda)
[![BSD Simplified License](https://img.shields.io/badge/license-BSD%20Simplified-blue.svg)](./LICENSE)
[![Join the chat at https://gitter.im/thephoeron/let-over-lambda](https://badges.gitter.im/Join%20Chat.svg)](https://gitter.im/thephoeron/let-over-lambda?utm_source=badge&utm_medium=badge&utm_campaign=pr-badge&utm_content=badge)

Doug Hoyte's "Production" version of macros from Let Over Lambda, including community updates; available from Quicklisp.

> **The book is free to read online.** Doug Hoyte has made the whole of _Let Over Lambda_ free to read on [letoverlambda.com](https://letoverlambda.com/), as [HTML](https://letoverlambda.com/index.cl/toc) and as a [PDF](https://letoverlambda.com/lol.pdf). It explains the macros this library takes from it.

## Installing

LET-OVER-LAMBDA is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "let-over-lambda")
```

To use it in a system of your own, add `"let-over-lambda"` to the system's `:depends-on`, and `"named-readtables"` too if your files use its reader syntax (see [Usage](#usage)).

Quicklisp's dist of 2026-12-26 ships version 1.1.0 (its archive of 2023-10-21). Version 1.2.0 fixes the readtable name the next section uses and restores `fact`, `choose` and the `if-match` pruner, among other things (see the [changelog](CHANGELOG.md)). Until a Quicklisp dist has 1.2.0, clone this repository into `~/quicklisp/local-projects/`, and the same form loads your copy instead.

## Usage

The book explains the operators this library takes from it, and the user manual covers the rest. To use the library's read macros, select its readtable in each file that uses them, after `in-package`:

```lisp
(defpackage #:lol-user
  (:use #:cl #:let-over-lambda))
(in-package #:lol-user)
(named-readtables:in-readtable lol:lol-syntax)
```

The [LET-OVER-LAMBDA User Manual](https://thephoeron.github.io/let-over-lambda/) covers only what differs from the book, and has an [API reference](https://thephoeron.github.io/let-over-lambda/api-reference.html) with an entry for each of the 56 exported names, a tested example and a link to the section of the book that explains it, where there is one. Its sources are in [`docs/`](docs/index.md). The differences that matter most when following the book:

- **The readtable:** the library doesn't change the global readtable as the book's code does. Its read macros are in the named readtable `lol:lol-syntax`, also named `:lol-syntax`, whose backquote is [fare-quasiquote](https://github.com/fare/fare-quasiquote)'s.
- **`#~m` returns strings:** it calls `cl-ppcre:scan-to-strings`, not `cl-ppcre:scan`, so a match gives the matched text and the captured groups, which `if-match` binds to `$1`, `$2` and so on.
- **Additions:** `if-match`, `when-match`, `defun!`, `#~m` modifiers and nesting `#"` strings come from Doug Hoyte's production code or later contributors, not the book.
- **Faults fixed:** in `fformat`, `fact`, `choose`, `defmacro/g!`, `#>`, `nlet-tail` and `sortf`, among others; see [What Differs from the Book](https://thephoeron.github.io/let-over-lambda/differences.html) and the [changelog](CHANGELOG.md).

```lisp
(funcall #~m/b(.)/ "abc")
;; => "bc", #("c")
(if-match (#~m/(\w+)@(\w+)/ "mail to ada@example")
  (list $1 $2)
  :no-match)
;; => ("ada" "example")
```

On LispWorks 8.1.2, compiled code that calls a `dlambda` form where it is written, as in `(funcall (dlambda (:a () 1)) :b 2)`, passes the wrong arguments: the compiler binds a `&rest` variable to the first argument alone when a `lambda` form wrapped in a `let` is called in place, and `dlambda` expands to one. Keep the closure in a global variable, or call it through a function declared `notinline`; the [manual](https://thephoeron.github.io/let-over-lambda/differences.html#lispworks-812) has the details.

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

Release 1.2.0 was prepared by Claude (Anthropic's AI model): it reviewed the code against Doug Hoyte's code for the book and his production code, restored the three exported functions that had no definition, fixed the faults listed in the [changelog](CHANGELOG.md), and wrote the docstrings, the cl-falsify test suite, the CI, the user manual and the sections of this README on installing, usage and tests. It was orchestrated by "the Phoeron" Colin J.E. Lupton, who maintains LET-OVER-LAMBDA.

## License

Copyright &copy; 2008&ndash;2026, the Authors. Released under the BSD License
(BSD Simplified). Please see [`LICENSE`](./LICENSE) for details.
