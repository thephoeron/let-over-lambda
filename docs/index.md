# LET-OVER-LAMBDA User Manual

LET-OVER-LAMBDA is the code from Doug Hoyte's book
[_Let Over Lambda_][BOOK], packaged as a Common Lisp library: his
"production" version of the book's macros, with fixes and additions from
this repository's contributors since 2013.

> **The book is free to read online.** Doug Hoyte has made the whole of
> _Let Over Lambda_ available on its site, as [HTML][TOC] and as a
> [PDF][PDF]. The book explains the macros the library takes from it, and
> this manual doesn't repeat it: it covers how the library differs from the
> book's code, including the names added since, and gives a reference entry
> for each exported name, with a link to the section of the book that
> explains it where there is one.

| Page | Covers |
|---|---|
| [What Differs from the Book](differences.md) | The named readtable, behaviour that changed, faults fixed, names added since the book, what the library leaves out, and a LispWorks note |
| [API Reference](api-reference.md) | An entry for each of the 56 exported names, with a tested example and the book section that explains it |

## Installing

LET-OVER-LAMBDA is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "let-over-lambda")
```

Quicklisp's dist of 2026-12-26 ships version 1.1.0. This manual describes
version 1.2.0; until a Quicklisp dist has it, clone the
[repository](https://github.com/thephoeron/let-over-lambda) into
`~/quicklisp/local-projects/`, and the same form loads your copy.

In a file that uses the library's reader macros, select its readtable after
the file's `in-package`, and add `"named-readtables"` to your system's
`:depends-on`:

```lisp
(defpackage #:lol-user
  (:use #:cl #:let-over-lambda))
(in-package #:lol-user)
(named-readtables:in-readtable lol:lol-syntax)
```

Conventions used on every page:

- Symbols are written without a package prefix when `let-over-lambda`
  (nickname `lol`) exports them.
- `;; =>` gives the values of the forms above it, separated by commas, and
  `;; signals` gives the type of the condition the form above it signals.
- Each page's examples run in order in a fresh image, in the package
  `lol-user` above with the readtable `lol:lol-syntax`, and give what is
  shown on SBCL 2.6.11.

## Authors

- [Doug Hoyte](https://github.com/hoytech)
- ["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron)
- [Jorge Gajon](https://github.com/gajon)
- [André Miranda](https://github.com/EuAndreh/)

This manual's text was written by Claude (Anthropic), orchestrated by
["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron), who
maintains LET-OVER-LAMBDA. The book's text is Doug Hoyte's and is linked
here, not copied.

---

Copyright &copy; 2008&ndash;2026, the [LET-OVER-LAMBDA Authors](https://github.com/thephoeron/let-over-lambda#authors-and-contributors). Released under the BSD License (BSD Simplified); see [`LICENSE`](https://github.com/thephoeron/let-over-lambda/blob/master/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)

[BOOK]: https://letoverlambda.com/
[TOC]: https://letoverlambda.com/index.cl/toc
[PDF]: https://letoverlambda.com/lol.pdf
