# Changelog

All notable changes to LET-OVER-LAMBDA. Versions follow [Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html).

## 1.1.1 (unreleased)

A maintenance release: bug fixes, with the public API and the results of every exported operator unchanged.

### Fixed
- The readtable is named `lol:lol-syntax` again, the name the README and the exports give, as well as `:lol-syntax`, the name 1.1.0 gave it. In 1.1.0, `(named-readtables:in-readtable lol:lol-syntax)` signalled that no such readtable exists, and the library's own test suite could not start (issue 19).
- `defmacro/g!` and `defun!` declare the gensym variables they bind ignorable, so a `g!` symbol that a body only quotes or names as a function no longer draws an unused-variable warning (issue 18). The expansions of the macros they define are unchanged.
- `#>` stops at its terminator in a file with CR LF line endings. Before, the return at the end of the terminator's line became part of the terminator, and reading went on to the end of the file.
- `#~m` and `#~s` read to the very end of a text, as `read-from-string` gives it, instead of signalling end of file while looking for modifiers.
- The source loads on CLISP: `sortf`'s template no longer uses `#1=` labels, which fare-quasiquote can't expand at read time there. The expansion of `sortf` is unchanged.
- `nlet-tail` no longer binds a loop variable it never uses, which CCL warned about.

### Added
- Docstrings on every exported definition.
- A cl-falsify test suite in place of the Prove one: known answers for every exported operator (the checks of the 1.1.0 suite among them), claims tested on drawn inputs, and misuse.
- t/tools/coverage.lisp, which measures branch coverage on SBCL with sb-cover (83 of 84 branches; the one left can't be reached), and t/tools/deliberate-breaks.lisp, which breaks the library in 53 ways and checks that the tests aimed at each break fail (all 53 caught).
- GitHub Actions CI on six Lisps (SBCL, CCL, ECL, ABCL, Clasp and CLISP), with the Quicklisp systems that depend on LET-OVER-LAMBDA loaded on SBCL. CMUCL 21f is left out, as named-readtables no longer loads on it (issue 21). The Travis CI and CircleCI configurations are gone, as those services no longer run them.

### Notes
- `fact`, `choose` and `prune-if-match-bodies-from-sub-lexical-scope` are exported but have no definition, as in 1.1.0. `fact` and `choose` are in chapter 1 of Doug Hoyte's original code for the book ([lol-orig.lisp](https://letoverlambda.com/lol-orig.lisp)) but were never brought into this repository. `prune-if-match-bodies-from-sub-lexical-scope` came with his later production code, imported in 2013, and was removed in 2015 when `if-match` was rewritten.

## 1.1.0 (2023-08-02)

Extend LOL-SYNTAX named-readtable to include FARE-QUASIQUOTE.

## Earlier news (from the README)

##### 3/19/2015

Add symbols for anaphoric macro internals, `IT`, `THIS`, and `SELF` to package exports for better end-user experience.  Will be available in April 2015 release of Quicklisp.

##### 8/14/2014

Issue with incompatible change to backquote syntax in SBCL 1.2.2 resolved; tested against and builds on SBCL 1.2.0-1 and 1.2.2.  Will be available in the August release of Quicklisp.

##### 12/18/2013

Now available in the December 2013 distribution of Quicklisp
