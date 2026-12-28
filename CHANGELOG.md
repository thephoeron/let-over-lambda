# Changelog

All notable changes to LET-OVER-LAMBDA. Versions follow [Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html).

## 1.2.0 (unreleased)

A minor release. The three exported names that had no definition, `fact`, `choose` and `prune-if-match-bodies-from-sub-lexical-scope`, are functions again; faults in Doug Hoyte's code and in later changes are fixed; and compiled `fformat` calls now do what `format` does. Nothing is removed: every 1.1.0 export is still exported, and both readtable names stay. Version 1.1.1 was prepared on the way and never released; its changes are part of this release.

### Added
- `fact` and `choose`, restored from chapter 1 of Doug Hoyte's code for the book ([lol-orig.lisp](https://letoverlambda.com/lol-orig.lisp)), which his production code also has. The package has exported both since 2013, but that year's import left their definitions out.
- `prune-if-match-bodies-from-sub-lexical-scope`, restored from his production code, with the corrections in issue 3. It came with the 2013 import and was removed in 2015, when `if-match` was rewritten so that it no longer needs it; `if-match` is unchanged and still does not call it.
- Docstrings on every exported definition.
- A user manual in docs/: what differs from the book's code and from Doug Hoyte's production code, and an API reference with an entry, an example and a link to the online book for each exported name. The README's usage section now covers only what differs from the book and links to it.
- A cl-falsify test suite in place of the Prove one: known answers for every exported operator (the checks of the 1.1.0 suite among them), claims tested on drawn inputs, and misuse.
- t/tools/coverage.lisp, which measures branch coverage on SBCL with sb-cover, and t/tools/deliberate-breaks.lisp, which breaks the library on purpose and checks that the tests aimed at each break fail.
- GitHub Actions CI on six Lisps (SBCL, CCL, ECL, ABCL, Clasp and CLISP), with the Quicklisp systems that depend on LET-OVER-LAMBDA loaded on SBCL. CMUCL 21f is left out, as named-readtables no longer loads on it (issue 21). The Travis CI and CircleCI configurations are gone, as those services no longer run them.

### Faults fixed in the book's code
These are in Doug Hoyte's code for the book, lol-orig.lisp.
- `fformat`'s compiler macro, the same in his production code, compiled a call with a constant control string into a call of the `formatter` function with the destination as its stream. So compiled code with destination `t` wrote somewhere other than `*standard-output*` on SBCL, ABCL and Clasp and signalled a `type-error` on CCL, a string with a fill pointer was passed as a stream, a destination that was `nil` only at run time wrote instead of returning a string, and a constant control string that was not a literal string, such as `(quote "~A")`, failed to compile. Now a literal control string compiles to `format` with a `formatter` function as its control, which does what `format` does for every destination; other calls are left as they are. Calls whose destination is a literal `nil` or a stream give the same results as before.
- `fact` never returned for an argument that is not a non-negative integer, and so neither did `choose` when R is greater than N. Both now signal a `type-error` for such arguments. Their results are otherwise the book's.
- `defmacro/g!` bound a gensym variable for every `g!` symbol in a body, and a body that only quoted one or named it as a function drew an unused-variable warning. It now declares them ignorable (issue 18). The expansions of the macros it defines are unchanged.
- `#>` ended its terminator at the newline, so in a file with CR LF line endings the return became part of the terminator, and reading went on to the end of the file. It now drops that return.
- `nlet-tail` bound a loop variable it never used, which CCL warned about. It no longer does.
- `sortf`'s template used `#1=` and `#2=` labels, which fare-quasiquote can't expand at read time on CLISP, so the source didn't load there. The template now repeats the two places instead; the expansion of `sortf` is unchanged.

### Faults fixed in Doug Hoyte's production code
These came with his production code, the version of the book's code in Antiweb, imported here in 2013.
- `#~m` and `#~s` signalled end of file when the text ended right after the expression, while looking for modifiers. They now read to the very end of a text, as `read-from-string` gives it.
- `prune-if-match-bodies-from-sub-lexical-scope` kept the THEN part of a nested `if-match` and the body of a nested `when-match`, which bind `$1`, `$2` and so on of their own, and dropped their match forms. It now drops those bodies and walks the match forms and ELSE parts (issue 3).

### Faults fixed in later changes to this repository
- The readtable is named `lol:lol-syntax` again, the name the README and the exports give, as well as `:lol-syntax`, the name 1.1.0 gave it. In 1.1.0, `(named-readtables:in-readtable lol:lol-syntax)` signalled that no such readtable exists, and the library's own test suite could not start (issue 19).
- `defun!`, added in 2015, declares the gensym variables it binds ignorable, as `defmacro/g!` now does (issue 18).

### Known issues
- LispWorks 8.1.2's compiler binds a `&rest` variable to the first argument alone when a `lambda` form wrapped in a `let` is called where it is written: compiled, `(funcall (let () (lambda (&rest args) args)) :b 2)` returns `:B` instead of `(:B 2)`. `dlambda` expands to such a form, so a compiled `(funcall (dlambda ...) key arg)` gets the wrong arguments there. Keep the closure in a global variable or call it through a function declared `notinline`. The test suite does the latter in the one test that called a `dlambda` in place. `dlambda` itself is unchanged.

## 1.1.0 (2023-08-02)

Extend LOL-SYNTAX named-readtable to include FARE-QUASIQUOTE.

## Earlier news (from the README)

##### 3/19/2015

Add symbols for anaphoric macro internals, `IT`, `THIS`, and `SELF` to package exports for better end-user experience.  Will be available in April 2015 release of Quicklisp.

##### 8/14/2014

Issue with incompatible change to backquote syntax in SBCL 1.2.2 resolved; tested against and builds on SBCL 1.2.0-1 and 1.2.2.  Will be available in the August release of Quicklisp.

##### 12/18/2013

Now available in the December 2013 distribution of Quicklisp
