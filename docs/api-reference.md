# API Reference

Every name the `let-over-lambda` package exports has an entry on this page,
56 in all. Each entry gives:

- its **kind**: function, macro, read macro, readtable or anaphor;
- its **syntax**: lambda list or form;
- where it **comes from**: the book's code, Doug Hoyte's production code, or
  a later change to this repository (see
  [What Differs from the Book](differences.md));
- the **book section** that explains it, on the book's site, where the whole
  book is free to read; for a name added since the book, the section closest
  to it, where there is one;
- what it does and returns, in a few lines;
- an **example**, run against the library.

The book explains the operators that come from it, and this page doesn't
repeat it. The examples run in order in a fresh image, in the package
`lol-user` of the [front page](index.md) with the readtable
`lol:lol-syntax`, and give what is shown on SBCL 2.6.11. The package
`let-over-lambda` has the nickname `lol`.

| Section | Entries |
|---|---|
| [Utilities](#utilities) | `mkstr`, `symb`, `group`, `flatten`, `fact`, `choose` |
| [Macro Definers](#macro-definers) | `defmacro/g!`, `defmacro!`, `defun!`, `g!-symbol-p`, `o!-symbol-p`, `o!-symbol-to-g!-symbol` |
| [Read Macros](#read-macros) | `lol-syntax`, <code>&#124;#&quot;-reader&#124;</code>, <code>&#124;#~-reader&#124;</code>, `segment-reader`, `match-mode-ppcre-lambda-form`, `subst-mode-ppcre-lambda-form` |
| [Regular Expression Matching](#regular-expression-matching) | `if-match`, `when-match`, `dollar-symbol-p`, `prune-if-match-bodies-from-sub-lexical-scope` |
| [Programs That Program](#programs-that-program) | `dlambda`, `nlet-tail` |
| [Anaphoric Macros](#anaphoric-macros) | `aif`, `alambda`, `it`, `self`, <code>&#124;#&#96;-reader&#124;</code>, `alet%`, `alet`, `this`, `let-binding-transform` |
| [Pandoric Macros](#pandoric-macros) | `pandoriclet`, `pandoriclet-get`, `pandoriclet-set`, `get-pandoric`, `with-pandoric`, `pandoric-hotpatch`, `pandoric-recode`, `plambda`, `pandoric-eval` |
| [Efficiency](#efficiency) | <code>&#124;#f-reader&#124;</code>, `fast-progn`, `safe-progn`, `fformat` |
| [Tlists](#tlists) | `make-tlist`, `tlist-left`, `tlist-right`, `tlist-empty-p`, `tlist-add-left`, `tlist-add-right`, `tlist-rem-left`, `tlist-update` |
| [Sorting Networks](#sorting-networks) | `build-batcher-sn`, `sortf` |

---

## Utilities

### mkstr

**Kind:** function. **Syntax:** `(mkstr &rest args)`

**Comes from:** the book's code. **Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Returns a string of each of ARGS printed with `princ`, one after another.

```lisp
(mkstr "pi is " 3.14 #\! :x)
;; => "pi is 3.14!X"
```

### symb

**Kind:** function. **Syntax:** `(symb &rest args)`

**Comes from:** the book's code. **Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Interns the `mkstr` of ARGS in the current package and returns the symbol.

```lisp
(symb 'make- 'point)
;; => MAKE-POINT
```

### group

**Kind:** function. **Syntax:** `(group source n)`

**Comes from:** the book's code. **Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Splits the list SOURCE into sublists of N elements, the last holding what is
left. Signals an error when N is zero.

```lisp
(group '(a b c d e) 2)
;; => ((A B) (C D) (E))
```

### flatten

**Kind:** function. **Syntax:** `(flatten x)`

**Comes from:** the book's code; the look inside SBCL's comma objects was
added in 2014. **Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Returns the atoms of the tree X other than `nil`, from left to right.

```lisp
(flatten '((a . b) (c (d nil e))))
;; => (A B C D E)
```

### fact

**Kind:** function. **Syntax:** `(fact x)`

**Comes from:** the book's code, restored in 1.2.0 with a type check.
**Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Returns the factorial of the non-negative integer X. Signals a `type-error`
for any other X, where the book's version never returns.

```lisp
(fact 10)
;; => 3628800
(fact 1/2)
;; signals type-error
```

### choose

**Kind:** function. **Syntax:** `(choose n r)`

**Comes from:** the book's code, restored in 1.2.0 with type checks.
**Book:** [1.3 The Lisp Utility](https://letoverlambda.com/index.cl/guest/chap1.html#sec_3)

Returns the binomial coefficient: the number of ways to choose R things from
N, for non-negative integers R no greater than N. Signals a `type-error`
otherwise.

```lisp
(choose 5 2)
;; => 10
(choose 2 5)
;; signals type-error
```

---

## Macro Definers

### defmacro/g!

**Kind:** macro. **Syntax:** `(defmacro/g! name lambda-list [docstring] declaration* form*)`

**Comes from:** the book's code; docstrings and declarations since 2015.
**Book:** [3.5 Unwanted Capture](https://letoverlambda.com/index.cl/guest/chap3.html#sec_5)

Defines a macro as `defmacro` does, binding each symbol in its body whose
name starts with `G!` to a fresh gensym, so that the expansion can use it
without capturing a variable of the caller's.

```lisp
(defmacro/g! swap! (a b)
  `(let ((,g!tmp ,a))
     (setf ,a ,b ,b ,g!tmp)))
;; => SWAP!
(let ((tmp 1) (other 2))
  (swap! tmp other)
  (list tmp other))
;; => (2 1)
```

### defmacro!

**Kind:** macro. **Syntax:** `(defmacro! name lambda-list [docstring] declaration* form*)`

**Comes from:** the book's code; docstrings, declarations and `o!`
parameters in destructuring patterns since 2015. **Book:** [3.6 Once Only](https://letoverlambda.com/index.cl/guest/chap3.html#sec_6)

Defines a macro as `defmacro/g!` does. Each parameter whose name starts with
`O!` has its argument evaluated once, in order, and the value bound to the
gensym of the same name with `G!` in front.

```lisp
(defmacro! square (o!x)
  `(* ,g!x ,g!x))
;; => SQUARE
(let ((x 3))
  (list (square (incf x)) x))
;; => (16 4)
```

### defun!

**Kind:** macro. **Syntax:** `(defun! name lambda-list [docstring] declaration* form*)`

**Comes from:** added in 2015; not in the book. **Book:** the idea is in
[3.5 Unwanted Capture](https://letoverlambda.com/index.cl/guest/chap3.html#sec_5).

Defines a function as `defun` does, binding each `g!` symbol in its body to
a fresh gensym on every call: for functions that build code for macros.

```lisp
(defun! twice-form (form)
  `(let ((,g!v ,form))
     (list ,g!v ,g!v)))
;; => TWICE-FORM
(eval (twice-form '(+ 1 2)))
;; => (3 3)
```

### g!-symbol-p

**Kind:** function. **Syntax:** `(g!-symbol-p s)`

**Comes from:** the book's code. **Book:** [3.5 Unwanted Capture](https://letoverlambda.com/index.cl/guest/chap3.html#sec_5)

True when S is a symbol whose name starts with `G!` and goes on.

```lisp
(list (g!-symbol-p 'g!x) (g!-symbol-p 'g!) (g!-symbol-p 'x))
;; => (T NIL NIL)
```

### o!-symbol-p

**Kind:** function. **Syntax:** `(o!-symbol-p s)`

**Comes from:** the book's code. **Book:** [3.6 Once Only](https://letoverlambda.com/index.cl/guest/chap3.html#sec_6)

True when S is a symbol whose name starts with `O!` and goes on.

```lisp
(list (o!-symbol-p 'o!n) (o!-symbol-p 'n))
;; => (T NIL)
```

### o!-symbol-to-g!-symbol

**Kind:** function. **Syntax:** `(o!-symbol-to-g!-symbol s)`

**Comes from:** the book's code. **Book:** [3.6 Once Only](https://letoverlambda.com/index.cl/guest/chap3.html#sec_6)

Returns the symbol `G!NAME`, interned in the current package, for the symbol
`O!NAME`.

```lisp
(o!-symbol-to-g!-symbol 'o!n)
;; => G!N
```

---

## Read Macros

### lol-syntax

**Kind:** readtable name. **Syntax:** `(named-readtables:in-readtable lol:lol-syntax)`

**Comes from:** added in 2014; the book changes the current readtable
instead. **Book:** [4 Read Macros](https://letoverlambda.com/index.cl/guest/chap4.html)

The named readtable that holds the standard syntax, fare-quasiquote's
backquote and the library's read macros: `#"`, `#>`, `#~`,
<code>#`</code> and `#f`. It is also named `:lol-syntax`. Select it with
`named-readtables:in-readtable` in each file that uses the read macros.

```lisp
(and (named-readtables:find-readtable 'lol:lol-syntax)
     (named-readtables:find-readtable :lol-syntax)
     t)
;; => T
```

### `|#"-reader|`

**Kind:** read macro, on `#"`. **Syntax:** `#"text"#`

**Comes from:** the book's code; nesting from the production code.
**Book:** [4.3 Reading Strings](https://letoverlambda.com/index.cl/guest/chap4.html#sec_3)

Reads a string up to `"#`, with no escape characters, so quotes and
backslashes need no escaping. A `#"` inside it opens a nested string that a
later `"#` closes, and both stay in the text. The same section of the book
explains `#>`, which reads a here-document: the rest of its line names a
terminator, and the string runs from the next line to that terminator.

```lisp
#"say "hi" \o/"#
;; => "say \"hi\" \\o/"
```

### `|#~-reader|`

**Kind:** read macro, on `#~`. **Syntax:** `#~m/regex/[modifiers]` or `#~s/regex/replacement/`

**Comes from:** the book's code; modifiers from the production code;
`#~m` returns strings since 2015. **Book:** [4.4 CL-PPCRE](https://letoverlambda.com/index.cl/guest/chap4.html#sec_4)

Reads as a function of one string. `#~m` matches the regular expression and
returns `cl-ppcre:scan-to-strings`'s values, the match and a vector of the
captured groups, with any modifiers, such as `i`, applied. `#~s` replaces
every match and returns `cl-ppcre:regex-replace-all`'s values. Any
character can stand for the slash.

```lisp
(funcall #~m/(\d+)-(\d+)/ "pages 12-15")
;; => "12-15", #("12" "15")
(funcall #~s|a|o| "banana")
;; => "bonono", T
```

### segment-reader

**Kind:** function. **Syntax:** `(segment-reader stream ch n)`

**Comes from:** the book's code. **Book:** [4.4 CL-PPCRE](https://letoverlambda.com/index.cl/guest/chap4.html#sec_4)

Reads N strings from STREAM, each ending at the character CH, and returns
them as a list. `#~` uses it to read its regular expression and
replacement.

```lisp
(with-input-from-string (s "abc/def/rest")
  (segment-reader s #\/ 2))
;; => ("abc" "def")
```

### match-mode-ppcre-lambda-form

**Kind:** macro, used by `#~m`. **Syntax:** `(match-mode-ppcre-lambda-form args mods)`

**Comes from:** the book's code; MODS from the production code. **Book:**
[4.4 CL-PPCRE](https://letoverlambda.com/index.cl/guest/chap4.html#sec_4)

Returns the form of a function that matches a string against the regular
expression `(first args)`, with the modifier string MODS. Both arguments are
evaluated.

```lisp
(funcall (eval (match-mode-ppcre-lambda-form '("a(b)") "")) "xab")
;; => "ab", #("b")
```

### subst-mode-ppcre-lambda-form

**Kind:** macro, used by `#~s`. **Syntax:** `(subst-mode-ppcre-lambda-form args)`

**Comes from:** the book's code. **Book:** [4.4 CL-PPCRE](https://letoverlambda.com/index.cl/guest/chap4.html#sec_4)

Returns the form of a function that replaces every match of the regular
expression `(first args)` in a string with `(second args)`. ARGS is
evaluated.

```lisp
(funcall (eval (subst-mode-ppcre-lambda-form '("o" "0"))) "foo")
;; => "f00", T
```

---

## Regular Expression Matching

These four come from Doug Hoyte's production code, not the book. The book's
[4.4 CL-PPCRE](https://letoverlambda.com/index.cl/guest/chap4.html#sec_4)
explains the `#~` functions they build on.

### if-match

**Kind:** macro. **Syntax:** `(if-match (match-function string) then [else])`

**Comes from:** the production code, rewritten in 2015.

Calls MATCH-FUNCTION, usually a `#~m` function, on STRING. When it matches,
runs THEN with `$1`, `$2` and so on standing for the captured groups;
otherwise runs ELSE. Using a group the match doesn't have signals an error.

```lisp
(if-match (#~m/(\w+)@(\w+)/ "me@host")
  (list $1 $2)
  :no-match)
;; => ("me" "host")
```

### when-match

**Kind:** macro. **Syntax:** `(when-match (match-function string) form*)`

**Comes from:** the production code, rewritten in 2015.

`if-match` with FORMS as its THEN part and no ELSE part.

```lisp
(when-match (#~m/(\d+)/ "item 42")
  (* 2 (parse-integer $1)))
;; => 84
```

### dollar-symbol-p

**Kind:** function. **Syntax:** `(dollar-symbol-p s)`

**Comes from:** the production code.

Returns the integer N when S is a symbol named `$N`, and false otherwise.

```lisp
(list (dollar-symbol-p '$2) (dollar-symbol-p 'x))
;; => (2 NIL)
```

### prune-if-match-bodies-from-sub-lexical-scope

**Kind:** function. **Syntax:** `(prune-if-match-bodies-from-sub-lexical-scope tree)`

**Comes from:** the production code, removed in 2015 and restored in 1.2.0
with the corrections in [issue 3](https://github.com/thephoeron/let-over-lambda/issues/3).
**Book:** the idea is in [6.6 Sub-Lexical Scope](https://letoverlambda.com/index.cl/guest/chap6.html#sec_6).

Returns TREE without the THEN part of each `if-match` form in it and the
body of each `when-match` form, which bind `$1`, `$2` and so on of their
own. The match forms, and the ELSE part of each `if-match`, stay and are
pruned in turn. `if-match` no longer calls it, as its `$` variables are
symbol macros that an inner `if-match` shadows.

```lisp
(prune-if-match-bodies-from-sub-lexical-scope
 '(list $1 (if-match (m s) $1 $2)))
;; => (LIST $1 (IF-MATCH (M S) $2))
```

---

## Programs That Program

### dlambda

**Kind:** macro. **Syntax:** `(dlambda (key lambda-list form*)*)`

**Comes from:** the book's code. **Book:** [5.7 Dlambda](https://letoverlambda.com/index.cl/guest/chap5.html#sec_7)

Returns a function that dispatches on its first argument. Each clause whose
KEY is that argument is called with the other arguments; a clause with the
key `t` takes all of them when no other key matches. With no match and no
`t` clause, the function returns `nil`. On LispWorks 8.1.2, see
[the note on `dlambda`](differences.md#lispworks-812).

```lisp
(defparameter *dispatch*
  (dlambda (:inc (n) (1+ n))
           (t (&rest args) (list :other args))))
;; => *DISPATCH*
(list (funcall *dispatch* :inc 1) (funcall *dispatch* :x 2))
;; => (2 (:OTHER (:X 2)))
```

### nlet-tail

**Kind:** macro. **Syntax:** `(nlet-tail name ((var init)*) form*)`

**Comes from:** the book's code. **Book:** [5.4 Code-Walking with Macrolet](https://letoverlambda.com/index.cl/guest/chap5.html#sec_4)

A named `let` whose NAME may only be called in tail position. A call of NAME
sets the variables and jumps back to the start of the body, so a loop of any
length uses no stack.

```lisp
(nlet-tail sum ((i 0) (acc 0))
  (if (> i 100000) acc (sum (1+ i) (+ acc i))))
;; => 5000050000
```

---

## Anaphoric Macros

### aif

**Kind:** macro. **Syntax:** `(aif test then [else])`

**Comes from:** the book's code. **Book:** [6.1 More Phors?](https://letoverlambda.com/index.cl/guest/chap6.html#sec_1)

`if` on TEST, with `it` bound to TEST's value in THEN and ELSE.

```lisp
(aif (position #\a "banana") (list :at it) :none)
;; => (:AT 1)
```

### alambda

**Kind:** macro. **Syntax:** `(alambda lambda-list form*)`

**Comes from:** the book's code. **Book:** [6.1 More Phors?](https://letoverlambda.com/index.cl/guest/chap6.html#sec_1)

Returns a function of LAMBDA-LIST in which `self` names the function itself,
so that it can call itself.

```lisp
(funcall (alambda (n) (if (< n 2) 1 (* n (self (1- n))))) 5)
;; => 120
```

### it

**Kind:** anaphor. **Comes from:** the book's code; exported since 2015.
**Book:** [6.1 More Phors?](https://letoverlambda.com/index.cl/guest/chap6.html#sec_1)

The variable `aif` binds. It is exported so that code in another package
can refer to it, as the example of `aif` does.

### self

**Kind:** anaphor. **Comes from:** the book's code; exported since 2015.
**Book:** [6.1 More Phors?](https://letoverlambda.com/index.cl/guest/chap6.html#sec_1)

The name `alambda` gives the function it returns, as in the example of
`alambda`.

### `` |#`-reader| ``

**Kind:** read macro, on <code>#`</code>. **Syntax:** <code>#`template</code> or <code>#N`template</code>

**Comes from:** the book's code. **Book:** [6.2 Sharp-Backquote](https://letoverlambda.com/index.cl/guest/chap6.html#sec_2)

Reads as a function of the parameters `a1` to `aN`, `a1` alone by default,
that returns the backquoted TEMPLATE filled in with them.

```lisp
(mapcar #`(,a1 . ,(* a1 a1)) '(1 2 3))
;; => ((1 . 1) (2 . 4) (3 . 9))
(funcall #2`(,a2 ,a1) :x :y)
;; => (:Y :X)
```

### alet%

**Kind:** macro. **Syntax:** `(alet% ((var init)*) form*)`

**Comes from:** the book's code. **Book:** [6.3 Alet and Finite State Machines](https://letoverlambda.com/index.cl/guest/chap6.html#sec_3)

A `let` of the variables in which `this` is bound to the value of the last
form; the other forms run first, and the value of `this` is returned.

```lisp
(funcall (alet% ((n 0))
           (setq n 5)
           (lambda () n)))
;; => 5
```

### alet

**Kind:** macro. **Syntax:** `(alet ((var init)*) form*)`

**Comes from:** the book's code. **Book:** [6.3 Alet and Finite State Machines](https://letoverlambda.com/index.cl/guest/chap6.html#sec_3)

Like `alet%`, but returns a function that calls `this` with its arguments,
so that the body can change what the function does by setting `this`.

```lisp
(defparameter *state*
  (alet ((count 0))
    (lambda (n)
      (setq this (lambda (m) (list :after count m)))
      (setq count n))))
;; => *STATE*
(list (funcall *state* 3) (funcall *state* 4))
;; => (3 (:AFTER 3 4))
```

### this

**Kind:** anaphor. **Comes from:** the book's code; exported since 2015.
**Book:** [6.3 Alet and Finite State Machines](https://letoverlambda.com/index.cl/guest/chap6.html#sec_3)

The variable that `alet%`, `alet`, `pandoriclet` and `plambda` bind to the
function they return, as in the example of `alet`.

### let-binding-transform

**Kind:** function. **Syntax:** `(let-binding-transform bindings)`

**Comes from:** the book's code. **Book:** [6.6 Sub-Lexical Scope](https://letoverlambda.com/index.cl/guest/chap6.html#sec_6)

Returns the `let` bindings BINDINGS with each lone symbol made a list of one
element. `pandoriclet` uses it.

```lisp
(let-binding-transform '(a (b 1) c))
;; => ((A) (B 1) (C))
```

---

## Pandoric Macros

All of this section's operators are in the book's
[6.7 Pandoric Macros](https://letoverlambda.com/index.cl/guest/chap6.html#sec_7),
and come from the book's code.

### pandoriclet

**Kind:** macro. **Syntax:** `(pandoriclet ((var init)*) form*)`

Like `alet`, but the function also answers `:pandoric-get` and
`:pandoric-set` for its variables and `this`, so that `get-pandoric` and
`with-pandoric` can reach them from outside.

```lisp
(defparameter *acc*
  (pandoriclet ((total 0))
    (lambda (n) (incf total n))))
;; => *ACC*
(funcall *acc* 5)
;; => 5
```

### pandoriclet-get

**Kind:** function, used by `pandoriclet`. **Syntax:** `(pandoriclet-get bindings)`

Returns the `case` form that gives the value of the variable of BINDINGS
named by the variable `sym`, for `pandoriclet`'s expansion.

```lisp
(subseq (pandoriclet-get '((a 1) (b 2))) 2 4)
;; => (((A) A) ((B) B))
```

### pandoriclet-set

**Kind:** function, used by `pandoriclet`. **Syntax:** `(pandoriclet-set bindings)`

Returns the `case` form that sets the variable of BINDINGS named by the
variable `sym` to the value of the variable `val`, for `pandoriclet`'s
expansion.

```lisp
(first (pandoriclet-set '((a 1))))
;; => CASE
```

### get-pandoric

**Kind:** function, with a `setf` expander. **Syntax:** `(get-pandoric box symbol)`

Returns the value of the variable SYMBOL inside the pandoric function BOX.
`setf` sets it.

```lisp
(get-pandoric *acc* 'total)
;; => 5
(setf (get-pandoric *acc* 'total) 100)
;; => 100
(funcall *acc* 1)
;; => 101
```

### with-pandoric

**Kind:** macro. **Syntax:** `(with-pandoric (symbol*) box form*)`

Runs the forms with each SYMBOL standing for the variable of that name
inside the pandoric function BOX, for reading and for `setf`. BOX is
evaluated once.

```lisp
(with-pandoric (total) *acc*
  (setq total 0)
  (incf total 7))
;; => 7
```

### pandoric-hotpatch

**Kind:** function. **Syntax:** `(pandoric-hotpatch box new)`

Makes the pandoric function BOX call the function NEW from now on, and
returns NEW. BOX's own variables keep their values.

```lisp
(defparameter *box*
  (pandoriclet ((total 5))
    (lambda (n) (incf total n))))
;; => *BOX*
(functionp (pandoric-hotpatch *box* (lambda (n) (- n))))
;; => T
(list (funcall *box* 3) (get-pandoric *box* 'total))
;; => (-3 5)
```

### pandoric-recode

**Kind:** macro. **Syntax:** `(pandoric-recode (symbol*) box new)`

Like `pandoric-hotpatch`, but NEW is evaluated with each SYMBOL standing for
BOX's variable of that name, so the new code can use them.

```lisp
(functionp (pandoric-recode (total) *box*
             (lambda (n) (incf total (* 10 n)))))
;; => T
(funcall *box* 1)
;; => 15
```

### plambda

**Kind:** macro. **Syntax:** `(plambda lambda-list (symbol*) form*)`

Returns a function of LAMBDA-LIST that is also pandoric: `get-pandoric` and
`with-pandoric` can reach the variables named by the SYMBOLs, which must be
bound around it.

```lisp
(defparameter *point*
  (let ((x 0))
    (plambda (dx) (x)
      (incf x dx))))
;; => *POINT*
(funcall *point* 2)
;; => 2
(get-pandoric *point* 'x)
;; => 2
```

### pandoric-eval

**Kind:** macro. **Syntax:** `(pandoric-eval (symbol*) expression)`

Evaluates EXPRESSION, then calls `eval` on its value with each SYMBOL
standing for the lexical variable of that name around the call.

```lisp
(let ((x 1))
  (pandoric-eval (x) '(setq x (+ x 41)))
  x)
;; => 42
```

---

## Efficiency

### `|#f-reader|`

**Kind:** read macro, on `#f`. **Syntax:** `#f` or `#Nf`

**Comes from:** the book's code, which gives it no name; named since 2014.
**Book:** [7.2 Macros Make Lisp Fast](https://letoverlambda.com/index.cl/guest/chap7.html#sec_2)

Reads `#Nf` as `(declare (optimize (speed N) (safety 3-N)))`. N is 3 by
default and must be from 0 to 3.

```lisp
'(lambda (x) #1f (* x x))
;; => (LAMBDA (X) (DECLARE (OPTIMIZE (SPEED 1) (SAFETY 2))) (* X X))
```

### fast-progn

**Kind:** macro. **Syntax:** `(fast-progn form*)`

**Comes from:** the book's code. **Book:** [7.2 Macros Make Lisp Fast](https://letoverlambda.com/index.cl/guest/chap7.html#sec_2)

Runs the forms as `locally` does, compiled for speed 3 and safety 0.

```lisp
(fast-progn (+ 1 2))
;; => 3
```

### safe-progn

**Kind:** macro. **Syntax:** `(safe-progn form*)`

**Comes from:** the book's code. **Book:** [7.2 Macros Make Lisp Fast](https://letoverlambda.com/index.cl/guest/chap7.html#sec_2)

Runs the forms as `locally` does, compiled for speed 0 and safety 3.

```lisp
(safe-progn (+ 1 2))
;; => 3
```

### fformat

**Kind:** function, with a compiler macro. **Syntax:** `(fformat destination control-string &rest args)`

**Comes from:** the book's code; compiled calls fixed in 1.2.0. **Book:**
[7.2 Macros Make Lisp Fast](https://letoverlambda.com/index.cl/guest/chap7.html#sec_2)

`format`, except that a compiled call with a literal control string turns it
into a `formatter` function at compile time. Called or compiled, it returns
and writes what `format` does for every destination.

```lisp
(fformat nil "~A-~A" 1 2)
;; => "1-2"
(funcall (compile nil '(lambda (x) (fformat nil "<~A>" x))) 7)
;; => "<7>"
```

---

## Tlists

All of this section's functions are in the book's
[7.5 Tlists and Cons Pools](https://letoverlambda.com/index.cl/guest/chap7.html#sec_5),
come from the book's code, and are declaimed inline. A tlist is a queue: a
cons whose car is the list of its elements and whose cdr is the last cons
of that list.

### make-tlist

**Kind:** function. **Syntax:** `(make-tlist)`

Returns a new, empty tlist.

```lisp
(defparameter *queue* (make-tlist))
;; => *QUEUE*
```

### tlist-add-right

**Kind:** function. **Syntax:** `(tlist-add-right tlist item)`

Adds ITEM to the right end of TLIST.

```lisp
(tlist-add-right *queue* 1)
(tlist-add-right *queue* 2)
(car *queue*)
;; => (1 2)
```

### tlist-add-left

**Kind:** function. **Syntax:** `(tlist-add-left tlist item)`

Adds ITEM to the left end of TLIST.

```lisp
(tlist-add-left *queue* 0)
(car *queue*)
;; => (0 1 2)
```

### tlist-left

**Kind:** function. **Syntax:** `(tlist-left tlist)`

Returns the leftmost element of TLIST, or `nil` when it is empty.

```lisp
(tlist-left *queue*)
;; => 0
```

### tlist-right

**Kind:** function. **Syntax:** `(tlist-right tlist)`

Returns the rightmost element of TLIST, or `nil` when it is empty.

```lisp
(tlist-right *queue*)
;; => 2
```

### tlist-rem-left

**Kind:** function. **Syntax:** `(tlist-rem-left tlist)`

Removes the leftmost element of TLIST and returns it. Signals an error when
TLIST is empty.

```lisp
(tlist-rem-left *queue*)
;; => 0
(car *queue*)
;; => (1 2)
```

### tlist-empty-p

**Kind:** function. **Syntax:** `(tlist-empty-p tlist)`

True when TLIST has no elements.

```lisp
(list (tlist-empty-p *queue*) (tlist-empty-p (make-tlist)))
;; => (NIL T)
```

### tlist-update

**Kind:** function. **Syntax:** `(tlist-update tlist)`

Points TLIST's last cons at the end of its list again, after the list was
changed directly.

```lisp
(setf (cdr (last (car *queue*))) (list 3 4))
(tlist-update *queue*)
(tlist-add-right *queue* 5)
(car *queue*)
;; => (1 2 3 4 5)
```

---

## Sorting Networks

### build-batcher-sn

**Kind:** function. **Syntax:** `(build-batcher-sn n)`

**Comes from:** the book's code. **Book:** [7.6 Sorting Networks](https://letoverlambda.com/index.cl/guest/chap7.html#sec_6)

Returns the comparators of Batcher's merge-exchange sorting network for N
elements: a list of pairs `(i j)`, with I less than J, in the order they
apply.

```lisp
(build-batcher-sn 3)
;; => ((0 2) (0 1) (1 2))
```

### sortf

**Kind:** macro. **Syntax:** `(sortf comparator place*)`

**Comes from:** the book's code. **Book:** [7.7 Writing and Benchmarking Compilers](https://letoverlambda.com/index.cl/guest/chap7.html#sec_7)

Sorts the values of the PLACEs in place with the sorting network of
`build-batcher-sn`, so that COMPARATOR is false for each place and the one
before it.

```lisp
(let ((a 3) (b 1) (c 2))
  (sortf < a b c)
  (list a b c))
;; => (1 2 3)
```

---

Copyright &copy; 2008&ndash;2026, the [LET-OVER-LAMBDA Authors](https://github.com/thephoeron/let-over-lambda#authors-and-contributors). Released under the BSD License (BSD Simplified).

Back to the [LET-OVER-LAMBDA User Manual](index.md)
