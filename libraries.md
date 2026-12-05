# SCAM Libraries

| Module | Exports |
| :-- | :-- |
| [compile](#compile-scam-compilation) | [`build-program`](#build-program-src-file-exe-file-build-dir-is-quiet) [`compile-text`](#compile-text-text-file-env-in-build-dir-is-quiet) [`run-program`](#run-program-src-file-argv-build-dir-is-quiet) |
| [core](#core-general-purpose-functions) | [`1+`](#1-n) [`append`](#append-a-b-c-d-e-f-g-h-others) [`assert`](#assert-cond) [`assoc`](#assoc-key-vecv) [`assoc-initial`](#assoc-initial-prefix-vec) [`assoc-vec`](#assoc-vec-key-vec-vecv) [`butlast`](#butlast-vec) [`concat-vec`](#concat-vec-vec-delim) [`conj`](#conj-vec-item) [`cons`](#cons-item-vec) [`dict-collate`](#dict-collate-pairs) [`dict-compact`](#dict-compact-dict-result) [`dict-find`](#dict-find-key-dict) [`dict-get`](#dict-get-key-dict-default) [`dict-key`](#dict-key-key-_) [`dict-keys`](#dict-keys-dict) [`dict-remove`](#dict-remove-key-dict) [`dict-set`](#dict-set-key-value-dict) [`dict-value`](#dict-value-_-value) [`dict-values`](#dict-values-dict) [`eq?`](#eq-a-b) [`expect`](#expect-a-b) [`expect-x`](#expect-x-a-b-file-line) [`fexpect`](#fexpect-a-b) [`filtersub`](#filtersub-pat-repl-str) [`foldl`](#foldl-f-z-v) [`foldr`](#foldr-f-z-v) [`format`](#format-str) [`format-add`](#format-add-func) [`identity`](#identity-a) [`index-of`](#index-of-vec-item) [`indices`](#indices-lst) [`intersperse`](#intersperse-value-vec) [`last`](#last-vec) [`memoize`](#memoize-funcname) [`numeric?`](#numeric-s) [`printf`](#printf-fmt-values) [`repeat-words`](#repeat-words-v-n) [`reverse`](#reverse-list) [`see`](#see-substr-str) [`select-vec`](#select-vec-fn-list) [`select-words`](#select-words-fn-list) [`sort-by`](#sort-by-key-func-values) [`split`](#split-delim-str) [`sprintf`](#sprintf-fmt-values) [`strip`](#strip-vec) [`uniq`](#uniq-vec) [`urange`](#urange-min-max) [`vec-intersect`](#vec-intersect-a-b) [`vec-or`](#vec-or-vec) [`vec-subtract`](#vec-subtract-a-b) [`vsprintf`](#vsprintf-fmt-values) [`vsprintfx`](#vsprintfx-fmt-values-codes-fmt-fn) [`while`](#while-pred-do-initial) [`word-index?`](#word-index-n) [`xor`](#xor-a-b) |
| [getopts](#getopts-command-line-options-parser) | [`getopts`](#getopts-argv-opts) |
| [intrinsics](#intrinsics) | [`..`](#-values) [`._.`](#_-values) [`?`](#-fn-args) [`abspath`](#abspath-paths) [`addprefix`](#addprefix-prefix-list) [`addsuffix`](#addsuffix-suffix-list) [`append-for`](#append-for-target-vector-body) [`apply`](#apply-lambda-vec) [`at-exit`](#at-exit-func) [`basename`](#basename-paths) [`begin`](#begin-exprs) [`bundle`](#bundle-module-private) [`case`](#case-value-clauses) [`concat`](#concat-values) [`concat-for`](#concat-for-target-vector-delim-body) [`cond`](#cond-clauses) [`current-env`](#current-env) [`current-file`](#current-file) [`current-file-line`](#current-file-line) [`data`](#data-name-ctors) [`declare`](#declare-forms) [`define`](#define-forms) [`defmacro`](#defmacro-name-argname-body) [`demote`](#demote-value) [`dir`](#dir-paths) [`error`](#error-message) [`filter`](#filter-patterns-list) [`filter-out`](#filter-out-patterns-list) [`findstring`](#findstring-sub-str) [`first`](#first-vec) [`firstword`](#firstword-list) [`for`](#for-target-vector-body) [`foreach`](#foreach-target-list-delim-body) [`if`](#if-cond-then-expr-else-expr) [`join`](#join-list-a-list-b) [`lambda`](#lambda-params-body) [`lastword`](#lastword-list) [`let`](#let-bindings-body) [`let&`](#let-bindings-body) [`let-global`](#let-global-bindings-body) [`not`](#not-a) [`notdir`](#notdir-paths) [`nth`](#nth-index-vec) [`nth-rest`](#nth-rest-n-list) [`or`](#or-exprs) [`patsubst`](#patsubst-pat-repl-list) [`print`](#print-values) [`promote`](#promote-value) [`realpath`](#realpath-paths) [`require`](#require-module-private) [`rest`](#rest-vec) [`rrest`](#rrest-vec) [`set`](#set-name-value-retval) [`shell`](#shell-command) [`sort`](#sort-list) [`subst`](#subst-from-to-from-to-value) [`suffix`](#suffix-paths) [`when`](#when-cond-body) [`wildcard`](#wildcard-patterns) [`word`](#word-n-list) [`wordlist`](#wordlist-a-b-list) [`words`](#words-list) |
| [io](#io-file-io-and-shell-interaction) | [`chmod-file`](#chmod-file-filename-mode) [`clean-path`](#clean-path-path) [`cp-file`](#cp-file-src-dst-make-dst-dir) [`cp-file-atomic`](#cp-file-atomic-src-dst-make-dst-dir) [`escape-path`](#escape-path-path) [`file-exists?`](#file-exists-filename) [`fprintf`](#fprintf-fd-format-values) [`get-tmp-dir`](#get-tmp-dir-tmpl) [`getline`](#getline-prompt) [`hash-file`](#hash-file-filename) [`hash-files`](#hash-files-filenames) [`hash-output`](#hash-output-cmd-fmt-args) [`io-sprintf`](#io-sprintf-fmt-args) [`io-vsprintf`](#io-vsprintf-fmt-args) [`mkdir-p`](#mkdir-p-dir) [`mv-file`](#mv-file-from-to) [`path-basename`](#path-basename-path) [`path-dir`](#path-dir-path) [`path-notdir`](#path-notdir-path) [`pipe`](#pipe-stdin-fmt-args) [`quote-sh-arg`](#quote-sh-arg-arg) [`quote-sh-file`](#quote-sh-file-filename) [`read-file`](#read-file-filename) [`read-lines`](#read-lines-filename-start-end) [`resolve-path`](#resolve-path-dir-path) [`save-blob`](#save-blob-dir-name-data) [`shell-lines`](#shell-lines-cmd-fmt-args) [`shellf`](#shellf-cmd-fmt-args) [`unescape-path`](#unescape-path-loc) [`vfprintf`](#vfprintf-fd-format-values) [`write`](#write-fd-data) [`write-file`](#write-file-filename-data) [`write-file-atomic`](#write-file-atomic-file-name-data) |
| [math](#math-numeric-operations) | [`!=`](#-x-y) [`*`](#-x-y-others) [`*~`](#-x-y-p) [`+`](#-x-y-others) [`-`](#--x-y) [`/`](#-x-y-p-mode) [`//`](#-x-y) [`<`](#-x-y) [`<=`](#-x-y) [`=`](#-x-y) [`>`](#-x-y) [`>=`](#-x-y) [`^`](#-x-y-p) [`abs`](#abs-x-p) [`atan`](#atan-m-p) [`atan2`](#atan2-y-x-p) [`ceil`](#ceil-x) [`cos`](#cos-x-p) [`exp`](#exp-x-p) [`floor`](#floor-x) [`frexp10`](#frexp10-x) [`get-pi`](#get-pi-p) [`ln`](#ln-x-p) [`log`](#log-x-b-p) [`max`](#max-x-y) [`min`](#min-x-y) [`mod`](#mod-x-y) [`num-lex`](#num-lex-n) [`num-sort`](#num-sort-v) [`range`](#range-x-y-step) [`round`](#round-x-p-mode) [`sin`](#sin-x-p) [`sum`](#sum-args) [`trunc`](#trunc-x) |
| [memo](#memo-persistent-memoization) | [`memo-apply`](#memo-apply-fname-args) [`memo-blob-call`](#memo-blob-call-fname-args) [`memo-call`](#memo-call-fname-args) [`memo-chmod-file`](#memo-chmod-file-filename-mode) [`memo-drop`](#memo-drop) [`memo-hash-file`](#memo-hash-file-filename) [`memo-io`](#memo-io-fname-args) [`memo-on`](#memo-on-dbfile-expr) [`memo-read-file`](#memo-read-file-filename) [`memo-write-file`](#memo-write-file-filename-data) |
| [native](#native) | [`name-apply`](#name-apply-func-name-argv) [`native-bound?`](#native-bound-var-name) [`native-call`](#native-call-fn-name-args) [`native-eval`](#native-eval-str) [`native-flavor`](#native-flavor-var-name) [`native-name`](#native-name-var) [`native-origin`](#native-origin-var-name) [`native-value`](#native-value-var-name) [`native-var`](#native-var-var-name) [`set-native`](#set-native-var-name-value-retval) [`set-native-fn`](#set-native-fn-func-name-value-retval) |
| [peg](#peg-peg-parser-generator) | [`gen-lex`](#gen-lex-tokens) [`lex`](#lex-text-tokens) [`peg-*`](#peg--pf) [`peg-+`](#peg--pf) [`peg-?`](#peg--pf) [`peg-and`](#peg-and-pfs) [`peg-at`](#peg-at-pf) [`peg-c`](#peg-c-name-pf) [`peg-empty`](#peg-empty-caps) [`peg-not`](#peg-not-pf) [`peg-or`](#peg-or-pfs) [`peg-p`](#peg-p-in-out-caps) [`un-lex`](#un-lex-subj) |
| [repl](#repl-interactive-mode-for-scam) | [`repl`](#repl-build-dir-prompts-libs) [`repl-ep`](#repl-ep-text-build-dir-is-quiet-libs) |
| [string](#string-string-manipulation) | [`bytes-from-bytecodes`](#bytes-from-bytecodes-codes) [`gen-polysub`](#gen-polysub-froms-tos-input) [`string-from-bytecodes`](#string-from-bytecodes-codes) [`string-len`](#string-len-s) [`string-lower`](#string-lower-str) [`string-repeat`](#string-repeat-str-num) [`string-slice`](#string-slice-first-last-str) [`string-to-bytecodes`](#string-to-bytecodes-str) [`string-to-bytes`](#string-to-bytes-s) [`string-to-chars`](#string-to-chars-s) [`string-upper`](#string-upper-str) |
| [trace](#trace-tracing-and-profiling) | [`trace`](#trace-specs) [`trace-expect`](#trace-expect-a-b) [`tracing`](#tracing-specs-expr) [`untrace`](#untrace-vars-retval) |
| [utf8](#utf8-utf-8-coding) | [`utf8-decode`](#utf8-decode-bytes) [`utf8-encode`](#utf8-encode-codes) |



# compile: SCAM Compilation

The following diagram summarizes the stages of compiling a SCAM
expression:

                 pos                 env
                  |                   |
                  v                   v
     text    +---------+   form   +------+    IL    +------+   exe
    -------->|  parse  |--------->|  c0  |--------->|  c1  |-------->
             +---------+          +------+          +------+
                  |                   |                 |    errors
                  v                   v                 +----------->
                 pos                 env

Each expression begins at a position "pos" (a numeric index into the
sequence of tokens in the subject text).  Parsing emits a "form" (an AST
node) and a position at which to look for subsequent expressions.

The compiler front end (c0) operates on a form and an environment (a set
of symbol bindings), and emits an IL node and a new environment, since
expressions (e.g. `declare` and `define`) can alter the environment for
subsequent expressions.

The compiler back end (c1) emits executable code (Make source) and a
(hopefully empty) vector of errors.  The form and IL data structures can
convey errors as well as successful results, so the previous stages do
not need a separate error output value.

## Build Directory

During compilation, intermediate files are created under a directory
called the "build directory".  Subsequent compilations with the same
object directory can proceed faster by reusing these results.  This
defaults to ".scam/" if NIL is passed.

No two compilations should occur at the same time (e.g. in different
instances of SCAM) using the same directory.

## Exports

##### `(build-program SRC-FILE EXE-FILE ?BUILD-DIR ?IS-QUIET)`

Compile a SCAM program.

SRC-FILE = name of the SCAM source file\
EXE-FILE = name of an executable file to create.\
BUILD-DIR = nil, or the [object directory](#object-directory)\
IS-QUIET = non-nil to suppress compilation progress messages

On success, return `nil`.\
On failure, display message and return 1.


##### `(compile-text TEXT FILE ?ENV-IN ?BUILD-DIR ?IS-QUIET)`

Compile SCAM source code to a function.

TEXT = a string of SCAM source code containing a sequence of one or more
    expressions.\
FILE = the file from which the source was obtained; this will be
    available to the compiled code via `(current-file)`.\
ENV-IN = the environment (symbol definitions) visible to TEXT
   at the outset.  If nil, SCAM's default environment will be used.
   Otherwise, it must be a previously returned ENV-OUT value.\
BUILD-DIR = nil, or the [object directory](#object-directory).\
IS-QUIET = non-nil to suppress compilation progress messages

Result = `{ code: CODE, errors: ERRORS, env: ENV-OUT, requires: MODS }`

On success, the `code` member of the result contains a SCAM function that
will execute the compiled code, returning the value of the last
expression.

Example:

    > (define result
    +   (compile-text "(print 123) (require \"math\") (+ 1 2)" "--"))
    > (define f (dict-get "code" result))
    > (define out (f))
    123
    > out
    3


##### `(run-program SRC-FILE ARGV ?BUILD-DIR ?IS-QUIET)`

Compile and execute a SCAM program.

SRC-FILE = name of the SCAM source file\
ARGV = a vector to pass to the program's `main` function\
BUILD-DIR = nil, or the [object directory](#object-directory)\
IS-QUIET = non-nil to suppress compilation progress messages

On success, return `nil`.\
On failure, display message and return 1.


# core: General-Purpose Functions

The `core` library provides general-purpose functions, such as `eq?`, and
common operations on the fundamental data types in SCAM -- word lists,
vectors, and dictionaries.

## Exports

##### `(1+ N)`

Add one to N.  N must contain only decimal digits.


##### `(append ?A ?B ?C ?D ?E ?F ?G ?H ...OTHERS)`

Combine one or more (potentially empty) vectors, word lists, or
dictionaries.


##### `(assert COND)`

If COND is nil, display diagnostics and terminate execution.


##### `(assoc KEY VECV)`

Return the first vector in VECV whose first item is KEY.


##### `(assoc-initial PREFIX VEC)`

Return items that match PREFIX or begin with `(.. PREFIX " ")`.


##### `(assoc-vec KEY-VEC VECV)`

Return the first vector in VECV whose initial items match those in KEY-VEC.


##### `(butlast VEC)`

Return elements in vector VEC *except* for the last one.
This may also be applied to word lists or dictionaries.


##### `(concat-vec VEC ?DELIM)`

Concatenate strings in VEC, separating them with DELIM.


##### `(conj VEC ITEM)`

Add ITEM to end of vector VEC.


##### `(cons ITEM VEC)`

Add ITEM to the front of vector VEC.


##### `(dict-collate PAIRS)`

Create a new dictionary in which each key from DICT appears only once,
bound to a vector of all its values in DICT.


##### `(dict-compact DICT ?RESULT)`

Remove pairs in a dictionary that are preceded by pairs that share the
same KEY.


##### `(dict-find KEY DICT)`

Return the first pair matching KEY.  Unlike `dict-get`, this indicates
whether a match was found (every pair is non-nil).


##### `(dict-get KEY DICT ?DEFAULT)`

Return the value bound to KEY.  If more than one pair matches KEY, only
the first is returned.  If no pair is found, DEFAULT is returned.


##### `(dict-key {=KEY: _})`

Return the key portion of PAIR.


##### `(dict-keys DICT)`

Return a vector of keys from DICT.


##### `(dict-remove KEY DICT)`

Remove all pairs whose key portion is KEY from DICT.


##### `(dict-set KEY VALUE DICT)`

Bind KEY to VALUE in dictionary DICT, removing other entries for KEY.


##### `(dict-value {=_: VALUE})`

Return the value portion of PAIR.


##### `(dict-values DICT)`

Return a vector of values from DICT.


##### `(eq? A B)`

Return 1 if A and B are equal, nil otherwise.


##### `(expect A B)`

Compare A to B; if they are not equal, display diagnostics and terminate
execution.


##### `(expect-x A B FILE-LINE)`

Compare A to B, and if they are not equal, display diagnostics and
terminate execution.  This function is exported to enable users to
implement variants of `expect` in macros that supply their own FILE-LINE
value, obtained from `(current-file-line)`.

FILE-LINE = "file:line:" prefix for the diagnostic message.


##### `(fexpect A B)`

Like `expect`, but only the formatted versions of A and B are compared.
This accommodates only minor differences in the concrete layout that do
not affect the meaning of some types; chiefly, this ignores trailing
spaces in record values.


##### `(filtersub PAT REPL STR)`

Replace PAT with REPL if STR matches PAT; return nil otherwise.


##### `(foldl F Z V)`

Apply the two-argument function F to all elements of V, starting at the
left with `(F Z <first>)`.  If V is empty, return Z.


##### `(foldr F Z V)`

Like `foldl`, but starting from the right with `(F <last> Z)`.


##### `(format STR)`

Return a SCAM literal that evaluates to VALUE, using the "friendliest"
representation available.


##### `(format-add FUNC)`

Register a formatting function that will be used by `format`.


##### `(identity A)`

Return A.


##### `(index-of VEC ITEM)`

Return the index of ITEM in VEC, or 0 if ITEM is not found.


##### `(indices LST)`

Return a vector of the indices (1, 2, ...) of words in word list (or vector)
LST.


##### `(intersperse VALUE VEC)`

Insert VALUE into VEC between every two adjacent items.  If VEC is empty,
the result is empty.  Otherwise, the result has one less than twice as
many elements as VEC.


##### `(last VEC)`

Return the last item in vector VEC.


##### `(memoize FUNCNAME)`

Memoize a function that accepts up to three arguments.


##### `(numeric? S)`

Return S if S is a valid numeric literal in SCAM, nil otherwise.


##### `(printf FMT ...VALUES)`

Display a message to stdout, followed by a newline.  See `vsprintf` for
handling of FMT and VALUES.


##### `(repeat-words V N)`

Return a list of N words, constructed by appending copies of V.
N must be an integer; if less than one, the result is empty.


##### `(reverse LIST)`

Reverse word list (or vector) LIST.


##### `(see SUBSTR STR)`

Return 1 if SUBSTR appears within STR.  Print a diagnostic otherwise.
This is intended for use in unit tests, as follows:

    (expect 1 (see SUBSTR STR))


##### `(select-vec FN LIST)`

Return a vector of all members of VEC for which (FN member) is non-nil.


##### `(select-words FN LIST)`

Return a list of words in LIST for which `(FN <word>)` is non-nil.


##### `(sort-by KEY-FUNC VALUES)`

Sort a vector VALUES in order of increasing keys, where the key for each
item `i` is given by `(KEY-FUNC i)`.  As with `sort`, duplicates are
eliminated, but this applies to the original values, not the keys.  Key
values must not contain ASCII control characters other than TAB.


##### `(split DELIM STR)`

Split STR at each occurrence of DELIM.  Returns vector whose length is
one more than the number of occurrences of DELIM.


##### `(sprintf FMT ...VALUES)`

Like `vsprintf`, but values are provided as separate arguments.


##### `(strip VEC)`

Remove redundant spaces from a vector or list.

Consecutive spaces and tabs will be collapsed to a single space and
leading and trailing spaces will be removed.  Newline characters are
not disturbed.


##### `(uniq VEC)`

Return the unique members of VEC *without* re-ordering.  The first
occurrence of each member is retains.  This can be applied to word lists
or dictionaries as well.

The `sort` function returns unique items and is much faster, but it does
not preserve ordering.


##### `(urange MIN MAX)`

Return a list of integers in the range MIN..MAX (inclusive).

MIN and MAX are non-negative integers in "plain" decimal format (no
scientific notation or decimals).

Memory requirements and execution time are proportional to MAX, not
(MAX - MIN).


##### `(vec-intersect A B)`

Return entries in vector A that also appear in vector B.
This may also be applied to dictionaries.


##### `(vec-or VEC)`

Return the first non-nil member of VEC.


##### `(vec-subtract A B)`

Return entries in vector A that do not appear in vector B.
This may also be used to applied to dictionaries.


##### `(vsprintf FMT VALUES)`

Expand FMT, replacing escape sequences with values from vector VALUES,
returning the resulting string.

The following escape sequences are supported:
-  `%s` -> value
-  `%q` -> `(format value)`


##### `(vsprintfx FMT VALUES CODES FMT-FN)`

Like `vsprintf`, but without any built-in notion of format
codes.  Instead it accepts two additional arguments:

CODES = list of supported format codes, e.g. "s q" for "%s" and "%q".\
FMT-FN = a function that formats a value, given a format code.  It is
   called as (FMT-FN CODE VALUE-VEC) where VALUE-VEC is a demoted value,
   and returns a vector of strings (which will be concatenated).


##### `(while PRED DO INITIAL)`

Recursively apply FN to VALUE until `(PRED result)` is nil, then return
the final value.


##### `(word-index? N)`

Return non-nil if N is safe to pass to WORD or WORDLIST.  This means it
consists only of decimal digits and is non-zero.


##### `(xor A B)`

Return the parameter that is not nil (unless both or none are nil).


# getopts: Command Line Options Parser

## Exports

##### `(getopts ARGV OPTS)`

Parse command line options.

ARGV = argument vector, as supplied to `main`\
OPTS = a string of option specifiers\
Result = a dictionary

`ARGV` is a vector of command line arguments that will be parsed as a
sequence of options, option values, and/or non-option arguments.
Generally, options may appear in any order, before or after non-option
arguments, but an argument of `--` indicates that all subsequent
arguments are to be treated as non-option arguments.

The result is a dictionary that maps each option name to a *vector* of
values, or nil.  If an option was specified more than once in `OPTS`, the
vector will hold one eleent for each occurrence.

The key `"*"` holds all non-option arguments.

If errors were encountered, the key `"!"` holds a vector of
`GetoptsError` records:

 - `(MissingArg OPT)` : Option specifier `OPT` describes an option that
   takes an argument, but the option appeared in the last element of
   `ARGV`, so its argument is missing.
 - `(BadOption ARG)` : Argument `ARG` began with "-" but did not match any
   option specifiers.

`OPTS` describes the options that may be provided and whether or not
values are expected with them.  Each word in `OPTS` is an "option
specifier"; it begins with `-` or `--`, followed by an option name, and
optionally ending with `=`.  Option names may not contain `%`, `!`, `*`,
or whitespace.

If an option specifier ends in `"="`, it indicates that the option (when
found in `ARGV`) will be followed by another argument that contains the
value to be associated with the option.  When an option specifier does
not end in `"="`, value `1` is supplied for each occurrence of the
option.

Example:

    > (getopts ["a" "-f" "-f" "--g" "x" "b c" "--" "-f"]
    +          "-f --g= -h")
    {*: ["a" "b c" "-f"], f: [1 1], g: "x"}


# Intrinsics

There is no "intrinsics" module; all these exports are defined by the
SCAM language itself and are available to a program without any `require`
statement.

Intrinsic symbols fall into three different categories:

 - Special forms
 - Manifest functions
 - Manifest macros

Manifest functions and macros are like other functions and macros in
SCAM, except that they are provided by the language itself.  Special
forms are not functions, so they do not have values and cannot be passed
to other functions.

## Functions Matching Make Primitives

## Special forms

## SCAM Runtime Functions

## Exports

##### `(.. ...VALUES)`

This special form concatenates all of its arguments.


##### `(._. ...VALUES)`

This special form concatenates all of its arguments, separating them with
a single space character.


##### `(? FN ...ARGS)`

Call `(FN ...ARGS)` with tracing.

On entry to FN the function name and arguments are displaced, and on exit
the return value is displayed.  For example, in the REPL:

    > (define (f x) (+ x 1))
    > (f 1)
    2
    > (? f 1)
    --> (f 1)
    <-- f: 2
    2

`FN` may be a macro, in which case the function value of the macro will
be invoked, which will change the order of evaluation and potentially
change the number of times arguments are evaluated (to exactly once,
versus zero or more in the case of a direct macro invocation).


##### `(abspath PATHS)`

For each file name in PATHS, convert relative paths to absolute paths.
The file names do not need to refer to an existing file or directory.


##### `(addprefix PREFIX LIST)`

Add PREFIX to the start of each word in LIST.


##### `(addsuffix SUFFIX LIST)`

Add SUFFIX to the end of each word in LIST.


##### `(append-for (TARGET VECTOR) ...BODY)`

`append-for` is similar to `for` but it appends together all of the (vector)
values of BODY.  This is functionally similar to what is called `concat-map`
in some other languages.

    > (append-for (x [[1 2] [3 4]])
    +     x)
    "1 2 3 4"
    > (append-for (x [7 1 5 3])
    +    (if (> x 3) [x]))
    "7 5"


##### `(apply LAMBDA VEC)`

Call LAMBDA, passing as arguments the members of the vector VEC.

Example:

    > (apply nth [3 "a b c d"])
    "c"


##### `(at-exit FUNC)`

Add FUNC to a list of functions that will be run after `main` exits.
The earliest-registered functions will be called last.  Note that
FUNC is a function *value*, not a function name.

If FUNC has already been registered, it will not be added again.


##### `(basename PATHS)`

Remove the file extension from each word in PATHS.

See also: `path-basename`


##### `(begin ...EXPRS)`

Encloses a *block* of expressions.  A block is a sequence of expressions
that are evaluated in order.  The result of that last expression is
returned (or nil if no expressions are given).


##### `(bundle MODULE &PRIVATE?)`

Include a module in the program.  Like require, it causes compilation and
testing of the module, but it does not load the module or imports its
symbols.  This is valuable for programs that use `compile` and `repl` and
want to make one or more modules available to code they compile (e.g.
the SCAM compiler itself).

The `&private` flag causes private symbols also to be included, so that
`(require MODULE &private)` can be used on a bundled module.


##### `(case VALUE ...CLAUSES)`

Match a record value with its constructor.

Example:

    (case shape
       ((Square x) (^ x 2))
       ((Rectangle x y) (* x y))
       ((Triangle base height) (/ (* base height) 2))
       (else 0))

See the [language reference](reference.md#records) for more examples and
details.


##### `(concat ...VALUES)`

This special form concatenates all of its arguments.  This is
equivalent to `..`.


##### `(concat-for (TARGET VECTOR ?DELIM) ...BODY)`

`concat-for` is similar to `for` but it concatenates the values of BODY.
If `DELIM` is not present in the source, then it defaults to a single
space.

    > (concat-for (x [1 2 3] ";") (wordlist 1 x "a b c"))
    "a;a b;a b c"


##### `(cond ...CLAUSES)`

This special form expresses conditional execution of an arbitrary number
of possible blocks of code.  Each CLAUSE takes the form:

    (CONDITION ...EXPRS)

Example:

    (cond ((filter "foo" a)  "Found FOO")
          ((filter "bar" a)  "Found BAR")
          ((filter "baz" a)  (print "BAZ") "Found BAZ")
          (else              "Found NOTHING"))


##### `(current-env)`

This special form evaluates to the data structure that describes the lexical
environment at the point where it is invoked.  (See `gen.scm` for details of
this structure.)


##### `(current-file)`

This special form evaluates to the current file name.  Ordinarily, this
will refer to the location in the source file where the `(current-file)`
call appears, but when it appears within a macro it refers to the
location at which the macro was expanded.


##### `(current-file-line)`

This special form evaluates to `FILENAME:LINE:COL` describing the
"current" position in the program.  Ordinarily, this will refer to the
location in the source file where the `(current-file-line)` call appears,
but when it appears within a macro it refers to the location at which the
macro was expanded.


##### `(data NAME ...CTORS)`

Declare a record data type.

CTORS is a sequence of `(NAME ...ARGS)` expressions that declare data
constructors.  Records are discussed further in the [language
reference](reference.md#records).


##### `(declare ...FORMS)`

Declare a function, variable, or macro.

This special form takes two forms:

    (declare NAME FLAG...)             ; global data variable
    (declare (NAME PARAM...) FLAG...)    ; global function variable

The `declare` special form declares a global variable without assigning
a value.  This is usually used to access non-SCAM functions, or when
mutually recursive functions are defined.


##### `(define ...FORMS)`

Declare and define a function, variable, or macro.

This special form takes several forms:

    (define NAME FLAG... VALUE)              ; global data variable
    (define (NAME PARAM...) FLAG... BODY)    ; global function variable
    (define `NAME EXPR)                      ; symbol macro
    (define `(NAME PARAM...) FLAG... BODY)   ; compound macro

The `define` special form adds a name to the environment and associates
it with a definition.  The defined name will be visible to subsequent
expressions in the same block, and the definition supersedes any
previous definitions associated with the same name.

See `lambda` for descriptions of the `PARAM` syntax.

The `&public` flag may be included in `FLAG...`.  This indicates that the
symbol should be visible outside of the file in which it is defined.


##### `(defmacro (NAME ARGNAME) BODY)`

Declare an *executable macro*.  An executable macro is a function that
transforms syntax.  It takes one argument, a form, and returns a
different form.


##### `(demote VALUE)`

`demote` encodes any value as a word so that it may be embedded in a word
list.  It is used internally to construct vectors.


##### `(dir PATHS)`

Get the directory of each file path in word list PATHS.

    (dir "a/b c")  -->  "a/ ./"

See also: `notdir`, `path-dir`.


##### `(error MESSAGE)`

Terminate execution of the program with a non-zero status code, writing
`MESSAGE` to stderr.


##### `(filter PATTERNS LIST)`

Get all words in LIST that match PATTERNS.  Each word in PATTERNS is
compared against the words in LIST, and is considered a match when it is
equal, treating the first `%` character in a pattern as a wildcard.


##### `(filter-out PATTERNS LIST)`

Get all words in LIST that do *not* match PATTERNS.


##### `(findstring SUB STR)`

If SUB occurs within STR, return SUB.  Otherwise return `nil`.


##### `(first VEC)`

Get the first element of VEC.


##### `(firstword LIST)`

Get the first word in LIST.


##### `(for (TARGET VECTOR) ...BODY)`

`for` iterates over items in a vector, constructing a new vector.

`BODY` is evaluated in the scope of the variables named in TARGET, which
can be either a symbol or a [destructuring target
](reference.md#destructuring).

Example:

    > (for (x [[1 2] [3 4]])
    +    (reverse x))
    [[2 1] [4 3]]


##### `(foreach (TARGET LIST ?DELIM) ...BODY)`

The `foreach` special form iterates over a list, evaluates BODY (a sequence
of expressions) once for each word, and constructs a new word list from the
results of each evaluation.

`BODY` is evaluated in the scope of variables named in TARGET, which can
be either a symbol or a [destructuring
target](reference.md#destructuring).

    > (foreach (x "1 2 3") (1+ x))
    "2 3 4"

`DELIM` specifies the separator that will appear between elements of the
*resulting* list.  This defaults to a single space when `DELIM` is
absent.  When it is present and evaluates to `nil`, all element results
will be concatenated.


##### `(if COND THEN-EXPR [ELSE-EXPR])`

This special form conditionally executes either THEN-EXPR or ELSE-EXPR.
First, COND is evaluated.  If non-nil, THEN-EXPR will be evaluated and used
are the value for the `if` expression.  Otherwise, if ELSE-EXPR is present
it is evaluated and used, and if not `nil` is used.


##### `(join LIST-A LIST-B)`

Concatenate the respective words in LIST-A and LIST-B.


##### `(lambda (...PARAMS) BODY)`

A `lambda` expression evaluates to a function value.

`...PARAMS` is zero or more *targets* that name the formal arguments,
followed by zero or more *optional* parameters and then perhaps one
*rest* parameter.

A target is a symbol (not beginning with `...` or `?`) or a
[destructuring target](reference.md#destructuring).

An optional parameter is a symbol that begins with `?`.  Optional
parameters may be omitted by callers.

A rest parameter is a symbol that begins with `...`.  Rest parameters
capture, as a vector, all subsequent arguments passed to the function.
Callers may omit any of the arguments captured by a rest parameter.

`BODY` is a block of one or more expressions (see [`begin`](#begin) )
that will be executed when the function is called. The initial environment
of `BODY` contains bindings for the arguments names to the values passed
to the function.


##### `(lastword LIST)`

Get the last word in LIST.


##### `(let (...BINDINGS) ...BODY)`

This special form assigns names to values.  BINDINGS is a sequence of
`(TARGET VALUE)` pairs.  Each TARGET can be either a symbol or a
[destructuring target](reference.md#destructuring).

BODY (a sequence of expressions) is evaluated in an environment in which
every name in each TARGET is bound to its corresponding value.  The
value of the last expression in BODY is returned.

`let` is implemented in terms of `lambda`, and is equivalent to:

    ((lambda (NAME1 NAME2 ...) BODY) (VALUE1 VALUE2 ...))


##### `(let& (...BINDINGS) ...BODY)`

Declare symbol macros.

`let&` is a "lazy" let.  It binds the names to symbol macros instead of
local variables.  It also differs from `let` in that each expression is
evaluated in the context of the previous bindings -- more like Scheme's
`let*`.  The following expression:

    (let& ((NAME EXPR))
      BODY)

... is equivalent to the following:

    (begin
      (declare `NAME EXPR)
      BODY)

Since `let&` constructs symbol macros, each bound expression is not
always evaluated exactly once, as with `let`.  Instead, each expression
is evaluated once each time its associated name is evaluated within
`BODY` -- perhaps zero times, perhaps many more.

The `let&` form generally has lower overhead than `let`, since it does
not involve an anonymous function call (as does `let`).


##### `(let-global (...BINDINGS) ...BODY)`

This form modifies the value of some number of global variables *during
the execution of BODY*. Afterwards, the original values are restored.
Note that, unlike `let` or `let&`, the variables must already be in
scope.

BINDINGS is a sequence of `(TARGET VALUE)` pairs.  Each TARGET can be
either a symbol or a [destructuring target](reference.md#destructuring).
Each name mentioned in TARGET must identify a previously declared global
variable.

This expression evaluates to the value of the last expression in BODY.


##### `(not A)`

Logically invert A.  If A is `nil`, return 1.  Otherwise, return `nil`.


##### `(notdir PATHS)`

Return the filename portion of each path in word list PATHS.

    (notdir "a/b c")  -->  "b c"

See also: `dir`, `path-notdir`.


##### `(nth INDEX VEC)`

Returns the value stored at index INDEX (1-based) in vector VEC.


##### `(nth-rest N LIST)`

Get the tail of LIST, starting at the Nth element (1-based).


##### `(or ...EXPRS)`

Expressions in `...EXPRS` are evaluated sequentially until a non-`nil`
value is encountered.  The first non-`nil` value is returned; if all are
`nil`, `nil` is returned.


##### `(patsubst PAT REPL LIST)`

Replace PAT with REPL in LIST.  Patterns use the first `%` as a wildcard,
and a corresponding `%` in REPL will be replace with what the wildcard in
PAT matched.  See the GNU make documentation for subtleties.


##### `(print ...VALUES)`

Concatenate all values and write them to `stdout`.


##### `(promote VALUE)`

`promote` reverses the encoding done by `demote`.


##### `(realpath PATHS)`

For each file name in PATHS, resolve the name to a form without `.` or
`..` path elements or symbolic links.  See the UNIX `realpath` C function
for details.


##### `(require MODULE &PRIVATE?)`

The `require` special form provides access to functionality defined in
other modules.  When evaluated, it will load and execute the module
(unless it has already been required elsewhere in the program.)  Symbols
that have been declared as `&public` in the top-level of the required
module are "imported" into the current environment, making those symbols
visible to expressions that follow the `require` form, up to the end of
the enclosing block.

`(require MODULE &private)` is intended for use by unit test modules.
This will import all symbols defined in the top-level of the required
module (not just the `&public` ones).  Additionally, the qualification
step will not be required.  (See "qualification", below.)

When `MODULE` is one of the [standard library names](#scam-libraries), the
standard library will be supplied by the compiler.  Otherwise, `MODULE`
must end in `.scm` and identify a SCAM source file.  If it is a relative
path, it is treated as relative to the directory containing the requiring
file.  If no such file exists, the directories listed in `SCAM_LIBPATH`
(colon-delimited) are tried, in order, until a matching file is found.

When `MODULE` identifies a source file, that source file will be compiled
to determine its exports before compilation of the requiring module can
continue.  In turn, modules required by `MODULE` will also have to be
compiled in order to build `MODULE`, and so on.  Compilation results are
[cached](reference.md#cached-results) to avoid exponential build times.

**Qualification:** Each module source file may be accompanied by a
qualification test: a source file whose name is determined by adding `-q`
prior to the `.scm` extension.  For example, `foo-q.scm` is the
qualification test for `foo.scm`.  When a module is required, its
qualification test (if present) will be built and executed before
compilation of the requiring module continues.  If the qualification test
terminates with a non-zero exit code, it is considered a test failure and
compilation stops.  (Note that qualification test files must use the
`&private` flag when requiring the module they test in order to avoid a
dependency loop.)


##### `(rest VEC)`

Remove the first element from vector (or list) VEC.


##### `(rrest VEC)`

Remove the first two elements from vector (or list) VEC.


##### `(set NAME VALUE ?RETVAL)`

The `set` special form assigns a value to a previously declared global
variable.

NAME is given as a symbol, not a string. For example:

    (set var 12 nil)

The `set` expression returns `RETVAL` (or "" if `RETVAL` is not provided).


##### `(shell COMMAND)`

Execute COMMAND using the default shell as specified by the SHELL
variable (which is inherited from the SHELL environment variable).  The
data written to `stdout` by the COMMAND is captured, trailing newlines
are removed, and remaining newlines are converted to spaces, and the
result is returned by `shell`.


##### `(sort LIST)`

Sort the words in LIST in increasing lexicographical order, and
eliminate duplicate entries.


##### `(subst FROM TO {FROM TO}... VALUE)`

This special form replaces substrings with replacement strings within the
given VALUE.  For example:

    > (subst 2 3 1 2 12)
    23


##### `(suffix PATHS)`

Return the file extensions of all file names in PATHS.


##### `(when COND ...BODY)`

This special form is equivalent to `(if COND (begin ...BODY))`.


##### `(wildcard PATTERNS)`

Get files that match PATTERNS.  Patterns are delimited by whitespace
characters, except that a whitespace character preceded by a backslash
character will be treated as literal.

All matches are returned as a word list; whitespace characters within a
matching file name are *not* escaped.  (Good luck with that.)


##### `(word N LIST)`

Return the Nth word in LIST.  If N is greater than the length of the
list, return `nil`.  If N is less than 1, terminate the program with an
error message.


##### `(wordlist A B LIST)`

Extract the words in LIST from index A to index B, inclusive.  Extraneous
spaces between words are retained.  If B is less than A, `nil` is returned.

If A is less than 1 or B is less than zero, the program will be
terminated with an error message.


##### `(words LIST)`

Return the number of words in LIST.


# io: File I/O and Shell Interaction

## Exports

##### `(chmod-file FILENAME MODE)`

Modify file mode.  Return nil on success, description on error.
MODE is as defined by the `chmod` command.


##### `(clean-path PATH)`

Remove redundant "." and ".." path elements and repeated "/" characters
from an absolute or relative path.  PATH may include whitespace.


##### `(cp-file SRC DST ?MAKE-DST-DIR)`

Copy file SRC to DST.  Return nil on success, description on error.


##### `(cp-file-atomic SRC DST ?MAKE-DST-DIR)`

Copy file SRC to DST.  Return nil on success, description on error.

Operation is atomic on POSIX file systems -- that is, if DST is opened
and read by another process, it will either see the previous contents of
DST or an entire copy of SRC (never a partial copy).  A temporary file
(in the same directory as DST, and with a name based on DST) will be used
for this purpose.


##### `(escape-path PATH)`

Escape a relative path or absolute path, so that the result is:
 - safe as a sub-directory (has no "..", and is not an absolute path)
 - a word (contains no spaces)
 - directly usable with `filter` (contains no "%")
 - safe to include in an "include ..." directive (no globbing chars)
 - safe to use in a make rule without escaping
 - unique (the encoding can be reversed)


##### `(file-exists? FILENAME)`

Return FILENAME if file FILENAME exists.  The `wildcard` built-in
function is a faster alternative, but it caches results and will not
reflect files created/deleted when the program is running.


##### `(fprintf FD FORMAT ...VALUES)`

Format text and write to a file descriptor, 0 through 8.  See `vsprintf`
for handling of FORMAT and VALUES.  Unlike `printf`, no trailing newline
is appended.


##### `(get-tmp-dir ?TMPL)`

Obtain a directory underneath the build directory, or, if not running
in the context of a build (as "-q.scm" files do) then return ".scam/".
If TMPL is given, a new directory is created under the build directory
and returned, using TMPL as a template for the `mktemp` command.

Result ends in "/".


##### `(getline PROMPT)`

Read one line from `stdin`.

Note: On MacOS, input lines longer than 1023 characters will cause bad
things to happen.


##### `(hash-file FILENAME)`

Return the hash of one file (see `hash-files`).


##### `(hash-files FILENAMES)`

Hash multiple files, returning a dictionary mapping file names to hash
values.  Hash values are 16 bytes long.  The selection of which hash
algorithm to use depends on what is available in PATH; it is guaranteed
to remain the same for the duration of the program's execution.


##### `(hash-output CMD-FMT ...ARGS)`

Execute shell command, hash what it writes to `stdout`, and return the
hash.

CMD-FMT = format string as per `io-vsprintf` \
ARGS = arguments for CMD-FMT


##### `(io-sprintf FMT ...ARGS)`

[See `io-vsprintf`.]


##### `(io-vsprintf FMT ARGS)`

Format a string, similarly to vsprintf, but with the following format
sequences supported:

 - `%s` : the argument is output literally
 - `%A` : the argument is quoted for a POSIX shell
 - `%V` : the argument is treated as a vector of strings, each to be
          quoted as an argument to a POSIX shell
 - `%F` : the argument is quoted for a POSIX shell using `quote-sh-file`.


##### `(mkdir-p DIR)`

Create directory DIR and parent directories, if necessary.


##### `(mv-file FROM TO)`

Move file FROM to TO.

On success, return nil.  On failure, return an error description.


##### `(path-basename PATH)`

Remove the extension from NAME.  This is like the Make builtin `basename`
except that this properly handles a name with whitespace and does not
operate on a list of words.


##### `(path-dir PATH)`

Return the directory portion of a path.  This is like the Make builtin
`dir` except that this properly handles a path with whitespace and does
not operate on a list of words.


##### `(path-notdir PATH)`

Return the file portion of a path.  This is like the Make builtin
`notdir` except that this properly handles a path with whitespace and
does not operate on a list of words.


##### `(pipe STDIN FMT ...ARGS)`

Execute a command, providing STDIN as input, capturing `stdout` and `stderr`.
Return the exit status and output.  The output is returned unmolested,
except that NUL bytes may result in truncated lines.

STDIN = bytes to provide as input to the command.  If nil, /dev/null is
   supplied.  The size of STDIN may be limited by the maximum command size.\
FMT ...ARGS = arguments passed to `io-vsprintf` to construct the command.

Result = [STATUS STDOUT STDERR]


##### `(quote-sh-arg ARG)`

Quote argument ARG for POSIX shells.


##### `(quote-sh-file FILENAME)`

Quote FILENAME for POSIX shells and ensure it does not begin with '-'.


##### `(read-file FILENAME)`

Read the contents of file FILENAME and return it as a string.


##### `(read-lines FILENAME ?START ?END)`

Read contents of file FILENAME and return a vector of lines.  The number
of elements in the resulting vector is one more than the number of
newlines in the file.

Return `nil` if the file is not readable.


##### `(resolve-path DIR PATH)`

Combine a directory name and a path (relative or absolute).


##### `(save-blob DIR-NAME DATA)`

Write DATA to a file whose name is a hash of DATA, in directory DIR-NAME.
Return the path to the new file.


##### `(shell-lines CMD-FMT ...ARGS)`

Execute command, returning data written to `stdout` as a vector of
lines, split at "\n" characters.  To obtain the original output as one
string, do the following:

    (concat-vec RESULT "\n")

CMD-FMT = format string as per `io-vsprintf` \
ARGS = arguments for CMD-FMT

Note: Zero bytes in the output may result in truncated lines.


##### `(shellf CMD-FMT ...ARGS)`

Format a command using `io-vsprintf` and execute it using `shell`.


##### `(unescape-path LOC)`

Undo `escape-path`.


##### `(vfprintf FD FORMAT VALUES)`

See `fprintf`


##### `(write FD DATA)`

Write DATA to a file descriptor FD, 0 through 8.

Result is `nil` on success; non-nil if the file descriptor is bad.


##### `(write-file FILENAME DATA)`

Write DATA to file FILENAME.

On success, return nil.  On failure, return an error description.


##### `(write-file-atomic FILE-NAME DATA)`

Write DATA to file FILENAME.  The data is first written to a temporary
file which is then renamed to FILENAME, so that another process opening
the file will see either the old contents or (all of) the new contents.

On success, return nil.  On failure, return an error description.


# math: Numeric Operations

The `math` library implements operations on numbers.

Arbitrary-precision arithmetic is supported.  There is no *a priori*
limit imposed on the size of numbers.  Complex numbers are supprted as
"first-class" numbers -- there is not a separate set of complex-specific
functions.

## Numbers

Numbers are represented as strings of decimal digits, with an optional
sign, decimal point, E-notation suffix, and complex component.  More
formally:

    Number  := Float | Float "i" | Float PlusMin UFloat "i"
    Float   := "-"? UFloat
    UFloat  := Integer ("." Integer)? E?
    Integer := ( "0" | "1" | ... | "9" )+
    E       := ("E" | "e") PlusMin? Integer
    PlusMin := ("+" | "-")

Strings not conforming to the above syntax are treated as non-number
values.  Functions in this library generally return `"NaN"` when numeric
arguments are supplied non-number values, or when the results are
otherwise undefined.

## Precision

For many operators -- such as `+`, `-`, `*`, `//`, and `mod` -- the
result is always numerically exact.  Some functions -- like `/`, `log`,
`sin`, etc. -- yield an approximation with a limited number of digits.
These functions accept an optional argument for specifying precision;
otherwise the default is 16 significant digits (slightly more precise
than 64-bit IEEE-754 binary floating point).

Precision can be specified in two ways: significant digits, or place.

1. A positive decimal integer specifies a number of significant digits in
   the result.

2. A non-positive integer, or a non-negative integer preceded by a `+`
   character specifies the *place* (relative to the decimal point) of the
   least significant digit as the place with with value of 10^N.  (Note
   that SCAM numeric literals may not begin with "+", so places beginning
   with "+" must be quoted.)

The functions `round`, `/`, and `get-pi` guarantee rounding to the
*nearest* unit in the least significant digit, but more generally the
guarantee is within one unit of the least significant digit.

Examples:

    (/ 200 3 5)    ->  66.667        5 significant digits
    (/ 200 3 -1)   ->  66.7          10⁻¹ is least significant place
    (/ 200 3 0)    ->  67            10⁰ is least significant place
    (/ 200 3 "+1") ->  70
    (/ 200 3 "+2") -> 100            rounding to nearest 10²
    (/ 200 3 "+3") ->   0            rounding to nearest 10³

## Comparisons

Operators that perform comparisons or rely on then -- `<`, `=`, `min`,
`max`, and others -- treat non-numeric values are less then all numeric
values, but equivalent to all other non-number values.

Complex numbers are ordered "lexicographically": first the real
components are compared, and if equal the imaginary parts are compared.

## Exports

##### `(!= X Y)`

Return 1 if X != Y, nil otherwise.


##### `(* X Y ...OTHERS)`

Return the product of all arguments.


##### `(*~ X Y ?P)`

Compute X*Y to the [precision specified by P](#precision).  The result
will be within one unit of the least significant digit.


##### `(+ X Y ...OTHERS)`

Return the sum of all arguments.


##### `(- X ?Y)`

Return X - Y, or -X if only one parameter is given.

The `(- X)` form does not validate X or canonicalize the result.


##### `(/ X Y ?P ?MODE)`

Return X / Y to the [precision specified by P](#precision).  The answer
will be rounded to the *nearest* unit in the least significant digit.

MODE gives the rounding mode, as documented for `round`.


##### `(// X Y)`

Return floor(X / Y): the largest integer less than or equal to X/Y.


##### `(< X Y)`

Return 1 if X < Y, nil otherwise.


##### `(<= X Y)`

Return 1 if X <= Y, nil otherwise.


##### `(= X Y)`

Return 1 if X = Y, nil otherwise.


##### `(> X Y)`

Return 1 if X > Y, nil otherwise.


##### `(>= X Y)`

Return 1 if X >= Y, nil otherwise.


##### `(^ X Y ?P)`

Compute xʸ to the [precision given by P](#precision).


##### `(abs X ?P)`

Absolute value of a number.

The [precision parameter, P,](#precision) is relevant only when X is a
complex number.  In this case, the magnitude of the number is returned,
which involves an approximation.

When X is not complex, this function does not validate X or canonicalize
the result.


##### `(atan M ?P)`

Return the arctangent of M to the [precision given by P](#precision).

The result is in the range (-π/2,π/2).


##### `(atan2 Y X ?P)`

Return the angle between the X axis and the line from the origin to the
point (X,Y).  (**Note** that Y is the first argument and X is the
second.)

The result is in the range (-π,π).

The [precision is given by P](#precision).


##### `(ceil X)`

Equivalent to (round x 0 "+").


##### `(cos X ?P)`

Compute the cosine of X to the [precision given by P](#precision).


##### `(exp X ?P)`

Calculate eˣ to the [precision given by P](#precision).


##### `(floor X)`

Equivalent to (round x 0 "-").


##### `(frexp10 X)`

Return the fraction and exponent portions of X.

Result = [Ma Ea Mb Eb] where:
   X = a + bi = Ma·10ᴱᵃ + Mb·10ᴱᵇ·i
   Ea, Eb ∈ Integers;  Ma, Mb < 1

When a/b = 0, [Ma Ea]/[Mb Eb] = [0 0].
When X is not a number, Result is nil.


##### `(get-pi ?P)`

Compute π to the [precision given by P](#precision).


##### `(ln X ?P)`

Calculate the natural logarithm of X to the [precision given by
P](#precision).


##### `(log X ?B ?P)`

Calculate the logarithm of X with respect to B, to the [precision given
by P](#precision).


##### `(max X Y)`

Return the larger of X or Y.


##### `(min X Y)`

Return the smaller of X or Y.


##### `(mod X Y)`

Return the remainder of floor(X/Y).

`(mod X Y)` is equal to `(- X (* (// X Y) Y))`.


##### `(num-lex N)`

Convert a number to a string.  The *lexical* sort order of multiple
results corresponds to the *numeric* sort order of the numbers.  In other
words, for two numbers X and Y, LX = `(num-lex X)`, and LY = `(num-lex
Y)`, then:

    (< X Y)  <==>  (sort [LX LY]) == [LX LY]

This can be used with `sort-by` to obtain numeric sort order.  E.g.:

   (sort-by num-lex list)

sorts numbers by their numeric value.  And:

   (sort-by (lambda ([a b c]) (num-lex c)) dict)

sorts vectors by the numeric value of the third element of each vector.


##### `(num-sort V)`

Sort elements of V by the numeric order of the first sub-element.  V may
be a simple list of numbers, or vector of vectors to be sorted by the
first element of each, or a dictionary to be sorted by the numeric value
of each key.


##### `(range X Y ?STEP)`

Return a vector of numbers between X and Y, inclusive, starting at X.

STEP = difference between successive elements, defaults to 1.


##### `(round X ?P ?MODE)`

Round X to the [precision given by P](#precision).

MODE is one of the following:
 - `nil` ⇒ round to the nearest integer, ties to even
 - `"+"` ⇒ round up (ceiling)
 - `"-"` ⇒ round down (floor)
 - `"|"` ⇒ round towards zero (truncate)
 - `"<>"` ⇒ round away from zero

For complex numbers, rounding is applied to the real and imaginary
components.  When the precision is specified in terms of significant
digits, the least significant digit position will be relative to the
larger of the two components.  For example:

    (round 123.456+1.23456i 3)  ->  123+i


##### `(sin X ?P)`

Compute the sine of X to the [precision given by P](#precision).


##### `(sum ...ARGS)`

Sum all numbers in ARGS.  Each argument may be a number, or a vector of
numbers, or a vector of vectors of numbers, and so on.


##### `(trunc X)`

Equivalent to (round x 0 "|").


# memo: Persistent Memoization

See [memo.md](memo.md) for an overview of this module and its usage.
Individual functions are documented herein.

## Exports

##### `(memo-apply FNAME ARGS)`

Call `(FNAME ...ARGS)` or return cached results.

If memoization has been initialized with `memo-on`, and a cached result
is available, and if the operation's IO dependencies are still valid,
then its IO outputs will be replayed and the cached result will be
returned.  Otherwise, the function will be called and its result
returned, and if memoization is intialized, its IO operations and
dependencies recorded.

Note that FNAME is the *native name* of the function, and ARGS must
be a vector, so typical usage will look something like this:

    (memo-apply (native-name func) [arg])


##### `(memo-blob-call FNAME ...ARGS)`

Memoize a function call that might return a large amount of data.  The
return value is stored as an blob in the memo DB directory instead of
being stored directly in the memo DB file.  We assume the blobs are
retained as long as the DB file.


##### `(memo-call FNAME ...ARGS)`

Call `(FNAME ...ARGS)`, or return cached results.


##### `(memo-chmod-file FILENAME MODE)`

Call `chmod-file`, logging the IO as a dependency.  MODE is formatted as
per the `chmod` command.


##### `(memo-drop)`

Discard the result of the currently-being-evaluated memoized function,
preventing it from being persisted.  This is appropriate in the event of
an error or any other case that has resulted in, or will result in,
un-logged or un-replayable IO, or when the cost of logging of further IO
activity and results will probably exceed the benefit.


##### `(memo-hash-file FILENAME)`

Return the hash of the contents of file FILENAME and log the result as a
dependency of the function being recorded.


##### `(memo-io FNAME ...ARGS)`

Perform an IO operation.  Log the results as a dependency of the function
being recorded (if there is one).


##### `(memo-on DBFILE EXPR)`

Evaluate EXPR with memoization initialized.

If a session is already in progress, that session will be used and DBFILE
will be ignored.

If a session is not active, `memo-on` will initiate one prior to the
evaluation of EXPR, using DBFILE as the database, and after the
evaluation of EXPR, it will terminate the session and write any database
changes to DBFILE.

If a memoized function is called when a session is not active, it is a
fatal error.


##### `(memo-read-file FILENAME)`

Read data from FILENAME and log the result as a dependency of the
function being recorded.


##### `(memo-write-file FILENAME DATA)`

Write DATA to FILENAME, logging the IO transaction for playback.  The
limit on the size of DATA is system-specific, but at least 60KB for
any data and 100KB for text files.


# Native

This section describes features that provide access to lower-level
("native") GNU Make features that do not fit nicely into the SCAM
language, and require understanding of Make and some aspects of SCAM's
implementation on Make.  These may be useful when using SCAM to
interoperate tightly with non-SCAM Make code.

There is no "native" module.  These features are SCAM
[intrinsics](#intrinsics), so `(require "native")` is not required.

## Exports

##### `(name-apply FUNC-NAME ARGV)`

Call the function variable whose native name is NAME with elements of
vector ARGV as arguments.  Note: If there are more than 8 arguments, the
remaining arguments will be passed in a vector as the 9th argument (this
is the native calling convention for SCAM-compiled functions).


##### `(native-bound? VAR-NAME)`

Return 1 if native variable VAR-NAME has been assigned a value (as a data
or function variable), or `nil` if unassigned.


##### `(native-call FN-NAME ...ARGS)`

Call a Make function names FN-NAME, passing arguments ARGS.  This
compiles to `$(call FN-NAME,...)`.


##### `(native-eval STR)`

Evaluate STR as GNU Make source.  This compiles to `$(eval STR)`.


##### `(native-flavor VAR-NAME)`

Describe the flavor of native variable VAR-NAME, as does `$(flavor
VAR-NAME)` in Make.  One of:

 * `"simple"`
 * `"recursive"`
 * `"undefined"`


##### `(native-name VAR)`

Get the *native name* of a SCAM global variable, function, or a built-in
function.  VAR is the symbol that names the variable, not an expression
that will be evaluated.

The native name is the variable name as it appears in GNU Make.  The
difference between the SCAM name and the native name is a namespace
prefix that SCAM prepends to avoid conflicts with variables in the Make
environment.  The namespace prefix also avoids conflicts between SCAM
user functions and function in the SCAM compiler itself.


##### `(native-origin VAR-NAME)`

Describe the GNU make origin of a variable. VAR-NAME is an expression
that evaluates to the name of the variable  Origin
values include: `"undefined"`, `"file"`, `"command line"`, `"automatic"`,
... .  See GNU Make docs of `$(origin ...)` for more.


##### `(native-value VAR-NAME)`

Return the value of a variable.  VAR-NAME is an expression that evaluates
to the name of the variable.  This compiles to `$(value VAR-NAME)`.


##### `(native-var VAR-NAME)`

Evaluate a GNU Make variable.  Unlike `value`, native-var will trigger
expansion of recursive variables.  This compiles to `$(VAR-NAME)`.  Note:
VAR-NAME may not contain literal balanced parentheses.


##### `(set-native VAR-NAME VALUE ?RETVAL)`

Assign VALUE to a Make variable VAR-NAME using a "simple" assignment
(versus "recursive").  In SCAM, this is called a "data" variable (versus
"function").  This will replace any data or function variable binding for
VAR-NAME.


##### `(set-native-fn FUNC-NAME VALUE ?RETVAL)`

Assign VALUE to the Make variable FUNC-NAME using a "recursive"
assignment.  In SCAM, this is called a "function" variable (versus
"data").  This will replace any data or function variable binding for
FUNC-NAME.

Function variables cannot store values with complete fidelity -- the
value read back using `(native-value FUNC-NAME)` may not be exactly the
same.  However, it is guaranteed that when a SCAM function value is
assigned to a function, the variable's *behavior* (when called as a
function) will be as expected; and the value when read back using
`(native-value ...)` will be functionally equivalent to the original SCAM
function.

Function names cannot begin or end in spaces, and other limitations may
apply depending on the version of Make, but any valid SCAM symbol will
work.


# peg: PEG Parser Generator

The peg module exports *generators* that create parsing functions.

A *parsing* function attempts to "recognize" or "match" a syntactic
construct (a "pattern") within a subject (a sequence of symbols).  On
success, it may "consume" zero or more symbols.

The generators `peg-p` and `peg-empty` construct primitive parsing
functions, recognizing just 1 and 0 symbols, respectively.  Other
generators like `peg-and`, `peg-or`, and `peg-*` can be used to
construct more complicated parsing functions from these primitives.

Concretely, parsing functions have this prototype:

    (func subject start) -> [next ...captures] | nil

SUBJECT is a vector of symbols describing the string.  Before parsing,
text must be converted to a vector of symbols.  The `lex` and
`gen-lex` functions can be used for this purpose.

START and NEXT are indices into the SUBJECT vector.  The difference
between NEXT and START is the number of symbols consumed by the match.

CAPTURES is the vector of values produced by the parsing function.

## Exports

##### `(gen-lex TOKENS)`

Return a function that converts text to a vector of symbols.  See `lex`.


##### `(lex TEXT TOKENS)`

Convert text to a vector of symbols.  TOKENS is a vector including
strings that are symbols of interest to the parsing functions and/or
strings that delimit those symbols.

See also `un-lex`.


##### `(peg-* PF)`

Construct a PEG zero-or-more repetition.

Return a parsing function that will call PF sequentially until it fails,
and then succeed.  The resulting position will be what was returned by
the last successful match (or the starting position if none matched), and
the resulting captures will be all captures from successful matches,
appended.


##### `(peg-+ PF)`

Construct a PEG one-or-more repetition.

See `peg-*`.


##### `(peg-? PF)`

Construct a PEG optional match.

Return a parsing function that will always succeed, returning PF's results
if PF succeeds, or returning the starting position and no captures
otherwise.


##### `(peg-and ...PFS)`

Construct a PEG sequence.

Return a parsing function that will call parsing functions in PFS, one
after another, until one fails.  After each success, the next function
will be called with the remaining un-consumed symbols.  If all functions
in PFS succeed, the resulting position will will be the position
resulting from the final match, and the captures returned will be all
captures from all functions, appended.


##### `(peg-at PF)`

Construct a PEG positive lookahead.

Return a parsing function that will succeed if PF succeeds, but which
will not consume any symbols or produce any captures.


##### `(peg-c NAME PF)`

Construct a symbol capture.

Return a parsing function that succeeds when PF succeeds, and on success,
adds to the set of captures a dictionary pair whose key is NAME and whose
value is a vector of all matched symbols.


##### `(peg-empty ?CAPS)`

Construct a PEG empty string.

Return a parsing function that always succeeds, consuming no symbols,
with captures CAPS.


##### `(peg-not PF)`

Construct a PEG negative lookahead.

Return a parsing function that will succeed if PF fails and fail if PF
succeeds.


##### `(peg-or ...PFS)`

Construct a PEG prioritized choice.

Return a parsing function that will call parsing functions in PFS, one
after another until one succeeds.  It returns the first successful
result, or `nil` if none of them succeed.


##### `(peg-p IN ?OUT ?CAPS)`

Construct a PEG terminal symbol.

Return a parsing function that will succeed and consume a single symbol
when `(filter IN (filter-out OUT [SYMBOL]))` is true.  On success, its
captures will be CAPS.

Examples:

 - `(peg-p "%")` matches any symbol.
 - `(peg-p "%" nil [1])` matches any symbol, returning the capture [1].
 - `(peg-p "%" "\n")` matches any symbol except `"\n"`.


##### `(un-lex SUBJ)`

Recover original text from a string of symbols.


# repl: Interactive mode for SCAM

REPL mode reads lines of text from `stdin`, evaluating expressions and
displaying results and errors.  Typing `:q<RETURN>` or `Ctrl-D` will
exit REPL mode.  Typing `?<RETURN>` will show a command reference.

## Exports

##### `(repl ?BUILD-DIR ?PROMPTS ?LIBS)`

Enter REPL mode, and return when the user exits with `:q` or `Ctrl-D`.

BUILD-DIR = [build directory](#build-directory); `nil` for default.\
PROMPTS = [P1 P2]; P1 is shown when awaiting an expression; P2 is
   shown when awaiting completion of an expression.  If `nil`, default
   values will be used.\
LIBS = libraries to load and include in the initial environment;
   nil => use the default libraries; `"-"` => none.


##### `(repl-ep TEXT ?BUILD-DIR ?IS-QUIET ?LIBS)`

Evaluate TEXT and print results and errors as REPL mode does.

TEXT = SCAM source text containing zero or more expressions.\
BUILD-DIR = [build directory](#build-directory); `nil` for default.\
IS-QUIET = non-nil to suppress compilation progress messages.\
LIBS = libraries to require prior to evaluating TEXT; nil => use the
       default libraries; `"-"` => none.

Result = non-nil on error.


# string: String Manipulation

The `string` library provides some common string manipulation functions
that are not available as builtins.

## Exports

##### `(bytes-from-bytecodes CODES)`

Convert byte codes into a vector of single-byte strings.

CODES = a vector of byte values (numbers from 1 to 255).  Non-negative
   values out of range will be ignored.  Negative values will result in a
   fatal error.


##### `(gen-polysub FROMS TOS ?INPUT)`

Construct a function that performs a number of substitutions.  The
returned function accepts one argument and returns the result of the
substitutions.

FROMS = a vector of substrings to be replaced.\
TOS = a vector of corresponding replacements.\
INPUT = if non-nil, a lambda expression that will transform the
  input string before the substitutions.


##### `(string-from-bytecodes CODES)`

Construct a string from a vector of byte values.  This reverses
`string-to-bytecodes`.

CODES = a vector of byte values (numbers from 1 to 255).  Non-negative
   values out of range will be ignored.  Negative values will result in
   fatal error.


##### `(string-len S)`

Return the number of *characters* in S.  UTF-8 encoding is assumed.


##### `(string-lower STR)`

Convert letters to lower case.  Only ASCII letters are supported.


##### `(string-repeat STR NUM)`

Return a string that consists of NUM copies of STR concatenated.


##### `(string-slice FIRST LAST STR)`

Extract a substring, given start and end character indices.  The range is
inclusive and 1-based.  When LAST is less than FIRST, an empty string is
returned.

FIRST = index of first character to include (1 or greater).\
LAST = index of last character to include (0 or greater).


##### `(string-to-bytecodes STR)`

Get the numeric indices of all *bytes* in STR.  The result is a vector of
numbers from 1 to 255.


##### `(string-to-bytes S)`

Get all bytes in STR.  The result is a vector of strings, each containing
one byte. `concat-vec` reverses this operation.


##### `(string-to-chars S)`

Get all characters in STR.  The result is a vector of strings, each
containing one character. `concat-vec` reverses this operation.

UTF-8 encoding of STR is assumed.  If STR is not a well-formed UTF8
string, the result will contain all *bytes* in STR (so `concat-vec` will
still reverse the operation) but the bytes may not grouped at character
boundaries.


##### `(string-upper STR)`

Convert letters to upper case.  Only ASCII letters are supported.


# trace: Tracing and Profiling

The `trace` module performs run-time instrumentation of functions.

The function [`trace`](#trace-specs) can be called to instrument
functions at any point in time.

The [`tracing`](#tracing-specs-expr) macro can be used to perform tracing
with a limited duration.

When the `trace` module is *present*, it also recognizes `SCAM_TRACE` and
enhances the output of the [`?` special form](#-fn-args) for call-site
tracing.

## `SCAM_TRACE`

If the `SCAM_TRACE` environment variable is set, the "trace" module, when
present, will call `(trace SCAM_TRACE)` on program startup, prior to the
loading of the main module.

Regarding whether the `trace` module is present: The `trace` module is
present in the SCAM compiler, and therefore also in programs that are run
by the SCAM compiler in [immediate mode](reference.md#the-scam-compiler)
(which includes `-q` test programs).  In the case of executables that
have been built by the SCAM compiler, it is present only if included --
anywhere in that program -- with `(require "trace")`.

## Trace Specifications

The `SPECS` argument passed to `trace` or `tracing` or contained in
`SCAM_TRACE` specifies which functions are to be instrumented and what
information is to be reported.

    SPECS := SPEC (` ` SPEC)*
    SPEC := NAME (`:` MODE)?

In its simplest form, it is a list of function names.

Names that include a `%` character are treated as wildcards that match
currently-defined functions.  Additionally, the name may be enclosed in
double-quotes to indicate the [native name](#native-name-var) of a
function.

Names may be followed by a `:` character followed by a *mode*.  Possible
modes are:

 - `t` : Print the function name and arguments when it is called and its
         return value when it returns.  This is the default mode.

 - `f` : Print just the function name on entry and exit.

 - `c` : Count the number of times that the function is invoked.
         Function counts will be written to stdout when tracing is
         removed.  This can occur when `(tracing ...)` completes, or when
         the program exits.

 - `xN` : Evaluate the function body N times each time the function is
         invoked.  N must be a positive number or the empty string
         (which is treated as 11).

 - `-` : Exclude the function(s) from instrumentation.  Any functions
         matched by this entry will be skipped even when they match other
         entries in this specification string.  This does not depend on
         the ordering of entries.  For example, `(trace "a% %z:-")` will
         instrument all functions whose names begin with `a` except for
         those whose names end in `z`.

Some caution must be exercised when tracing functions, especially with
wildcards:

 1. Tracing a function *while it is executing* can run afoul of a bug in
    GNU Make and cause a fatal exception.  This should not occur when you
    are using `SCAM_TRACE` or calling tracing functions from the
    top-level of a module (unless native names are used) or from the
    REPL.

 2. Tracing a function that is used by the tracing infrastructure itself
    can lead to infinite recursion.  This can only occur if you use
    native naming to match system-provided functions, or use wildcards
    with native names.

The intent of `x` instrumentation is to cause the function to consume
more time by a factor of N (for profiling purposes).  It does this by
repeatedly executing the function one each invocation, returning only the
first result.  When `x` is used with recursive functions, the
multiplication of work only occurs at the outermost calls, which should
produce the desired effect.  The `x` mode should be used only with
functions that operate without side effects.  If your code employs side
effects, then this might break your program and it might not provide
meaningful information anyway.

## Exports

##### `(trace SPECS)`

Instrument functions as described by SPECS, a list of [trace
specifications](#trace-specifications).

Return a list of native names of the instrumented functions.

When `trace` is called, it will instrument specified functions *if* they
have already been defined, and it will cause tracing to be updated
immediately after any new module is loaded.  Note that during the
execution of a module, functions defined early in the module will remain
un-instrumented until the module completes loading (or until tracing is
explicitly added with `trace` or `tracing`).

`trace` can be performed repeatedly on the same function; only the most
recently-named tracing mode will remain in effect.  Invocation counts
will not be reset by new calls to trace.


##### `(trace-expect A B)`

Like [`expect`](#expect-a-b), but evaluation of A and B is done with
tracing enabled.


##### `(tracing SPECS EXPR)`

Evaluate EXPR while functions are instrumented according to
[SPECS](#trace-specifications).  On return, instrumentation is removed
and invocation counts will be reported, and then reset, for any functions
instrumented with mode `c`.

See the [reference manual](reference.md#tracing-examples) for examples.


##### `(untrace VARS RETVAL)`

Remove instrumentation from functions listed in VARS.  For any functions
currently instrumented for counting, report those counts and clear them.


# utf8: UTF-8 Coding

## Exports

##### `(utf8-decode BYTES)`

Convert UTF-8 encoded bytes to Unicode code points.

BYTES = vector of numeric byte values\
Result = vector of code points

Example:

    > (string-to-bytecodes "π²")
    [207 128 194 178]
    > (utf8-decode [207 128 194 178])
    [960 178]


##### `(utf8-encode CODES)`

Convert Unicode character indices to UTF-8 encoded bytes.

CODES = vector of Unicode code points\
Result = vector of code points

Example:

    > (utf8-encode [960 178])
    [207 128 194 178]
    > (string-from-bytecodes [207 128 194 178])
    "π²"

