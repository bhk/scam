;; # math: Numeric Operations
;;
;; The `math` library implements operations on numbers.
;;
;; Arbitrary-precision arithmetic is supported.  There is no *a priori*
;; limit imposed on the size of numbers.
;;
;; ## Numbers
;;
;; Numbers are represented as strings of decimal digits, with an optional
;; sign, decimal point, and E-notation suffix.  More precisely:
;;
;;     Number  := "-"? Integer ("." Integer)? Exp?
;;     Integer := ( "0" | "1" | ... | "9" )+
;;     Exp     := ("E" | "e") ("+" | "-" | "") Integer
;;
;; Strings not conforming to the above syntax are treated as non-number
;; values.  Functions in this library typically return `"NaN"` when a
;; numeric argument was given a non-number value, or when the results are
;; otherwise undefined.
;;
;; Comparison operators treat non-number values as less than all numeric
;; values, but equivalent to all other non-number values.
;;
;; ## Precision
;;
;; For many operators -- such as `+`, `-`, `*`, `//`, `mod`, and `^` -- the
;; result is always numerically exact.  Some functions -- like `/`, `log`,
;; `sin`, etc. -- yield an approximation with a limited number of digits.
;; These functions accept an optional argument for specifying precision;
;; otherwise the default is 16 significant digits (slightly more precise
;; than 64-bit IEEE-754 binary floating point).
;;
;; Precision can be specified in two ways: significant digits, or place.
;;
;; 1. A positive decimal integer specifies a number of significant digits in the
;;    result.
;;
;; 2. A non-positive integer, or a non-negative integer preceded by a `+`
;;    character specifies the *place* (relative to the decimal point) of the
;;    least significant digit as the place with with value of 10^N.  (Note
;;    that SCAM numeric literals may not begin with "+", so places beginning
;;    with "+" must be quoted.)
;;
;; The functions `round` and `/` guarantee rounding to the *nearest* unit in
;; the least significant digit, but more generally the guarantee is within
;; one unit of the least significant digit.
;;
;; Examples:
;;
;;     (/ 200 3 5)    ->  66.667        5 significant digits
;;     (/ 200 3 -1)   ->  66.7          10⁻¹ is least significant place
;;     (/ 200 3 "+0") ->  67            10⁰ is least significant place
;;     (/ 200 3 "+1") ->  70
;;     (/ 200 3 "+2") -> 100            rounding to nearest 10²
;;     (/ 200 3 "+3") ->   0            rounding to nearest 10³


(require "core.scm")
(require "math0.scm")
(require "math1.scm")
(require "math2.scm")


;; Return non-nil if either A or B are not simple integers: "-"? DIGIT+
;; Assumes that neither A nor B are nil.
;;
(define `(non-integers? a b)
  (subst "9-0" nil 9 nil 1 nil 0 nil (.. 9 a 9 b)))


;; Call a function that operates on a single FP number
;;
(define (f1 name x prec ?arg3)
  (fp2d (native-call name (d2fp x) (pod.from-prec prec) arg3)))


;; Round X
;;
;; X is decimal (raw input from client).
;; POD is in internal format (0% => place, else decimal)
;; MODE = rounding mode
;;
;; Result is decimal.
;;
(define `(d-round x prec mode)
  (f1 (native-name f-round) x prec mode))


;; Convert public-facing rounding mode notation to internal IDs.
;;
(define `(xlat-mode mode)
  (define `key (.. mode "!="))
  (define `dict { "-": ROUND-FLOOR,
                  "+": ROUND-CEIL,
                  "|": ROUND-TRUNC,
                  "<>": ROUND-AWAY})
  (or (if mode
          (subst key nil (filter (.. key "%") dict)))
      ROUND-NEAR))


;;--------------------------------
;; Binary Operators
;;--------------------------------


;; `op` dispatches to computed function names after validating the
;; input numbers:
;;
;;   (uNAME UX UY ?POD) --> U
;;       Inputs are valid U integers (no "." or "E..."); output
;;       is U-encoded value, perhaps non-integer or "NaN".
;;
;;   (fNAME FX FY ?POD) --> F  : valid FP values
;;       Inputs and outputs are FP-encoded.  Inputs are nil if invalid;
;;       an output of nil is converted to "NaN".
;;
;; NAME = suffix for constructing `uNAME` and `fNAME` functions
;; X, Y = decimal numbers
;; POD = (pod.from-prec ...) output
;; IS-CMP => pass nil values to f<NAME>, do not call convert result to decimal.
;;
(define `(op-macro name x y pod is-cmp ?arg4)
  (declare (u x y))
  (declare (f x y))
  (define `ufn (.. (native-name u) name))
  (define `ffn (.. (native-name f) name))
  (define `(d2u-macro d)
    (subst 1 "01" 2 "011" 4 "31" 5 "311"
           7 "61" 9 "81" 8 "611" 6 "3111" 3 "0111" d))

  (define `uresult
   (foreach (pair (d2u-macro (subst " " "?" (.. x ":" y))))
     (define `ux (filter-out ":%" (subst ":" " :" pair)))
     (define `uy (word 2 (subst ":" ": " pair)))
     ;; At least one digit, and no non-digit characters except leading "-"?
     (if (filter 99 (subst ":-" ":" ":0" 9 1 nil 0 nil (.. ":" pair)))
         ;; unsigned integer
         (native-call ufn ux uy pod arg4)
         ;; not simple unsigned integers
         (if is-cmp
             (native-call ffn (u2fp ux) (u2fp uy) pod arg4)
             (fp2u
              (native-call ffn (u2fp ux) (u2fp uy) pod arg4))))))
  (if is-cmp
      uresult
      (u2d uresult)))


;; The compiler optimizes this function body for the non-cmp case.
(define (op name x y ?pod ?arg4)
  (op-macro name x y pod nil arg4))

(define `(op-cmp name x y pod)
  (op-macro name x y pod 1))


(define (num-reduce opfn v)
  ;; quicker version of promote, valid for FP numbers
  (define `(num-nth n vec)
    (subst [" "] " " (word 1 v)))

  (if (word 2 v)
      ;; number-specific promote
      (native-call opfn (num-nth 1 v) (num-reduce opfn (rest v)))
      (num-nth 1 v)))


;; Use `fNAME` or `uNAME` to add/multiply numbers in a vector.
;;
(define (vecop name uv ident)
  (declare (u x y))
  (declare (f x y))
  (define `ufn (.. (native-name u) name))
  (define `ffn (.. (native-name f) name))

  (define `fpvec
    (foreach (u uv)
      ;; quicker version of demote, valid for FP numbers
      (subst " " [" "] (u2fp u))))

  (if uv
      (u2d (if (non-digit? (smash uv))
               (fp2u (num-reduce ffn fpvec))
               (num-reduce ufn uv)))
      ident))


(define `(addv uv)
  (vecop "+" uv 0))


(define `(mulv uv)
  (vecop "*" uv 1))


(define (sum-vec v ?prev)
  (if (findstring "!" v)
      (if (findstring prev v)
          "NaN"
          (sum-vec (strip (promote v)) v))
      (if v
          (addv (d2u v))
          0)))


(define (cmp x y)
  (op-cmp "-cmp" x y nil))


;;--------------------------------
;; Exports
;;--------------------------------


;; Return the sum of all arguments.
;;
(define `(+ x y ...others)
  &public
  (if others
      (addv (d2u (._. x y others)))
      (op "+" x y)))


;; Return X - Y.
;;
(define `(- x y)
  &public
  (op "-" x y))


;; Return the product of all arguments.
;;
(define `(* x y ...others)
  &public
  (if others
      (mulv (d2u (._. x y others)))
      (op "*" x y)))


;; Return X / Y to the [precision specified by P](#precision).  The answer
;; will be rounded to the *nearest* unit in the least significant digit.
;;
;; MODE gives the rounding mode, as documented for `round`.
;;
(define `(/ x y ?p ?mode)
  &public
  (op "/" x y (pod.from-prec p) (xlat-mode mode)))


;; Return floor(X / Y): the largest integer less than or equal to X/Y.
;;
(define (// x y)
  &public
  (op "/" x y 0 ROUND-FLOOR))


;; Compute X*Y to the [precision specified by P](#precision).  The result
;; will be within one unit of the least significant digit.
;;
(define `(*~ x y ?p)
  &public
  (op "*~" x y (pod.from-prec p)))


;; Compute xʸ to the [precision given by P](#precision).
;;
;; X must be non-negative, unless Y is an integer.
;;
(define `(^ x y ?p)
  &public
  (op "^" x y (pod.from-prec p)))


;; Return the remainder of floor(X/Y).
;;
;; `(mod X Y)` is equal to `(- X (* (// X Y) Y))`.
;;
(define `(mod x y)
  &public
  (op "-mod" x y))


;; Calculate the natural logarithm of X to the [precision given by
;; P](#precision).
;;
;; X must be be greater than 0.
;;
(define (ln x ?p)
  &public
  (fp2d (f-ln (d2fp x) (pod.from-prec p))))


;; Calculate the logarithm of X to the [precision given by P](#precision).
;;
;; B, if given, is the base; if nil, the natural logarithm of X will be
;; returned.
;;
;; X and B must be be greater than 0.
;;
(define (log x ?b ?p)
  &public
  (if b
      (op "-log" x b (pod.from-prec p))
      (ln x p)))


;; Calculate eˣ to the [precision given by P](#precision).
;;
(define (exp x ?p)
  &public
  (u2d (fp2u (f-exp (u2fp (d2u x)) (pod.from-prec p)))))


;; Return the angle between the X axis and the line from the origin to the
;; point (X,Y).  (**Note** that Y is the first argument and X is the
;; second.)
;;
;; The result is in the range (-π,π).
;;
;; The [precision is given by P](#precision).
;;
(define (atan2 y x ?p)
  &public
  (op "-atan2" y x (pod.from-prec p)))


;; Return the greatest integer less than or equal to X.
;;
(define `(floor x)
  &public
  (d-round x 0 ROUND-FLOOR))


;; Return the smallest integer greater than or equal to X.
;;
(define `(ceil x)
  &public
  (d-round x 0 ROUND-CEIL))


;; Return the integer portion of X (rounding towards zero).
;;
(define `(trunc x)
  &public
  (d-round x 0 ROUND-TRUNC))


;; Round X to the [precision given by P](#precision).
;;
;; **Note:** P defaults to `"+0"`, unlike other functions accepting
;; precision values.
;;
;; MODE is one of the following:
;;  - `nil` ⇒ round to the nearest integer, ties to even
;;  - `"+"` ⇒ round up (ceiling)
;;  - `"-"` ⇒ round down (floor)
;;  - `"|"` ⇒ round towards zero (truncate)
;;  - `"<>"` ⇒ round away from zero
;;
(define (round x ?p ?mode)
  &public
  (d-round x (or p 0) (xlat-mode mode)))


;; Return 1 if X > Y, nil otherwise.
;;
(define `(> x y)
  &public
  (findstring 1 (cmp x y)))


;; Return 1 if X < Y, nil otherwise.
;;
(define `(< x y)
  &public
  (> y x))


;; Return 1 if X != Y, nil otherwise.
;;
(define `(!= x y)
  &public
  (if (cmp x y) 1))


;; Return 1 if X = Y, nil otherwise.
;;
(define (= x y)
  &public
  (or (eq? x y)
      (not (cmp x y))))


;; Return 1 if X >= Y, nil otherwise.
;;
(define `(>= x y)
  &public
  (not (< x y)))


;; Return 1 if X <= Y, nil otherwise.
;;
(define `(<= x y)
  &public
  (not (> x y)))


;; Sum all numbers in ARGS.  Each argument may be a number, or a vector of
;; numbers, or a vector of vectors of numbers, and so on.
;;
(define (sum ...args)
  &public
  (sum-vec args))


;; Negate a number.  This function assumes that X is a valid number; it does
;; not validate or canonicalize X.
;;
(define `(0- x)
  &public
  (subst "--" "" (.. "-" x)))


;; Absolute value of a number.  This function assumes that X is a valid
;; number; it does not validate or canonicalize X.
;;
(define `(abs x)
  &public
  (patsubst "-%" "%" x))


;; Return the larger of X or Y.
;;
(define (max x y)
  &public
  (if (< x y)
      y
      x))


;; Return the smaller of X or Y.
;;
(define (min x y)
  &public
  (if (> x y)
      y
      x))


;; Compute the sine of X to the [precision given by P](#precision).
;;
(define `(sin x ?p)
  &public
  (f1 (native-name f-sin) x p))


;; Compute the cosine of X to the [precision given by P](#precision).
;;
(define `(cos x ?p)
  &public
  (f1 (native-name f-cos) x p))


;; Compute π to the [precision given by P](#precision).
;;
(define (get-pi ?p)
  &public
  (or (foreach (pod (pod.from-prec p))
        (define `count
          (repeat-words 0 (pod.size pod U1)))

        (or (patsubst "31%" "3.1%"
                      (u2d (smash (uf-trim-tz (const-pi count)))))
            0))

      "NaN"))


;; Return the arctangent of M to the [precision given by P](#precision).
;;
;; The result is in the range (-π/2,π/2).
;;
(define (atan m ?p)
  &public
  (atan2 m 1 p))


;; Return the fraction and exponent portions of X.
;;
;; Result = [M E] where X = M * 10ᴱ and E is an integer.
;;  - When X ≠ 0, 0.1 ≤ abs(M) < 1.
;;  - When X = 0, Result is [0 0].
;;  - When X is not a number, Result is nil.
;;
(define (frexp10 x)
  &public
  (let ((fx (uf-trim-tz (d2fp x))))
    (if (word 3 fx)
        (u2d (._. (.. (findstring "-" (fp.sign fx))
                      "0." (smash (fp.uf fx)))
                  (fp.xpo fx)))
        (if fx
            "0 0"))))


;;--------------------------------
;; range
;;--------------------------------


;; SKIP-START and SKIP-END are U digits giving the number of words
;; to trim from the start and end of the list.
;;
(define (uv-trim skip-start skip-end lst)
  (define `(u2d-digit d)
    (words (subst 0 nil 1 "1 " d)))

  (wordlist (u2d-digit (.. skip-start skip-end 1))
            (words lst)
            (._. (subst 0 nil 1 "1 " skip-end) lst)))


;; MIN and MAX are unsigned UV numbers.
;;
(define (uv-range min max)
  (define `(uv/10 x)
    (filter-out "%x" (.. x "x")))

  (define `(x10 lst)
    (foreach (n lst)
      (.. n "0 " n "1 " n "2 " n "3 " n "4 "
          n "5 "n "6 " n "7 " n "8 " n "9 ")))

  (if (u< max min)
      nil
      (uv-trim (lastword min)
               (subst (lastword max) "0" U9)
               (.. (if (not (word 2 min))
                       "0 1 2 3 4 5 6 7 8 9 ")
                   (x10 (uv-range (or (uv/10 min) 01) (uv/10 max)))))))


;; UA, UB = absolute value of A and B (UV numbers)
;; A<0, B<0 = truthy when A, B are negative
;;
(define (uv-sign-range ua ub a<0 b<0)
  (..
   ;; Negative range: A ... min(B,-1)
   (if a<0 (.. (addprefix "-" (reverse (uv-range (if b<0 ub 1) ua))) " "))
   ;; Non-negative range: max(A,0) ... B
   (if b<0 nil (uv-range (if a<0 0 ua) ub))))


(define `(f-range a b)
  nil)


(define (raw-range a b)
  ;; Remove sign and extraneous leading zeros.
  (define `(u-prep u)
    (or (native-strip
         (subst "0" " 0" (filter "01%" (subst "-" nil "01" " 01" u))))
        0))

  (strip
   (if (non-integers? a b)
       (f-range (u2fp a) (u2fp b))
       (uv-sign-range (u-prep a) (u-prep b) (u<0? a) (u<0? b)))))


;; Return a vector of numbers ranging from X to Y.  X and Y must be integers
;; in "simple" format (without a decimal point or E-notation).
;;
(define (range x y)
  &public
  (raw-range (d2u x) (d2u y)))


;;--------------------------------
;; format-fixed
;;--------------------------------


;; Convert X to a fixed-point representation.
;;
;; MIN-WIDTH = Minimum field width (nil => 0).  Padding with spaces on the
;;     left will be added as necessary.\
;; DECIMALS = Number of digits to the right of the decimal; nil => 0.  If
;;     less than or equal to zero, no decimal point is included,.
;;
(define (format-fixed x ?min-width ?decimals)
  &public
  (foreach (fmt (d2u (.. (or min-width 0) ":" (or decimals 0))))
    (define `pod (.. "-" (word 2 (subst ":" " " fmt))))
    (if (filter ":" (subst 0 nil 1 nil fmt))
        (f-fix (f-round (d2fp x) pod ROUND-NEAR)
               min-width
               decimals
               pod)
        "[INVALID_FORMAT]")))


;;--------------------------------
;; num-lex, num-sort
;;--------------------------------

;; The lexical form of a number X is one of the following:
;;     "0"                X == 0
;;     LEXP FRAC          X > 0
;;     "-" ~(LEXP FRAC)   X < 0
;;
;; FRAC is the fractional portion of X.
;;
;; `~N` refers to the 9's complement of N.
;;
;; LEXP is one of the following depending on E, the exponent of X:
;;     E            E in {1..8}
;;     "9" E        E in {09..89}
;;     "99" E       E in {090...899}
;;     "9"... E     E>1, generally: prefix one 9 for each digits in E/9
;;     "0" ~E       E in {-8..0}
;;     "00" ~E      E in {-98..-09}
;;     "0"... ~E    E<1, generally: prefix one 0 for each digit in -E/0.9


;; Return the 9's complement of a U value.
;;
(define `(u-complement-digits u)
  (neg-rreduce (subst 1 "~" 0 U9 u)))


(define `(lex-uns u)
  ;; If initial digit of E begins with 9, add another digit
  (subst (.. 9 U9) "9909"
         9 U9
         (.. (subst 1 nil 0 9 u) u)))


(define (lex-exp u)
  (if (n>0? u)
      (patsubst "0111111111%" "%" (lex-uns u))
      (u-complement-digits (lex-uns (subst "-" nil u)))))


(define (f-lex n)
  (if (fp<0? n)
      (.. "-" (u-complement-digits (f-lex (f-negate n))) ":")
      (if (findstring 1 (fp.uf n))
          (.. (lex-exp (fp.xpo n)) (fp.uf n))
          "0")))


;; Convert a number to a string.  The *lexical* sort order of multiple
;; results corresponds to the *numeric* sort order of the numbers.  In other
;; words, for two numbers X and Y, LX = `(num-lex X)`, and LY = `(num-lex
;; Y)`, then:
;;
;;     (< X Y)  <==>  (sort [LX LY]) == [LX LY]
;;
;; This can be used with `sort-by` to obtain numeric sort order.  E.g.:
;;
;;    (sort-by num-lex list)
;;
;; sorts numbers by their numeric value.  And:
;;
;;    (sort-by (lambda ([a b c]) (num-lex c)) dict)
;;
;; sorts vectors by the numeric value of the third element of each vector.
;;
(define (num-lex n)
  &public
  (u2d (smash (f-lex (d2fp n)))))


;; Sort elements of V by the numeric order of the first sub-element.  V may
;; be a simple list of numbers, or vector of vectors to be sorted by the
;; first element of each, or a dictionary to be sorted by the numeric value
;; of each key.
;;
(define (num-sort v)
  &public
  (define `prefixed-v
    (foreach (elem v)
      (.. (num-lex (word 1 (subst "!" " " elem)))
          "!#"
          elem)))
  (filter-out "%!#" (subst "!#" "!# " (sort prefixed-v))))
