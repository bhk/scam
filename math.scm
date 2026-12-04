;; # math: Numeric Operations
;;
;; The `math` library implements operations on numbers.
;;
;; Arbitrary-precision arithmetic is supported.  There is no *a priori*
;; limit imposed on the size of numbers.  Complex numbers are supprted as
;; "first-class" numbers -- there is not a separate set of complex-specific
;; functions.
;;
;; ## Numbers
;;
;; Numbers are represented as strings of decimal digits, with an optional
;; sign, decimal point, E-notation suffix, and complex component.  More
;; formally:
;;
;;     Number  := Float | Float "i" | Float PlusMin UFloat "i"
;;     Float   := "-"? UFloat
;;     UFloat  := Integer ("." Integer)? E?
;;     Integer := ( "0" | "1" | ... | "9" )+
;;     E       := ("E" | "e") PlusMin? Integer
;;     PlusMin := ("+" | "-")
;;
;; Strings not conforming to the above syntax are treated as non-number
;; values.  Functions in this library generally return `"NaN"` when numeric
;; arguments are supplied non-number values, or when the results are
;; otherwise undefined.
;;
;; ## Precision
;;
;; For many operators -- such as `+`, `-`, `*`, `//`, and `mod` -- the
;; result is always numerically exact.  Some functions -- like `/`, `log`,
;; `sin`, etc. -- yield an approximation with a limited number of digits.
;; These functions accept an optional argument for specifying precision;
;; otherwise the default is 16 significant digits (slightly more precise
;; than 64-bit IEEE-754 binary floating point).
;;
;; Precision can be specified in two ways: significant digits, or place.
;;
;; 1. A positive decimal integer specifies a number of significant digits in
;;    the result.
;;
;; 2. A non-positive integer, or a non-negative integer preceded by a `+`
;;    character specifies the *place* (relative to the decimal point) of the
;;    least significant digit as the place with with value of 10^N.  (Note
;;    that SCAM numeric literals may not begin with "+", so places beginning
;;    with "+" must be quoted.)
;;
;; The functions `round`, `/`, and `get-pi` guarantee rounding to the
;; *nearest* unit in the least significant digit, but more generally the
;; guarantee is within one unit of the least significant digit.
;;
;; Examples:
;;
;;     (/ 200 3 5)    ->  66.667        5 significant digits
;;     (/ 200 3 -1)   ->  66.7          10⁻¹ is least significant place
;;     (/ 200 3 0)    ->  67            10⁰ is least significant place
;;     (/ 200 3 "+1") ->  70
;;     (/ 200 3 "+2") -> 100            rounding to nearest 10²
;;     (/ 200 3 "+3") ->   0            rounding to nearest 10³
;;
;; ## Comparisons
;;
;; Operators that perform comparisons or rely on then -- `<`, `=`, `min`,
;; `max`, and others -- treat non-numeric values are less then all numeric
;; values, but equivalent to all other non-number values.
;;
;; Complex numbers are ordered "lexicographically": first the real
;; components are compared, and if equal the imaginary parts are compared.

(require "core.scm")
(require "math0.scm")
(require "math1.scm")
(require "math2.scm")
(require "mathc.scm")


(define `(u2d-NaN x) (u2d (or x "NaN")))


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


;; computed function names for integer, floating, and complex operators

(declare (u))  ;; UI in, U out (either UI or fp2u)
(declare (f))  ;; FP in and out
(declare (c))  ;; C in and out
(declare (cx)) ;; (FREAL,FIMAG) in, C out
(declare (fc)) ;; FP in, C out
(define `(uop-fn name) (.. (native-name u) name))
(define `(fop-fn name) (.. (native-name f) name))
(define `(cop-fn name) (.. (native-name c) name))
(define `(cxop-fn name) (.. (native-name cx) name))
(define `(fcop-fn name) (.. (native-name fc) name))


;; Call a function that operates on a single number, via one of:
;;   (f<NAME> FLOAT POD ARG3) -> FLOAT
;;   (fc<NAME> FLOAT POD ARG3) -> COMPLEX
;;   (c<NAME> COMPLEX POD ARG3) -> COMPLEX
;;
(define (op1 name x prec ?arg3)
  (define `uresult
    ;; foreach evals to nil (for free!) when pod.from-prec returns nil
    (foreach (pod (pod.from-prec prec))
      (if (findstring "i" x)
          (c2u (native-call (cop-fn name) (d2c x) pod arg3))
          (or (fp2u (native-call (fop-fn name) (d2fp x) pod arg3))
              (c2u (native-call (fcop-fn name) (d2fp x) pod arg3))))))

  (u2d-NaN (if x uresult)))


;; Round X
;;
;; X is decimal (raw input from client).
;; POD is in internal format (0% => place, else decimal)
;; MODE = rounding mode
;;
;; Result is decimal.
;;
(define `(d-round x prec mode)
  (op1 "-round" x prec mode))


;; `op` dispatches to computed function names after validating the
;; input numbers:
;;
;;   (uNAME UX UY ?POD) --> U
;;       Inputs are valid U integers (no "." or "E..."); output
;;       is U-encoded value, perhaps non-integer text (FP) or nil.
;;
;;   (fNAME FX FY ?POD) --> F  : valid FP values
;;       Inputs and outputs are FP-encoded.  Inputs are nil if invalid.
;;
;; NAME = suffix for constructing `uNAME` and `fNAME` functions
;; X, Y = decimal numbers
;; POD = (pod.from-prec ...) output, or nil (for exact functions)
;; IS-CMP => pass nil values to f<NAME>, do not call convert result to decimal.
;;
(define `(op-macro name x y pod is-cmp ?arg4)
  (define `(ufn x y)
    (native-call (uop-fn name) x y pod arg4))
  (define `(ffn x y)
    (native-call (fop-fn name) (u2fp x) (u2fp y) pod arg4))
  (define `(fcfn x y)
    (native-call (fcop-fn name) (u2fp x) (u2fp y) pod arg4))
  (define `(cfn x y)
    (let ((cx (u2c x))
          (cy (u2c y))
          (name name) (pod pod) (arg4 arg4))
      (native-call (cxop-fn name)
                   (c.a cx) (c.b cx) (c.a cy) (c.b cy) pod arg4)))

  (define `uresult
   (foreach (pair (d2u (subst " " "?" (.. x ":" y))))
     (define `ux (filter-out ":%" (subst ":" " :" pair)))
     (define `uy (word 2 (subst ":" ": " pair)))

     ;; See if both UX and UY are normalized: non-nil, contain only digits
     ;; and maybe one "-", and no extraneous leading zero
     (if (filter 99 (subst ":-" ":" ":0" 9 90 nil 1 nil 0 nil (.. ":" pair)))
         ;; unsigned integer
         (ufn ux uy)
         ;; not simple unsigned integers
         (if (findstring "i" pair)
             (if is-cmp
                 (cfn ux uy)
                 (c2u (cfn ux uy)))
             (if is-cmp
                 (ffn ux uy)
                 (or (fp2u (ffn ux uy))
                     (c2u (fcfn ux uy))))))))

  (if is-cmp
      uresult
      (u2d-NaN uresult)))


;; The compiler optimizes this function body for the non-cmp case.
(define (op name x y ?pod ?arg4)
  (op-macro name x y pod nil arg4))


(define `(op-cmp name x y)
  (op-macro name x y nil 1))


(define (num-reduce v opfn parse)
  (if (word 2 v)
      (native-call opfn (parse (word 1 v))
                   (num-reduce (rest v) opfn parse))
      (parse v)))


;; Reduce elements in vector V using operator NAME.
;;
;; V = list of zero or more U-encoded numbers (input text)
;; Result: decimal sum/product
;;
(define (vecop name v ident)
  (define `is-valid-ints?
    (not (non-digit? (smash (subst " -0" " 0" " 00" "x" (.. " " v))))))

  (define `u-result
    (cond (is-valid-ints?
           (num-reduce v (uop-fn name) (lambda (x) x)))
          ((findstring "i" v)
           (c2u (num-reduce v (cop-fn name) u2c)))
          (else
           (fp2u (num-reduce v (fop-fn name) u2fp)))))

  (if (word 1 v)
      (u2d-NaN u-result)
      ident))


(define `(addv v)
  (vecop "+" (d2u v) 0))


(expect 6 (addv [1 2 3]))
(expect 6.1 (addv [1.1 2 3]))
(expect 6+i (addv [1 2+i 3]))

(define `(mulv v)
  (vecop "*" (d2u v) 1))


(define (sum-flatten v ?prev)
  (if (findstring "!" v)
      (if (findstring prev v)
          v
          (sum-flatten (strip (promote v)) v))
      v))


(define (cmp x y)
  (op-cmp "-cmp" x y))


;;--------------------------------
;; Exports
;;--------------------------------


;; Return the sum of all arguments.
;;
(define `(+ x y ...others)
  &public
  (if others
      (addv (._. x y others))
      (op "+" x y)))


;; Negate a number.  This function assumes that X is a valid number; it does
;; not validate or canonicalize X.
;;
(define (0- x)
  &public
  (if (not (filter "%i" x))
      (subst "--" nil (.. "-" x))
      (subst "+-" nil
             "-" "--" "+" "-" "--" "+"
             "E" "e" "e-" "e" "e+" "e-"
             (.. "+" x))))


;; Return X - Y, or -X if only one parameter is given.
;;
;; The `(- X)` form does not validate or canonicalized the number; it
;; simply swaps signs.
;;
(define `(- x ?y)
  &public
  (if y
      (op "-" x y)
      (0- x)))


;; Return the product of all arguments.
;;
(define `(* x y ...others)
  &public
  (if others
      (mulv (._. x y others))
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
(define (ln x ?p)
  &public
  (op1 "-ln" x p))


;; Calculate the logarithm of X with respect to B, to the [precision given
;; by P](#precision).
;;
(define (log x ?b ?p)
  &public
  (op "-log" x b (pod.from-prec p)))


;; Calculate eˣ to the [precision given by P](#precision).
;;
(define (exp x ?p)
  &public
  (op1 "-exp" x p))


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


;; Equivalent to (round x 0 "-").
;;
(define `(floor x)
  &public
  (d-round x 0 ROUND-FLOOR))


;; Equivalent to (round x 0 "+").
;;
(define `(ceil x)
  &public
  (d-round x 0 ROUND-CEIL))


;; Equivalent to (round x 0 "|").
;;
(define `(trunc x)
  &public
  (d-round x 0 ROUND-TRUNC))


;; Round X to the [precision given by P](#precision).
;;
;; MODE is one of the following:
;;  - `nil` ⇒ round to the nearest integer, ties to even
;;  - `"+"` ⇒ round up (ceiling)
;;  - `"-"` ⇒ round down (floor)
;;  - `"|"` ⇒ round towards zero (truncate)
;;  - `"<>"` ⇒ round away from zero
;;
;; For complex numbers, rounding is applied to the real and imaginary
;; components.  When the precision is specified in terms of significant
;; digits, the least significant digit position will be relative to the
;; larger of the two components.  For example:
;;
;;     (round 123.456+1.23456i 3)  ->  123+i
;;
(define (round x ?p ?mode)
  &public
  (d-round x p (xlat-mode mode)))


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
  (addv (sum-flatten args)))


;; Absolute value of a number.
;;
;; The [precision parameter, P,](#precision) is relevant only when X is a
;; complex number.  In this case, the magnitude of the number is returned,
;; which involves an approximation.
;;
;; When X is not complex, this function does not validate X or canonicalize
;; the result.
;;
(define (abs x ?p)
  &public
  (if (filter "%i" x)
      (fp2d (cf-mag (d2c x) (pod.from-prec p)))
      (patsubst "-%" "%" x)))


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
  (op1 "-sin" x p))


;; Compute the cosine of X to the [precision given by P](#precision).
;;
(define `(cos x ?p)
  &public
  (op1 "-cos" x p))


;; Compute π to the [precision given by P](#precision).
;;
(define (get-pi ?p)
  &public
  (u2d-NaN (foreach (pod (pod.from-prec p))
             (fp2u (f-pi pod)))))


;; Return the arctangent of M to the [precision given by P](#precision).
;;
;; The result is in the range (-π/2,π/2).
;;
(define (atan m ?p)
  &public
  (atan2 m 1 p))


;; Return the fraction and exponent portions of X.
;;
;; Result = [Ma Ea Mb Eb] where:
;;    X = a + bi = Ma·10ᴱᵃ + Mb·10ᴱᵇ·i
;;    Ea, Eb ∈ Integers;  Ma, Mb < 1
;;
;; When a/b = 0, [Ma Ea]/[Mb Eb] = [0 0].
;; When X is not a number, Result is nil.
;;
(define (frexp10 x)
  &public
  (let ((z (d2c x)))
    (define `(M sign uf)
      (.. sign "0." (smash (uf-trim-tz uf))))
    (when z
      (u2d (subst "+" nil
                  (._. (if (c.has-real? z)
                           (._. (M (c.a-sign z) (c.a-uf z))
                                (c.a-xpo z))
                           "0 0")
                       (if (c.has-imag? z)
                           (._. (M (c.b-sign z) (c.b-uf z))
                                (c.b-xpo z))
                           "0 0")))))))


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
  ;; Return non-nil if either A or B are not simple integers: "-"? DIGIT+
  (define `(non-integers? a b)
    (subst 99 "x" "9-0" nil 9 nil 1 nil 0 nil (.. 9 a 9 b 9)))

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
  ;; validate arguments
  (foreach (fmt (d2u (.. (or min-width 0) ":" (or decimals 0))))
    (define `pod (.. "-" (word 2 (subst ":" " " fmt))))
    (if (filter ":" (subst 0 nil 1 nil fmt))
        (f-fix (f-round (d2fp x) pod ROUND-NEAR)
               min-width
               decimals)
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
