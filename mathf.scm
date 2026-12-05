;;----------------------------------------------------------------
;; mathf: Floating point format and operations
;;----------------------------------------------------------------

(require "core.scm")
(require "mathi.scm")


;; math.scm re-exports this
(define `(abs x)
  &public
  (patsubst "-%" "%" x))


(define `(non-digit? u)
  &public
  (subst 0 "" 1 "" u))


(define `(sign-mul sign-a sign-b)
  (if (findstring sign-a sign-b) "+" "-"))


;; Convert a multi-digit UV number to a single string of 1's where the count
;; of 1's equals the value of the multi-digit number.
;;
(define (tally uv)
  &public
  (if (word 2 uv)
      (tally (.. (subst 1 T10 (word 1 uv)) (rest uv)))
      (subst 0 nil uv)))


;; Return a list with U words, all "0".  U may have digits larger than 9.
;;
(define (i-zeros u)
  &public
  (if (filter-out "-% 0" u)
      (subst 1 " 0"
             (if (findstring "10" u)
                 (tally (subst "0" " 0" u))
                 (subst 0 nil u)))))


;;--------------------------------
;; PREC and POD
;;--------------------------------


;; The rounding digit position (UI exponent), or nil if POD is
;; specified as significant digits.
(define `(pod.place pod)
  &public
  (filter "0% -%" pod))


;; Number of significant digits (ASCII decimal), or nil if POD is specified
;; as a digit position.
(define `(pod.digits pod)
  &public
  (filter-out "0% -%" pod))


;; Return number of digits in result, given exponent of result.
(define `(pod.size pod xpo)
  &public
  (or (pod.digits pod)
      (u2d (i- xpo pod))))


(define `(pod.usize pod xpo)
  &public
  (if (pod.place pod)
      (i- xpo pod)
      (d2u pod)))


;; Validate and convert PREC (public precision specification) to POD
;; (internal precision specification).
;;
;;   PREC                      POD
;;   ---------                 -------
;;   +N, -N, 0 =>  place   =>  +U, U      UI exponent
;;   1-9+      =>  digits  =>  1-9+       decimal significant digits
;;   nil       =>  digits  =>  16
;;   other     => invalid  =>  nil
;;
(define (pod.from-prec prec)
  &public
  (if (not prec)
      16
      (if (findstring prec (word 1 prec))
          (or (filter "0 -0 1 8 16" prec)
              (foreach (u (patsubst "+0%" "0%" (d2u prec)))
                (if (not (subst 0 nil 1 nil (patsubst "-0%" "%" u)))
                    (if (filter "-% +%" prec)
                        ;; place
                        u
                        ;; digits
                        (if (filter "0%" prec)
                            (pod.from-prec (patsubst "0%" "%" prec))
                            prec))))))))


;; Add one digit of precision to POD
(define `(pod+1 pod)
  &public
  (if (pod.place pod)
      (i-1 pod)
      (1+ pod)))


;;----------------------------------------------------------------
;; FP construction, normalization, etc.
;;----------------------------------------------------------------

(define `FP0 &public "0 + 0")
(define `FP1 &public "01 + 01")

(define `(fp.xpo n) &public (word 1 n))        ;; exponent (UI)
(define `(fp.sign n) &public (word 2 n))       ;; sign
(define `(fp.uf n) &public (nth-rest 3 n))     ;; fraction (UF)
(define `(fp.msd n) &public (word 3 n))        ;; most significant digit of UF
(define `(fp.uf<<1 n) &public (nth-rest 4 n))  ;; remainder of digits of UF


;; Construct an FP number
;;
(define `(fp.ctor exp sgn frac)
  &public
  (._. exp sgn frac))


;; Construct a normalized FP number
;;
(define (fp.new exp sign uf)
  &public
  (if (filter 0 (word 1 uf))
      (if (findstring 1 (word 2 uf))
          ;; fast path for common case
          (fp.ctor (i-1 exp) sign (rest uf))
          (if (not (findstring 1 uf))
              FP0
              (let ((zeros (subst "001" "0 01" (smash uf)))
                    (sign sign)
                    (exp exp))
                (fp.ctor (Mi- exp (i-add-ones 0 (subst 0 1 (word 1 zeros))))
                         sign
                         (or (native-strip (spread (rest zeros))) 0)))))
      (if uf
          (fp.ctor exp sign uf)
          "0 + 0")))


;; Normalize X.
;; (Evaluates X multiple times.)
;;
(define `(f-norm-m x)
  (fp.new (fp.xpo x) (fp.sign x) (fp.uf x)))


;; Normalize X with fast path for already-normalized.
;; (Evaluates X multiple times.)
;;
(define `(f-norm-if x)
  (if (not (findstring 1 (fp.msd x)))
      (f-norm-m x)
      x))


;; Normalize X (ensure that UF >= 0.1 unless N is zero).
;;
(define (f-norm x)
  (f-norm-if x))


;; Construct a normalized FP number given FRAC/10.  FRAC/10 is returned by
;; uf-round-at or uf-div.  because the FRAC can sometimes overflow into the
;; next higher digit after rounding.  Here either increment the exponent OR
;; shift the FRAC to multiply by 10.
;;
(define (fp.ctor<<1 exp sgn frac>>1)
  (if (filter 0 (word 1 frac>>1))
      (if (filter 0 (word 2 frac>>1))
          (fp.new exp sgn (rest frac>>1))
          (fp.ctor exp sgn (or (rest frac>>1) 0)))
      (fp.ctor (i+1 exp) sgn frac>>1)))


;; Return value of `(trunc X)` as a UI value (signed, U-encoded).
;;
(define (fp.trunc-ui x)
  &public
  (if (n>0? (fp.xpo x))
      (.. (findstring "-" (fp.sign x))
          (smash (subst 9 nil (filter "0%" (join (i-zeros (fp.xpo x))
                                                 (subst 0 9 (fp.uf x)))))))
      0))


;; Return (X / 10ᵖ) mod 1.  Result is UF fraction.
;;
(define (fp.mod1-uf x ?mod10)
  &public
  (define `pos (fp.xpo x))
  (define `uf (.. mod10 (fp.uf x)))
  (define `uf<<1 (nth-rest (if mod10 3 4) x))

  (if (n>0? pos)
      ;; Avoid using POS as word index if it's too large.
      ;; (word 1 LIST) == (word 4294967297 LIST) in some `make` builds.
      (or (if (not (word 9 (spread pos)))
              (nth-rest (u2d pos) uf<<1))
          0)
      (native-strip (._. (i-zeros (abs pos)) uf))))


;; Return (X / 10ᵖ) mod 10.  Result is UF fraction, remainder/10.
;;
(define `(fp.mod10-uf x)
  &public
  (fp.mod1-uf x "0 "))


;; Convert a valid UI value (signed, U-encoded) to an FP value.  Valid
;; means: no extraneous characters, no extraneous leading zeros, and just
;; one optinal `-` prefix.
;;
(define (ui2fp i)
  &public
  (define `exp
    (i-carry-all (.. 0 (subst "-" nil 1 nil 0 1 i))))
  (if (findstring 1 i)
      (._. exp (subst "0" " 0" (patsubst "0%" "+0%" i)))
      FP0))


;; Parse and validate the text form of an FP value.  X is U-encoded text, in
;; which digits have been converted to unary, but other non-digit text may
;; appear.
;;
;; The result is an FP value, or NIL if the input is not properly formatted.
;;
;; Syntax for valid numbers:   "-"? DIGITS ("." DIGITS)? ([Ee] SIGN? DIGITS)?
;;
(define (u2fp u ?n-exp ?n-sign ?n-frac)
  &public
  ;; U-strings cannot contain 2; they have been converted to "011".
  (define `(begins? prefix u)
    (findstring (.. 2 prefix) (.. 2 u)))
  (define `(rm-prefix prefix u)
    (subst (.. 2 prefix) "" (.. 2 u)))
  (define `(rm-suffix suffix u)
    (subst (.. suffix 2) "" (.. u 2)))

  (cond
   ;; simple integer
   ((not (non-digit? u))
    (if u
        (begin
          (define `exp
            (if (or n-exp (word 10 (spread u)) (filter "00%" (.. u "0")))
                (i-add-ones (or n-exp 0) (subst 1 nil 0 1 u))
                (.. "0" (subst 1 nil 0 1 u))))
          (fp.new exp
                  (or n-sign "+")
                  (native-strip (.. (spread u) n-frac))))))

   ;; Remove exponent
   ((findstring "E" (subst "e" "E" u))
    (let ((parts (subst " " 8 "e" " E" "E" " E " u)))
      (if (filter 3 (words parts))
          (foreach (en (patsubst "+%" "%" (subst "+-" "X" (word 3 parts))))
            (if (not (non-digit? (patsubst "-%" "%" en)))
                (u2fp (word 1 parts) en))))))

   ;; Strip (valid) sign prefix: valid-signed("-" ++ N) <=> valid-unsigned(N)
   ((begins? "-0" u)
    (u2fp (rm-prefix "-" u) n-exp "-"))

   ;; Extract fractional part
   ((findstring "." u)
    ;; validate frac and leave any garbage in u
    (foreach (f (lastword (subst "." " " u)))
      (if (non-digit? f)
          nil
          (u2fp (subst "." "x" (rm-suffix (.. "." f) u))
                n-exp
                n-sign
                (spread f)))))
   ;; else nil
   ))


;; Convert FP to a U-encoded string.  Digits are denoted in unary form (0,
;; 01, 011, ...) but a decimal point and exponent may also appear.
;;
(define (fp2u x)
  &public
  (define `exp (fp.xpo x))
  (define `sgn (fp.sign x))
  (define `frac (fp.uf x))
  (define `msd (fp.msd x))
  (define `frac*10 (fp.uf<<1 x))

  (cond
   ((findstring 1 msd)
    ;; We use fixed point when 1e-6 <= X < 1e21; "E" notiation otherwise.
    ;; X is in this range when -5 <= EXP <= 21.  We reduce EXP to a string
    ;; with which we can quickly check that range.  We also use the string
    ;; for padding 0's on the left/right in the fixed point representation.

    (define `uv-result
      (foreach (et (or (subst "10" "091" "10" "91" 0 nil exp)
                       "-"))
        (if (findstring et "-11111 91911 91111111111")
            ;; Fixed point  (-5 <= EXP <= 21)
            (if (filter "-%" et)
                ;; -5...0 => EXP is number of zeros left of first digit
                (.. "0. " (subst 1 "0 " "-" nil et) frac)
                ;; 1..21 => EXP is number of digits left of decimal
                (subst "10" "1" "00" "0"
                       (join frac (.. (subst 9 T9 1 " 0" et) "."))))
            ;; "E" notation
            (.. msd ". " frac*10
                ;; Two spaces before "e" allow preceding redundant
                ;; zeros to be trimmed; "." after the exponent
                ;; preserves its trailing zeros.
                "  e" (subst "+-" "-" (.. "+" (i-1 exp))) "."))))

    (.. (findstring "-" sgn)
            ;; Remove trailing 0's after "." and trailing "." after digits
            ;; (and possible preceding "e+/+XX").  Remove spaces.
            (subst ". 0" ".0" ". " nil " " nil
                   (.. (filter-out "%0" (subst "0 " "0" uv-result))
                       " "))))

   ;; normalized?
   ((findstring 1 frac)
    ;; not a normal path
    (fp2u (f-norm x)))

   (x 0)))


;;--------------------------------
;; FP operations
;;--------------------------------

(define `(f-negate n)
  &public
  (subst " +" " !" " -" " +" "!" "-" n))


(define `(fp>0? fx)
  &public
  (findstring "+ 01" (filter-out 0 fx)))


(define `(fp<0? fx)
  &public
  (findstring "- 01" (filter-out 0 fx)))


(define `(fp!=0? fx)
  &public
  (filter "01%" (fp.msd fx)))


(define `(fp=0? fx)
  &public
  (filter "0" (fp.msd fx)))


(define `(f-abs fx)
  &public
  (subst "- " "+ " fx))


(define `(d2fp dx)
  &public
  (u2fp (d2u dx)))


(define `(fp2d fx)
  &public
  (u2d (fp2u fx)))


;; Round X to specified precision
;;
;; mode = one of {ROUND-NEAR/TRUNC/AWAY/CEIL/FLOOR}
(define (f-round x pod mode)
  &public
  ;; Convert signed rounding mode to unsigned mode
  (define `uns-mode
    (uns-round-mode mode (fp.sign x)))

  (cond
   ((findstring 1 (fp.msd x))
    ;; return NIL if POD is NIL
    (foreach (num-digits (pod.size pod (fp.xpo x)))
      (foreach (uns-mode uns-mode)
        (if (filter "-%" num-digits)
            ;; Rounding place is to the left of EXP => 0 unless mode=CEILING
            (if (filter ROUND-AWAY uns-mode)
                (fp.ctor (i+1 pod) (fp.sign x) "01")
                FP0)
            ;; num-digits 0 or greater
            (fp.ctor<<1 (fp.xpo x)
                        (fp.sign x)
                        (uf-round-at num-digits uns-mode (fp.uf x)))))))

   ((findstring 1 (fp.uf x))
    (or 0 (f-round (f-norm x) pod mode)))

   (x
    ;; return NIL when X is NIL
    FP0)))


(define (f+x ae as af be bs bf)
  (define `b-pad
    (if (findstring "-" (subst "10" "-" (._. ae be)))
        ;; multi-digit ae or be
        (subst 1 "0 " (tally (spread (i- ae be))))
        ;; single-digit exponents
        (subst be nil 1 "0 " ae)))

  (cond
   ((i< ae be)
    (f+x be bs bf ae as af))

   ((filter as bs)
    ;; sign is same => add
    (fp.ctor<<1 ae as (uf-add (>>1 af) (>>1 (.. b-pad bf)))))

   (else
    ;; difference
    (f-norm (._. ae (uf-sign-sub af (.. b-pad bf) (findstring "-" as)))))))


;; Add A to B.  FP-encoded numbers in and out.
;;
(define (f+ a b)
  &public
  (and a b
       (f+x (fp.xpo a) (fp.sign a) (fp.uf a)
            (fp.xpo b) (fp.sign b) (fp.uf b))))


;; Subtract B from A.
;;
(define `(f-sub-m a b)
  &public
  (f+ a (f-negate b)))


(define (f- a b)
  &public
  (f-sub-m a b))


;; Multiply A by B.
;;
;; Note: Accepts non-normalized values.
;;
(define (f* a b)
  &public
  (define `exp (i+ (fp.xpo a) (fp.xpo b)))
  (define `sgn (sign-mul (fp.sign a) (fp.sign b)))
  (define `m (uv-mul (fp.uf a) (fp.uf b)))
  (and a b (fp.new exp sgn m)))


;; Return X².
;;
(define (f-sq x)
  &public
  (f* x x))


;; f*~: Compute X*Y to the precision given by POD (see pod.from-prec).
;; Called via (prec-op "mulp" ...)
;;
;; X & Y must be normalized (no leading zeros in UF).
;;
(define (f*~ x y pod)
  &public
  (and
   pod x y
   ;; Add one to `exp` because the product might round up to the next place,
   ;; so uf-round-at shifts the fraction (divides it by 10).
   (foreach (exp (i+ (fp.xpo x) (fp.xpo y)))
     (foreach (digits (pod.size pod exp))
       (define `(digits-from f)
         (native-strip
          (._. (word 1 (fp.uf f))
               (wordlist 1 digits (rest (fp.uf f))))))

       (if (n<0? digits)
           ;; Rounding place is more than one digit to the left of our result.
           FP0
           ;; Compute and round even when digits==0, because rounding can
           ;; carry into the last digit place.
           (f-round (fp.new exp
                            (sign-mul (fp.sign x) (fp.sign y))
                            (uv-mul (digits-from x) (digits-from y)))
                    pod ROUND-NEAR))))))


;; o2 operator
(define (i*~ x y pod)
  (fp2u (f*~ (ui2fp x) (ui2fp y) pod)))


;; Divide X by Y.
;;
;; X & Y must be normalized (no leading zeros in UF).
;; POD = see pod.from-prec
;; MODE = rounding mode.
;;
;; The numerical value of X/Y is given simply:
;;
;;    Q = X/Y = X.UF/X.UF * 10^(X.EXP-Y.EXP) * X.SGN * Y.SGN
;;
;; But there are some complications:
;;
;;  1. uf-div requires X.UF < Y.UF, so we divide X.UF by 10 and increment
;;     X.EXP when necessary.
;;  2. In order to count *significant* digits in QF, we need X.UF >= Y.UF/10,
;;     which ensures the first digit of Q.UF is non-zero.
;;  3. Rounding may result in Q.UF==1 overflowing the UF value result.  The
;;     rounding functions return Q.UF/10 to avoid overflow.
;;
(define (f/ x y pod mode)
  &public
  (define `x.uf (fp.uf x))
  (define `y.uf (fp.uf y))
  (define `q.sgn (sign-mul (fp.sign x) (fp.sign y)))

  (cond
   ;; Handle zero and non-normalized
   ((not (findstring 101 (.. (fp.msd x) (fp.msd y))))
    (if (findstring 1 y.uf)
        (if (findstring 1 x.uf)
            (f/ (f-norm x) (f-norm y) pod mode)
            (if x FP0 nil))
        nil))

   ;; Now: X.UF >= 0.1,  Y.UF >= 0.1
   (pod
    (let ((q.exp_ (Mi- (fp.xpo x) (fp.xpo y)))
          (x.uf_ x.uf)
          (y.uf y.uf)
          (q.sgn q.sgn)
          (pod pod)
          (uns-mode (uns-round-mode mode q.sgn))
          (xlt? (uf< x.uf y.uf)))

      ;; ensure X < Y when calling uf-div
      (define `x.uf (if xlt? x.uf_ (>>1 x.uf_)))
      (define `q.exp (if xlt? q.exp_ (i+1 q.exp_)))

      (foreach (q.exp q.exp)
        (foreach (num-digits (pod.size pod q.exp))
          (if (filter "-%" num-digits)
              ;; Rounding place is to the left of Q.EXP
              ;; result = 0 unless uns-mode=AWAY
              (if (filter ROUND-AWAY uns-mode)
                  (fp.ctor (i+1 pod) q.sgn "01")
                  FP0)

              ;; Non-negative num-digits
              (fp.ctor<<1 q.exp q.sgn (uf-div x.uf y.uf num-digits uns-mode)))))))))


;; o2 operator
(define (i/ x y pod mode)
  (fp2u (f/ (ui2fp x) (ui2fp y) pod mode)))


;; Return the remainder after flooring division:  R = A - B*floor(A/B)
;;
;; For positive A, B:
;;    R = A - B*floor(A/B)
;;    A/B = AF/BF << (AE-BE)
;;    floor(A/B) = floor(AF/BF << (AE-BE))
;;    (uf-div AF BF N=(AE-BE) ROUND-REMAINDER) -->
;;       REM = (AF - BF*Qt) << N
;;        Qt = floor(AF/BF << N) >> N
;;           = floor(A/B) >> N
;;       REM = (AF - BF*floor(A/B) >> AE << BE) << AE >> BE
;;           = (A - B*floor(A/B)) >> BE
;;
(define (f-mod a b)
  &public
  (cond
   ;; Normalized and non-zero?
   ((not (findstring 101 (.. (fp.msd a) (fp.msd b))))
    (if (findstring 1 (fp.uf b))
        (if (findstring 1 (fp.uf a))
            (f-mod (f-norm a) (f-norm b))
            (if a FP0 nil))
        nil))

   ;; signs differ?
   ((not (findstring (fp.sign a) (fp.sign b)))
    (let ((m (f-mod a (f-negate b)))
          (b b))
      (if (findstring 1 (fp.uf m))
          (f+ b m)
          m)))

   ((i< (fp.xpo a) (fp.xpo b))
    a)

   (else
    (fp.new (fp.xpo b)
            (fp.sign a)
            (uf-div (>>1 (fp.uf a))
                    (fp.uf b)
                    (u2d (Mi- (i+1 (fp.xpo a)) (fp.xpo b)))
                    ROUND-REMAINDER)))))


;; o2 operator
(define (i-mod x y)
  (if (findstring "-" (.. x y))
      (fp2u (f-mod (ui2fp x) (ui2fp y)))
      (i-div-uns x y ROUND-REMAINDER)))


;; Truncate FX (towards zero).
;;
(define (f-trunc fx)
  &public
  (if (n>0? (fp.xpo fx))
      ;; Avoid using EXP as a word index if it's too large
      (if (word 9 (spread (fp.xpo fx)))
          fx
          (wordlist 1 (u2d (i-add-ones (fp.xpo fx) 11)) fx))
      (if fx FP0)))


;; Raise N to the next integer equal to or larger (away from zero).
;;
(define (f-mag-ceiling n)
  (if (n>0? (fp.xpo n))
      (let ((tr (f-trunc n))
            (n n))
        (if (findstring 1 (subst tr nil n))
            ;; round magnitude up
            (fp.ctor<<1 (fp.xpo tr)
                        (fp.sign tr)
                        (uf-carry (>>1 (.. (fp.uf tr) 1))))
            tr))
      (if (findstring 1 (fp.uf n))
          (fp.ctor "01" (fp.sign n) "01")
          (if n FP0))))


(define (f-floor n)
  &public
  (cond
   ((findstring " -" n) (f-mag-ceiling n))
   (n (f-trunc n))))


(define (f-ceil n)
  &public
  (cond
   ((findstring " +" n) (f-mag-ceiling n))
   (n (f-trunc n))))


;; ASSERT: A and B are normalized (fp.uf >= 0.1)
;;
(define (f-cmp a b)
  &public
  (cond
   ;; Both are positive
   ((findstring (findstring "+ 01" a) b)
    (or (i-cmp (fp.xpo a) (fp.xpo b))
        (uf-cmp (fp.uf a) (fp.uf b))))

   ;; Treat NaN as less than everything else
   ((not (and a b))
    (if a 1 (if b "~")))

   ;; A=0 or B=0 ?
   ((findstring "00" (.. (fp.msd a) (fp.msd b) 0))
    (cond
     ;; A!=0, B=0
     ((findstring 1 (fp.msd a))
      (if (filter "-" (fp.sign a)) "~" 1))
     ;; A=0, B!=0
     ((findstring 1 (fp.msd b))
      (if (filter "-" (fp.sign b)) 1 "~"))
     ;; A=B=0
     (else nil)))

   ((fp<0? a)
    (if (fp<0? b)
        (f-cmp (f-negate b) (f-negate a))
        "~"))

   (else 1)))


(define `(f< fa fb)
  &public
  (findstring 1 (f-cmp fb fa)))


;;--------------------------------
;; f-fix
;;--------------------------------


;; Make LIST N words long or longer, prepending WORDs if necessary.
(define (extend-left list n word)
  (._. (filter word (join (repeat-words word n) list))
       list))


;; Format number as a fixed-width decimal
;; MIN = minimum width (padding is spaces on left)
;; DEC = digits to the right of the decimal
;;
(define (f-fix x ?min ?dec)
  &public
  (define `right
    (subst 00 0 (join (repeat-words 0 dec)
                      (wordlist 1 dec (fp.mod1-uf x)))))
  (define `left
    (spread (fp.trunc-ui x)))

  (define `chars
    (if x
        (u2d (._. left (if (n>0? dec) (._.  "." right))))
        "N a N"))

  (subst " " nil "_" " " (extend-left chars min "_")))


;;--------------------------------
;; f-range, i-range
;;--------------------------------


;; Non-integer X or Y, or STEP != 1.
;;
(define (f-range x y ustep)
  (let ((step (u2fp ustep))
        (x x) (y y))
    (let ((k (f/ (f- y x) step 0 ROUND-FLOOR))
          (x x) (step step))
      (u2d
       (foreach (ndx (d2u (uv-range 0 (spread (fp.trunc-ui k)))))
         (fp2u (f+ x (f* step (ui2fp ndx)))))))))


(define (i-range x y step)
  (define `neg-x (subst "- " nil (spread x)))
  (define `neg-min-y (if (i<0? y) (subst "- " nil (spread y)) 01))
  (define `pos-min-x (if (i<=0? x) 0 (spread x)))
  (define `pos-y (spread y))

  (if (filter 01 step)
      (native-strip
       (._.
        ;; Negative range: X ... min(Y,-1)
        (if (i<0? x) (addprefix "-" (reverse (uv-range neg-min-y neg-x))))
        ;; Non-negative range: max(X,0) ... Y
        (if (i<0? y) nil (uv-range pos-min-x pos-y))))
      ;; step might be a float..
      (f-range (ui2fp x) (ui2fp y) step)))
