;;----------------------------------------------------------------
;; math2 : Transcendental functions
;;----------------------------------------------------------------

(require "core.scm")
(require "math0.scm")
(require "math1.scm")

;;----------------------------------------------------------------
;; Utilities (to reconcile with mcore.scm & math.scm)
;;----------------------------------------------------------------


(define `FP2 "01 + 011")


(define `(fp=0? x)
  (not (fp!=0? x)))


(define `(fp-is-int? x)
  (and (u>0? (fp.xpo x))
       (u>= (fp.xpo x) (d2u (words (uf-trim-tz (fp.uf x)))))))


;; Return value of `(trunc X)` as a UI value (signed, U-encoded).
;;
(define (fp.trunc-ui x)
  (if (n>0? (fp.xpo x))
      (.. (findstring "-" (fp.sign x))
          (smash (subst 9 nil (filter "0%" (join (u-zeros (fp.xpo x))
                                                 (subst 0 9 (fp.uf x)))))))
      0))


;; add one or two 1's to the magnitude of a U-encoded integer
(define `(ui-bump u ones)
  (or (filter-out (.. "%" T10) (.. u ones))
      (u-carry-all (.. u ones))))


;; Remove the initial (words B) words from A
;;
(define `(wsub a b)
  (nth-rest (words (>>1 b)) a))


(define `(nzeros len)
  (repeat-words 0 len))


(define `(place-zeros pod)
  (u-zeros (0- pod)))


;; Conver POD to count of digits after the decimal place, assuming
;; the result is >= 0.1.
;;
(define (pod-to-count pod)
  (>>1 (if (pod.place pod)
           (place-zeros pod)
           (nzeros pod))))



;; see fp.mod1-uf & fp.mod10-uf
(define (xfp2uf x ?mod10)
  (define `pos (fp.xpo x))
  (define `uf (.. mod10 (fp.uf x)))
  (define `uf<<1 (nth-rest (if mod10 3 4) x))

  (if (n>0? pos)
      ;; Avoid using POS as word index if it's too large.
      ;; (word 1 LIST) == (word 4294967297 LIST) in some `make` builds.
      (or (if (not (word 9 (spread pos)))
              (nth-rest (u2d pos) uf<<1))
          0)
      (native-strip (._. (u-zeros (abs pos)) uf))))


;; Return (X / 10ᵖ) mod 1.  Result is UF fraction.
;;
(define `(fp.mod1-uf x)
  (xfp2uf x))


;; Return (X / 10ᵖ) mod 10.  Result is UF fraction, remainder/10.
;;
(define `(fp.mod10-uf x)
  (xfp2uf x "0 "))


;; Return first N digits of C, rounded to NEAREST unit in the last digit, or
;; NIL if there are not enough digits in C to determine the rounding at N.
;;
;; C = a UF value accurate to ± one unit in last digit.
;; COUNT = a list with N words
;;
(define (round-uf-const c count)
  ;; If C[N+1...] is empty or matches "49*" or "50*", we need more digits.
  ;; If C[N+1] ∈ {5,6,7,8,9}, return C[1..N] + 1
  ;; Otherwise, return C[1..N].

  (foreach (r (smash (wsub c count)))
      (define `not50*
        (subst ".011111" nil "0" nil (.. "." r)))
      (define `not49*
        (subst ".01111" nil U9 nil (.. "." r)))

      (and not49*
           not50*
           (if (filter "011111%" r)
               (uf-carry (.. (wordlist 1 (words count) c) 1))
               (wordlist 1 (words count) c)))))


;; Return first N digits of a constant, rounded to the nearest unit in the
;; last digit.  If necessary, call FNAME to obtain more digits.
;;
;; FNAME = the name of a function that, when called as (FNAME COUNT),
;;    returns a UF value accurate to within 10⁻ᴺ when rounded to N digits.
;; COUNT = a list of N words
;;
(define (get-uf-const fname count)
  (define `value-var (.. fname "/v"))
  (define `count-var (.. fname "/c"))
  (define `(compute-value nw)
    (rest (uf-round-at (words nw) ROUND-NEAR (native-call fname nw))))

  (or (round-uf-const (native-var value-var) count)
      (if (word 1 count)
          (begin
            (set-native count-var
                        (patsubst "%" 0 (._. "0 0 0 0 0"
                                             (join count (native-var count-var)))))
            (set-native value-var (compute-value (native-var count-var)))
            (get-uf-const fname count)))))


;; Multipy A x B using up to N digits of each, returning up to N digits.
;; May recalculate N.
;;
(define `(uf-mulp-raw a b n)
  (wordlist 1 n (uv-mul (or (wordlist 1 n a) 0)
                        (or (wordlist 1 n b) 0))))


;; Multipy A x B using up to N digits of each, returning up to N digits.
;;
(define `(uf-mulp a b n-expr)
  (foreach (n n-expr)
    (uf-mulp-raw a b n)))


;; Add or subtract.
;;
(define (uf-addsub a b is-sub?)
  (if b
      (uf-add a (if is-sub? (uv-complement b) b))
      a))


;; Divide fraction UF by integer U, returning at least N digits.
;;
(define `(uf-divu uf u n)
  ;; (uf-div A B) requires A < B.
  (define `q
    (uf-div (>>1 uf) (u2uv u) n ROUND-NEAR))
  (nth-rest 3 (.. (subst 1 nil 0 "0 " u) q)))


;;================================================================
;; Trigonometric Functions
;;================================================================


;; uf-atan-loop(x,a,b) = ∑ [n ≥ 0] x * aⁿ / (2n + b)
;;
;; arctan(x)  = uf-atan-loop(x, -x², 1)
;; arctanh(x) = uf-atan-loop(x, x², 1)
;;
;; X = UF number
;; ALZ = leading zeros in A
;; ANZ = digits following leading zeros in A
;; IS-SUB = when non-nil, subtract alternate terms
;; COUNT = list of words, one per digit of precision required
;;
(define (uf-atan-loop x alz anz is-sub b count)
  (define `b+2 (ui-bump b 11))
  (define `x/b (uf-divu x b (words (>>1 count))))

  (define `x*anz
    (uf-mulp anz x (words (wsub count alz))))

  ;; The remaining terms...
  (define `remainder
    (if (word (words (>>1 alz)) count)
        ;; uf-add accepts extra spaces and/or nil
        (._. alz (uf-atan-loop x*anz alz anz is-sub b+2 (wsub count alz)))))

  (if count
      (if (filter 0 (word 1 x))
          (if (filter 0 (word 2 x))
              (._. "0 0" (uf-atan-loop (nth-rest 3 x) alz anz is-sub b
                                       (nth-rest 3 count)))
              (>>1 (uf-atan-loop (rest x) alz anz is-sub b (rest count))))
          (uf-addsub x/b remainder is-sub))))


;; Compute arctanh(X).
;;
;; X must be less than (e²-1)/(e²+1) ≈ ~0.761594 or else the result will
;; overflow the UF range [0,1).  Performance is best with much smaller
;; values of X; the closer to zero the better.
;;
;; X = UF value
;; DIGITS = decimal
;;
;; Return value is a UF value.
;;
;; arctanh(x) = ∑ [n ≥ 0] x²ⁿ⁺¹ / (2n+1)
;;            = ∑ [n ≥ 0] x * x²ⁿ / (2n+1)
;;
(define (uf-atanh x count)
  (let ((xlz (uf-get-lz x))
        (xnz (uf-trim-lz x))
        (x² (uv-mul x x))
        (count count))
    (if xnz
        (begin
          (define `nz-out
            (let ((alz (uf-get-lz x²))
                  (anz (uf-trim-lz x²))
                  (count (wsub count xlz))
                  (xnz xnz))
              ;; Handle the first iteration of the loop here, mostly to
              ;; improve accuracy (no truncation in the initial X/1 term).
              (uf-add (._. alz (uf-atan-loop (uf-mulp xnz anz (words count))
                                             alz anz nil U3
                                             (wsub count alz)))
                      xnz)))
          (native-strip (._. xlz nz-out)))
        0)))


;; Compute arctan(X).
;;
;; X = UF value
;; COUNT = list of N words, where N = number of digits of precision
;; Result is a UF value.
;;
;; arctan(x) = ∑ [n ≥ 0] (-1)ⁿ x²ⁿ⁺¹ / (2n+1)
;;           = ∑ [n ≥ 0] (-1)ⁿ x * x²ⁿ / (2n+1)
;;
(define (uf-atan x count)
  (let ((xlz (uf-get-lz x))
        (xnz (uf-trim-lz x))
        (x² (uv-mul x x))
        (count count))
    (if xnz
        (native-strip (._. xlz (uf-atan-loop xnz (uf-get-lz x²) (uf-trim-lz x²)
                                             "-" U1 (wsub count xlz))))
        0)))


;; Return π/10 in UF format.
;;
(define (uf-pi count)
  ;; 1/239 = 0.(0041841)
  (define `uf1/239 (repeat-words
                    " 0 0 01111 01 011111111 01111 01"
                    (words count)))
  (define `4*acot5 (uf*4 (uf-atan U2 count)))
  (define `acot239 (uf-atan uf1/239 count))

  ;; π/4 = 4*atan(1/5) - atan(1/239)
  (uf*4 (>>1 (uf-sub 4*acot5 acot239))))


;; Return N digits of π, caching results.
;;
(define `(const-pi count)
  (get-uf-const (native-name uf-pi) count))


(define (f-pi pod)
  &public
  (make-fp U1 "+" (const-pi (pod-to-count pod))))


;; Compute atan(UFM)
;;
(define (f-atan-tiny ufm count count-lz)
  (define `small-count
    (._. count (if count-lz (uf-get-lz ufm))))

  (make-fp-norm "0" "+" (uf-atan ufm small-count)))


;; Compute atan(FX / FY)
;;
;; FLIPS describes lines around which we have reflected coordinates to
;;    arrive at FM: "/" => X=Y diagonal, "|" => Y axis.
;;
;; Note:  atan(X) = atan(1) + atan(A)   where A = (X-1)/(X+1)
;;        atan(X) = π/4 + atan(A)   where A = (X-1)/(X+1)
;;
(define (f-atan2 fy fx pod ?flips)
  &public
  (define `FP0.42 "0 + 01111 011")
  (define `(round x)
    (f-round x pod ROUND-NEAR))

  (cond
   ((findstring " -" fy)
    (f-negate (f-atan2 (f-abs fy) fx pod)))

   ((fp<0? fx)
    (f-atan2 fy (f-abs fx) pod "|"))

   ((f< fx fy)
    (f-atan2 fx fy pod (.. flips "/")))

   ((not pod)
    nil)

   ((and (fp!=0? fx) fx fy)
    ;; 0 < FY/FX <= 1
    (round
     (let ((fm (f/ fy fx (pod+1 pod) ROUND-NEAR))
           (count (pod-to-count pod))
           (flips flips) (pod pod))

       (let ((theta
              (if (f< fm FP0.42)
                  (f-atan-tiny (fp.mod1-uf fm) count (pod.digits pod))
                  ;; atan(x) = π/4 - atan(a) where a = (1-x)/(x+1))
                  ;; Here we know the result will not have leading zeros, so
                  ;; we can ignore the pod-is-digits case.
                  (let& ((π/4 (make-fp "0" "+" (rest (uf*0.25 (const-pi count)))))
                         (a (f/ (f-sub-m FP1 fm)
                                (f+ fm FP1)
                                (pod+1 pod)
                                ROUND-NEAR)))
                    (f-sub-m π/4 (f-atan-tiny (fp.mod1-uf a) count nil)))))
             (count-lz (pod.digits pod))
             (flips flips) (count count))

         ;; Transform theta to reverse the transformations applied to X & Y.
         (define `small-count
           (._. count (if count-lz (uf-get-lz (fp.mod1-uf theta)))))

         (if flips
             (f+ (if (filter "|/" flips)
                     theta
                     (subst " +" " -" theta))
                  (make-fp-norm U1 "+" (if (filter "|" flips)
                                             (const-pi small-count)
                                             (uf*0.5 (const-pi small-count)))))
              theta)))))))


;; Called from `op`
(define (u-atan2 y x pod)
  (fp2u (f-atan2 (u2fp y) (u2fp x) pod)))


;; Compute X - N·π
;;
;; N = multiplier, must NOT be zero!
;; EXTRA = allowance for additional precision (see below).
;;
;; The non-trivial thing here is that when X is very close to N·π, and POD
;; is digits, the first non-zero digit in the result can be far to the right
;; of the decimal point, leaving us with not enough significant digits in R.
;;
(define (f-sub-pi x n pod extra)
  ;; PIP is the rounding place for π that we expect to give enough precision
  ;; for the remainder, assuming up to EXTRA leading zeros in R.
  (define `pip
    (u-
     ;; right of decimal in pi*n
     (u+ (or (pod.place pod) (0- (d2u pod)))
         extra)
     ;; left of decimal in pi*n
     (fp.xpo x)))

  (foreach (pip pip)
    (let ((r (f-sub-m x (f* n (f-pi (u-1 pip)))))
          (x x) (n n) (pod pod) (extra extra) (pip pip))
      (if (and (pod.digits pod)
               (or (fp=0? r)
                   (u< (fp.xpo r) extra)))
          (f-sub-pi x n pod pip)
          r))))


;; circ(k, x, m) = ∑ [n≥0] x·(-m)ⁿ / (2n+k+1)!
;;               = x - x·m/k/(k+1) + x·m²/k/(k+1)/(k+2)/(k+3) - ...
;;
(define (uf-circ-loop k x m count)
  (define `x*m/k/k+1
    (foreach (n (words (._. "0" count)))
      (uf-divu (uf-divu (uv-mul x m) k n) (ui-bump k 1) n)))

  (if (findstring 1 (word 1 x))
      (uf-sub x (uf-circ-loop (ui-bump k 11) x*m/k/k+1 m count))
      (if count
          (>>1 (uf-circ-loop k (rest x) (wordlist 1 (words count) m)
                             (rest count)))
          x)))


;; Compute sin(FX) or cos(FX)
;;
;; IS-SIN : if true, compute `sin`, else compute `cos`
;; POD : required precision
;;
(define (f-circ is-sin x pod)
  (define `FP-1 "01 - 01")
  (define `FP4 "01 + 01111")
  (define `FP0.5 "0 + 011111")
  (define `FP0.8 "0 + 011111111")
  (define `-U2 "-011")

  (define `(count-u-digits u)
    (d2u (words (subst 0 " 0" "-" nil u))))

  (define `(f2w x) (subst " " "_" x))
  (define `(w2f w) (subst "_" " " w))

  ;; Convert POD to a rounding place for use in uf-circ-loop.  Rounding
  ;; errors *could* accumulate over iterations, which are on the order of
  ;; PLACE itself, so we add log10(PLACE) extra digits.
  (define `loop-digits
    (foreach (place (or (pod.place pod)
                        (if is-sin
                            (u- (fp.xpo x) (d2u pod))
                            (0- (d2u pod)))))
      (u- (count-u-digits place) place)))

  ;; second term is smaller than rounding position!
  (define `infinitesimal
    (u< (fp.xpo x) (or (pod.place pod)
                       (0- (d2u pod)))))

  (cond
   ((not (and x pod))
    nil)

   ((fp=0? x)
    (if is-sin FP0 FP1))

   ;; x ≤ ~π/4 : use series
   ((f< (f-abs x) FP0.8)
    (if infinitesimal
        (if is-sin x FP1)
        (foreach (loop-digits loop-digits)
          (define `(trim-mod1 x)
            (wordlist 1 loop-digits (fp.mod1-uf x)))
          (let ((x (trim-mod1 x))
                (x² (trim-mod1 (f* x x)))
                (sign (fp.sign x))
                (zeros (u-zeros loop-digits))
                (is-sin is-sin))
            (if is-sin
                (make-fp-norm 0 sign (uf-circ-loop U2 x x² zeros))
                (f-sub-m
                 FP1
                 (make-fp-norm 0 "+" (uf-circ-loop U3 (uf*0.5 x²) x²
                                                   zeros))))))))

   (else
    ;; Find nearest multiple of pi/2
    (define `pip (u- -U2 (fp.xpo x)))
    (foreach (_n (f2w (f/ (f* x FP2) (f-pi pip) 0 ROUND-NEAR)))
      (define `n (w2f _n))
      (foreach (m (fp2d (f-mod n FP4)))
        (define `sp-pod (or (pod.place pod)
                            (if (filter (if is-sin "0 2" "1 3") m)
                                pod                  ;; need digits
                                (0- (d2u pod)))))    ;; use place
        (foreach (_xr (f2w (f-sub-pi x (f* n FP0.5) sp-pod -U2)))
          (define `xr (w2f _xr))
          ;; 0: xr ≅ x:       sin/cos x = sin/cos(x)       = sin/cos(xr)
          ;; 1: xr ≅ x-π/2:   sin/cos x = cos/sin(π/2-x)   = cos/sin(-xr)
          ;; 2: xr ≅ x-2π/2:  sin/cos x = -sin/cos(x-π)    = -sin/cos(xr)
          ;; 3: xr ≅ x-3π/2:  sin/cos x = -cos/sin(3π/2-x) = -cos/cin(-xr)
          (f* (if (filter "2 3" m) FP-1 FP1)
              (f-circ (if (filter "1 3" m) (not is-sin) is-sin)
                      (if (filter "1 3" m) (f-negate xr) xr)
                      pod))))))))


(define (f-sin x pod)
  &public
  (f-round (f-circ 1 x pod) pod ROUND-NEAR))


(define (f-cos x pod)
  &public
  (f-round (f-circ nil x pod) pod ROUND-NEAR))


;;================================================================
;; Logarithms
;;================================================================


;; Compute log(X) using:
;;
;;   log(x) = 2 * arctanh((x-1)/(x+1))
;;
;; A = X-1
;; B = (X+1)/10     Note: A < B
;; Result = log(X)
;;
(define (uf-log a b digit-zeros)
  ;;(assert (uf< a b))
  (uf*2 (uf-atanh (uf-div (or a 0) b (words digit-zeros) ROUND-NEAR)
                  digit-zeros)))


;; Result = log(X)  [UF]
;; X-1 may be nil (=> 0).
;; Assert: 0 ≤ X-1 < 0.2  ==>  0 ≤ Result < ~0.18
;;
(define `(uf-log-pos x-1 digit-zeros)
  (uf-log x-1              ;; x-1        < 0.2
          (._. "011" x-1)  ;; (x+1)/10   > 0.2
          digit-zeros))


;; Result = -log(X)  [UF]
;; X may be nil (=> 0).
;; Assert: 0.82 < X < 1  ==>  0 ≤ Result < 0.22
;;
(define `(uf-log-neg x digit-zeros)
  (define `(uf-invert x)
    (uf-carry (uv-complement x)))

  (uf-log (uf-invert x)  ;; 1-x       < 0.18
          (._. U1 x)   ;; (1+x)/10  > 0.182
          digit-zeros))


;; UM is a multiplier used to obtain a value close to 1 to in both uf-log-fr
;; and uf-exp-med.
;;
(define `um-frac "0 011")               ;; M = 1.02
(define `um/10 (._. U1 um-frac))
(define `um-top/10 "01 0 01")           ;; Top = (1+M)/2


(define (log-M count)
  (uf-log-pos um-frac (._. "0 0" count)))


(define `(const-log-M count)
  (get-uf-const (native-name log-M) count))


;; A vector [U₁ U₂ ...] where Uⱼ = Mʲ/10 and Mʲ < 10.
;;
(declare m-powers)

(define (calc-m-powers x/100 v)
  (if (findstring 1 (word 1 x/100))
      (set m-powers v v)
      (calc-m-powers (rest (uv-mul x/100 um/10))
                     (.. v (if v " ")
                         (patsubst "00%" "0%" (smash x/100))))))

(define `cached-m-powers
  (or m-powers (calc-m-powers (>>1 um/10) nil)))


;; A vector [R₁ R₂ ...] where Rⱼ = Top/Mʲ
;;
(declare m-powers-r)

(define (calc-m-powers-r)
  (set m-powers-r
       (patsubst
        "00%" "0%"
        (foreach (u cached-m-powers)
          (smash (uf-div um-top/10
                         (wordlist 1 6 (spread u))
                         4 ROUND-NEAR)))))
  m-powers-r)


(define `cached-m-powers-r
  (or m-powers-r (calc-m-powers-r)))


;; Count number of values in VALUES that are greater than UX.
;;
;; VALUES = list of U-encoded fractions in *descending* order
;; UX = a UF-encoded fraction
;;
(define (psrch ux values valuesgt)
  (if (eq? values valuesgt)
      ;; done
      (words valuesgt)
      ;; pick midpoint
      (foreach (ndx (words (subst "0 0" 0 (patsubst "%" 0 (._. values
                                                               valuesgt)))))
        (if (uf< ux (spread (word ndx values)))
            ;; midpoint > ux
            (psrch ux values (wordlist 1 ndx values))
            ;; midpoint <= ux
            (psrch ux (wordlist 2 ndx (.. "0 " values)) valuesgt)))))


;; Calculate logarithm for 0.1 ≤ X < 1.
;;
;; X is UF-encoded.
;; DIGITS-ZEROS is a list of "0" words, one per digit of accuracy.
;; Result = -log(X)/10 as UF number. 0 ≤ Y < ~0.23.
;;
;; We first find `a` closest to 1 where:
;;   a = x*Mᵖ
;;   x = a / Mᵖ
;;   log(x) = log(a) - log(M)*p
;;
;; We then compute log(a) using uf-log-pos/neg.  log(M) is cached.
;;
(define (uf-log-fr x digit-zeros)
  ;; DP = P where UX*Mᵖ is closest to 1.
  (foreach (dp (psrch x cached-m-powers-r nil))
    (define `Mᵖ
      (u2uv (word dp cached-m-powers)))

    (let ((a (if (filter 0 dp)
                 (>>1 x)
                 (uf-mulp Mᵖ x (words (._. "0 0" digit-zeros)))))
          (p (u2uv (d2u dp)))
          (digit-zeros digit-zeros))

      (define `a-mod-1 (rest a))
      (define `p-len (words p))
      (define `m-digit-words (._. digit-zeros 0 p))

      (define `p*logm/10
        (nth-rest p-len (uv-mul (const-log-M m-digit-words) p)))

      (define `count
        (.. digit-zeros " 0 " (word 75 digit-zeros)))

      (if (filter "01%" (word 1 a))  ;; a>=1
          (uf-sub p*logm/10 (>>1 (uf-log-pos a-mod-1 count)))
          (uf-add p*logm/10 (>>1 (uf-log-neg a-mod-1 count)))))))


(define (log-10 count)
  (uf-log-fr U1 (._. "0 0" count)))


(define `(const-log-10 count)
  (get-uf-const (native-name log-10) count))


;; When non-nil, override POD for the final rounding step in f-ln, f-exp,
;; sin, cos, atan, atan2.  [Used in testing.]
;;
(declare result-pod &public)


;; See log-size.
;; EXP and UF are the exponent and the fractional part of FX.
;; Result = U value with a single digit (may need carry propagation).
;;
(define (log-size-x exp uf)
  (cond
   ((filter "-01111 -0111 -011 -01 011 0111 01111 011111" exp)
    ;; 0.00001 ≤ x < 0.1  or  10 ≤ x < 100000
    U1)

   ((filter 01 exp)
    ;; 1 ≤ X < 10
    (if (findstring "11" (wordlist 1 2 uf))  ;; uf ≥ 1.2?
        ;; x >= 1.2
        "0"
        ;; X < 1.2 : return number of zeros after "1.", after replacing
        ;; "0010" with "0001" insize UF.
        (begin
          (define `lz
            (word 1 (subst " " nil "001000" "000100" U1 " " (.. uf "000"))))
          (.. "-0" (subst 0 1 lz)))))

   ((filter 0 exp)
    ;; 0.1 ≤ X < 1
    (if (findstring "111" (word 1 uf))  ;; uf ≥ 0.3?
        ;; 0.3 ≤ X < 1
        (if (findstring T9 (word 1 uf))
            ;; Count number of 9's after "0.".
            (.. "-0" (word 1 (subst U9 1  " 1" 1 uf)))
            ;; 0.3 ≤ x < 0.9
            "0")
        ;; X < 0.3  [X < 0.368 would be closer, but requires more code]
        U1))

   (else
    ;; exp >= 6 or exp <= -5
    ;; result = 1 + digitsin(-exp/5) = digitsin(exp*2)
    (.. 0 (subst 1 nil 0 1 (patsubst "011111%" "00%" (subst "-" nil exp)))))))


;; Estimate the exponent of log(FX), or 1+floor(log₁₀(logₑ(FX))).  The
;; estimate is either the exact value or one less.
;;
;; As FX approaches 0 or ∞, the exponent approaches ∞.
;; As FX approaches 1, the exponent approaches -∞.
;; If FX==1, results are undefined.
;;
;; FX is an FP value.
;; Result = U-value.
;;
(define `(log-size fx)
  (u-carry-all (log-size-x (fp.xpo fx) (fp.uf fx))))


;; COUNT = the number of digits to the right of the decimal point
;;
(define (f-log2 exp uf count)
  ;; Calculate using:  log(z * 10ᵖ) = log(z) + p*log(10)

  ;; 0 .. ~0.23
  (define `log-frac*0.1
    (uf-log-fr uf count))

  ;; log(10)*0.1 ≈ 0.23.  This will be multiplied by the exponent, so add as
  ;; many digits as in the exponent.
  (define `log-10*0.1
    (const-log-10 (._. count "0 0" (spread (abs exp)))))

  (if (uf< um/10 uf)
      ;; 0.102 < X < 1
      (f+ (if (findstring 1 exp)
              (f* (.. "01 + " log-10*0.1)
                  (u2fp exp))
              FP0)
          (.. "01 - " log-frac*0.1))
      ;; 0.1 <= X <= 0.102
      (f+ (f* (.. "01 + " log-10*0.1)
              (u2fp (u-sub-m exp U1)))
          (.. "0 + " (uf-log-pos (rest uf) (>>1 count))))))


;; Count digits to the right of the decimal point, given a starting place
;; and a number of digits.
;;
;; COUNT = list of N words, where N is the number of digits.
;; PLACE = a single-digit U value describing the starting place: 10^PLACE
;; Result = a list of NR words, where NR = no. of digits right of the decimal.
;;
(define (adjust-digit-count count place)
  (if (filter "-%" place)
      ;; PLACE is negative: add -SIZE words to COUNT
      (.. count (subst "-0" nil 1 " 1" place))
      ;; PLACE is positive: remove that many words from COUNT
      (nth-rest (words (subst 1 " 1" place)) count)))


;; Compute natural logarithm of FX.
;;
(define (f-ln fx pod)
  &public
  (define `count
    (if (pod.place pod)
        ;; NUPLACE = negative exponent (negative => left of decimal)
        (place-zeros pod)
        ;; POD = decimal number of digits.
        (adjust-digit-count (nzeros pod) (log-size-x (fp.xpo fx) (fp.uf fx)))))

  (and (fp>0? fx)
       pod
       (f-round (f-log2 (fp.xpo fx) (fp.uf fx) count)
                (or result-pod pod) ROUND-NEAR)))


;; Compute the logarithm of FX in base FB.
;;
(define (f-log fx fb pod)
  &public
  ;; DIV-COUNT is a count (word list) representing the number of significant
  ;; digits needed for the arguments to f-div in order to obtain a result
  ;; with precision as given by POD.  A-PLACE and B-PLACE are the places of
  ;; the most significant digit in A and B.
  (define `(div-count a-place b-place)
    (if (pod.place pod)
        ;; POD = place: U value (negative => left of decimal; non-negative => right)
        (adjust-digit-count
         (adjust-digit-count (._. "0 0" (place-zeros pod)) (0- a-place))
         b-place)
        ;; POD = decimal number of digits
        (._. "0 " (nzeros pod))))

  (define `result
    (foreach (x-size (log-size-x (fp.xpo fx) (fp.uf fx)))
      (foreach (b-size (log-size-x (fp.xpo fb) (fp.uf fb)))
        (let ((count-pre (div-count x-size b-size))
              (fx fx) (fb fb) (pod pod) (x-size x-size) (b-size b-size))

          (f/ (f-log2 (fp.xpo fx) (fp.uf fx)
                       (adjust-digit-count count-pre x-size))
              (f-log2 (fp.xpo fb) (fp.uf fb)
                       (adjust-digit-count count-pre b-size))
              (or result-pod pod)
              ROUND-NEAR)))))

  (and pod
       (fp>0? fx)
       (fp>0? fb)
       result))


;; Called from `op`
(define (u-log x b pod)
  (fp2u (f-log (u2fp x) (u2fp b) pod)))


;;--------------------------------
;; Exponentiation
;;--------------------------------


;; eˣ = ∑ [k ≥ 0] xᵏ / k!
;;    = ∑ [k ≥ 0] t(k), where t(0) = 1, t(k+1) = t(k) * x / (k+1)
;;
;; COUNT = list of N words, where N is number of digits of accuracy + 2
;;
(define (uf-exp-loop t x k+1 count)
  (define `(>>2 u) (._. "0 0" u))
  (define `k+2 (ui-bump k+1 1))

  ;; The remaining terms...
  (define `remainder
    (foreach (n (words count))
        (if (filter-out 0 n)
            ;; uf-add accepts extra spaces and/or nil
            (uf-exp-loop (uf-divu (uf-mulp-raw x t n) k+1 n)
                         x k+2 count))))

  (if count
      (if (findstring 1 (word 1 t))
          (uf-add remainder (>>1 t))
          (if (filter 0 (word 2 t))
              (>>2 (uf-exp-loop (nth-rest 3 t) x k+1 (nth-rest 3 count)))
              (>>1 (uf-exp-loop (rest t) x k+1 (rest count)))))))


;; Calculate eˣ.  Fast only when X is close to 0.
;;
;; X = UF-number (0 - 0.999....)
;; COUNT = list of N words, where N is requested precision + 2
;; Result = eˣ/10    (0 - 0.2718281828...)
;;
(define (uf-exp-small x count)
  ;; assumes no overflow
  (define `(uf-add-0.1 uf) (join uf 1))
  (uf-add-0.1 (uf-exp-loop x x U2 count)))


;; Calculate eˣ where 0 ≤ X ≤ ~2.30585.
;;
;; X/10 = UF fraction with value of X/10: 0 ... ~0.230585
;; COUNT = a list of N words, where N = requested precision + 2
;; Result = eˣ/100 ∈ (0.01,0.1)
;;
;; We compute via:
;;   x = j·ln(M) + r
;;   eˣ = Mʲ · eʳ
;;
(define (uf-exp-med x/10 count lnM)
  (define `lnM*10 (rest lnM))   ;; assume lnM < 0.1 (M < ~1.1)
  (define `x/100 (>>1 x/10))
  ;; fit a UV integer into a single word, and trim all leading zeros
  (define `(uv-to-word uv)
    (patsubst "0:%" "%" (patsubst "0:0:%" "%" (subst " " ":" uv))))

  ;; assume x/100 < LNM  ==>  M > 1.01
  ;; X/100 / (Y*10) ==> X/Y / 1000 => floor(X/Y) is first 3 digits
  (foreach (_j (uv-to-word (uf-div x/100 lnM*10 3 ROUND-TRUNC)))
    (define `j>0? (findstring 1 _j))
    (define `j (subst ":" " " _j))
    (define `j-dec (u2d (subst ":" nil _j)))

    (if j>0?
        (foreach (_p (word j-dec cached-m-powers))
          ;; r/10 = x/10 - j*lnM/10
          (define `r/10 (uf-sub x/10 (nth-rest (words j) (uv-mul lnM j))))
          (define `Mʲ/10 (wordlist 1 (words (>>1 count)) (spread _p)))
          (define `r-count (.. count (if (filter "0111%" _p) " 0")))
          (uv-mul (uf-exp-small (rest r/10) r-count) Mʲ/10))

        ;; X*10 < LNM
        (>>1 (uf-exp-small (rest x/10) count)))))


;; Calculate eˣ.
;;
;; eˣ = 10ⁱ·Mʲ·eʳ  where x = i·ln(10) + j·ln(M) + r
;; See math.md for an overview.
;;
(define (f-exp x pod)
  &public
  (define `out
    ;; count = number of sig digits needed for result
    (define `count (nzeros (pod.size pod (u+ (fp.xpo x) U1))))
    ;; kln10 = digits needed for ln(10)
    (define `ln10-ct (._. count "0 0" (u-zeros (fp.xpo x))))

    (if count
        ;; Compute i = x // log(10))
        (let ((ln10 (make-fp U1 "+" (const-log-10 ln10-ct)))
              (x x) (count count))
          (let ((i (f/ x ln10 "0" ROUND-FLOOR))
                (x x) (count count) (ln10 ln10))
            ;; I = floor(X/log(10))
            (define `exp
              (u-add-ones (fp.trunc-ui i) 11))
            (define `r0
              (fp.mod10-uf (f-sub-m x (f* i ln10))))
            (define `lnM
              (const-log-M (._. 0 0 0 count)))

            ;; The largest result we expect from uf-exp-med is ~10.  The
            ;; exact value should always be less than 10, imprecision
            ;; in calculating e^r could yield 10.
            (make-fp-norm exp "+" (uf-exp-med r0 (>>1 count) lnM))))
        FP0))

  (and x
       pod
       (f-round out (or result-pod pod) ROUND-NEAR)))


;; Raise X to the power of N.
;;
;; X = FP number
;; N = U-encoded non-negative integer
;;
(define (f-u-raise x n)
  &public
  (foreach (_n2 (subst "11" 2 "10" "022222" n))
    (define `n>1 (findstring 2 _n2))
    (define `n-is-odd? (findstring 1 _n2))
    (define `n//2 (subst 1 nil 2 1 _n2))
    (define `n/2 (subst 2 1 _n2))

    (if n>1
        (if n-is-odd?
            (f* (f-sq (f-u-raise x n//2)) x)
            (f-sq (f-u-raise x n/2)))
        (if (findstring 1 n)
            x
            FP1))))


;; Compute xʸ, defined as exp(y * log(x)).
;;
(define (f^ fx fy pod)
  &public

  ;; exponent of result + one or two digits for more accuracy
  (define `xpo
    (u+ (fp.trunc-ui (f* fy (u2fp (fp.xpo fx))))
        (if (filter "-" (fp.sign fy))
            U2
            U1)))

  ;; Compute significant digits needed.  See `Precision` in math.md.
  (foreach (udigits (pod.usize pod xpo))

    (define `(non-zero? f)
      (findstring 1 (word 3 f)))

    (define `x-or-y-zero?
      (filter "00% %0" (.. (word 3 fx) (word 3 fy))))

    ;; precision needed for (f-ln FX)
    (define `ln-pod
      (u2d (u+1 (u+ udigits (u+ (log-size fx) (fp.xpo fy))))))

    (define `result-digits
      (f* fy (d2fp (words (fp.uf fx)))))

    ;; We can use f-u-raise when Y is integer, Y>=0, and enough digits are
    ;; requested.  (For very large results with limited precision, the
    ;; exp/log approach is faster and less likely to fail.)
    (define `can-raise?
      (and (filter "+" (fp.sign fy))
           (fp-is-int? fy)
           (f< result-digits (u2fp (u*10 udigits)))))

    (and
     fx fy pod
     (cond
      (x-or-y-zero?
       (cond ((non-zero? fx) FP1)
             ((non-zero? fy) FP0)))

      ((u<=0? udigits)
       FP0)

      (can-raise?
       (f-round (f-u-raise fx (fp.trunc-ui fy)) pod ROUND-NEAR))

      ((fp<0? fx)
       (if (fp-is-int? fy)
           (subst "+" (if (fp!=0? (f-mod fy FP2)) "-" "+")
                  (f^ (f-abs fx) fy pod))))

      (else
       (f-exp (f* (f-ln fx ln-pod) fy) pod))))))


;; Called frop `op`
(define (u^ x y pod)
  (fp2u
   (if (and (filter "0% -0" y)
            (filter "0 -0%" pod))
       ;; When Y>=0 and rounding place is at or right of decimal (POD is
       ;; U>=0), result will be exact, so use f-u-raise, which is faster.
       (if (filter "0 -0" y)
           FP0
           (f-round (f-u-raise (u2fp x) y) pod ROUND-NEAR))
       (f^ (u2fp x) (u2fp y) pod))))
