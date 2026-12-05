;;----------------------------------------------------------------
;; mathc: Complex numbers
;;----------------------------------------------------------------

(require "core")
(require "mathi.scm")
(require "mathf.scm")
(require "mathfx.scm")


(define final-pod-ov nil)
(define `(final-pod pod)
  (or final-pod-ov pod))


(define `(f/N x y pod)
  (f/ x y pod ROUND-NEAR))


(define (i-max x y)
  (if (i< x y) y x))


(define `(f-both-zero? a b)
  (not (filter "01%" (._. (fp.msd a) (fp.msd b)))))


;; TODO: avoid intermediate value explosions
(define `(f+~ x y pod) (f+ x y))


(define `(di+ x y)
  (u2d (i+ (d2u x) (d2u y))))


(define (pod+ pod n)
  (if (pod.place pod)
      (i- pod (d2u n))
      (di+ pod n)))


;;----------------------------------------------------------------
;; "C" encoding
;;----------------------------------------------------------------


;; Construct a new C number representing A+Bi.  A, B are FP-encoded numbers.
;;
;;    C = [B.xpo B.sign B.u A.xpo A.sign ...A.uf]
;;
(define (c.ctor a b)
  ;; Crafted version of the following; evaluates each arg once.
  ;;   (._. (fp.xpo b) (fp.sign b) (smash (fp.uf b)) a))
  (._. (subst "-" "- " "+" "+ " " 0" 0 b) a))


(define `(c.ctor-real a) (.. "0 + 0 " a))
(define (c.new a b) (and a b (c.ctor a b)))
(define (c.new-real a) (if a (c.ctor-real a)))
(define `(c.a c) &public (nth-rest 4 c))
(define `(c.b c) &public (.. (wordlist 1 2 c) (spread (word 3 c))))
(define `(c.a-xpo c) &public (word 4 c))
(define `(c.a-sign c) &public (word 5 c))
(define `(c.a-uf c) &public (nth-rest 6 c))
(define `(c.b-xpo c) &public (word 1 c))
(define `(c.b-sign c) &public (word 2 c))
(define `(c.b-u c) (word 3 c))
(define `(c.b-uf c) &public (native-strip (spread (c.b-u c))))

(define `(c.has-real? c)
  &public
  (findstring 1 (word 1 (c.a-uf c))))

(define `(c.has-imag? c)
  &public
  (findstring 1 (c.b-u c)))

(define `(c.non-zero? c)
  (or (c.has-real? c) (c.has-imag? c)))


(define `FP2 "01 + 011")
(define `FP4 "01 + 01111")
(define `FP1/2 "0 + 011111")
(define `FP1/4 "0 + 011 011111")
(define `C0 (c.ctor-real FP0))
(define `C1 (c.ctor-real FP1))
(define `C2 (c.ctor-real FP2))


;; Parse and validate text form of a C value.  X is U-encoded text, in which
;; digits have been converted to unary but other non-digit text may appear.
;;
;; Return a C value, or NIL when the input is not a valid number.
;;
(define (u2c x)
  &public
  (define `(rm-u-prefix prefix str)
    (subst (.. 9 prefix) nil (.. 9 str)))

  (define `(prep-i b)
    (patsubst "+%" "%"
              (patsubst "%i" "%"
                        (subst "i" "01i" "001i" "0i" "101i" "1i" b))))

  ;; split at "+/-" between REAL & IMAGINARY
  (if (not (findstring "i" x))
      (c.new-real (u2fp x))
      ;; split at "+" or "-" that isn't part of E+/-
      (foreach (w (word 1 (subst "+" " +" "-" " -" "E " "E" "e " "e" x)))
        ;; one word => imaginary component
        (define `one? (findstring x w))
        (c.new (if one? "0 + 0" (u2fp w))
               (u2fp (prep-i (if one? w (rm-u-prefix w x))))))))


;; Convert "C" format to U-encoded string. Return nil if C is nil.
;;
(define (c2u x)
  &public
  ;; Include at least one numeric digit for valid SCAM source format
  (define `abs-i
    (fp.ctor (c.b-xpo x) "+" (spread (c.b-u x))))

  (if x
      (or
       (.. (if (c.has-real? x)
               (.. (fp2u (c.a x))
                   (if (c.has-imag? x)
                       (.. (c.b-sign x) (patsubst 01 nil (fp2u abs-i)) "i")))
               (if (c.has-imag? x)
                   (.. (fp2u (c.b x)) "i"))))
       0)))


(define (d2c text) &public (u2c (d2u text)))
(define (c2d text) &public (u2d (c2u text)))


;; Dispatch to (cx<NAME> X-REAL X-IMAG Y-REAL Y-IMAG ...)
;;
(define (cx2 name x y ?opt1 ?opt2)
  &public
  (native-call name (c.a x) (c.b x) (c.a y) (c.b y) opt1 opt2))


(define (cx-round a b pod mode)
  (if (or (pod.place pod)
          (fp=0? b)
          (fp=0? a))
      (c.new (f-round a pod mode) (f-round b pod mode))
      (cx-round a b
                (i- (if (i< (fp.xpo a) (fp.xpo b)) (fp.xpo b) (fp.xpo a))
                    (d2u pod))
                mode)))

(define (c-round x pod mode)
  (cx-round (c.a x) (c.b x) pod mode))


(define (cx+ xa xb ya yb)
  (c.new (f+ xa ya) (f+ xb yb)))

(define (c+ x y)
  (cx+ (c.a x) (c.b x) (c.a y) (c.b y)))


(define (cx- xa xb ya yb)
  (c.new (f- xa ya) (f- xb yb)))

(define `(c- x y)
  (cx2 (native-name cx-) x y))


(define (cx* xa xb ya yb)
  (c.new (f- (f* xa ya) (f* xb yb))
         (f+ (f* xa yb) (f* xb ya))))

(define (c* x y)
  (cx* (c.a x) (c.b x) (c.a y) (c.b y)))


(define (cx*~ xa xb ya yb pod)
   (foreach (p++ (pod+1 pod))
     (cx-round (f- (f*~ xa ya p++) (f*~ xb yb p++))
               (f+ (f*~ xa yb p++) (f*~ xb ya p++))
               pod
               ROUND-NEAR)))


(define (cx/ xa xb ya yb pod mode)
  ;; X/Y = X·Y̅ / (Y·Y̅) = X·Y̅ / |Y|²
  (foreach (p++ (pod+1 (pod+1 pod)))
    (let ((d (f+ (f-sq ya) (f-sq yb)))
          (a (f+ (f*~ xa ya p++) (f*~ xb yb p++)))
          (b (f- (f*~ xb ya p++) (f*~ xa yb p++)))
          (p++ p++) (pod pod) (mode mode))
      (cx-round (f/ a d p++ mode)
                (f/ b d p++ mode)
                pod
                mode))))

(define (c/ x y pod mode)
  (cx/ (c.a x) (c.b x) (c.a y) (c.b y) pod mode))


(define (cx-cmp xa xb ya yb)
  (or (f-cmp xa ya)
      (f-cmp xb yb)))


(define (cx-mod xa xb ya yb)
  (let ((q (cx/ xa xb ya yb 0 ROUND-FLOOR))
        (xa xa) (xb xb) (ya ya) (yb yb))
    (let ((m (cx* (c.a q) (c.b q) ya yb))
          (xa xa) (xb xb))
      (cx- xa xb (c.a m) (c.b m)))))


;; Compute ln(X) where X = A + B·i
;;
(define (cx-ln a b pod)
  (define `pod++ (pod+1 pod))
  ;; ln( r*eᶿⁱ ) = ln(r) + θi = ln(r²)/2 + θi
  (define `r² (f+ (f* a a) (f* b b)))
  (define `lnr (f/N (f-ln r² pod++) FP2 pod))
  (define `θ (f-atan2 b a pod))
  (cx-round lnr θ pod ROUND-NEAR))

(define (c-ln x pod)
  (cx-ln (c.a x) (c.b x) pod))

;; Float -> Complex
(define (fc-ln fx pod)
  (cx-ln fx FP0 pod))


;; Compute eˣ where X = A + B·i
;;
(define (cx-exp a b pod)
  ;; e^(a+bi) = e^a * e^(bi) = e^a * ( cos b + i sin b )
  (define `pod++ (pod+1 pod))
  (let ((ea (f-exp a pod++))
        (cb (f-cos b pod++))
        (sb (f-sin b pod++))
        (pod pod))
    (cx*~ ea FP0 cb sb pod)))


(define (c-exp x pod)
  (cx-exp (c.a x) (c.b x) pod))


;; Compute log X base B: log_b(x) = ln(x) / ln(b)
;;
(define (cx-log xa xb ba bb pod)
  (define `pod++ (pod+1 pod))
  (c/ (cx-ln xa xb pod++)
      (cx-ln ba bb pod++)
      (final-pod pod)
      ROUND-NEAR))


;; Compute X^Y
;;
(define (cx^ xa xb ya yb pod)
  ;; TODO: proper internal precision calculation
  (define `pod-int (pod+ pod 5))
  (define `x=0? (not (or (fp!=0? xa) (fp!=0? xb))))
  (define `y=0? (not (or (fp!=0? ya) (fp!=0? yb))))

  ;; x^y = e^(y*(ln x))
  (if (or x=0? y=0?)
      (cond ((not x=0?) C1)
            ((not y=0?) C0))
      ;; x != 0
      (let ((lnx (cx-ln xa xb pod-int))
            (ya ya) (yb yb) (pod-int pod-int) (pod pod))
        (c-exp (cx*~ ya yb (c.a lnx) (c.b lnx) pod-int) pod))))


(define (fc^ fx fy pod)
  (cx^ fx FP0 fy FP0 pod))


;; Compute sin(X) where X = A + B·i
;;
(define (cx-sin a b pod)
  (foreach (pod++ (pod+1 pod))
    ;; sin z = (e^iz - e^-iz)/2i
    (c/ (c- (cx-exp (f-negate b) a pod++)
            (cx-exp b (f-negate a) pod++))
        (c.ctor FP0 FP2)
        pod
        ROUND-NEAR)))


(define (c-sin x pod)
  (cx-sin (c.a x) (c.b x) pod))


;; Compute cos(X) where X = A + B·i
;;
(define (cx-cos a b pod)
  (foreach (pod++ (pod+1 (pod+1 pod)))
    ;; sin z = (e^iz - e^-iz)/2i
    ;; cos z = (e^iz + e^-iz)/2
    (c/ (c+ (cx-exp (f-negate b) a pod++)
            (cx-exp b (f-negate a) pod++))
        C2
        pod
        ROUND-NEAR)))


(define (c-cos x pod)
  (cx-cos (c.a x) (c.b x) pod))


;; Complex -> Float
(define (cf-mag x pod)
  &public
  (f^ (f+ (f-sq (c.a x))
          (f-sq (c.b x)))
      FP1/2 pod))


;; Calculate log(1 + Z) where Z = X/Y.
;; Z must be a real number >= -1
;;
;; log(z+1) = z - z²/2 + z³/4 - ...
;; log(z+1) = z, with error < z²/2.
;;     For error < 0.5U:  |(z²/2)/z| < 10^-N
;;                               |z| < 2e-N
;;                         (exp10 z) < -N
;;
(define (f-ln2 x y pod)
  (cond
   ((fp=0? x) FP0)

   ((pod.place pod)
    ;; log(in) : Dᵢ = -Nₒ + 2
    (foreach (podi (u2d (i-max U1 (i- U3 (pod.place pod)))))
      (f-ln (f/N (f+~ x y podi) y podi) pod)))

   ((f< (f-abs x) (f-abs y))
    ;; |x/y| < 1
    (if (f< pod (f- (fp.xpo y) (fp.xpo x)))
        ;; very tiny |a/b| < 10^-N   =>  log(1+x) ~= x
        (f/N x y pod)
        ;; `+` will expand number of digits, to xt most ~ 2·POD
        (f-ln (f+ FP1 (f/N x y (1+ pod))) pod)))

  (else
   ;; x/b >= 1
   (f-ln (f/N (f+~ x y (di+ pod 3)) y (di+ pod 2)) pod))))


;; Compute atan(X) where X = A + Bi
;;
;; atan(a + bi) -> ra + rb·i where:
;;
;;   ra = 1/2 · atan2(2a, 1 - a² - b²)
;;   rb = 1/4 · ln( (a² + (b+1)²) / (a² + (b-1)²) )
;;      = 1/4 · ln( 1 + 4b / (a² + (b-1)² )
;;
(define (cx-atan a b pod)
  (define `a² (f-sq a))
  (define `b² (f-sq b))
  (define `pod++ (pod+1 pod))
  (foreach (pod++ (pod+1 pod))
    (cx-round
     (f* (f-atan2 (f* a FP2) (f- (f- FP1 a²) b²) pod++) FP1/2)
     (f* (f-ln2 (f* b FP4) (f+~ a² (f-sq (f- b FP1)) pod++) pod) FP1/4)
     pod
     ROUND-NEAR)))


(define (c-atan x pod)
  (cx-atan (c.a x) (c.b x) pod))


(define (cx-atan2 ya yb xa xb pod)
  ;; TODO: analyze intermediate precision requirements
  (foreach (pod++ (pod+1 pod))
    (if (f-both-zero? xa xb)
        (f/N (f-pi pod++) FP4 pod)
        (c-atan (cx/ ya yb xa xb pod++ ROUND-NEAR) pod))))


(define (cx-range xa xb ya yb ustep)
  (let ((step (u2c ustep))
        (xa xa) (xb xb) (ya ya) (yb yb))
    ;; use real component of (x // step) as K (number of elements - 1)
    (let ((k (c.a (c/ (cx- ya yb xa xb) step 0 ROUND-FLOOR)))
          (x (c.ctor xa xb))
          (step-a (c.a step))
          (step-b (c.b step)))
      (u2d
       (foreach (ndx (d2u (uv-range 0 (spread (fp.trunc-ui k)))))
         (c2u (c+ x (cx* step-a step-b
                         (ui2fp ndx) FP0))))))))
