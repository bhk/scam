(require "core")
(require "math0.scm")
(require "math1.scm")
(require "math2.scm")

(define final-pod-ov nil)
(define `(final-pod pod)
  (or final-pod-ov pod))

;; Parse complex number to "C" format

(define `FP2 "01 + 011")
(define `FP0.5 "0 + 011111")

(define `(f=0? f) (filter "%0" (fp.msd f)))

(define (d+ x y) (u2d (u+ (d2u x) (d2u y))))

(define (pod+ pod n)
  (if (pod.place pod)
      (u- pod (d2u n))
      (d+ pod n)))

;; A, B = FP-encoded numbers
;; C = [IXPO ISIGN IU RXPO RSIGN ...RUF]
(define (c.ctor a b)
  ;; Crafted version of the following; evaluates each arg once.
  ;;   (._. (fp.xpo b) (fp.sign b) (smash (fp.uf b)) a))
  (._. (subst "-" "- " "+" "+ " " 0" 0 b) a))

(define `(c.ctor-real a) (.. "0 + 0 " a))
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

(define `C0 (c.ctor-real FP0))
(define `C1 (c.ctor-real FP1))
(define `C2 (c.ctor-real FP2))


;; Parse and validate text form of a C value.  X is U-encoded text, in which
;; digits have been converted to unary but other non-digit text may appear.
;;
;; Returns a C value, or NIL when the input is not a valid number.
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
      (let ((a (u2fp x)))
        (if a (c.ctor-real a)))
      ;; split at "+" or "-" that isn't part of E+/-
      (foreach (w (word 1 (subst "+" " +" "-" " -" "E " "E" "e " "e" x)))
        ;; one word => imaginary component
        (define `one? (findstring x w))
        (c.ctor (if one? "0 + 0" (u2fp w))
                (u2fp (prep-i (if one? w (rm-u-prefix w x))))))))


;; Convert "C" format to U-encoded decimal (unary-encoded, not a valid U
;; integer).  Returns nil if C is nil.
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


(define (cx-round a b pod mode)
  (if (or (pod.place pod)
          (f=0? b)
          (f=0? a))
      (c.ctor (f-round a pod mode) (f-round b pod mode))
      (cx-round a b
                (u- (if (u< (fp.xpo a) (fp.xpo b)) (fp.xpo b) (fp.xpo a))
                    (d2u pod))
                mode)))

(define `(cx-round-near a b pod)
  (cx-round a b pod ROUND-NEAR))

(define (c-round x pod mode)
  (cx-round (c.a x) (c.b x) pod mode))


(define (cx+ xa xb ya yb)
  (c.ctor (f+ xa ya) (f+ xb yb)))

(define (c+ x y)
  (cx+ (c.a x) (c.b x) (c.a y) (c.b y)))


(define (cx- xa xb ya yb)
  (c.ctor (f- xa ya) (f- xb yb)))

(define (c- x y)
  (cx- (c.a x) (c.b x) (c.a y) (c.b y)))


(define (cx* xa xb ya yb)
  (c.ctor (f- (f* xa ya) (f* xb yb))
          (f+ (f* xa yb) (f* xb ya))))

(define (c* x y)
  (cx* (c.a x) (c.b x) (c.a y) (c.b y)))


(define (cx*~ xa xb ya yb pod)
   (foreach (p++ (pod+1 pod))
     (cx-round-near (f- (f*~ xa ya p++) (f*~ xb yb p++))
                    (f+ (f*~ xa yb p++) (f*~ xb ya p++))
                    pod)))


(define (cx/ xa xb ya yb pod mode)
  ;; X/Y = X*Y̅ / (Y*Y̅) = X*Y̅ / |Y|²
  (foreach (p++ (pod+1 (pod+1 pod)))
    (let ((d (f+ (f-sq ya) (f-sq yb)))
          (a (f+ (f*~ xa ya p++) (f*~ xb yb p++)))
          (b (f- (f*~ xb ya p++) (f*~ xa yb p++)))
          (p++ p++) (pod pod))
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
  (let ((q (cx/ xa xb ya yb 0 ROUND-FLOOR)))
    (let ((m (cx* (c.a q) (c.b q) ya yb)))
      (cx- xa xb (c.a m) (c.b m)))))


;; Compute ln(X).
;;
(define (cx-ln xa xb pod)
  (define `pod++ (pod+1 pod))
  ;; ln( r*eᶿⁱ ) = ln(r) + θi = ln(r²)/2 + θi
  (define `r² (f+ (f* xa xa) (f* xb xb)))
  (define `lnr (f/ (f-ln r² pod++) FP2 pod ROUND-NEAR))
  (define `θ (f-atan2 xb xa pod))
  (cx-round lnr θ pod ROUND-NEAR))

(define (c-ln x pod)
  (cx-ln (c.a x) (c.b x) pod))

;; Float -> Complex
(define (fc-ln fx pod)
  (cx-ln fx FP0 pod))


(define (cx-exp xa xb pod)
  ;; e^(a+bi) = e^a * e^(bi) = e^a * ( cos b + i sin b )
  (define `pod++ (pod+1 pod))
  (let ((ea (f-exp xa pod++))
        (cb (f-cos xb pod++))
        (sb (f-sin xb pod++)))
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
      (let ((lnx (cx-ln xa xb pod-int)))
        (c-exp (cx*~ ya yb (c.a lnx) (c.b lnx) pod-int) pod))))


(define (fc^ fx fy pod)
  (cx^ fx FP0 fy FP0 pod))


;; Compute sin(X)
;;
(define (cx-sin xa xb pod)
  (foreach (pod++ (pod+1 pod))
    ;; sin z = (e^iz - e^-iz)/2i
    (c/ (c- (cx-exp (f-negate xb) xa pod++)
            (cx-exp xb (f-negate xa) pod++))
        (c.ctor FP0 FP2)
        pod
        ROUND-NEAR)))


(define (c-sin x pod)
  (cx-sin (c.a x) (c.b x) pod))


;; Compute cos(X)
;;
(define (cx-cos xa xb pod)
  (foreach (pod++ (pod+1 (pod+1 pod)))
    ;; sin z = (e^iz - e^-iz)/2i
    ;; cos z = (e^iz + e^-iz)/2
    (c/ (c+ (cx-exp (f-negate xb) xa pod++)
            (cx-exp xb (f-negate xa) pod++))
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
      FP0.5 pod))
