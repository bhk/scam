(require "core")
(require "math0.scm" &private)
(require "math1.scm" &private)
(require "math.scm" &private)

;; Parse complex number to "C" format

(define `(f=0? f) (filter "%0" (fp.msd f)))

(define `(pod.from-nuplace nuplace) nuplace)
(define `(pod.from-ddigits d) d)
(define `(pod.from-uplace place) (0- place))
(define `(pod.from-prec prec) (prec-to-pod prec))

(define `(pod.is-place? pod) (filter "0% -%" pod))
(define `(pod.is-digits? pod) (filter-out "0% -%" pod))
(define `(pod.uplace pod) (0- pod))     ;; valid only if is-place?
(define `(pod.nuplace pod) pod)         ;; valid only if is-place?
(define `(pod.udigits pod) (d2u pod))   ;; valid only if NOT is-place?
(define `(pod.ddigits pod) pod)         ;; valid only if NOT is-place?

;; increase number of digits by one
(define `(pod+1 pod)
  (if (pod-is-place? pod)
      (pod.from-nuplace (u+1 (pod.nuplace pod)))
      (pod.from-ddigits (1+ (pod.ddigits pod)))))


;; A, B = FP-encoded numbers
;; C = [IXPO ISIGN IU RXPO RSIGN ...RUF]
(define (make-c a b)
  &public
  ;; Crafted version of the following; evaluates each arg once.
  ;;   (._. (fp.xpo b) (fp.sign b) (smash (fp.uf b)) a))
  (._. (subst "-" "- " "+" "+ " " 0" 0 b) a))

(define `(c.real c) (nth-rest 4 c))
(define `(c.imag c) (.. (wordlist 1 2 c) (spread (word 3 c))))

(define `(c.imag-xpo c) (word 1 c))
(define `(c.imag-sign c) (word 2 c))
(define `(c.imag-u c) (word 3 c))
(define `(c.real-xpo c) (word 4 c))
(define `(c.real-sign c) (word 5 c))
(define `(c.real-uf c) (nth-rest 6 c))

(define `(c.has-real? c)
  (findstring 1 (word 1 (c.real-uf c))))
(define `(c.has-im? c)
  (findstring 1 (c.imag-u c)))
(define `(c.non-zero? c)
  (or (c.has-real? c) (c.has-im? c)))


;; Convert decimal to "C" format.  Returns nil on error.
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
      (make-c (u2fp x) "0 + 0")
      ;; split at "+" or "-" that isn't part of E+/-
      (foreach (w (word 1 (subst "+" " +" "-" " -" "E " "E" "e " "e" x)))
        ;; one word => imaginary component
        (define `one? (findstring x w))
        (make-c (if one? "0 + 0" (u2fp w))
                (u2fp (prep-i (if one? w (rm-u-prefix w x))))))))


;; Convert "C" format to U-encoded decimal (unary-encoded, not a valid U
;; integer).  Returns "NaN" if C is nil.
;;
(define (c2u x)
  &public
  ;; Include at least one numeric digit for valid SCAM source format
  (define `abs-i
    (make-fp (c.imag-xpo x) "+" (spread (c.imag-u x))))

  (if (not x)
      "NaN"
      (or
       (.. (if (c.has-real? x)
               (.. (fp2u (c.real x))
                   (if (c.has-im? x)
                       (.. (c.imag-sign x) (patsubst 01 nil (fp2u abs-i)) "i")))
               (if (c.has-im? x)
                   (.. (fp2u (c.imag x)) "i"))))
       0)))


(define (c-round a b pod mode)
  (if (or (pod.is-place? pod)
          (f=0? b)
          (f=0? a))
      (make-c (f-round a pod mode) (f-round b pod mode))
      (c-round a b
         (pod.from-uplace
          (u- (if (u< (fp.xpo a) (fp.xpo b)) (fp.xpo b) (fp.xpo a))
              (pod.udigits pod)))
         mode)))

(define `(c-round-near a b pod)
  (c-round a b pod ROUND-NEAR))


;; (if (findstring "i" (.. x y))
;;    (cop name (u2c x) (u2c y))
;;    ...)
;;

;; X, Y = C-encoded
;; Result = U-encoded
(define (cop name x y ?pod)
  (declare (c))
  (define `cfn (.. (native-name c) name))
  (c2u
   (native-call cfn
                (c.real x) (c.imag x)
                (c.real y) (c.imag y)
                pod)))


(define (c+ xa xb ya yb)
  (make-c (f+ xa ya) (f+ xb yb)))


(define (c* xa xb ya yb _)
  (make-c (f- (f* xa ya) (f* xb yb))
          (f+ (f* xa yb) (f* xb ya))))


(define (c*~ xa xb ya yb pod)
   (foreach (p++ (pod+1 pod))
     (c-round-near (f- (f*~ xa ya p++) (f*~ xb yb p++))
                   (f+ (f*~ xa yb p++) (f*~ xb ya p++))
                   pod)))


(define (c/ xa xb ya yb pod)
  ;; X/Y = X*Y̅ / (Y*Y̅) = X*Y̅ / |Y|²
  (foreach (p++  (pod+1 pod))
    (let ((d (f+ (f-sq ya) (f-sq yb)))
          (a (f+ (f*~ xa ya p++) (f*~ xb yb p++)))
          (b (f- (f*~ xb ya p++) (f*~ xa yb p++)))
          (p++ p++) (pod pod))
      (c-round-near (f/ a d p++ ROUND-NEAR)
                    (f/ b d p++ ROUND-NEAR)
                    pod))))


(define (c-cmp xa xb ya yb)
  (or (f-cmp xa ya)
      (f-cmp xb yb)))


;;----------------------------------------------------------------
;; Tests
;;----------------------------------------------------------------


;; make-c, c.real, c.imag

(expect "1230" (fp2d (c.real (make-c (d2fp 1.23e3) (d2fp 3.21e1)))))
(expect "32.1" (fp2d (c.imag (make-c (d2fp 1.23e3) (d2fp 3.21e1)))))

;; u2c

(define (d2c x)
  (u2c (d2u x)))

(define `(dc a b)
  (make-c (d2fp a) (d2fp b)))

(expect (dc 1.23 0) (d2c "1.23"))
(expect (dc -12.3 0) (d2c "-1.23e+1"))
(expect (dc -0.123 0) (d2c "-1.23e-1"))

(expect (dc 0 1) (d2c "i"))
(expect (dc 0 1) (d2c "1i"))
(expect (dc 0 1) (d2c "+i"))
(expect (dc 0 1) (d2c "+1i"))
(expect (dc 0 -1) (d2c "-i"))
(expect (dc 0 -1) (d2c "-1i"))
(expect (dc 0 2) (d2c "+2i"))
(expect (dc 0 -1.23) (d2c "-1.23e-0i"))
(expect (dc 0 -12.3) (d2c "-1.23e+1i"))

(expect (dc 1.23 1) (d2c "1.23+i"))
(expect (dc 1.23 -1) (d2c "1.23-i"))
(expect (dc 1.23 1) (d2c "1.23+1i"))
(expect (dc 1.23 -1) (d2c "1.23-1i"))
(expect (dc 1.23 1.0) (d2c "1.23E-0+1.0e+0i"))
(expect (dc -1.23 -1.0) (d2c "-1.23e+0-1.0E-0i"))

;; c2u

(define (c2d z)
  (u2d (c2u z)))
(define (ri2c2d a b)
  (c2d (make-c (d2fp a) (d2fp b))))

(expect "NaN" (u2d (c2u nil)))
(expect 0 (ri2c2d 0 0))
(expect 0.001 (ri2c2d 0.001 0))
(expect 1.23 (ri2c2d 1.23 0))
(expect "1i" (ri2c2d 0 1))
(expect "-1i" (ri2c2d 0 -1))
(expect "3-i" (ri2c2d 3 -1))
(expect "1+i" (ri2c2d 1 1))
(expect "100+i" (ri2c2d 100 1))
(expect "1+1.3e+23i" (ri2c2d 1 1.3e23))

;; c-round

(define (dc-round a b p)
  (c2d (c-round-near (d2fp a) (d2fp b) (pod.from-prec p))))

(expect 1.23 (dc-round 1.2345 0 -2))
(expect 12300 (dc-round 12345 0 3))
(expect 0.00123 (dc-round 0.0012345 0 3))
(expect 1.23 (dc-round 1.2345 0e99 3))

(expect "12300i" (dc-round 0 12345 3))
(expect "0.00123i" (dc-round 0 0.0012345 3))
(expect "1.23i" (dc-round 0 1.2345 3))

(expect "1.2+3.2i" (dc-round 1.23 3.21 -1))
(expect "100+i" (dc-round 100 1.2 3))
(expect "0.1+0.0001i" (dc-round 0.1 0.000123 4))

;; c+

(define (dop name x y ?p)
  (u2d (cop name (d2c x) (d2c y) (pod.from-prec (or p 16)))))

(expect 3 (dop "+" 1 2))
(expect "1+i" (dop "+" 1 "i"))
(expect "3+3i" (dop "+" "1+i" "2+2i"))

;; c*

(expect "7+i" (dop "*" "2+i" "3-i"))

;; c*~

(expect 2 (dop "*~" 1 2))
(expect 12.193 (dop "*~" 1.2345678 9.87654321 5))
(expect "2.002001i" (dop "*" "1.001+i" "1+1.001i"))
(expect "2.002i" (dop "*~" "1.001+i" "1+1.001i" 4))
(expect "1.002i" (dop "*~" 1.001 "0+1.001i" 5))
;;TODO: (f+~)
;;(expect nil (dop "*~" "1e999999+1e-999999i" "1e999999+1e-999999i" 10))

;; c/

(expect "1i" (dop "/" -1 "i"))
(expect "2+i" (dop "/" "7+i" "3-i"))
(expect 1 (dop "/" "1+1e-20i" 1))

;; c-cmp

(define (dc> x y) (findstring 1 (dop "-cmp" x y)))
(define (dc= x y) (not (dop "-cmp" x y)))
(define (dc< x y) (if (findstring "~" (dop "-cmp" x y)) 1))

(assert (dc= 0 0))
(assert (dc> 2 1))
(assert (dc< 1 2))
(assert (dc= "2+i" "2+i"))
(assert (dc> "2+2i" "2+i"))
(assert (dc< "2-i" "2+i"))
