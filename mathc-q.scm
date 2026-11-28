(require "core")
(require "math0.scm")
(require "math1.scm")
(require "mathc.scm" &private)

;;----------------------------------------------------------------
;; Tests
;;----------------------------------------------------------------

;; make-c, c.real, c.imag

(expect 1230 (fp2d (c.real (make-c (d2fp 1.23e3) (d2fp 3.21e1)))))
(expect 32.1 (fp2d (c.imag (make-c (d2fp 1.23e3) (d2fp 3.21e1)))))

;; u2c

(define (d2c x)
  (u2c (d2u x)))

(define `(dc a b)
  (make-c (d2fp a) (d2fp b)))

(expect (dc 1.23 0) (d2c 1.23))
(expect (dc -12.3 0) (d2c -1.23e+1))
(expect (dc -0.123 0) (d2c -1.23e-1))

(expect (dc 0 1) (d2c "i"))
(expect (dc 0 1) (d2c "+i"))
(expect (dc 0 -1) (d2c "-i"))
(expect (dc 0 1) (d2c "+1i"))
(expect (dc 0 1) (d2c 1i))
(expect (dc 0 -1) (d2c -1i))
(expect (dc 0 -1.23) (d2c -1.23e-0i))
(expect (dc 0 -12.3) (d2c -1.23e+1i))

(expect (dc 1.23 1) (d2c 1.23+i))
(expect (dc 1.23 -1) (d2c 1.23-i))
(expect (dc 1.23 1) (d2c 1.23+1i))
(expect (dc 1.23 -1) (d2c 1.23-1i))
(expect (dc 1.23 1.0) (d2c 1.23E-0+1.0e+0i))
(expect (dc -1.23 -1.0) (d2c -1.23e+0-1.0E-0i))

;; c2u

(define (c2d z)
  (u2d (c2u z)))
(define (ri2c2d a b)
  (c2d (make-c (d2fp a) (d2fp b))))

(expect "NaN" (u2d (c2u nil)))
(expect 0 (ri2c2d 0 0))
(expect 0.001 (ri2c2d 0.001 0))
(expect 1.23 (ri2c2d 1.23 0))
(expect 1i (ri2c2d 0 1))
(expect -1i (ri2c2d 0 -1))
(expect 3-i (ri2c2d 3 -1))
(expect 1+i (ri2c2d 1 1))
(expect 100+i (ri2c2d 100 1))
(expect 1+1.3e+23i (ri2c2d 1 1.3e23))

;; c-round

(define (dc-round a b p)
  (c2d (c-round-near (d2fp a) (d2fp b) (pod.from-prec p))))

(expect 1.23 (dc-round 1.2345 0 -2))
(expect 12300 (dc-round 12345 0 3))
(expect 0.00123 (dc-round 0.0012345 0 3))
(expect 1.23 (dc-round 1.2345 0e99 3))

(expect 12300i (dc-round 0 12345 3))
(expect 0.00123i (dc-round 0 0.0012345 3))
(expect 1.23i (dc-round 0 1.2345 3))

(expect 1.2+3.2i (dc-round 1.23 3.21 -1))
(expect 100+i (dc-round 100 1.2 3))
(expect 0.1+0.0001i (dc-round 0.1 0.000123 4))

;; c+

(define (dop name x y ?p ?is-cmp)
  (u2d (cop name (d2c x) (d2c y) (pod.from-prec (or p 16)) is-cmp)))

(expect 3 (dop "+" 1 2))
(expect 1+i (dop "+" 1 "i"))
(expect 3+3i (dop "+" 1+i 2+2i))

;; c*

(expect 7+i (dop "*" 2+i 3-i))

;; c*~

(expect 2 (dop "*~" 1 2))
(expect 12.193 (dop "*~" 1.2345678 9.87654321 5))
(expect 2.002001i (dop "*" 1.001+i 1+1.001i))
(expect 2.002i (dop "*~" 1.001+i 1+1.001i 4))
(expect 1.002i (dop "*~" 1.001 0+1.001i 5))
;;TODO: (f+~)
;;(expect nil (dop "*~" 1e999999+1e-999999i 1e999999+1e-999999i 10))

;; c/

(expect 1i (dop "/" -1 "i"))
(expect 2+i (dop "/" 7+i 3-i))
(expect 1 (dop "/" 1+1e-20i 1))

;; c-cmp

(define (dc> x y) (findstring 1 (dop "-cmp" x y nil 1)))
(define (dc= x y) (not (dop "-cmp" x y nil 1)))
(define (dc< x y) (if (findstring "~" (dop "-cmp" x y nil 1)) 1))

(assert (dc= 0 0))
(assert (dc> 2 1))
(assert (dc< 1 2))
(assert (dc= 2+i 2+i))
(assert (dc> 2+2i 2+i))
(assert (dc< 2-i 2+i))
