(require "core")
(require "math0.scm")
(require "math1.scm")
(require "mathc.scm" &private)

(define `here (print (current-file-line) ": here"))

;;----------------------------------------------------------------
;; Utilities
;;----------------------------------------------------------------

;; _op1 & _op2: complex-specific versions of `o1` and `o2`

(define (_op1 name x ?p ?arg4)
  (declare (cx))
  (let ((z (d2c x)))
    (c2d (native-call (.. (native-name cx) name)
                      (c.a z) (c.b z)
                      (pod.from-prec p)
                      arg4))))

(define `(_op2-macro name x y arg3 arg4 ?is-raw)
  (declare (cx))
  (let ((zx (d2c x))
        (zy (d2c y)))
    (define `z
      (native-call (.. (native-name cx) name)
                   (c.a zx) (c.b zx)
                   (c.a zy) (c.b zy)
                   arg3
                   arg4))
    (if is-raw z (c2d z))))

(define (_op2 name x y ?p ?arg4)
  (_op2-macro name x y (pod.from-prec p) arg4))

(define (_op2-raw name x y ?arg3)
  (_op2-macro name x y arg3 nil 1))

;;----------------------------------------------------------------
;; Tests
;;----------------------------------------------------------------

;; c.ctor, c.a, c.b

(expect 1230 (fp2d (c.a (c.ctor (d2fp 1.23e3) (d2fp 3.21e1)))))
(expect 32.1 (fp2d (c.b (c.ctor (d2fp 1.23e3) (d2fp 3.21e1)))))

(expect "0 + 0 01 + 01 011" (c.ctor-real "01 + 01 011"))

;; u2c

(expect nil (u2c nil))

(define (C x) (d2c x))
(define `(dc a b) (c.ctor (d2fp a) (d2fp b)))

(expect (dc 1.23 0) (C 1.23))
(expect (dc -12.3 0) (C -1.23e+1))
(expect (dc -0.123 0) (C -1.23e-1))

(expect (dc 0 1) (C "i"))
(expect (dc 0 1) (C "+i"))
(expect (dc 0 -1) (C "-i"))
(expect (dc 0 1) (C "+1i"))
(expect (dc 0 1) (C 1i))
(expect (dc 0 -1) (C -1i))
(expect (dc 0 -1.23) (C -1.23e-0i))
(expect (dc 0 -12.3) (C -1.23e+1i))

(expect (dc 1.23 1) (C 1.23+i))
(expect (dc 1.23 -1) (C 1.23-i))
(expect (dc 1.23 1) (C 1.23+1i))
(expect (dc 1.23 -1) (C 1.23-1i))
(expect (dc 1.23 1.0) (C 1.23E-0+1.0e+0i))
(expect (dc -1.23 -1.0) (C -1.23e+0-1.0E-0i))

;; c2u

(define (ri2c2d a b)
  (c2d (c.ctor (d2fp a) (d2fp b))))

(expect nil (u2d (c2u nil)))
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

(define (_round x ?p ?mode)
  (_op1 "-round" x p (or mode ROUND-NEAR)))


(expect 12300 (_round 12345 3))
(expect 0.00012 (_round 0.0001234 2))
(expect 1.23-2i (_round 1.2345-2i 3))
(expect 1.23 (_round 1.2345+0e99i 3))

(expect 12300i (_round 12345i 3))
(expect 0.00123i (_round 0.0012345i 3))
(expect 1.23i (_round 1.2345i 3))

(expect 1.2+3.2i (_round 1.23+3.21i -1))
(expect 100+i (_round 100+1.2i 3))
(expect 0.1+0.0001i (_round 0.1+0.000123i 4))

;; c+

(expect 3 (_op2 "+" 1 2))
(expect 1+i (_op2 "+" 1 "i"))
(expect 3+3i (_op2 "+" 1+i 2+2i))

;; c+

(expect 2 (_op2 "-" 3 1))

;; c*

(expect 7+i (_op2 "*" 2+i 3-i))

;; c*~

(expect 2 (_op2 "*~" 1 2))
(expect 12.193 (_op2 "*~" 1.2345678 9.87654321 5))
(expect 2.002001i (_op2 "*" 1.001+i 1+1.001i))
(expect 2.002i (_op2 "*~" 1.001+i 1+1.001i 4))
(expect 1.002i (_op2 "*~" 1.001 0+1.001i 5))

;; c/

(define (_/ x y ?pod ?mode) (_op2 "/" x y pod (or mode ROUND-NEAR)))

(expect 1i (_/ -1 "i"))
(expect 2+i (_/ 7+i 3-i))
(expect 1 (_/ 1+1e-20i 1))
(expect 3.5+0.5i (_/ 7+i 2))

;; c-cmp

(define (_cmp x y) (_op2-raw "-cmp" x y))
(define (_> x y) (findstring 1 (_cmp x y)))
(define (_= x y) (not (_cmp x y)))
(define (_< x y) (if (findstring "~" (_cmp x y)) 1))

(assert (_= 0 0))
(assert (_> 2 1))
(assert (_< 1 2))
(assert (_= 2+i 2+i))
(assert (_> 2+2i 2+i))
(assert (_< 2-i 2+i))

;; c-mod

(expect 1 (_op2 "-mod" 7+2i 2))
(expect 1i (_op2 "-mod" 7i 2))

;; c-ln

(define (_ln x ?p) (_op1 "-ln" x p))

(expect 3.14i (_ln -1 3))
(expect 1.57i (_ln 1i 3))
(expect 0.69314718+3.14159265i (_ln -2 9))

;; c-exp

(define (_exp x ?p) (_op1 "-exp" x p))

(expect 1 (_exp 0))
(expect 2.718281828459045 (_exp 1))
(expect -1 (_exp 3.14159265358979323i -16))
(expect 1i (_exp 1.570796i -5))

;; c-log

;; TODO:  *log*, not *ln*
(define (_ln x y ?p) (_op2 "-log" x y p))

(expect 0.0928-0.4208i (_ln 4 -2 -4))  ;; negative base, undefined
(expect 1.2079-0.4058i (_ln -25 -5 5))
(expect -0.674-0.7387i (_ln 1-i 1+i 4))

;; c^

(define (_^ x y ?p) (_op2 "^" x y p))

(expect 1 (_^ 1234 0))
(expect 0 (_^ 0 1234))
(expect nil (_^ 0 0))
(expect 1000000 (_^ 10 6))
(expect -1 (_^ 1i 2))
(expect -1 (_^ 2.718281828459045 3.14159265358979323i 14))
(expect 1 (_^ 1i 4))

;; c-sin

(define (_sin x ?p) (_op1 "-sin" x p))

(expect 0 (_sin 0 8))
(expect 1 (_sin 1.570796326794896 5))
(expect 1.1752i (_sin 1i 5))
(expect -1.1752i (_sin 3.14159+i 5))

;; c-cos

(define (_cos x ?p) (_op1 "-cos" x p))

(expect 1 (_cos 0))
(expect 0 (_cos 1.5707963 6))
(expect 1.5431 (_cos 1i 5))
(expect -1.5431 (_cos 3.14159+i 5))

;; f-ln2

(define (_ln2 x y ?p)
  (fp2d (f-ln2 (d2fp x) (d2fp y) (pod.from-prec p))))

(expect 0 (_ln2 0 1234 5))
(expect 1.235e-10 (_ln2 1.23456e-10 1 4))
(expect -1e-10 (_ln2 -1e-10 1 5))
(expect -9.21 (_ln2 -9999 10000 4))
(expect -0.106472244510517 (_ln2 -101 1000 15))
(expect 0.0962188577405429 (_ln2 101 1000 15))
(expect 2.302585 (_ln2 9 1 -6))

;; c-atan

(define (_atan x ?p) (_op1 "-atan" x p))

(expect 0 (_atan 0))
(expect 0.7854 (_atan 1 4))
(expect 1.047 (_atan 1.732050807568878 4))
(expect nil (_atan 1i))
(expect 1.570796+0.549306i (_atan 2i -6))
(expect 0.549306i (_atan 0.5i -6))

;; cx-range

(define (_range x y ?step)
  (_op2-raw "-range" x y (or (d2u step) 01)))

(expect "9 10 11" (_range 9 11))
(expect "-2 -1 0 1 2" (_range -2 2))
(expect "-1i 0 1i 2i 3i" (_range -1i 3i 1i))
(expect "0 0.7+0.7i 1.4+1.4i" (_range 0 2+2i 0.7+0.7i))
(expect 4i (_range 4i 4i))


;; TODO: Explosions

;; (expect 23000 (_ln 1e9999+1e-9999i 3))
;; (expect nil (_op2 "*~" 1e999999+1e-999999i 1e999999+1e-999999i 10))
