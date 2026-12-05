(require "core.scm")
(require "mathi.scm")
(require "mathf.scm")
(require "mathi-q.scm" &private)
(require "mathf-q.scm" &private)
(require "mathfx.scm" &private)

;;----------------------------------------------------------------
;; Test utils
;;----------------------------------------------------------------

;; Convert args to/from internal representations for float & prec
(define (f1 fname x ?p)
  (fp2d (native-call fname (d2fp x) (pod.from-prec p))))


;; Sloppy `expect` for UF return values.  Expect OUT to match the digits in
;; REF except perhaps for PLUS-OR-MINUS in the digit after the last digit in
;; REF.
;;
(define (uf-match ref plus-or-minus out)
  (let ((delta (uf-carry (._. (patsubst "%" 0 ref) plus-or-minus)))
        (ref ref)
        (out out))
    (if (or (uf< (uf-add ref delta) out)
            (uf< out (uf-sub ref delta)))
        (begin
          (print "ref = " (u2d (smash ref)))
          (print "out = " (u2d (smash out))))
        1)))

(define `(uf±1 ref out)
  (assert (uf-match (UV ref) U10 out)))

(uf±1 1234 (UV 1235))
(uf±1 1234 (UV 1233))

(define `(uf= ref out)
  (expect (UV ref) out))


;; (define `(uf±0.5 ref out)
;;   (assert (uf-match (UV ref) U5 out)))
;;
;; (uf±0.5 (UV 1234) (UV 1234))
;; (uf±0.5 (UV 1234) (UV 12345))
;; (uf±0.5 (UV 1234) (UV 12335))


;;----------------------------------------------------------------
;; Tests
;;----------------------------------------------------------------


;; wsub

(expect "1 2 3 4" (wsub "1 2 3 4" nil))
(expect "2 3 4" (wsub "1 2 3 4" "a"))
(expect nil (wsub "1 2 3 4" "1 2 3 4"))

;; fp.trunc-ui

(expect 1000 (u2d (fp.trunc-ui (FP 1e3))))
(expect -1000 (u2d (fp.trunc-ui (FP -1e3))))
(expect 1234 (u2d (fp.trunc-ui (FP 1.2345e3))))
(expect 0 (u2d (fp.trunc-ui (FP -1.2345e-3))))

;; fp.mod1-uf, fp.mod10-uf

(uf= 345 (fp.mod1-uf (FP 12.345)))   ;; x = p+2
(uf= 2345 (fp.mod1-uf (FP 1.2345)))  ;; x = p+1
(uf= 2345 (fp.mod1-uf (FP 0.2345)))  ;; x = p
(uf= 0345 (fp.mod1-uf (FP 0.0345)))  ;; x = p-1
(uf= 0234 (fp.mod10-uf (FP 0.234)))  ;; x = p-1
(uf= 123 (fp.mod10-uf (FP 1.23)))    ;; x = p
(uf= 23 (fp.mod10-uf (FP 12.3)))     ;; x = p+1
(uf= 0 (fp.mod10-uf (FP 1e99999999)))
(uf= 0 (fp.mod10-uf (FP 1e99)))
(uf= 0 (fp.mod10-uf (FP 1.234e4294967297)))

;; round-uf-const

(define `K2 "0 0")
(expect (round-uf-const nil K2) nil)
(expect (round-uf-const (UV 0) K2) nil)
(expect (round-uf-const (UV 01) K2) nil)
(expect (round-uf-const (UV 013) K2) (UV 01))
(expect (round-uf-const (UV 016) K2) (UV 02))
(expect (round-uf-const (UV 014) K2) nil)
(expect (round-uf-const (UV 015) K2) nil)
(expect (round-uf-const (UV 050) K2) (UV 05))
(expect (round-uf-const (UV 0149) K2) nil)
(expect (round-uf-const (UV 0150) K2) nil)
(expect (round-uf-const (UV 01499) K2) nil)
(expect (round-uf-const (UV 01500) K2) nil)
(expect (round-uf-const (UV 01498) K2) (UV 01))
(expect (round-uf-const (UV 01501) K2) (UV 02))
(expect (round-uf-const (UV 0105) K2) (UV 01))
(expect (round-uf-const (UV 0194) K2) (UV 02))

;; get-uf-const

(define (guc-func count)
  (wordlist 1 (words (._. 0 0 count))
            (UV 012349999999999888888888888888888888888)))

(define (guc n)
  (get-uf-const (native-name guc-func) (nzeros n)))

(declare guc-func/v)
(declare guc-func/c)

;; Initially compute N+5 digits
(expect (guc 3) (UV 012))
(expect 8 (words guc-func/c))
(expect (UV 01235000) guc-func/v)
;; This allows us to compute 5 digits
(expect (guc 5) (UV 01235))
(expect 8 (words guc-func/c))
;; To know the first three digits, we need digits beyond the last 9
(expect (guc 4) (UV 0123))
(expect 18 (words guc-func/c))
(expect (guc 5) (UV 01235))
(expect 18 (words guc-func/c))
;; increase size by at least 50%
(expect (guc 19) (UV 0123499999999998889))
(expect 27 (words guc-func/c))

;; uf-divu

(uf= 1234 (uf-divu (UV 24681212) (U 2) 4))
(uf= 01020 (uf-divu (UV 24481212) (U 24) 4))
(uf= 001003 (uf-divu (UV 24481212) (U 244) 4))

;; uf-atanh

(uf±1 0010000003333335333334762 (uf-atanh (UV 001) (nzeros 25)))
(uf±1 0123406264175351930433597 (uf-atanh (UV 01234) (nzeros 25)))
(uf±1 7126565760712450802820306 (uf-atanh (UV 61234) (nzeros 26)))
(expect 0 (uf-atanh "0" (nzeros 10)))
(uf±1 01 (uf-atanh (UV 0008) "0 0 0"))

;; f-atan, f-atan2, i-atan2

(define `(d-atan2 x y p)
  (fp2d (f-atan2 (FP x) (FP y) (pod.from-prec p))))

(expect nil (d-atan2 1 1 "X"))
(expect 0.1 (d-atan2 0.1 1 2))    ;; no flips
(expect 3.04 (d-atan2 0.1 -1 3))  ;; flip: |
(expect 1.47 (d-atan2 1 0.1 3))   ;; flip: /
(expect 1.67 (d-atan2 1 -0.1 3))  ;; flip: | /
(expect 0.786 (d-atan2 1 1 3))     ;; FM > 0.42

(expect nil (f-atan2 FP1 nil 3))
(expect nil (f-atan2 nil FP1 3))

(expect 0.4636476 (fp2d (f-atan (FP 0.5) 7)))

(expect 0.1 (u2d (i-atan2 (U 1) (U 10) 2)))
(expect 3.04 (u2d (i-atan2 (U 1) (U -10) 3)))

;; f-sub-pi

(define (fsp x n p ?extra)
 (f-sub-pi (d2fp x) (d2fp n) (pod.from-prec p) (d2u (or extra -5))))

;; Simple remainder: no excessive amount of digits
(let ((digits (words (fp.uf (fsp 3.21 1 5 -2)))))
  (assert (f< 5 digits))
  (assert (f< digits 13)))

;; Need to retry
(let ((digits (words (fp.uf (fsp 3.1415926535897 1 6 -3)))))
  (assert (f< 5 digits))
  (assert (f< digits 13)))

(begin
  ;; very long X needs more digits of PI than just POD
  (define `x (f- (d2fp 1e40) FP1))
  (define `n (f/ x (f-pi (pod.from-prec 50)) 0 ROUND-NEAR))
  (expect 0 (fp.xpo (f-sub-pi x n (pod.from-prec 20) "-011"))))


;; f-sin, f-cos

(define (d-sin x ?p) (fp2d (f-sin (d2fp x) (pod.from-prec p))))
(define (d-cos x ?p) (fp2d (f-cos (d2fp x) (pod.from-prec p))))

(expect 0 (d-sin 0))
(expect 1e-20 (d-sin 1e-20))

;; sin/cos transformations
(expect 0.47942554 (d-sin 0.5 8))
(expect -0.47942554 (d-sin -0.5 8))
(expect 0.87758256 (d-cos 0.5 8))

(expect 0.93203909 (d-sin 1.2 8))
(expect 0.90929743 (d-sin 2 8))
(expect 0.36235775 (d-cos 1.2 8))
(expect -0.41614684 (d-cos 2 8))

(expect 0.14112001 (d-sin 3 8))
(expect -0.14112001 (d-sin -3 8))
(expect -0.058374143 (d-sin 3.2 8))
(expect -0.9899925 (d-cos 3 8))
(expect -0.9899925 (d-cos -3 8))

(expect -0.93203909 (d-sin -1.2 8))
(expect -0.98398595 (d-sin -1.75 8))

(expect 0.36235775 (d-cos -1.2 8))
(expect -0.17824606 (d-cos -1.75 8))

(expect 0 (d-sin 3.14159265358979 -14))
(expect 3.2384626e-15 (d-sin 3.14159265358979 8))

(expect 1e-99999999 (d-sin 1e-99999999 16))

;; uf-log-pos, uf-log-neg

;; N digits usually yields N-1 valid digits to the right of the decimal.
(uf= 0 (uf-log-pos (UV 0) (nzeros 19)))
(uf±1 173953307123438 (uf-log-pos (UV 19) (nzeros 16)))  ;; near max value
(uf±1 012422519986057 (uf-log-neg (UV 987654321) (nzeros 15)))
(uf±1 19723216952971 (uf-log-neg (UV 821) (nzeros 15)))  ;; near min value
(uf±1 00001012094878302507 (uf-log-pos (UV 000010121) (nzeros 20)))

;; const-log-M

(uf= 0198026273 (const-log-M (nzeros 10)))

;; psrch

(expect 0 (psrch (UV 30) (d2u [30 03 02 01]) nil))
(expect 1 (psrch (UV 29) (d2u [30 03 02 01]) nil))
(expect 3 (psrch (UV 01) (d2u [30 03 02 01]) nil))
(expect 4 (psrch (UV 001) (d2u [30 03 02 01]) nil))

;; m-powers

(expect 116 (words cached-m-powers))
(expect 233 (words (subst 0 " 0" (lastword cached-m-powers))))

;; uf-log-fr

(uf±1 20923241675108496126 (uf-log-fr (UV 1234) (nzeros 20)))
(uf±1 023 (uf-log-fr (UV 79) "0 0"))
(uf±1 02 (uf-log-fr (UV 79) "0"))

;; log-size

;; (lst FLOAT VEC) : Ensure that result of (log-size FLOAT) is in VEC
(define `(lst x sizes)
  (let ((o (log-size (FP x))))
    (expect o (or (filter (U sizes) o)
                  (U sizes)))))

;; Vectors holds [EXACT-RESULT ACCEPTABLE]
(lst 1.5e+21714724095 11) ;; 0.500e11
(lst 1.7e+4386374267 [11 10]) ;; 0.101e11
(lst 1.0441001e+43386 5) ;; 0.999e5
(lst 5.2977952e+21714 5) ;; 0.500e5
(lst 2.3673759e+4386 [5 4]) ;; 0.101e5
(lst 3.99828929e+4338 4) ;; 0.999e4
(lst 2.96762838e+2171 4) ;; 0.500e4
(lst 4.3393704e+438 [4 3]) ;; 0.101e4
(lst 7.247486605e+433 3) ;; 0.999e3
(lst 1.403592218e+217 3) ;; 0.500e3
(lst 7.307059979e+43 [3 2]) ;; 0.101e3
(lst 2.432308974e+43 2) ;; 0.999e2
(lst 5.1847055286e+21 2) ;; 0.500e2
(lst 24343.009424 [2 1]) ;; 0.101e2
(lst 21807.2987982 1) ;; 0.999e1
(lst 148.413159103 1) ;; 0.500e1
(lst 2.74560101502 [1 0]) ;; 0.101e1
(lst 2.715564905319 0) ;; 0.999e0
(lst 1.6487212707 0) ;; 0.500e0
(lst 1.106276641763 [0 -1]) ;; 0.101e0
(lst 1.1050604065095 -1) ;; 0.999e-1
(lst 1.051271096376 -1) ;; 0.500e-1
(lst 1.0101511771513 -1) ;; 0.101e-1
(lst 1.010040066633 -2) ;; 0.999e-2
(lst 1.0050125208594 -2) ;; 0.500e-2
(lst 1.00101051022176 -2) ;; 0.101e-2
(lst 1.000999499166709 -3) ;; 0.999e-3
(lst 1.000500125020836 -3) ;; 0.500e-3
(lst 1.000101005100672 -3) ;; 0.101e-3
(lst 1.0000999049901712 -4) ;; 0.999e-4
(lst 1.0000500012500208 -4) ;; 0.500e-4
(lst 1.0000101000510052 -4) ;; 0.101e-4
(lst 1.00000999004990022 -5) ;; 0.999e-5
(lst 1.00000500001250002 -5) ;; 0.500e-5
(lst 1.00000101000051005 -5) ;; 0.101e-5
(lst 1.00000000000999000000005 -11) ;; 0.999e-11
(lst 1.00000000000500000000001 -11) ;; 0.500e-11
(lst 1.00000000000101 -11) ;; 0.101e-11
(lst 0.99999899000051 -5)  ;; -0.101e-5
(lst 0.9999950000125 -5)  ;; -0.5e-5
(lst 0.9999900100499 -5)  ;; -0.999e-5
(lst 0.999989900051 -4)  ;; -0.101e-4
(lst 0.99995000124998 -4)  ;; -0.5e-4
(lst 0.99990010498984 -4)  ;; -0.999e-4
(lst 0.99989900510033 -3)  ;; -0.101e-3
(lst 0.99950012497917 -3)  ;; -0.5e-3
(lst 0.99900149883437 -3)  ;; -0.999e-3
(lst 0.99899050987833 -2)  ;; -0.101e-2
(lst 0.99501247919268 -2)  ;; -0.5e-2
(lst 0.99005973429701 -2)  ;; -0.999e-2
(lst 0.98995083371588 -1)  ;; -0.101e-1
(lst 0.95122942450071 -1)  ;; -0.5e-1
(lst 0.9049279063021 -1)  ;; -0.999e-1
(lst 0.90393303288586 [0 -1])  ;; -0.101e0
(lst 0.60653065971263 0)  ;; -0.5e0
(lst 0.36824750461366 0)  ;; -0.999e0
(lst 0.36421897957152 [1 0])  ;; -0.101e1
(lst 0.0067379469990855 1)  ;; -0.5e1
(lst 4.5856206642207e-05 1)  ;; -0.999e1
(lst 4.1079555225301e-05 [2 1])  ;; -0.101e2
(lst 1.9287498479639e-22 2)  ;; -0.5e2
(lst 4.1113197817301e-44 2)  ;; -0.999e2
(lst 1.3685394711739e-44 [3 2])  ;; -0.101e3
(lst 7.124576407e-218 3) ;; -0.500e3
(lst 1.379788683e-434 3) ;; -0.999e3
(lst 2.30448177e-439 [4 3]) ;; -0.101e4
(lst 3.36969415e-2172 4) ;; -0.500e4
(lst 2.50106965e-4339 4) ;; -0.999e4
(lst 4.2240862e-4387 [5 4]) ;; -0.101e5
(lst 1.8875777e-21715 5) ;; -0.500e5
(lst 9.5776258e-43387 5) ;; -0.999e5
(lst 6e-4386374268 [11 10]) ;; -0.101e11
(lst 6.9e-21714724096 11) ;; -0.500e11
(lst 7.3e-43386018743 11) ;; -0.999e11

(expect 0 (log-size 1))  ;; Any value is acceptable.

;; adjust-digit-count

(expect "0 0 1 1" (adjust-digit-count "0 0" "-011"))
(expect "" (adjust-digit-count "0 0" "011"))
(expect "0" (adjust-digit-count "0 0" "01"))
(expect "0" (adjust-digit-count "0 0" "01"))

;; log

(expect 0.6931 (fp2d (f-ln (FP 2) (pod.from-prec 4))))

(define `(d-log x b ?p)
  (fp2d (f-log (FP x) (FP b) (pod.from-prec p))))

;; place vs. digits
(expect 2.322 (d-log 5 2 4))
(expect 2.32 (d-log 5 2 -2))

;; invalid
(expect nil (d-log 5 0))
(expect nil (d-log 5 nil))
(expect nil (d-log 5 1 "x"))

;;--------------------------------
;; exp
;;--------------------------------

;; uf-exp-small

(define `(uf-exp-small-round u digits)
  (rest (uf-round-at digits ROUND-NEAR (uf-exp-small u (nzeros digits)))))
(uf= 1648721270700128 (uf-exp-small-round (UV 5) 16))
(uf= 24596031111569 (uf-exp-small-round (UV 9) 14))

;; uf-exp-med

(define (ufem x/10 n)
  (uf-exp-med (UV x/10) (nzeros n) (const-log-M (._. 0 0 0 (nzeros n)))))

(uf±1 01000 (ufem 0 6))
(uf±1 02718 (ufem 1 6))
(uf±1 09974 (ufem 23 6))
(uf±1 10074 (ufem 231 6))
(uf±1 059874141715197 (ufem 17896596280238 15))
(uf±1 099999990700596 (ufem 2302585 15))

;; cached-m-powers

(expect (smash um/10) (word 1 cached-m-powers))
(expect (smash (rest (uv-mul um/10 um/10)))
        (word 2 cached-m-powers))
(expect 01
        (word 1 (uv-mul (u2uv (lastword cached-m-powers)) um/10)))

;; f-exp

(expect 2.7182818 (fp2d (f-exp (FP 1) (pod.from-prec 8))))
(expect 8 (fp2d (f-exp (FP 2.0793) (pod.from-prec 3))))

;; f-u-raise

(expect 1     (fp2d (f-u-raise (FP 2) (U 0))))
(expect 1     (fp2d (f-u-raise (FP -2) (U 0))))
(expect 2     (fp2d (f-u-raise (FP 2) (U 1))))
(expect 4     (fp2d (f-u-raise (FP -2) (U 2))))
(expect -2048 (fp2d (f-u-raise (FP -2) (U 11))))

;;--------------------------------
;; f^, i^
;;--------------------------------

(define `(d^ x y p)
  (fp2d (f^ (FP x) (FP y) (pod.from-prec p))))

(expect nil (f^ FP0 nil 3))
(expect nil (f^ nil FP0 3))
(expect nil (f^ FP1 FP1 nil))
(expect nil (f^ FP0 FP0 3))

(expect 0 (d^ 0 7 3))
(expect 1 (d^ 7 0 3))
(expect 10 (d^ 9 1 "+1"))
(expect 0.25 (d^ 4 -1 4))
(expect 1 (d^ 1.1 -1 0))
(expect 1.21 (d^ -1.1 2 -2))
(expect -0.9091 (d^ -1.1 -1 -4))
(expect 100 (d^ 9 2 "+2"))

;; selecting f-u-raise vs. f-exp vs. FP0
(let-global ((f-exp (lambda () (FP 1)))
             (f-u-raise (lambda () (FP 2e100))))
  (expect 1 (d^ 4 -1 9))       ;; Y < 0
  (expect 1 (d^ 9 10.1 9))     ;; Y non-integer
  (expect 1 (d^ 9 100 "+91"))  ;; digits <= 1/10th of size
  (expect 1 (d^ 9 100 10))     ;; digits <= 1/10th of size
  (expect 2e+100 (d^ 9 100 "+90"))  ;; digits > 1/10th of size
  (expect 2e+100 (d^ 9 100 11)))    ;; digits > 1/10th of size

(expect 2.65613989e+95 (d^ 9 100 9))
(expect 2.6561398888e+95 (d^ 9 100 11))

;; f-u-pwr cases: Y = 0, positive  &  POD = +/-0 or negative place
(define `(di^ x y p)
  (u2d (i^ (U x) (U y) (pod.from-prec p))))

(let-global ((f^ (lambda () (FP 1)))
             (f-u-raise (lambda () (FP 2))))
  (expect 0 (di^ 99 0 -0))
  (expect 2 (di^ 2 3 -0))
  (expect 2 (di^ 99 9 -2))
  (expect 1 (di^ 2 3 "+1"))
  (expect 1 (di^ 99 -1 -0)))

(expect 8 (di^ 2 3 -0))
(expect 0.25 (di^ 4 -1 -2))
(expect 20 (di^ 4 2 "+1"))
