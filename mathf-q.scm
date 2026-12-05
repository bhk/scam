(require "core.scm")
(require "mathi.scm")
(require "mathi-q.scm" &private)
(require "mathf.scm" &private)

;;--------------------------------
;; Utilities
;;--------------------------------

(define (FP n)
  (u2fp (U n)))

;; Construct an FP number from decimal without normalizing
;;
(define (DFP exp m)
  (fp.ctor (U exp)
           (or (findstring "-" m) "+")
           (UV (subst "-" nil m))))


;;--------------------------------
;; Tests
;;--------------------------------

;; non-digit

(assert (non-digit? " "))
(assert (non-digit? 2))
(expect nil (non-digit? "01"))

;; f-norm

(expect "01 + 01"    (f-norm "011 + 0 01"))
(expect "-0111 + 01" (f-norm "-011 + 0 01"))
(expect "0 + 01"     (f-norm "01 + 0 01"))
(expect "-011 + 01"  (f-norm "-01 + 0 01"))
(expect "-0111 - 01" (f-norm "01 - 0 0 0 0 01"))
(expect "-0100 - 01" (f-norm (.. "01 - " (repeat-words 0 101) " 01")))

;; ui2fp

(expect (FP 0) (ui2fp 0))
(expect (FP -0) (ui2fp -0))
(expect (FP 12345) (ui2fp (U 12345)))
(expect (FP -12345) (ui2fp (U -12345)))

;; u2fp

;; cond: (not (non-digit? u))
(expect (FP nil) nil)
(expect (FP 1) "01 + 01")
(expect (FP 11) "011 + 01 01")
(expect (FP 01) "01 + 01")
(expect (FP 00) "0 + 0")
;; (word 10 (spread u))
(expect (FP (.. 1 (smash (repeat-words 0 200))))
        (.. "011001 + 01 " (repeat-words 0 200)))
(expect (FP (.. "0." (smash (repeat-words 0 200)) "1"))
        (.. "-01100 + 01"))
;; cond: (findstring "E" (subst "e" "E" u))
(expect (FP "1E1") "011 + 01")
(expect (FP "1e1") "011 + 01")
(expect (FP "1e1 ") nil)
(expect (FP "1e 1") nil)
(expect (FP "1E") nil)
(expect (FP "E1") nil)
(expect (FP "1e+1") "011 + 01")
(expect (FP "1e++1") nil)
(expect (FP "1e+21") "011011 + 01")
(expect (FP "1e-1") "0 + 01")
(expect (FP "1e+-1") nil)
(expect (FP "1ee1") nil)
(expect (FP "1e+e3") nil)
;; cond: (begins? "-0")
(expect (FP "-1") "01 - 01")
(expect (FP "--1") nil)
;; cond: (findstring "." u)
(expect (FP "1.") nil)
(expect (FP "1.x") nil)
(expect (FP ".1") nil)
(expect (FP "1.2") "01 + 01 011")
(expect (FP "1.2.2") nil)
;; misc.
(expect (FP "+1") nil)
(expect (FP -12.34e-3) "-01 - 01 011 0111 01111")
;; disallow extraneous spaces
(for (n [1 -1 "1.2" "1e3" "1.2e3" "1.2e+3" "1.2e-3" ])
  (expect nil (FP (.. " " n)))
  (expect nil (FP (.. n " "))))

;; fp2d & fp2u

;; cond: (findstring ... "0")
(expect 0.2 (fp2d "01 + 0 011"))
(expect 0.02 (fp2d "0 + 0 011"))
(expect 20 (fp2d "0111 + 0 011"))
(expect 0 (fp2d "0111 + 0 0 0"))
;; cond: (findstring 1 frac)
;; if: EXP in -5..21
(expect 0.000001 (fp2d (FP 1e-6)))
(expect 100000000000000000000 (fp2d (FP 1e20)))
(expect 123 (fp2d (fp.ctor (U 3) "+" (UV 123))))
(expect 120 (fp2d (fp.ctor (U 3) "+" (UV 12000))))
(expect 123.4 (fp2d (fp.ctor (U 3) "+" (UV 1234))))
;; if EXP not in -5..21
(expect 1e-7 (fp2d (FP 1e-7)))
(expect 9.99e-7 (fp2d (FP 9.99e-7)))
(expect 1e+21 (fp2d (FP 1e21)))
(expect 1e+99 (fp2d (fp.ctor (U 100) "+" (UV 1))))
(expect 1.23e+100 (fp2d (fp.ctor (U 101) "+" (UV 123000))))
;; cond: fp & else
(expect nil (fp2d nil))
(expect 0 (fp2d "-011 + 0 0 0 0"))
(expect 0 (fp2d "-011 - 0 0 0 0"))


;;--------------------------------
;; tally
;;--------------------------------


(expect "111" (tally (UV 3)))
(expect T10 (tally (UV 10)))
(expect 123 (words (subst 1 " 1" (tally (UV 123)))))


;; u-zeros

(expect " 0 0 0" (i-zeros "0111"))
(expect " 0" (i-zeros "0001"))
(expect nil (i-zeros "-0001"))
(expect " 0 0 0 0 0 0 0 0 0 0" (i-zeros "010"))

;;--------------------------------
;; PREC and POD
;;--------------------------------

;; pod.from-prec


(define (pt prec)
  (let ((pod (pod.from-prec prec)))
    (if pod
        (if (pod.place pod)
            (.. "up=" (u2d pod))
            (.. "dd=" pod)))))

(expect (pt "-") nil)
(expect (pt nil) "dd=16")
;; +N, -N, 0
(expect (pt -2) "up=-2")
(expect (pt "+2") "up=2")
(expect (pt "+0") "up=0")
(expect (pt -0) "up=-0")
(expect (pt "+91") "up=91")
(expect (pt -91) "up=-91")
(expect (pt 0) "up=0")
(expect (pt 00) "up=0")
;; word-index?
(expect "dd=2" (pt 2))
(expect "dd=2" (pt 002))
(expect "dd=91" (pt 91))
;; garbage
(expect nil (pod.from-prec "+-0"))
(expect nil (pod.from-prec "-+0"))
(expect nil (pod.from-prec " 0"))
(expect nil (pod.from-prec "0 "))
(expect nil (pod.from-prec "4 "))
(expect nil (pod.from-prec "+"))
(expect nil (pod.from-prec "0+"))
(expect nil (pod.from-prec "0-"))
(expect nil (pod.from-prec " -1"))
(expect nil (pod.from-prec "-1-"))


;;--------------------------------
;; FP operations
;;--------------------------------

;; fp>0?

(expect nil (fp>0? "0 + 0"))
(expect nil (fp>0? "0 - 0 01"))
(assert (fp>0? "0 + 01"))
(assert (fp>0? "0 + 0 0 0 011"))

;; fp<0?
(assert (fp<0? "0 - 0 01"))
(expect nil (fp<0? "01 - 0"))

;; fp!=0?

(expect nil (fp!=0? "0 + 0"))
(expect 01 (fp!=0? "0 + 01"))

;; f-negate

(expect "01 - 0" (f-negate "01 + 0"))
(expect "01 + 0" (f-negate "01 - 0"))
(expect "-01 + 0" (f-negate "-01 - 0"))

;; f+

(define `(d+ x y) (fp2d (f+ (FP x) (FP y))))

(expect 0 (d+ 0 0))
;; same sign; pad empty
(expect 3 (d+ 2 1))
;; same sign; pad non-empty
(expect 12 (d+ 10 2))
(expect 10.21 (d+ 10 0.21))
;; different sign; pad non-empty
(expect -7 (d+ -10 3))
(expect nil (f+ (FP 1) nil))
(expect nil (f+ nil (FP 1)))
;; x < y
(expect 3 (d+ 1 2))
;; +/- ae/be
(expect 100.01 (d+ 1e2 1e-2))
(expect 100.01 (d+ 1e-2 1e2))
(expect 99.99 (d+ -1e-2 1e2))
(expect -100.01 (d+ -1e-2 -1e2))

;; f-

(expect (DFP 1 8) (f- (FP 10) (FP 2)))
(expect (FP 12) (f-norm (f- (FP 10) (FP -2))))
(expect nil (f- (FP 1) nil))
(expect nil (f- nil (FP 1)))

;; sign-mul

(expect "-" (sign-mul "+" "-"))
(expect "-" (sign-mul "-" "+"))
(expect "+" (sign-mul "+" "+"))
(expect "+" (sign-mul "-" "-"))

;; f*

(expect (FP -124) (f* (FP 31) (FP -4)))
(expect nil (f* nil (FP 4)))
(expect nil (f* (FP 4) nil))

;; f*~

(define (d*~ x y p)
  (fp2d (f*~ (d2fp x) (d2fp y) (pod.from-prec p))))

;; 12 * 12 = 0144    MSD from uv-mul is zero
;; 24 * 24 = 0576    MSD zero, but next digit rounds to MSD
;; 32 * 32 = 1024    MSD non-zero
;; 99 * 99 = 9801    MSD non-zero, rounds up to next place

(expect 32 (d*~ 4 8 0))

;; PREC as place

(expect 144 (d*~ 12 12 "+0"))
(expect 140 (d*~ 12 12 "+1"))
(expect 100 (d*~ 12 12 "+2"))
(expect 0 (d*~ 12 12 "+3"))
(expect 0 (d*~ 12 12 "+4"))

(expect 600 (d*~ 24 24 "+2"))
(expect 1000 (d*~ 24 24 "+3"))
(expect 0 (d*~ 24 24 "+4"))

(expect 1000 (d*~ 32 32 "+3"))
(expect 0 (d*~ 32 32 "+4"))

(expect 9800 (d*~ 99 99 "+2"))
(expect 10000 (d*~ 99 99 "+3"))
(expect 10000 (d*~ 99 99 "+4"))
(expect 0 (d*~ 99 99 "+5"))

;; PREC as digits

(expect 100 (d*~ 12 12 1))    ;; MSD 0
(expect 600 (d*~ 24 24 1))    ;; MSD zero, rounds up
(expect 1000 (d*~ 32 32 1))   ;; MSD non-zero
(expect 10000 (d*~ 99 99 1))  ;; MSD rounds to next place

;; -*~

(expect (U 73930)  (i*~ (U 333) (U 222) (pod.from-prec "+1")))


;; f/

(define (df/ a b p)
  (fp2d (f/ (d2fp a) (d2fp b) (pod.from-prec p) ROUND-NEAR)))

(define (df/down a b p)
  (fp2d (f/ (d2fp a) (d2fp b) (pod.from-prec p) ROUND-FLOOR)))

;; cond: (not "AF and BF begin with non-zero digit")
;; B nil
(expect nil (f/ 1 nil 8 ROUND-NEAR))
(expect nil (f/ 0 nil 8 ROUND-NEAR))
;; B zero
(expect nil (f/ (FP 1) "011 + 0" 4 ROUND-NEAR))
(expect nil (f/ (FP 1) "011 + 0" 4 ROUND-NEAR))
;; B non-normalized
(expect 2 (fp2d (f/ (FP 4) "011 + 0 011" 4 ROUND-NEAR)))
;; A nil
(expect nil (df/ nil 1 8))
;; A zero
(expect 0 (df/ 0 1 4))
;; A non-normalized
(expect 2 (fp2d (f/ "011 + 0 011" (FP 1) 4 ROUND-NEAR)))
;; signs
(expect 6.67   (df/ 20 3 3))
(expect -6.67  (df/ 20 -3 3))
(expect 6.67   (df/ -20 -3 3))
(expect 6.7    (df/  20 3 -1))
;; cond: prec
;; af<bf vs. af>=bf
(expect 0.4 (df/ 2 5 1))
(expect 1.2 (df/ 6 5 2))
;; prec: PLACE vs. DIGITS
(expect 6.67   (df/ 20 3 3))
(expect 6.67   (df/ 20 3 -2))
(expect 7      (df/ 20 3 -0))
(expect 10     (df/ 20 3 "+1"))
(expect 6.66   (df/down 20 3 -2))
(expect 6      (df/down 20 3 -0))
(expect -6.67  (df/down 20 -3 -2))
(expect 0      (df/down 20 3 "+1"))
(expect -100   (df/down 20 -3 "+2"))
;; round(AF/BF) == 1
(expect 100    (df/ 199 2 2))
;; cond: [else]
(expect nil    (f/ (FP 3) (FP 2) nil ROUND-FLOOR))

;; f-mod

(expect nil (f-mod nil (FP 1)))
(expect nil (f-mod (FP 1) nil))
(expect nil (f-mod (FP 1) "01 + 0"))
;; normalization
(expect (FP 2) (f-mod (FP 8) "011 + 0 0111"))
(expect (FP 2) (f-mod "011 + 0 011111111" "01 + 0111"))
;; signs differ
(expect (FP 2) (f-mod (FP 5) (FP 3)))
(expect (FP -1) (f-mod (FP 5) (FP -3)))
(expect (FP -2) (f-mod (FP -5) (FP -3)))
(expect (FP 1) (f-mod (FP -5) (FP 3)))
;; ae < be
(expect (FP 3) (f-mod (FP 23) (FP 4)))
;; else
(expect 0.72 (fp2d (f-mod (FP 45) (FP 1.23))))
(expect 2.88 (fp2d (f-mod (FP 12) (FP 4.56))))

;; f-round

(define (frt x prec mode)
  (fp2d (f-round (d2fp x) (pod.from-prec prec) mode)))

;; significant digits
(expect 120 (frt 123 2 ROUND-NEAR))
(expect 0.0012 (frt 0.00123 2 ROUND-NEAR))
;; decimal place
(expect 123 (frt 123.431 0 ROUND-NEAR))
(expect 120 (frt 123.431 "+1" ROUND-NEAR))
(expect 123.4 (frt 123.431 -1 ROUND-NEAR))
(expect "0 + 0" (f-round "01111 + 0" 2 ROUND-NEAR))
;; exponent with large magnitude
(expect "0 + 0" (f-round (FP 1e-999999999) "-3" ROUND-NEAR))
;; rounding modes
(expect 2 (frt 1.5 1 ROUND-NEAR))
(expect -2 (frt -1.5 1 ROUND-NEAR))
(expect 1 (frt 1.5 1 ROUND-TRUNC))
(expect -1 (frt -1.5 1 ROUND-TRUNC))
(expect 2 (frt 1.5 1 ROUND-AWAY))
(expect 1 (frt 0.0001 0 ROUND-AWAY))
(expect 100 (frt 1.5 "+2" ROUND-AWAY))
(expect -2 (frt -1.5 1 ROUND-AWAY))
;; sign-sensitive rounding modes
(expect 2 (frt 1.5 1 ROUND-CEIL))
(expect -1 (frt -1.5 1 ROUND-CEIL))
(expect 1 (frt 1.5 1 ROUND-FLOOR))
(expect -2 (frt -1.5 1 ROUND-FLOOR))

;; f-cmp

(define (f-cmp-desc a b)
  (let ((ret (f-cmp a b)))
    (cond
     ((not ret) "=")
     ((findstring "1" ret) ">")
     (else "<"))))

;; positive
(expect ">" (f-cmp-desc (FP 20) (FP 5)))
(expect "<" (f-cmp-desc (FP 20) (FP 50)))
(expect "=" (f-cmp-desc (FP 20) (FP 20)))
;; nil/NaN
(expect ">" (f-cmp-desc (FP -1) nil))
(expect "<" (f-cmp-desc nil (FP -1)))
(expect "=" (f-cmp-desc nil nil))
;; A=0
(expect "<" (f-cmp-desc (FP 0) (FP 1)))
(expect "=" (f-cmp-desc (FP 0) (FP -0)))
(expect ">" (f-cmp-desc (FP 0) (FP -1)))
;; B=0
(expect ">" (f-cmp-desc (FP 1) (FP 0)))
(expect "<" (f-cmp-desc (FP -1) (FP 0)))
;; A<0
(expect "<" (f-cmp-desc (FP -1) (FP 0)))
(expect ">" (f-cmp-desc (FP -1) (FP -2)))
;; else
(expect ">" (f-cmp-desc (FP 1) (FP -2)))

;; f-sq

(expect 400 (fp2d (f-sq (FP 20))))

;; f-fix

(define (ff xd wd pd)
  (f-fix (FP xd) (or wd 0) (or pd 0)))


;; left of decimal: exp>0
(expect (ff 123.45 nil nil) "123")        ;; wordlist
(expect (ff 1e2 nil nil)    "100")        ;; rpad left of decimal
(expect (ff 123.45 nil 0) "123")        ;; wordlist
;; left of decimal: exp<=0
(expect (ff 1.23e-2 nil nil) "0")
(expect (ff 123e-1 nil nil)  "12")
;; right of decimal: exp>0
(expect (ff 1e2 nil 2)      "100.00")     ;; padding to right
(expect (ff 123.456 nil 2)  "123.45")     ;; trim digits to right
(expect (ff 1e-99999999 nil 2)  "0.00")   ;; big -E
(expect (ff 1e-4 nil 4)  "0.0001")
(expect (ff 1e-3 nil 4)  "0.0010")
;; right of decimal: exp<=0
(expect (ff 1.23e-2 nil nil) "0")
(expect (ff 1.23e-2 nil 3)   "0.012")
(expect (ff 1.23e-1 nil 3)   "0.123")
(expect (ff 1.23e-2 nil 5)   "0.01230")
;; sign
(expect (ff -1.23 5 2) "-1.23")
(expect (ff -1.23 7 2) "  -1.23")
;; w>len
(expect (ff 1.23 5 2)     " 1.23")
(expect (ff 1.23 5 nil)   "    1")
;; extraneous zeros
(expect (ff "0001" nil nil)   "1")

;; f-range, i-range

(define (df-range x y ?step)
  (f-range (FP x) (FP y) (or (d2u step) 01)))
(define (di-range x y ?step)
  (i-range (U x) (U y) (or (d2u step) 01)))

(expect "9 10 11" (df-range 9 11))
(expect "-1 0 1" (df-range -1 1))
(expect "9 9.4 9.8 10.2 10.6 11" (df-range 9 11 0.4))
(expect "9 9.7 10.4" (df-range 9 11 0.7))
(expect "11 10.3 9.6" (df-range 11 9 -0.7))
(expect 9 (df-range 9 9))
(expect 9 (df-range 9 10 2))
(expect nil (df-range 9 11 "1i"))

(expect "0 1 2 3" (di-range 0 3))
(expect "9 10 11" (di-range 9 11))
(expect "-2 -1" (di-range -2 -1))
(expect "-2 -1 0" (di-range -2 0))
(expect "1 0.3 -0.4 -1.1 -1.8" (di-range 1 -2 -0.7))
(expect nil (di-range 1 2 "1i"))
