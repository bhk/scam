;;----------------------------------------------------------------
;; mathi : Integer arithmetic and unary encoding/decoding
;;----------------------------------------------------------------

(require "core.scm")


;; Convert decimal digits to unary digits.
;;
(define `(d2u-macro d)
  &public
  (subst 1 "01" 2 "011" 4 "31" 5 "311"
         7 "61" 9 "81" 8 "611" 6 "3111" 3 "0111" d))


;; Convert unary digits to decimal digits.
;;
(define `(u2d-macro u)
  &public
  (subst "0111" 3 "3111" 6 "611" 8 "81" 9 "61" 7
         "311" 5 "31" 4 "011" 2 "01" 1 u))


(define (d2u d)
  &public
  (d2u-macro d))


(define (u2d u)
  &public
  (u2d-macro u))


(define `(spread u)
  &public
  (subst 0 " 0" u))


(define `(smash uf)
  &public
  (subst " " nil uf))


(define `(u2uv u)
  &public
  (native-strip (spread u)))


(define `U1 &public  "01")
(define `U2 &public  "011")
(define `U3 &public  "0111")
(define `U4          "01111")
(define `U5 &public  "011111")
(define `U6          "0111111")
(define `U7          "01111111")
(define `U8          "011111111")
(define `U9 &public  "0111111111")
(define `U10 &public "01111111111")
(define `T9 &public  "111111111")
(define `T10 &public "1111111111")


;; Non-nil if X > 0.  X may be in decimal *or* UI format.
;;
(define `(n>0? x)
  &public
  (subst 0 nil (filter-out "-%" x)))


(define `(n<0? x)
  &public
  (filter-out "-0" (filter "-%" x)))


(define `(i<0? i)
  &public
  (filter "-01%" i))


(define `(i>0? i)
  &public
  (filter "01%" i))


(define `(i<=0? i)
  &public
  (filter "-% 0" i))


(define `(i0- i)
  &public
  (subst "--" "" (.. "-" i)))


;; Get leading zeros in UF value U.
;;
(define (uf-get-lz u)
  &public
  (subst ":" " " (filter-out "01%" (subst " " ":" ":01" " 01" u))))


;; Trim leading zeros from UF value U.
;;
(define (uf-trim-lz u)
  &public
  (subst ":" " " (filter "01%" (subst " " ":" ":01" " 01" u))))


;; Get trailing zeros in UF value U.
;;
(define `(uf-get-tz u)
  &public
  (subst "." " " (filter "%0" (subst "0 " "0." u))))


;; Trim trailing zeros from UF value U.
;;
(define `(uf-trim-tz u)
  &public
  (subst "." " " (filter-out "%0" (subst "0 " "0." u))))


(define `(uf-ends-in-0? u)
  (filter "09" (.. u "9")))


(define (i-carry-fn u nines zeros)
  (subst (.. nines 1) (.. 1 zeros)
         (if (findstring (.. nines nines 1) u)
             (i-carry-fn u (.. nines nines) (.. zeros zeros))
             u)))


;; Reduce digits in I to 0..9 by carry propagation.  I may have digits with
;; values from 0 to 27, but MUST already have enough digits to hold the
;; resulting value.  (If carry propagates from the top digit, a mal-formed
;; result beginning with "1" (not "01") will result.)
;;
(define `(i-carry i)
  (foreach (w (subst U10 "10" i))
    ;; Now digits in W are <= 18.
    (if (findstring U10 w)
        (i-carry-fn w U9 0)
        w)))


;; Return a well-formed UF value (with digit values 0...9) that has the same
;; numeric value of N, which may have digits with values from 0 to 27.
;;
(define `(uf-carry uf)
  &public
  (filter "0%" (spread (i-carry (smash uf)))))


;; Add A to B.  A, B, and result are UF-encoded.  Result is modulo 1.
;;
(define `(uf-add a b)
  &public
  (uf-carry (subst "10" "1" "00" 0 (join a b))))


;; Remove extraneous leading zeros from a non-negative UI value.
;;
(define `(i-norm-uns i)
  &public
  (.. 0 (smash (rest (subst "01" "0 1" i)))))


(define `(neg-digits u)
  (subst "1" "~" u))


(define `(neg-swap u)
  (subst "~" "*" 1 "~" "*" 1 u))


(define `(uf-cmp-digit uf u1)
  (word 1 (subst (._. "~" u1) nil 0 nil (.. "~ " (smash uf)))))


;; Combine 1's with adjacent ~'s (anti-1's).
;;
(define `(neg-rreduce u)
  &public
  (subst "111111~~~~~~" nil
         "111~~~" nil
         "11~~" nil
         "1~" nil
         u))


;; Return 10's complement of UV.  The result is possibly not well-formed
;; (it may contain a digit with value 10).  The result is equivalent
;; to (1 - UF) mod 1.
;;
(define `(uv-complement uv)
  &public
  (.. (subst "1110111" 0
             "11011" 0
             "101" 0
             (patsubst "0%" "%0111111111"
                       (patsubst "0111111%" "%101111"
                                 uv)))
      1))


;; Assert: at most one "~" in each digit
(define (borrow-n i zeros)
  (if (findstring (.. zeros "~") i)
      (subst (.. zeros "~") (.. "~" (subst 0 U9 zeros))
             "1~" nil
             (borrow-n i (.. zeros zeros)))
 i))


;; Zero-extend X on the left to have numdigits(X) + numdigits(Y) digits
;;
(define `(lzpad x y)
  (spread (.. (subst 1 "" y) x)))


;; Eliminate "~" digits by borrowing from 1's in more significant places.
;; On entry, digits in I may contain all 1's or all ~'s (up to 9 of them).
;; If there are no 1's to borrow from, one or more "~" digits may remain in
;; the result.
;;
(define `(borrow-macro i)
  (borrow-n (neg-rreduce (subst "0~" "~0111111111" i)) "0"))


;; Return abs(A) - abs(B).  Might return "-0" or leading zeros.
;;
(define (i-sub-abs a b)
  ;; add "unary negative" B to A
  (define `x
    (subst "-" nil "10" "1" "00" 0
           ;; prepend "-" so the joined lists have the same length
           (join (.. "-" (lzpad a b))
                 (.. "-" (lzpad (neg-digits b) a)))))

  ;; Normalize but retain "-" if present as initial word.
  (foreach (u (smash (neg-rreduce x)))
    (if (findstring "~" u)
        (borrow-macro
         (if (filter "~%" (subst 0 nil u))
             ;; negative
             (.. "- " (neg-swap u))
             ;; positive
             u))
        u)))


;; Add two UI numbers, returning a normalized UI number (no extraneous
;; leading zeros, and 0 for -0.
;;
(define (i+ a b)
  &public

  ;; Eliminate redundant leading zeros and signs, perserving sign.
  (define `(i-norm u)
    (patsubst "-0" 0 (smash (patsubst "0%" 0 (subst "--" nil "01" "0 1"
                                                    "-" "- " u)))))

  ;; Note: Assumes both A and B have the same sign
  (define `(i-add-abs a b)
    (i-carry
     (smash
      (subst "-" nil "10" "1" "00" "0"
             (join (lzpad b a) (lzpad a b))))))

  (i-norm
    (.. (findstring "-" a)
        (if (findstring "9-0" (.. 9 (findstring "-" a) b))
            (i-sub-abs a b)
            (i-add-abs a b)))))


(define `(Mi- a b)
  &public
  (i+ a (i0- b)))


(define (i- a b)
  &public
  (Mi- a b))


;; Subtract B from A.  Result is modulo 1.
;; E.g.:  0.1 - 0.2  -->  0.9
;;
(define `(uf-sub a b)
  &public
  ;; Assert: A and B are normalized numbers
  (uf-add a (uv-complement b)))


;; Combine 1's with ~'s after a join.  For performance, we minimize the
;; number of subst calls *and* the number of times that substitutions are
;; made within a string during the subst calls.
;;
(define `(cmp-reduce u)
  (subst "111110~~~~~" 0     ;; max remaining reduction is "11110~~~~"
         "10~" nil           ;; max remaining reduction is "111~~~"
         "11~~" nil
         "1~" nil
         0 nil
         u))


(define `(i-cmp-unsigned a b)
  &public
  (word 1 (cmp-reduce (join (lzpad a b) (lzpad (neg-digits b) a)))))


;; Compare A to B, two UI values (or UV integers).
;;
;;   If A>B, return "1..."  (word consisting of 1's)
;;   If A=B, return nil
;;   If A<B, return "~..."  (word consisting of ~'s)
;;
(define (i-cmp a b)
  &public
  (if (findstring "-" (.. a b))
      (if (findstring 1 (.. a b))
          (if (findstring "-" a)
              (if (findstring "-" b)
                  (i-cmp (subst "-" nil b) (subst "-" nil a))
                  "~")
              1))
      (i-cmp-unsigned a b)))


(define `(i< a b)
  &public
  (findstring 1 (i-cmp b a)))


(define `(i>= a b)
  &public
  (not (i< a b)))


;; Compare A to B.  The return value is as for `i-cmp`.
;; A and B may contain extraneous spaces.
;;
(define (uf-cmp a b)
  &public
  (word 1 (cmp-reduce (join a (neg-digits b)))))


(define `(uf< a b)
  &public
  (findstring 1 (uf-cmp b a)))


;; Subtract B from A, returning [SIGN ...RESULT].
;;   SIGN = "+" or "-"
;;   RESULT = UF-encoded number [0...1)
;;
(define (uf-sign-sub a b negate?)
  &public
  ;; expect normalized numbers
  (define `prefix+ (if negate? "-" "+"))
  (define `prefix- (if negate? "+" "-"))

  (define `(sub-reduce u)
    (subst "111110~~~~~" 0     ;; max remaining reduction is "11110~~~~"
           "10~" nil           ;; max remaining reduction is "111~~~"
           "11~~" nil
           "1~" nil
           "10" 1
           "00" 0
           u))

  (foreach (u (smash (sub-reduce (join a (neg-digits b)))))
    (if (findstring "~" u)
        (u2uv
         (borrow-macro
          (if (filter "~%" (subst 0 nil u))
              ;; negative
              (._. prefix- (neg-swap u))
              ;; positive
              (._. prefix+ u))))
        (._. prefix+ (u2uv u)))))


;; Propagate carry until all digits are proper (9 or less).
;;
(define (i-carry-all u)
  &public
  (if (findstring U10 u)
      (i-carry-all
       (patsubst "-1%" "-01%"
                 (patsubst "1%" "01%" (subst T10 "X0" "0X" 1 u))))
      u))


;; Increment I by one for each "1" in ONES.  ONES is a string containing
;; an arbitrary number of "1" characters.
;;
(define (i-add-ones i ones)
  &public
  (or (filter-out "-% %1111111111" (.. i ones))
      (i+ i (i-carry-all (.. "0" ones)))))


;; Subtract 1 from a UI value.
;;
(define (i-1 e)
  &public
  (or (patsubst "%1" "%" (filter-out "-% %0" e))
      (filter-out "0% %1111111111" (.. e 1))
      (i+ e "-01")))


(define `(i+1 u)
  &public
  (or (filter-out "-% %1111111111" (.. u 1))
      (i+ u "01")))


(define `(i*10 u)
  &public
  (.. u 0))


;;--------------------------------
;; Multiplication
;;--------------------------------


;; Propagate carry from each digit to the next higher digit (without
;; cascading).
;;
(define `(uf-xcarry u)
  (subst T10 "X 0" " 0X" "1" u))


;; Reduce maximum digit value from 19 (or less) to 10.  Reduce maximum digit
;; by 9 when maximum digit is 19 or greater.
;;
(define `(uf-carry_19_10 u)
  (subst " 01111111111" "1 0" u))


;; Reduce maximum digit value from 27 to 10.
;;
(define `(uf-carry_27_10 u)
  (uf-carry_19_10 (uf-carry_19_10 u)))


;; Reduce maximum digit value from 45 to 27.
;;
(define `(uf-carry_45_27 u)
  (subst " 011111111111111111111" "11 0" u))


;; Reduce maximum digit value from 81 to 10.
;;
(define (uf-carry_81_10 u)
  (uf-carry_19_10 (uf-xcarry u)))


(define `(>>1 uf)
  &public
  (._. "0" uf))

(define `(j>>1 a b)
  (join a (._. "0" b)))

(define `(j>>2 a b)
  (join a (._. "0 0" b)))

(define `(j>>4 a b)
  (join a (._. "0 0 0 0" b)))


;; Add two values without performing a carry operation (leaving large digit
;; values).
;;
(define `(uf-add-x a b)
  (subst "10" "1" "00" 0 (join a b)))


;; After one or more `join` operations, remove extraneous '0' characters and
;; propagate overflow from each digit to next higher digit (non-cascading).
;;
(define `(merge-and-carry u)
  (define `(space-carry u)
    (subst T10 "X " " X" "1" u))

  (.. 0 (subst " " " 0" (space-carry (subst 0 nil u)))))


;; True when A's length > B's length.
;;
(define `(longer? a b)
  (word (words (.. "1 " b)) a))


;; Multiply by single digit (UF values in & out), and do not carry.
;; Leaves digits with values up to 81.
;;
(define `(uf*digit_81 a digit)
  (>>1 (subst "1" (subst "0" nil digit) a)))


;; Multiply by single digit (UF values in & out).
;;
(define `(uf*digit a digit)
  (uf-carry (uf-xcarry (uf*digit_81 a digit))))


;; (uf*CONSTANT u)

(define `(uf*2 u)
  &public
  (uf-carry_19_10 (subst 1 11 u)))


(define `(uf*4 u)
  &public
  ;; Versus "(subst 1 1111 u) + carry20 + carry10", this is slightly smaller
  ;; and faster for large numbers.
  (subst " 011111" "x 0"
         "1" "xx"
         " 0xxxxx" "1 0"
         "x" "11" u))


(define `(uf*0.1 u)  (>>1 u))
(define `(uf*0.2 u)  (uf*2 (>>1 u)))
(define `(uf*0.4 u)  (uf*4 (>>1 u)))
(define (uf*0.5 a) &public (subst "11" "2" "1 0" " 011111" "2" 1 (.. a " 0")))

(define `(uf*0.3_10 u) (uf-carry_27_10 (>>1 (subst 1 111 u))))
(define `(uf*0.7_10 u) (uf-carry_81_10 (>>1 (subst 1 1111111 u))))
(define `(uf*0.9_10 u) (uf-carry_81_10 (>>1 (subst 1 111111111 u))))


;;----------------------------------------------------------------
;; `vmul` precomputes products for digits of the multiplier, and handles 9
;; digits per iteration.
;;
;; The pre-computed products are in improper form, with digit values up to
;; 11 (in the case of A*6).
;;
;; Times are surprisingly linear with the size of B:
;;    (len(B)+9) * (len(A)+80) * 0.135
;;----------------------------------------------------------------

;; Multiply by a digit, given precomputed results:

(define (A*0 b u1 u2 u3 u4 u5 u7 u9) nil)
(define (A*01 b u1 u2 u3 u4 u5 u7 u9) u1)
(define (A*011 b u1 u2 u3 u4 u5 u7 u9) u2)
(define (A*0111 b u1 u2 u3 u4 u5 u7 u9) u3)
(define (A*01111 b u1 u2 u3 u4 u5 u7 u9) u4)
(define (A*011111 b u1 u2 u3 u4 u5 u7 u9) u5)
(define (A*0111111 b u1 u2 u3 u4 u5 u7 u9) (uf*2 u3))
(define (A*01111111 b u1 u2 u3 u4 u5 u7 u9) u7)
(define (A*011111111 b u1 u2 u3 u4 u5 u7 u9) (uf*2 u4))
(define (A*0111111111 b u1 u2 u3 u4 u5 u7 u9) u9)


(define (vmul-9 b u1 u2 u3 u4 u5 u7 u9)
  (declare (A*))
  (define `(d n)
    (native-var (.. (native-name A*) (word n b))))

  ;; max digit = 9*11=99 --> 9+9=18
  (merge-and-carry
   (j>>4 (j>>2 (j>>1 (d 1) (d 2))
               (j>>1 (d 3) (d 4)))
         (j>>2 (j>>1 (d 5) (d 6))
               (j>>1 (d 7) (j>>1 (d 8) (d 9)))))))


;; Multiply A by B.  U1, U3, etc., hold the values of A*1, A*3, etc.
;;
(define (vmul-loop b u1 u2 u3 u4 u5 u7 u9)
  (define `(>>9 u)
    (.. "0 0 0 0 0 0 0 0 0 " u))

  (if (word 10 b)
      (uf-carry_45_27
       (uf-add (>>9 (vmul-loop (nth-rest 10 b) u1 u2 u3 u4 u5 u7 u9))
               (native-var (native-name vmul-9))))
      (native-var (native-name vmul-9))))


(declare (vmul a b))


;; (uv-mul A B) must produce len(A)+len(B) digits.  vmul does that only when
;; B ends in a non-zero digit, so we strip trailing zeros before calling it.
;;
(define (vmul-0 a b)
  (if (findstring 1 b)
      (._. (vmul a (uf-trim-tz b)) (uf-get-tz b))
      (._. (patsubst "%" 0 a) b)))


(define (vmul a b)
  (if (uf-ends-in-0? b)
      (vmul-0 a b)
      (vmul-loop b (uf*0.1 a) (uf*0.2 a) (uf*0.3_10 a) (uf*0.4 a)
                 (uf*0.5 a) (uf*0.7_10 a) (uf*0.9_10 a))))


;;----------------------------------------------------------------
;; uv-mul-fixed
;;
;; These functions are tailored to the size of the multiplier.  Each returns
;; numbers with maximum digit values of 27.
;;----------------------------------------------------------------

;; Multiply A by B if B has 1..8 digits.  Return nil otherwise.
;;
(define `(uv-mul-fixed a b)
  (declare (uf*b a b))
  (native-var (.. (native-name uf*b) (words b))))


(define `(uv-sq-fixed a)
  (declare (uf*b a b))
  ;; note: uf*bX requires two arguments to enclosing function!
  (native-call (.. (native-name uf*b) (words a)) a a))


(define (uf*b1 a b)
  (uf-xcarry (uf*digit_81 a b)))


(define (uf*b2 a b)
  (define `(d n)
    (uf*digit_81 a (word n b)))

  ;; max digit size:  81 + 81 = 172  -->  16 + 9 = 25
  (merge-and-carry
   (j>>1 (d 1) (d 2))))


;; B may hold more than three digits.
;; ETC, if given, will also be added to  the result (max. digit = 27).
;;
(define (uf*b3 a b ?etc)
  (define `(d n)
    (uf*digit_81 a (word n b)))

  ;; max digit size:  81 + 81 + 81 + 27 = 270 -->  9 + 27 = 36  --> 27
  (uf-carry_19_10
   (merge-and-carry
    (j>>2 (j>>1 (d 1) (d 2))
          (j>>1 (d 3) etc)))))


(define (uf*b4 a b) (uf*b3 a b (uf*b1 a (word 4 b))))
(define (uf*b5 a b) (uf*b3 a b (uf*b2 a (nth-rest 4 b))))
(define (uf*b6 a b) (uf*b3 a b (uf*b3 a (nth-rest 4 b))))
(define (uf*b7 a b) (uf*b3 a b (uf*b4 a (nth-rest 4 b))))
(define (uf*b8 a b) (uf*b3 a b (uf*b5 a (nth-rest 4 b))))


;; Multiply two UF values.  The result will have exactly (words A) + (words
;; B) digits.  Values must not contain extraneous spaces.
;;
(define (uv-mul a b)
  &public
  (if (longer? b a)
      (uv-mul b a)
      (uf-carry
       (or (uv-mul-fixed a b)
           (vmul a b)))))


;; Square A.  Evaluates A only once.
;;
(define (uv-sq a)
  &public
  (uf-carry
   (or (uv-sq-fixed a)
       (vmul a a))))


;; Multiply X and Y.  Inputs and outputs are signed U-encoded numbers.
;;
(define (i* x y)
  &public
  (.. (filter "-" (.. (findstring "-" x) (findstring "-" y)))
      (i-norm-uns (smash (uv-mul (filter "0%" (spread x))
                                 (filter "0%" (spread y)))))))


;;--------------------------------
;; Rounding
;;--------------------------------


;; modes common to signed and unsigned operations:
(define `ROUND-NEAR   &public "N")  ;; ordinary rounding
(define `ROUND-TRUNC  &public "T")  ;; toward zero
(define `ROUND-AWAY   &public "A")  ;; away from zero

;; sign-sensitive modes used ONLY by signed operations
(define `ROUND-CEIL   &public "C")  ;; up (+AWAY, -TRUNC)
(define `ROUND-FLOOR  &public "F")  ;; down (+TRUNC, -AWAY)

;; only i-div-uns/uf-div and their impl (uf-div-long, div-loop, div-round)
(define `ROUND-REMAINDER &public "R")


;; Convert sign-sensitive rounding modes to unsigned modes
(define `(uns-round-mode mode sign)
  &public
  (or (filter-out [ROUND-CEIL ROUND-FLOOR] mode)
      ;; FLOOR or CEILING
      (if (filter (.. sign mode)
                  (._. (.. "+" ROUND-FLOOR) (.. "-" ROUND-CEIL)) )
          ROUND-TRUNC
          ROUND-AWAY)))


;; ROUND-NEAR: see uf-round
(define (uf-round-N uf ra rb)
  (define `round-up?
    (findstring 1 (or (if rb
                          (uf-cmp ra (uf*0.5 rb))
                          (uf-cmp-digit ra U5))   ;; compare to 0.5
                      (subst 11 nil (lastword uf)))))
  (if round-up?
      (uf-carry (.. uf 1))
      uf))


;; ROUND-TRUNC: see uf-round
(define (uf-round-T uf _ _)
  uf)


;; ROUND-AWAY: see uf-round
(define (uf-round-A uf ra _)
  (if (findstring 1 ra)
      (uf-carry (.. uf 1))
      uf))


;; Adjust result as per rounding mode, remainder and divisor.
;;
;; MODE = an unsigned mode
;; UF = result computed to requested precision
;; RA = UF value
;; RB = UF value, or nil to represent 1 (not representable in UF)
;;
;; Computing RA/RB would give the value of digits to follow the last digit
;; of UF for an exact answer.  For example, rounding NEAR should increment
;; result when RA > RB/2.
;;
(define `(uf-round mode uf ra rb)
  &public
  (declare (uf-round-))
  (native-call (.. (native-name uf-round-) mode) uf ra rb))


;; Round UF to the nearest N digits, returning UF/10.
;; N is in decimal.  N >= 0.
;;
(define (uf-round-at n mode uf)
  &public
  (uf-round mode
            (>>1 (wordlist 1 n uf))
            (if (filter 0 n)
                uf
                (nth-rest 2 (nth-rest n uf)))
            nil))


;;--------------------------------
;; Division
;;--------------------------------


(define `(x10+ digit ?extra)
  (.. (subst 1 T10 digit) extra))

;; Tally (unary 1's without leading 0) of first two digits in UF
(define `(tally2 uf)
  (subst 0 "" (x10+ (word 1 uf) (word 2 uf))))

;; Tally of first three digits
(define `(tally3 uf)
  (subst 0 nil (x10+ (x10+ (word 1 uf) (word 2 uf))
                     (word 3 uf))))


;; Guess the first digit of A/B using the first 3 digits of A and the
;; first 2 digits of B.  We assume A < B.  A & B are UF numbers.
;;
;;  E.g.  A = 0.123xxx     "01 011 0111 ..."
;;        B = 0.23xxx      "011 0111 ..."
;;   result = 0.4          "01111"
;;
;; In: A = dividend
;;     BHI = (tally2 B)
;;
(define `(guess-digit a bhi)
  (define `ahi (tally3 a))
  ;; min(floor(ahi/bhi),9)
  (define `q (subst bhi "x" 1 nil "x" 1 ahi))
  (.. 0 (subst T10 T9 q)))


;; Perform rounding of division result.  At this point, after dividing A/B,
;; A = B*Q + REM*10^(-N), where N is (words Q/10)-1.
;;
;; MODE = an unsigned mode, or DIV-REMAINDER
;; Q/10 = UF initial digits of A/B, prefixed with "0 "
;; REM = UF remainder (always less than B)
;; B = divisor
;;
(define `(div-round mode result rem divisor)
  (if (filter ROUND-REMAINDER mode)
      rem
      (uf-round mode result rem divisor)))


;; Compute A/B
;;
;; ZA = A/10, UF-encoded
;; B = divisor, UF-encoded, 0.1...1.0, B > A
;; BHI = (tally2 B)
;; NUM-DIGITS = required precision
;; MODE = rounding mode
;;
;; We choose a guess for the next digit, D, using the initial
;; digits of A and B:
;;   (1) Atop = A mod 0.001  [0.000 .. 0.999] Af = A - Atop
;;   (2) Btop = B mod 0.01   [0.10 .. 0.99];  Bf = B - Btop
;;   (3) D = floor(10*Atop / Btop)
;;   (4) 10*Atop - D*Btop <= Btop - 0.01                 [3,2]
;;   (5) 10*Atop - (D*B - D*Bf) <= Btop - 0.01           [4,2]
;;   (6) 10*Atop - D*B < Btop - 0.01 - D*Bf              [5]
;;   (7) 10*A - D*B < BTop - 0.01 - D*Bf + 10*Af         [6,1]
;;   (8) 10*A - D*B < B                                  [7,1,2]
;;
;; When D is 10 we substitute 9, since we know:
;;   (9) 10*A - 9*B < B                                  [A < B]
;;
(define (div-loop za b bhi num-digits mode digits)
  (define `a (rest za))
  (define `z (word 1 za))

  (cond
   ;; Z is non-zero only when the previous quotient digit was too large by
   ;; one; we adjust for this and continue...  [4% of the time]
   ((findstring "1" z)
    ;; Assert: Z == U9
    (div-loop (uf-add za (>>1 b))
              b bhi num-digits mode
              (subst "1x" "" (.. digits "x"))))

   ;; done?
   ((word num-digits digits)
    (div-round mode (>>1 digits) a b))

   ;; calculate next digit
   (else
    (foreach (d (guess-digit a bhi))
      ;; initial digit of 10*A-D*B is 0 if no overflow, 9 otherwise
      (define `next-za
        (uf-sub a (uf*digit b d)))
      (div-loop next-za b bhi num-digits mode
                (.. digits (if digits " ") d))))))


;; uf-div-long: handle arbitrarily long divisors
;;
(define `(uf-div-long a b n mode)
  (div-loop (>>1 a) b (tally2 b) n mode nil))


;;--------------------------------
;; uf-div1
;;--------------------------------

;; For uf-div1 and uf-div2 we compute X/Y via X*(1/Y).  When Y has have
;; prime factors other than 2 and 5, 1/Y is a repeating decimal.  For those,
;; we compute the repeating portion, multiply it by X, and then use
;; power-seq-1 to generate enough digits of precision.
;;
;; In order to have certainty about the initial digits, we need to assurance
;; that the exact value does not contain indefinitely long strings of 0s.
;; (Otherwise, an arbitrarily small error in our approximation from the
;; exact value could affect the digits of interest.)
;;
;; We know that in the repeating portion of the quotient (the portion after
;; which the dividend digits have been "consumed" in long division) there
;; are never more than len(Y)-1 consecutive 0s (unless all remaining zeros
;; are zero).  [Consider what partial remainder in long division could
;; generate as many zeros as the size of the divisor...]
;;
;; Therefore, we compute N + 1 + len(Y) digits of the power sequence, unless
;; X is longer than N.


;; Divide X by two, rounding up in last digit if odd.
;;
(define `(uf/2 x)
  &public
  (subst "11" "2" "1 0" " 011111" "2" 1 x))


(define (uf*3 u)
  (uf-carry (subst 1 111 u)))


;; Add two UF numbers, returning a non-well-formed UF number (with digit
;; values up to 10).
;;
(define `(uf-add_10 x y)
  (uf-carry_19_10 (uf-add-x x y)))


(define `(uf*0.25 x)
  &public
  (subst "11" "2"
         "1 0" " 0112"
         "22" 1
         "2 0" " 011111"
         (._. x "0 0")))


(define `(uf*1.5 x)
  (uf-carry (subst "11" "x"
                   "1 0" " 0xxxxx"
                   "x" "111" (._. x 0))))


;; Add X to Y, returning a non-canonical value (digits up to 10).
;;
(define `(uf-add_10 x y)
  (uf-carry_19_10 (uf-add-x x y)))


;; Compute A * (1 + X + X^2 + X^3 + ...) in special cases wherein X can be
;; described as 1>>N.  ZEROS = string of N "0" words.
;;
(define (power-seq-1 a zeros n0 n1)
  (if (word n1 (nth-rest n0 zeros))
      ;; All remaining terms approach Residue:  0 < Residue <= 1>>N
      ;; Exact  = A + Residue
      ;; Result = A + 1>>N
      ;;        = Exact + 1>>N - Residue
      (wordlist 1 (words zeros) (uf-add a (.. zeros 1)))
      (power-seq-1 (uf-add_10 a (._. zeros a))
                   (._. zeros zeros)
                   n0 n1)))


(define `(rdiv a b n zs m)
  ;; XMIN = x0+x1-1 = x0 + len(B) + 2
  ;; This conservative definition for x0 is faster to compute than
  ;; the exact value, which would be given by:
  ;;    (if (word 4 (nth-rest n a))
  ;;        (words (nth-rest 3 a))
  ;;        n))
  (define `x0
    (if (word n a) (words a) n))

  (define `x1
    (words (.. b " 1 1 1")))

  (power-seq-1 m zs x0 x1))


;; uf-div1: single-digit divisors
;;
(define (uf-div1 a b n mode)
  (define `(uf*1.42857 x)
    (rest (uv-mul x [U1 U4 U2 U8 U5 U7])))

  (define `product
    (cond
     ((filter [U3 U6 U7 U9] b)
      ;; repeating decimals
      (rdiv a b n
            (if (filter U7 b)
                "0 0 0 0 0 0"
                "0")
            (if (filter [U3 U6] b)
                (if (filter U3 b)
                    (uf*3 a)         ;; 3
                    (uf*1.5 a))      ;; 6
                (if (filter U7 b)
                    (uf*1.42857 a)   ;; 7
                    a))))            ;; 9

     ((filter [U1 U2 U4 U8] b)
      (rest
       (if (findstring U4 b)
           (uf*0.25 (if (filter U4 b) a (uf*0.5 a)))    ;; 4 & 8
           (if (filter U2 b) (uf*0.5 a) a))))           ;; 2 & 1

     (else
      (uf*2 a))))  ;; 5

  (uf-round-at n mode product))


;;--------------------------------
;; uf-div2
;;--------------------------------


(define (recip-loop divisor r)
  (define `next-r
    (subst divisor "x" (subst "x" nil 1 T10 r)))

  (.. (subst 1 nil r)
      (if (filter "1 %x1" r)
          nil
          (.. " " (recip-loop divisor next-r)))))


;; Calculate a repeating decimal reciprocal for a 2-digit number that is
;; relatively prime to 10.  Result is a UF-number holding 0.1/X.
;; E.g.:  When X = 0.13, the result is 0.76923.
;;
;; note: this gets memoized
;;
(define (recip2 x)
  (native-strip (subst "x" 1 " " " 0" (recip-loop (tally2 x) T10))))


(memoize (native-name recip2))


(define (recip-div2 x y n r)
  (rest (rdiv x y n (._. "0" (patsubst "%" 0 r)) (uv-mul x r))))


(define (uf-div2 x y n mode)
  ;;(expect 2 (words y))
  (cond
   ;; Note: while uf-div requires Y>=0.1, uf-div2 does not.  This may happen
   ;; after divisors that are multiples of 2 or 5 are reduced, below.
   ((filter 0 (word 1 y))
    (uf-div1 (rest x) (rest y) n mode))

   ((filter [0 U2 U4 U5 U6 U8] (word 2 y))
    ;; multiple of 2 or 5
    (if (filter [0 U5] (word 2 y))
        (if (filter U5 (word 2 y))
            (uf-div2 (uf*0.2 x) (wordlist 1 2 (uf*0.2 y)) n mode)
            (uf-div1 x (word 1 y) n mode))
        (uf-div2 (uf*0.5 x) (uf/2 y) n mode)))

   (else
    (uf-round-at n mode (recip-div2 x y n (recip2 y))))))


;;--------------------------------
;; uf-div3
;;--------------------------------

;; We convert the divisor Y to a string of tally marks -- a string of 1's
;; whose length is the numeric value of Y<<len(Y) -- and we convert the
;; first len(Y) dividend digits to tally marks.  Each `(subst YT ...)`
;; precisely yields the next quotient digit and a remainder for computing
;; subsequent digits.
;;
;;   YT = divisor as a string of tally marks (Y<<len(Y))
;;   XT = initial digits of dividend as tally marks (0's indicating the
;;       previous quotient digit; 1's for partial remainder)
;;   X = remaining UF digits in dividend (0 <= X < 1)
;;   Q = quotient digits computed so far
;;   N = number of digits required on return
;;   MODE = ROUND-NEAR/CEILING/TRUNCATE
;;
;; sdiv-loop uses an unusual representation for its results.  Digits have no
;; "0" prefix; exactly one space delimits each digit; both 0's and 1's
;; designate 1's.  It is more efficient to correct this after the loop.

(define (sdiv-done yt xt x n)
  ;; Include next digit and then one more non-zero digit if
  ;; any value remains in X or XT
  (.. (subst "01" " " (.. 0 xt 1)) (findstring 1 x)))


(define (sdiv-loop yt xt x n ?zeros)
  (define `xstep
    ;; (subst 0 nil ...) removes 0's from X and 0's denoting Y in XT
    (subst 0 nil (.. (subst 1 T10 xt) (word 1 x))))

  (._. (subst 1 nil xt)
       (native-call (if (word n zeros)
                        (native-name sdiv-done)
                        (native-name sdiv-loop))
                    yt (subst yt 0 xstep) (rest x) n (.. zeros " 0"))))


(define (uf-div3 x y n mode)
  (define `raw
    (sdiv-loop (tally3 y) (tally3 x) (nth-rest 4 x) n))

  (uf-round-at n mode (native-strip (subst 0 1 " " " 0" raw))))


(declare (uf-div a b n mode))


;; Compute remainder using ROUND-TRUNC and subtraction.
;;
(define (uf-remainder a b n)
  (define `(<<n u)
    (or (rest (nth-rest n u)) 0))

  (<<n (uf-sub a (uv-mul b (rest (uf-div a b n ROUND-TRUNC))))))


;; Divide A by B
;;
;; In:  A & B are UF-encoded numbers (0 - 0.999...)
;;        A < B
;;        B >= 0.1
;;      N = number of digits of quotient to compute (in *DECIMAL*)
;;      MODE = an unsigned mode or ROUND-REMAINDER
;;
;; Out: The returned value (UF-encoded) depends on MODE:
;;
;;     ROUND-TRUNC  =>  Qt/10
;;     ROUND-NEAR   =>  Qn/10   [round to nearest, ties to even]
;;     ROUND-AWAY   =>  Qc/10
;;     ROUND-REMAINDER =>  REM
;;
;;   where Qt, Qn, Qc, and REM are defined as:
;;
;;     Qt = floor(A/B << N) >> N
;;     Qc = Qt + (REM>0 ? 1>>N : 0)
;;     Qn = Qt + (REM>0.5 or (REM=0.5 and is-odd(floor(Q<<N))) ? 1>>N : 0)
;;     REM = (A - Qt*B)<<N
;;
;;   ["X>>N" means X*10^-N and "X<<N" means X*10^N.]
;;
;;   Note that Qn or Qc may be equal to 1, which cannot be represented in a
;;   UF-number.  This is the reason why Q{x}/10 is returned instead of Q{x}.
;;
(define (uf-div a b n mode)
  &public
  ;;(assert (findstring 1 (word 1 b)))
  (cond
   ((uf-ends-in-0? b)
    (uf-div a (uf-trim-tz b) n mode))

   ((filter "0 -%" n)
    (div-round mode 0 a b))

   ((not (findstring 1 a))
    0)

   ((word 4 b)
    (uf-div-long a b n mode))

   ((filter ROUND-REMAINDER mode)
    (uf-remainder a b n))

   (else
    ;; call uf-div1, uf-div2, or uf-div3
    (native-call (.. (native-name uf-div) (words b)) a b n mode))))


;; Divide A by B, rounding down to the nearest integer.  If B==0, nil is
;; returned.
;;
;; A and B are non-negative UI values.
;;
;; MODE = ROUND-TRUNC => quotient (truncated)
;;        ROUND-REMAINDER => remainder
;;
(define (i-div-uns a b mode)
  &public
  (cond
   ((not (eq? mode ROUND-REMAINDER))
    (print "i-div-uns: mode = " mode)
    nil)

   ;; extraneous leading zeros
   ((findstring " 00" (._. "" a b))
    (i-div-uns (patsubst "00%" "0%" a) (patsubst "00%" "0%" b) mode))

   ((and a (findstring 1 b))
    (define `_a (spread a))  ;; has initial extraneous space
    (define `_b (spread b))  ;; has initial extraneous space
    (define `uresult
      ;; num-digits = max(0, (len A) - (len B) + 1)
      (foreach (num-digits (words (nth-rest (words _b) _a)))
        (if (filter 0 num-digits)
            ;; B is longer than A
            (if (filter ROUND-REMAINDER mode)
                a
                0)
            (uf-div (.. "0" _a) (native-strip _b) num-digits mode))))
    (i-norm-uns (smash uresult)))))


;; SKIP-START and SKIP-END are U digits giving the number of words
;; to trim from the start and end of the list.
;;
(define (uv-trim skip-start skip-end lst)
  (define `(u2d-digit d)
    (words (subst 0 nil 1 "1 " d)))

  (wordlist (u2d-digit (.. skip-start skip-end 1))
            (words lst)
            (._. (subst 0 nil 1 "1 " skip-end) lst)))


;; MIN and MAX are UV numbers; MIN must be non-negative; MAX may have a
;; leading `-`.
;;
(define (uv-range min max)
  &public
  (define `(uv/10 x)
    (filter-out "%x" (.. x "x")))

  (define `(x10 lst)
    (foreach (n lst)
      (.. n "0 " n "1 " n "2 " n "3 " n "4 "
          n "5 "n "6 " n "7 " n "8 " n "9 ")))

  (if (i< max min)
      nil
      (uv-trim (lastword min)
               (subst (lastword max) "0" U9)
               (.. (if (not (word 2 min))
                       "0 1 2 3 4 5 6 7 8 9 ")
                   (x10 (uv-range (or (uv/10 min) 01) (uv/10 max)))))))
