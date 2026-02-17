;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname LAB7) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
;;Exercise 1:

;f : Number Number Number -> Number
;Takes 3 numbers, does local reassignments and calculations and returns a sum

(define (f x y z)
  (local [(define x (+ y z))]
    (local [(define y z)]
      (local [(define z (* x y))]
        (+ x y z)))))
 
(check-expect (f 1 2 3) 23)

;g : String Boolean -> Number
;Takes a string & boolean value, converts the string to a num, does some calculations,
;and returns a sum

(define (g a b)
  (+ (local [(define b (string->number a))]
       (local [(define a (sqr b))]
         (- a b)))
     (string-length a)
     (if b 10 5)))

(check-expect (g "5" true) 31)

;;Exercise 2:

;multiplies : [List-of Numbers] Number -> Number
;takes a list of numbers and a value n  and multiplies
;each number by it if it is positive.Otherwise keep the number as it is.

(check-expect (multiplies (list -1 2 2 -4) 2) 3)
(check-expect (multiplies (list -1 4 2 5) 3) 32)
(check-expect (multiplies (list -1 2 2 1) 2) 9)
(check-expect (multiplies (list 2 1 2 -4) 5) 21)
(define (multiplies lst-m n)
  (local [(define lst-op (fix-lst lst-m n))]
    (foldl + 0 lst-op)))

;fix-lst : [List-of Numbers] N -> [List-of Numbers]
;Multiplies the positive numbers in a list of numbers by number n

(check-expect (fix-lst (list -1 1 1 -4) 3) (list -1 3 3 -4))
(check-expect (fix-lst (list -1 1 2 4) 2) (list -1 2 4 8))
(check-expect (fix-lst (list -1 1 3 1) 2) (list -1 2 6 2))

(define (fix-lst l nums)
  (cond [(empty? l) '()]
        [(pos? (first l)) (cons (* (first l) nums) (fix-lst (rest l) nums))]
        [else (cons (first l) (fix-lst (rest l) nums))]))


;pos? : Number -> Boolean
;Checks whether the number is positive, if it is then return true else false.

(check-expect (pos? 50) #t)
(check-expect (pos? -50) #f)
(check-expect (pos? 0) #f)

(define (pos? num)
  (cond
    [(> num 0) #t]
    [else #f]))

;;Exercise 3:

;numlist-intersect : [List-of Number] [List-of Number] -> [List-of Number]
;Takes in a two lists of Numbers, and returns one list with all the numbers
;in both lists

(define (numlist-intersect l1 l2)
  (local [(define (both? n lst)
            (cond
              [(first lst)]
   
   




;;Exercise 4:

;intersect : [List-of X] [List-of Y] ->