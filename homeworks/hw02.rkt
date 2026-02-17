;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM2 3|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/universe)
(require 2htdp/image)
;; ====================================================
;Excercise 3

;Integer-->Integer
;Determine the next number in the collatz sequence
(check-expect (next-collatz 12) 6)
(check-expect (next-collatz 3) 10)
(check-expect(next-collatz 1) 0)
(define (next-collatz x)
  (cond
    [(= x 1) 0]
    [(=(remainder x 2) 0)(/ x 2)]
    [(=(remainder x 2) 1)(+(* x 3) 1)]))
        
      

;This world program tests the Collatz Conjecture
;A world is a number represting the progression of the Collatz Conjecture
(define (collatz-tester starting-world)
  (big-bang starting-world
    [to-draw render1 800 400]
    [on-key handle-key1]
    [stop-when the-end]))
;Key-Event-->Wolrd
(define (handle-key1 startnum k)
  (cond
    [(key=? k "right")(next-collatz startnum)]
    [else startnum]))

;World-->Image
;Draws the Collatz-Tester
(define (render1 startnum)
  (cond
    [(= startnum 1) (text " 1 Collatz-Conjecture Proved!!! The End" 40 "black")]
    [(=(remainder startnum 2) 0) (beside (text(number->string startnum) 40 "black") (text "  Even  " 40 "black") (text (number->string startnum) 40 "black") (text "/2=" 40 "black") (text(number->string (next-collatz startnum)) 40 "green"))]  
    [(=(remainder startnum 2) 1)(beside (text(number->string startnum) 40 "black") (text "  Odd  " 40 "black") (text (number->string startnum) 40 "black") (text "*3 +1 =" 40 "black")(text(number->string (next-collatz startnum)) 40 "green"))]))
;World State-->World State
;Determines when the Collatz Conjecture is proved and ends the program
(define (the-end startnum)
  (= startnum 0))
;; ====================================================