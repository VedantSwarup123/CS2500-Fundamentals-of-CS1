;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM1 Vedant|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))

; Excercice 1
; The use of dangeling paranthesis are forbidden. The closing right-parenthesis should be on the same line as the last expression of your code.

;Excercise 2
; numbers, strings, images, and Boolean values

;Excercise 3
; (pig-latinize "sal") should be "alsay"
; (pig-latinize "meg") should be "gemay"

;Signature: String-->String
;Purpose Statement: Moves the first letter of the word if it is a consonant to the end of the word and then adds the suffix ay
(define (pig-latinize s)
  (string-append (substring s 1) (substring s 0 1 ) "ay"))

;Excercise 4
; (1 2 3) should return 2
; (true false true) should retrun false

;Signature: Number or String or Boolean-> Number or String or Boolean
;Purpose Statement: Give 3 inputs return the second input
(define (middle a b c)
b)
; This function can take numbers strings and Booleans

;Excercise 5
;Signature: Number-> Number
;Purpose Statement: Give height of climb returns cost
; (travel 3500) should be 645
; (travel 100) should be 135
(define(travel x)
(+(* 0.15 x) 120))

;Excerice 6
;Signature: String and Day-> Boolean
;Purpose Statement: Give a date, returns whethers its valid or not
;(valid-date? "January" 22) should be true
;(valid-date? "January 31) should be false
;(valid-date April 30) should be true
;(valid-date Novemer 31 should be false)
;(valid-date Febuary 29 should be true as it sometimes true
(define (valid-date? month day)
  (cond
    [(or (string=? month "January") (string=? month "March") (string=? month "May")
         (string=? month "July") (string=? month "August") (string=? month "October")
         (string=? month "December"))
     (<= day 31)]
    [(or (string=? month "April") (string=? month "June")
         (string=? month "September") (string=? month "November"))
     (<= day 30)]
    [(string=? month "February")
     (<= day 29)]))

;Excercise 7
;Signature: Image-->String
;Purpose Statement: Compares image height to image width to classify if image is tall wide or square
(require 2htdp/image)

(define test1(rectangle 20 20 "solid" "brown"))
(define test2(rectangle 30 20 "solid" "brown"))
(define test3(rectangle 20 30 "solid" "brown"))
;(image-classify test1) should be square
;(image-classify test2) should be wide
;(image-classify test3) should be tall

(define (image-classify i)
(cond
[(> (image-height i) (image-width i)) "tall" ]
[(< (image-height i) (image-width i)) "wide"]
[(= (image-height i) (image-width i)) "square"]))


;Excercise 8

;Draws a scene with house


(define sun (ellipse 40 40 "solid" "yellow"))
(define ground(rectangle 200 40 "solid" "dark brown"))
(define door(rectangle 10 25 "solid" "purple"))
(define house(rectangle 50 50 "solid" "gold"))
(define window(rectangle 7 7 "outline" "orange"))
(define roof(triangle 66 "solid" "red"))
(define stump(rectangle 13 32 "solid" "brown"))
(define leaves(ellipse 34 51 "solid"  "forest green"))
(define windowinside(rectangle 6 6 "solid" "white"))

(place-images
   (list ¡
         door
         roof
         window
         window
         windowinside
         windowinside
         house
         ground
         leaves
         stump)
         
   (list (make-posn 33 33)
         (make-posn 150 150)
         (make-posn 150 95)
         (make-posn 140 129)
         (make-posn 160 129)
         (make-posn 140 129)
         (make-posn 160 129)
         (make-posn 150 136)
         (make-posn 100 180)
         (make-posn 50 110)
         (make-posn 50 145))
   (rectangle 200 200 "solid" "light blue")) 
     
  
    


  




