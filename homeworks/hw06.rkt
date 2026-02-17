;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM6 3|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/image)
(require 2htdp/universe)

 ;Excercise 2a
;count-trues:[List of Boolean]--> Nat
;Counts number of trues in list
(check-expect (count-trues (cons #true (cons #false (cons #true '())))) 2)
(check-expect (count-trues (cons #true (cons #false (cons #false '())))) 1)
(check-expect (count-trues (cons #false (cons #false (cons #false '())))) 0)
(check-expect (count-trues '() ) 0)
(define (count-trues list)
  (cond
    [(empty? list) 0]
    [(first list) (+ 1 (count-trues (rest list)))]
    [else (count-trues (rest list))]))

;Excercise 2b
;nth-is-true?: List of Booleans Non-Negative Integer-->Boolean
;given index number, looks through list to find if it is true or false
(check-expect (nth-is-true? (cons #true (cons #false (cons #true '()))) 0) #true)
(check-expect (nth-is-true? (cons #true (cons #false (cons #true '()))) 1) #false)
(check-expect (nth-is-true? (cons #true (cons #false (cons #true '()))) 2) #true)
(define (nth-is-true? list n)
  (cond
    [(empty? list) #false]
    [(= n 0) (first list)]
    [else (nth-is-true? (rest list) (- n 1))]))

;Excercise 2c
;first true: List of Booleans-->Number
;Given list, returns fist index of true. If no true is found returns -1
(check-expect (first-true (cons #true (cons #false (cons #true '()))))0)
(check-expect (first-true (cons #false (cons #true (cons #true '())))) 1)
(check-expect (first-true (cons #false (cons #false (cons #false '()))))-1)
(check-expect (first-true (cons #false (cons #false (cons #false '()))))-1)

;Excercise 2d
(define (first-true list)
   (cond
    [(empty? list) -1]
    [(first list) 0]
    [(= (first-true (rest list)) -1) -1] ;hack to fix if the list has no trues.
    [else (+ 1 (first-true (rest list)))]))

;Excercise 2e
;set-false: List of Boolean-->List of Boolean
;consumes a list of Booleans and an index n
;and returns the list with the n-th item in the list (counting from 0)
;it should instead throw an error
(check-expect (set-false (cons #true (cons #false (cons #true '())))1)(cons #true (cons #true (cons #true '()))))
(check-expect (set-false '() 0)'())
(check-error (set-false (cons #true (cons #true (cons #true '())))1)  "The old value at the given index must be false")
(define (set-false list n)
  (cond
  [(empty? list) '()]
  [(= n 0) (result-checker (first list) (rest list))]
  [else (cons (first list) (set-false (rest list)(- n 1)))]))
;result-checker Boolean List-->List
;Checks if element of list is false, if so turns it true. If element is true, throws an error
(check-expect (result-checker #false (cons #true (cons #true (cons #true '()))))(cons #true (cons #true (cons #true (cons #true '())))))
(check-error (result-checker #true (cons #true (cons #true (cons #true '())))) "The old value at the given index must be false")
(define (result-checker f r)
  (cond
    [f (error "The old value at the given index must be false")]
    [else (cons #true r)]))

;Excercise 2f
;draw-map: List of Booleans-->Image
;purpose: Draws horizental sequence of rectangles representing a list of booleans. N determines width of rectangle
 (check-expect (draw-map '() 4) empty-image)
(check-expect (draw-map (list #true) 3)
              (rectangle (* 3 10) 10 "solid" "black"))
(check-expect (draw-map (list #false) 2)
              (rectangle (* 2 10) 10 "outline" "black"))
(define (draw-map list n)
  (cond
    [(empty? list) empty-image]
    [else
     (beside
      (rectangle (* n 10) 10 
                 (if (first list) "solid" "outline")
                 "black")
      (draw-map (rest list) n))]))

;Excercise 3a
(define (bit-bucket starting-world)
  (big-bang starting-world
    [to-draw render]
   ))
       
;render list: world-->image
;Renders UI based on world
(check-expect 
 (render '()) 
 (above
  (text "True values: 0/Total:0" 20 "black")  
  empty-image                                    
  (text "[THIS SPACE FOR RENT]" 25 "black")))
(check-expect 
 (render (list #false #false))
 (above
  (text "True values: 0/Total:2" 20 "black") 
  (beside
   (rectangle (* 5 10) 10 "outline" "black") 
   (rectangle (* 5 10) 10 "outline" "black"))   
  (text "[THIS SPACE FOR RENT]" 25 "black")))
(check-expect 
 (render (list #true #false #true))
 (above
  (text "True values: 2/Total:3" 20 "black") 
  (beside
   (rectangle (* 5 10) 10 "solid" "black")       
   (rectangle (* 5 10) 10 "outline" "black")     
   (rectangle (* 5 10) 10 "solid" "black"))      
  (text "[THIS SPACE FOR RENT]" 25 "black")))
(define (render list)
   (above
    (text (string-append "True values: " (number->string (count-trues list)) "/Total:" (number->string (length list))) 20 "black")
    (draw-map list 5)
    (text "[THIS SPACE FOR RENT]" 25 "black")))
