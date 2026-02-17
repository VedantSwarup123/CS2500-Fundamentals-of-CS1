;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |True lab3|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/image)
(require 2htdp/universe)

; A Position is a (make-posn Number Number)
; Int.: the x and y coordinates of a point in 2d space
(define pos-0 (make-posn 0 0))
(define pos-1 (make-posn 1 -3))
(define pos-2 (make-posn 1.5 pi))
(define (position-templ p)
  (... (posn-x p) ... (posn-y p) ...))

;1
;One is raw data type the other is describing it 

; Posn Posn--> Posn
;Adds X and Y values of 2 Posns to make a new Posn
;2
(check-expect (pos-adder (make-posn 3 4) (make-posn 4 3))(make-posn 7 7))
(check-expect (pos-adder (make-posn 7 6) (make-posn 6 3))(make-posn 13 9))
(define (pos-adder pos1 pos2)
  (make-posn (+(posn-x pos1)(posn-x pos2))(+ (posn-y pos1) (posn-y pos2))))

;3
;You cant have interpretation in the data definition

;4

; A anitrac is a (make-anitrac String String Boolean String)
;Where the first string is the name of the animal
;The second string is the name of the species of the animal
;The boolean is whether it is kept inside outside or inside
; And the last string is one of
;-herbivorous
;-carnivorous
;-omnivorous
(define-struct anitrac [name species outside? diet])
(make-anitrac "Vignesh" "Monkey" #false "omnivorous")
(make-anitrac "Dal" "Wolverine" #false "omnivorous")
(define (anitrac-templ p)
  (... (anitrac-name p) ... (anitrac-species p) ...))

;5
; An Address is a (make-address Nat String String String Nat) where
; - num is the number of the building on the street
; - st is the name of the street
; - city is the city the building is in
; - us-state is the state the city is in, and
; - zip is the zipcode of the building
(define-struct address [num st city us-state zip])
(make-address 21 "Hunnewell" "Wellsley" "Massachusetss" 0281)
(make-address 126 "Cedar" "Wellsley" "Massachusetss" 0281)
(define (address-templ p)
  (... (address-num p) ... (address-st p) ...))

; An NEUStudent is a
; (make-student String String PositiveNumber Address Address) where
; - first is the student's first name
; - last is the student's last name
; - nuid is the student's NUID #
; - local is the student's local address, and
; - perm is the student's permanent address

(define-struct student [first last nuid local perm])
(make-student "Vignesh" "Saravanakumar" 234567 "9 Smith Street" "10 Smile Street")
(make-student "Vedant" "Swarup" 234564 "10 King Street" "11 Super street")
(define (student-templ p)
  (... (student-nuid p) ... (student-local p) ...))
;6
(check-expect (student-email student ["Bigwish" "Saravanakumar" 123567 "Somewhere he lives" "Here he lives"]) "saravanakumar.b@husky.edu.neu")
(define (student-email NEUSTUDENT)
  (string-append (string-downcase (student-last NEUSTUDENT)) "." (substring 0 1 (string-downcase(student-first NEUSTUDENT)))
                 "@husky.edu.neu"))

;8
(define dot (rectangle 10 10 "solid" "white"))
(define backround (rectangle 500 500 "solid" "black"))

;This world program simulates a game where you move a dot around by clicking on pixels. The world keeps track of the dot through a posn
(define (game starting-world)
  (big-bang starting-world
    [to-draw render]
    [on-mouse mousehand]))
    
   

;Mouse-Event-->Wolrd
(define (mousehand pos x y mouse-event)
  (cond
    [(mouse=? "button-down" mouse-event) (make-posn x y)]
    [else pos]))

;World-->Image
;Draws the Collatz-Tester
(define (render pos)  
(place-image dot (posn-x pos) (posn-y pos) backround))

    




