;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM3 3|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require 2htdp/universe)
(require 2htdp/image)
;Excercise 3
;a)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A star is one of
;-1
;-2
;-3
;-4
;-5
; And represents a hotels luxuary rating in stars ranging from 1 to 5
(define star0 1)
(define star1 2)
(define star2 3)
;(define (star-temp star0)
;  (...star0...))
; A price is one of
;-"$"
;-"$$"
;-"$$$"
;-"$$$$"
; And represents the hotels pricing from cheap to expensive   
(define price0 "$")
(define price1 "$$")
(define price2 "$$$")
; (define (price-templ price0)
;   (...price0...))

(define-struct hotel [name star price])
; A hotel is a (make-hotel String star price)
; Where String represents the name of the hotel, star represents the star of the hotel, and price represents the price of hotel
(define hotel0(make-hotel "Sharriton" star0 price0))
(define hotel1(make-hotel "Marriot" star1 price1))
(define hotel2(make-hotel "Holiday Inn" star2 price2))
(define hotel3(make-hotel "Inn" 5 "$$$"))
(define (hotel-templ h)
  (...(hotel-name h)...(hotel-star)...(hotel-price h)...))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;b
;Hotel+Price-->Boolean
;Determine if hotel is in your price range
(check-expect (in-budget? hotel1 price2) #true)
(check-expect (in-budget? hotel1 price0) #false)
(check-expect (in-budget? hotel1 price1) #true)
(define (in-budget? h p)
  (<= (string-length(hotel-price h)) (string-length p)))
;c
;Hotel-->Hotel
;Consumes a Hotel, called h, and produces a Hotel that has one fewer "$" than h, adds the string "Cheaper " to the beginning of the hotel name, and has the same star rating
(check-expect(make-cheaper hotel1)(make-hotel "Cheaper Marriot" star1 price0))
(check-expect(make-cheaper hotel0) hotel0)
(check-expect(make-cheaper hotel2)(make-hotel "Cheaper Holiday Inn" star2 price1))
(define (make-cheaper h)
  (cond
    [(=(string-length(hotel-price h))1) h]
    [else (make-hotel (string-append "Cheaper " (hotel-name h)) (hotel-star h)(substring (hotel-price h) 1))]))
;d

;Hotel-->Image
;Draws a Yelp like overview of Hotel
(define (draw-yelp h)
  (cond
    [(=(hotel-star h)1) (place-images
                         (list (star 20 "solid" "red")
                   
                               (text (hotel-price h) 20 "black")
                               (text (hotel-name h) 20 "black"))
         
                         (list (make-posn 50 50)
                               (make-posn 45 80)
                               (make-posn 150 20))
                             
                         (rectangle 300 100 "outline" "black"))] 

    [(=(hotel-star h)2) (place-images
                         (list (star 20 "solid" "red")
                               (star 20 "solid" "red")
                               (text (hotel-price h) 20 "black")
                               (text (hotel-name h) 20 "black"))
         
                         (list (make-posn 50 50)
                               (make-posn 80 50) 
                               (make-posn 45 80)
                               (make-posn 150 20))
                             
                         (rectangle 300 100 "outline" "black"))]   
    [(=(hotel-star h)3) (place-images
                         (list (star 20 "solid" "red")
                               (star 20 "solid" "red")
                               (star 20 "solid" "red")
                    
                               (text (hotel-price h) 20 "black")
                               (text (hotel-name h) 20 "black"))
         
                         (list (make-posn 50 50)
                               (make-posn 80 50)
                               (make-posn 110 50)
                               (make-posn 45 80)
                               (make-posn 150 20))
                             
                         (rectangle 300 100 "outline" "black"))]
    [(=(hotel-star h)4)(place-images
                        (list(star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (text (hotel-price h) 20 "black")
                             (text (hotel-name h) 20 "black"))
         
                        (list (make-posn 50 50)
                              (make-posn 80 50)
                              (make-posn 110 50)
                              (make-posn 140 50)
                              (make-posn 45 80)
                              (make-posn 150 20))
                             
                        (rectangle 300 100 "outline" "black"))]
    [(=(hotel-star h)5)(place-images
                        (list(star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (star 20 "solid" "red")
                             (text (hotel-price h) 20 "black")
                             (text (hotel-name h) 20 "black"))
          
                        (list (make-posn 50 50)
                              (make-posn 80 50)
                              (make-posn 110 50)
                              (make-posn 140 50)
                              (make-posn 170 50)
                              (make-posn 45 80)
                              (make-posn 150 20))
                             
                        (rectangle 300 100 "outline" "black"))]))


   
