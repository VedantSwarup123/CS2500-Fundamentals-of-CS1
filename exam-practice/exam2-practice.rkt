;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname |exam2-practice (FINAL|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
;; Exam 2 Practice!


#|
Design the function remove-both. It consumes a string n and a PB,
the data representation of phone books de-
signed by your current partner. The result is also a PB but with
all occurrences of nand the following phone number removed.
|#
; A PB is one of:
; -- '()
; -- (cons String (cons Number PB))
; interpretation A phone book such as
; (cons "Alan" (cons 617738.1212 pb))
; means "Alan"'s phone number is 617738.1212,
; and the rest of the phone book is pb

(define (pb-temp pb)
  (cond
    [(empty? pb) ...]
    [(cons? pb) (... (first pb) ... (pb-temp (rest pb)))]))


;; 1.

; remove-both : String PB -> PB
; Removes the phone book entry with the same name and phone number removed
;IF NO DATA STRUC IS ACTUALLY MADE YOU DONT USE ANY FUNC LIKE (MAKE PHONE BOOK)) YOU JUST CREATE THE PRIM FOLLOWING THE RULES

(check-expect (remove-both "Alan" (cons "Alan" (cons 617738.1212 '()))) '())
(check-expect (remove-both "John" '()) '())
(check-expect (remove-both "Alan" (cons "Pam" (cons 123456 (cons "Alan" (cons 617738.1212 '())))))
              (cons "Pam" (cons 123456 '())))

(define (remove-both s pb)
  (cond
    [(empty? pb) '()]
    [(cons? pb) (if (string=? s (first pb))
                    (remove-both s (rest (rest pb)))
                    (cons (first pb) (cons (second pb) (remove-both s (rest (rest pb))))))]))



#|
Design the function drop. It consumes and produces
a list of Posns. Each Posn whose y coordinate is larger than 200
is removed. All other y coordinates are increased by 3.
(a) Develop the signature for drop, its purpose statement, and
examples. You may assume the standard definition of Posn.
(b) Use the existing abstractions (2e: figures 91 and 92; 1e: figure
57, p. 313; reproduced as figures 1 and 2 at the end of the exam)
to complete the design of drop.
(c) Complete the design of the function without the use of exist-
ing abstractions (“loops”).
|#

;; 2a.

(define P0 (make-posn 0 0))
(define P1 (make-posn 0 1))
(define P2 (make-posn 0 201))
(define P3 (make-posn 1 200))
(define P-LIST0 '())
(define P-LIST1 (list P0 P1))
(define P-LIST2 (list P0 P1 P2))
(define P-LIST3 (list P0 P1 P2 P3 P2))

; drop : [ListOf Posn] -> [ListOf Posn]
; remove any posn with a y-coordinate larger than 200 and increases other y-coordinates by 3

(check-expect (drop P-LIST0) P-LIST0)
(check-expect (drop P-LIST1) (list (make-posn 0 3) (make-posn 0 4)))
(check-expect (drop P-LIST3) (list (make-posn 0 3) (make-posn 0 4) (make-posn 1 203)))


;; 2b. 

;; plan:
;; remove all y coordinates greater than 200 --> filter
;; add 3 to all others --> map

;; drop implementation using local with list abstractions
(define (drop/local lop)
  (local [(define (less-than-200? p)
            (<= (posn-y p) 200))
          (define (add-3 p)
            (make-posn (posn-x p) (+ 3 (posn-y p))))]
    (map add-3 (filter less-than-200? lop))))

;; drop implementation using lambda with list abstractions
(define (drop/lambda lop)
  (map (lambda (p) (make-posn (posn-x p) (+ 3 (posn-y p))))
       (filter (lambda (p) (<= (posn-y p) 200)) lop)))



;; 2c.

;; drop implementation using local without list abstractions
;;(rule of thumb: for list abstractions, you can use lambda or local.
;; if no list abstractions, use local functions.)
(define (drop lop)
  (local [;; less-than-200? : Posn -> Boolean
          ;; determines if this posn's y-coordinate is less than or equal to 200
          (define (less-than-200? p)
            (<= (posn-y p) 200))

          ;; add-3 : Posn -> Posn
          ;; adds 3 to this posn's y-coordinate
          (define (add-3 p)
            (make-posn (posn-x p) (+ 3 (posn-y p))))]
    (cond [(empty? lop) '()]
          [(cons? lop) (if (less-than-200? (first lop)) 
                           (cons (add-3 (first lop)) (drop (rest lop)))
                           (drop (rest lop)))]))) 
1

#|
Problem 3 Design count-wings. The function consumes a
Butterfly and counts the pairs of wings that surround its body.
You may assume the standard definition of N (natural num-
bers).
|#
(define LEFT-WING "(")
(define RIGHT-WING ")")
; A Butterfly is one of:
; -- "body"
; -- (list LEFT-WING Butterfly RIGHT-WING)

(define B0 "body") ;; base case
(define B1 (list LEFT-WING B0 RIGHT-WING))
(define B2 (list LEFT-WING B1 RIGHT-WING))

;; count-wings: Butterfly -> Natural
;; Counts the pairs of wings on a Butterfly

(check-expect (count-wings B0) 0)
(check-expect (count-wings B1) 1)
(check-expect (count-wings B2) 2)

(define (count-wings b)
  (cond
    [(string? b) 0]
    [(list? b) (+ 1 (count-wings (second b)))])) ;; cons? and (first (rest b)) would also work


#|
Problem 4 Design the function cleanse, which consumes an Enumeration
and removes all bad strings. To simplify the problem, we assume that
there is only one bad string: "@#$%".
|#
(define-struct bullets (loi))
(define-struct points (loi))
(define-struct item (low))
; An Enumeration is one of:
; -- (make-bullets LoI) ;; bulletized items
; -- (make-points LoI) ;; numbered points
;
; An LoI is a [List-of Item]
;
; An Item is a structure: (make-item LoW)
;
; An LoW is a [List-of Word]
;
; A Word is one of:
; -- String
; -- Enumeration
;
; interpretation: An Enumeration is a generic data
; representation of HTML, LateX, etc nested,
; itemized lists.


(define BAD "@#$%")
(define LOW-1 (list "Hi" "Ayush" ""))
(define LOW-2 (list "Logan" "Sarah Jane" "Elaine" BAD))
(define LOW-3 (list "Ayush" BAD "Logan" BAD))
(define LOW-4 '())

(define I-1 (make-item LOW-1))
(define I-2 (make-item LOW-2))
(define I-3 (make-item LOW-3))
(define I-4 (make-item LOW-4))

(define LOI-1 '())
(define LOI-2 (list I-1 I-2 I-3))
(define LOI-3 (list I-1 I-3))

(define B-1 (make-bullets LOI-1))
(define B-2 (make-bullets LOI-2))
(define B-3 (make-bullets LOI-3))

(define P-1 (make-points LOI-1))
(define P-2 (make-points LOI-2))
(define P-3 (make-points LOI-3))

(define LOW-5 (list "F1" "F2" "OOD" B-1 P-2))
(define I-6 (make-item (list LOW-5 LOW-1)))
(define LOI-6 (list I-1 I-4 I-6))
(define P-4 (make-points LOI-6))

;; examples for test results
(define LOW-2UPDT (list "Logan" "Sarah Jane" "Elaine"))
(define LOW-3UPDT (list "Ayush" "Logan"))
(define I2-UPDT (make-item LOW-2UPDT))
(define I3-UPDT  (make-item LOW-3UPDT))
(define LOI-2UPDT (list I-1 I2-UPDT I3-UPDT))
(define P-2UPDT (make-points LOI-2UPDT))

(define LOW-5UPDT (list "F1" "F2" "OOD" B-1 P-2UPDT))
(define I-6UPDT (make-item (list LOW-5UPDT LOW-1)))
(define LOI-6UPDT (list I-1 I-4 I-6UPDT))
(define P-4UPDT (make-points LOI-6UPDT))


;; cleanse : Enumeration -> Enumeration
;; Removes any bad strings in an Enumeration which is only "@#$%"

;; cases to test:
;; - enumeration with an empty list of items
;; - enumerations of both types (bullets and points)
;; - enumeration with no bad words
;; - enumeration with a bad word and no mutual recursion
;; - enumeration with mutual recursion

(check-expect (cleanse B-1) B-1) ; empty case, bullets
(check-expect (cleanse P-2) P-2UPDT) ; has at least one bad word, points
(check-expect (cleanse P-4) P-4UPDT) ; mutual recursion (list of words has an enumeration)

;; need a function for each data type:
;; - cleanse : Enumeration -> Enumeration
;; - cleanse-loi : LoI -> LoI
;; - cleanse-item : Item -> Item
;; - cleanse-low : LoW -> LoW
;; - cleanse-word : Word -> Word

;; note: you can also define any of these functions outside of the local, but
;; then you would also need tests for those functions where you cover all edge cases

(define (cleanse e)
  (local [;; cleanse-loi : LoI -> LoI
          ;; Remove all instances of the bad word from a LoI
          (define (cleanse-loi loi)
            (map cleanse-item loi))

          ;; cleanse-item : Item -> Item
          ;; Remove all instances of the bad word an Item
          (define (cleanse-item itm)
            (make-item (cleanse-low (item-low itm))))

          ;; cleanse-low : LoW -> LoW
          ;; Remove all instances of the bad word from a LoW
          (define (cleanse-low low)
            (cond
              [(empty? low) empty]
              [(and (string? (first low)) (string=? (first low) "@#$%"))
               (cleanse-low (rest low))] 
              [else (cons (cleanse-word (first low))
                          (cleanse-low (rest low)))]))

          ;; cleanse-word : Word -> Word
          ;; Process a Word, either passing through a String or cleansing an Enumeration
          (define (cleanse-word w)
            (cond
              [(string? w) w] ; regular strings are unchanged
              [(bullets? w) (cleanse w)] ; call cleanse on bullets
              [(points? w) (cleanse w)] ; call cleanse on points
              [(list? w) (cleanse-low w)] ; if word is list of words
              [else w]))]          
    (cond [(bullets? e) (make-bullets (cleanse-loi (bullets-loi e)))]
          [(points? e) (make-points (cleanse-loi (points-loi e)))])))

  