;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname HM8) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct hbs-alloc [block hbs])
; A HBSAllocResult is a (make-hbs-alloc Integer HBS)
; Represents the result of an allocation call, where:
; - block is the starting block number for the chunk that was allocated;
;   or -1 if no space available
; - hbs is the updated HBS after the allocation
(define HBSAR-1 (make-hbs-alloc 1
                                (list (list #f #t)
                                      (list #t #f #f #f))))
(define HBSAR-2 (make-hbs-alloc 1
                                (list (list #t #t)
                                      (list #f #f #f #f))))
(define HBSAR-3 (make-hbs-alloc 1
                                (list (list #f #f)
                                      (list #f #f #f #f))))
(define example-bitmap (list #f #f #f #f #t #t #t #t))
(define HBS-1
  (list (list #f #t)
        (list #t #f #f #f)
        (list #f #f #f #f #f #f #f #f)))
(define HBS-3
  (list (list #f #f)
        (list #f #f #f #f)
        (list #f #f #f #f #f #f #f #f)))

(define (hbsar-temp hbsar)
  (... (hbs-alloc-block hbsar) ...
       (hbs-temp (hbs-alloc-hbs hbsar) ...)))

;EX 1a
;blocks-remaining: HBSAllocResult-->Nat
;determines number of free blocks remaining given a HBSAR
(check-expect (blocks-remaining HBSAR-1) 3)
(check-expect (blocks-remaining HBSAR-2) 4)
(check-expect (blocks-remaining HBSAR-3) 0)

(define (blocks-remaining hbsar)
  (blocks-remaining-helper (hbs-alloc-hbs hbsar)))
;blocks-remaining-helper: HBS-->Nat
;Recursivly goes through HBS
;and calculates blocks free by multipying number of #true by chunk size at that level.

(check-expect (blocks-remaining-helper (list (list #f #f) (list #f #f #f #f))) 0)
(check-expect (blocks-remaining-helper  (list (list #t #t) (list #f #f #f #f))) 4)
(check-expect (blocks-remaining-helper (list (list #t #f) (list #f #f #f #f))) 2)

(define (blocks-remaining-helper hbs)
  (cond
    [(empty? hbs) 0]
    [(cons? hbs) (+ (* (chunk-size hbs) (count-trues (first hbs)))
             (blocks-remaining-helper (rest hbs)))]))

;chunk-size: HBS->Nat
;Calculates the size of the chunk at current level of HBS
(check-expect (chunk-size (list (list #f #f) (list #f #f #f #f))) 2)
(check-expect (chunk-size (list (list #f #f))) 1)
(check-expect (chunk-size (list (list #f #f) (list #f #f #f #f) (list #f #f #f #f))) 4)

(define (chunk-size hbs)
  (expt 2 (sub1 (length hbs))))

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

;b

;find-chunk: HBS Nat-->Nat
;returns index of first free chunk of inputed size
(check-expect (find-chunk (list (list #f #t) (list #f #f #f #f)) 2) 2)
(check-expect (find-chunk (list (list #f #f) (list #f #f #f #f)) 2) -1)
(check-expect (find-chunk (list (list #t #t) (list #f #f #f #f)) 2) 0)
(define (find-chunk HBS chunk-size)
  (chunk-helper (reverse HBS) chunk-size 1))

;chunk-helper: HBS Nat Nat-->Nat
;returns index of first free chunk of inputed size
(check-expect (chunk-helper (list (list #f #f #f #f) (list #f #t)) 2 1) 2)
(check-expect (chunk-helper (list (list #f #f) (list #f #f #f #f)) 2 1) -1)
(define (chunk-helper HBS chunk-size x)
  (cond
    [(empty? HBS) -1] ;If no avaliable space is found returns -1
    [(and (not (= (first-true (first HBS)) -1)) (>= x chunk-size)) (* x (first-true (first HBS)))] ;checks to see if chunk is avaliable on given level or higher
    [(cons? HBS) (chunk-helper (rest HBS) chunk-size (* x 2))])) ;if not avaliable moves onto next level
                                                                   
;first true: List of Booleans-->Number
;Given list, returns fist index of true. If no true is found returns -1      
(check-expect (first-true (cons #true (cons #false (cons #true '()))))0)
(check-expect (first-true (cons #false (cons #true (cons #true '())))) 1)
(check-expect (first-true (cons #false (cons #false (cons #false '()))))-1)
(check-expect (first-true (cons #false (cons #false (cons #false '()))))-1)       
(define (first-true list)
   (cond
    [(empty? list) -1]
    [(first list) 0]
    [(= (first-true (rest list)) -1) -1] ;hack to fix if the list has no trues.
    [else (+ 1 (first-true (rest list)))]))

;c
;initialize-hbs : [List-of Boolean] -> [List-of [List-of Boolean]]
(define (initialize-hbs base-level)
  (append (build-hbs-levels base-level) (list base-level)))

; build-hbs-levels : [List-of Boolean] -> [List-of [List-of Boolean]]
(define (build-hbs-levels level)
  (if (< (length level) 2)
      '()
      (([build-hbs-levels (group-up level)])
        (cons build-hbs-levels (build-hbs-levels group-up)))))

; group-up : [List-of Boolean] -> [List-of Boolean]
(define (group-up bools)
  (cond
    [(or (empty? bools) (empty? (rest bools))) '()]
    [else (cons (pair->chunk (first bools) (second bools))
                (group-up (rest (rest bools))))]))

; pair->chunk : Boolean Boolean -> Boolean
(define (pair->chunk b1 b2)
  (and b1 b2))

;; Exercise 2: alloc-chunk : HBS Nat -> HBSAllocResult
;; Finds a free chunk of size s and marks it as allocated (b = #f).
(define (alloc-chunk HBS s)
  (local [(define i (find-chunk HBS s))]
    (if (= i -1)
        (make-hbs-alloc -1 HBS)
        (make-hbs-alloc i (sorter HBS s i #f)))))

;; Exercise 3: free-chunk : HBS Nat Nat -> HBS
;; Frees a chunk of size s starting at block i (by setting bits to true).
(check-expect (free-chunk (list (list #f #t)
                                (list #f #f #f #f)
                                (list #f #f #t #t #f #f #f #f))
                          2 2)
              (list (list #f #t)
                    (list #f #f #f #f)
                    (list #f #f #t #t #f #f #f #f)))

(check-expect (free-chunk (list (list #t #f)
                                (list #t #f #f #f)
                                (list #f #f #f #f #f #f #f #f))
                          2 0)
              (list (list #t #t)
                    (list #t #f #f #f)
                    (list #f #f #f #f #f #f #f #f)))


(check-expect (free-chunk (list (list #f #f)
                                (list #f #t #f #f)
                                (list #f #f #f #f #f #f #t #f))
                          2 6)
              (list (list #f #f)
                    (list #f #t #f #f)
                    (list #f #f #f #f #f #f #t #f)))

;freeing full first chunk, all levels change
(check-expect (free-chunk (list (list #f #f)
                                (list #f #f #f #f)
                                (list #t #t #t #t #f #f #f #f))
                          4 0)
              (list (list #t #f)
                    (list #t #f #f #f)
                    (list #t #t #t #t #f #f #f #f)))
(define (free-chunk HBS s i)
  (...
  
 