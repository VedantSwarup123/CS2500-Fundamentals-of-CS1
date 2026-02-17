;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname hm9) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))

;Excercise 1a
;diag-matrix : NaturalNumber NaturalNumber -> DM
;Creates diagonal matrix with n determining dimensions and d determining the number in the diagnoal.
(check-expect (diag-matrix 3 1)
              (list (list 1 0 0)
                    (list 0 1 0)
                    (list 0 0 1)))
(check-expect (diag-matrix 0 1) empty)
(check-expect (diag-matrix 1 1) (list (list 1)))
(check-expect (diag-matrix 2 2) (list (list 2 0) (list 0 2)))
(define (diag-matrix n d)
  (cond
    [(= n 0) empty]
    [else
     (cons (cons d (make-list (- n 1) 0))
           (cons-onto-all 0 (diag-matrix (- n 1) d)))]))

;; cons-onto-all : X Listof[Listof[X]] -> Listof[Listof[X]]
;; produces a new list by cons'ing x onto every list in ls
(check-expect (cons-onto-all 0 (list (list 1 0 0)
                                     (list 0 1 0)
                                     (list 0 0 1)))
              (list (list 0 1 0 0)
                    (list 0 0 1 0)
                    (list 0 0 0 1)))
(check-expect (cons-onto-all 2 empty)
              empty)
(define (cons-onto-all x ls)
  (cond [(empty? ls) empty]
        [else
         (cons (cons x (first ls))
               (cons-onto-all x (rest ls)))]))
;Excercise 1b
;; append-no-dups : List[X] List[X] (X X --> Boolean) --> List[X]
;; appends two lists while having only one copy of each element (no duplicates according to
;; the given equivalence relation)
(check-expect (append-no-dups (list 1 2 2 3) (list 3 4 5) =)
              (list 1 2 3 4 5))
(check-expect (append-no-dups (list "a" "b" "c" "d") (list "d" "d" "e" "f") string=?)
              (list "a" "b" "c" "d" "e" "f"))
(check-expect (append-no-dups empty empty =) empty)

(define (append-no-dups lst1 lst2 equiv?)
  (dup-remover (append lst1 lst2) equiv?))

;; dup-remover : List[X] (X X -> Boolean) -> List[X]
;; Removes duplicate elements from a list based on the given equivalence relation.
(check-expect (dup-remover (list 1 2 2 3) =) (list 1 2 3))
(check-expect (dup-remover (list "a" "b" "a" "c") string=?) (list "b" "a" "c"))
(check-expect (dup-remover empty =) empty)
(check-expect (dup-remover (list 1 2 2 3) =) (list 1 2 3))

(define (dup-remover lst equiv?)
  (cond
    [(empty? lst) empty]
    [(filter-out-equiv? (first lst) equiv?
                        (rest lst))  (cons (first lst) (dup-remover (rest lst) equiv?))]
    [else (dup-remover (rest lst) equiv?)]))

                              
;; filter-out: X (X X-->Boolean) List[X]  -> Boolean
;;returns false if x is equivalent (as determined by equiv?) to anything in lst2
(check-expect (filter-out-equiv? 1 = (list 2 3 4)) true)
(check-expect (filter-out-equiv? 2 = (list 2 3 4)) false)
(check-expect (filter-out-equiv? "a" string=? (list "b" "c")) true)
(check-expect (filter-out-equiv? "b" string=? (list "a" "b")) false) 
(define (filter-out-equiv? x equiv? lst2)
  (not (ormap (lambda (y) (equiv? x y)) lst2)))

;Excercise 2
; TwoList is (list Any Any)
; Interpretation: a list of two elements
(define EX-TWOLIST-1 (list 3 10))
(define EX-TWOLIST-2 (list 9 2))
(define EX-TWOLIST-3 (list "yay" "ney"))
(define (twolist-temp t)
  (... t...))
;a
;zip : [List-of Anything] [List-of Anything] -> TwoList
;;Given two lists, produces a list of TwoLists (lists of size 2),
;; where each TwoList contains the corresponding elements from the input lists.
;; If the lists are of unequal length, zipping stops when the shorter list ends.
(check-expect (zip (list 'a 'b 'c) (list 10 20 30))
              (list (list 'a 10) (list 'b 20) (list 'c 30)))
(check-expect (zip (list "x" "y" "z" "extra") (list #true #false #true))
              (list (list "x" #true) (list "y" #false) (list "z" #true)))
(check-expect (zip (list 100 200) (list "one" "two" "three"))
              (list (list 100 "one") (list 200 "two")))
(check-expect (zip (list) (list 1 2 3))
              (list))
(check-expect (zip (list "a" "b" "c") (list))
              (list))
(check-expect (zip (list) (list))
              (list))
(check-expect (zip (list (list 1 2) (list 3 4)) (list "a" "b"))
              (list (list (list 1 2) "a") (list (list 3 4) "b")))
(check-expect (zip (list 42) (list "answer"))
              (list (list 42 "answer")))
(define (zip lst1 lst2)
  (cond
    [(or (empty? lst1) (empty? lst2)) '()] 
    [else (cons (list (first lst1) (first lst2)) (zip (rest lst1) (rest lst2)))]))

;Excercise 2b
;map-2list: (A B --> C) [List-of A] [List-of B]->[List of C]
;returns list that is the result of applying function to the corresponding element of each list
(check-expect (map-2list (list 2 3 4) (list 5 6 7) *) (list 10 18 28))
(check-expect (map-2list '() '() string-append) '())
(check-expect (map-2list (list "a" "b") (list 1 2)
                         (lambda (x y) (string-append x (number->string y))))
              (list "a1" "b2"))
(check-error (map-2list (list 1 2 3) (list 4 5 6) (lambda (x) x)))

(define (map-2list lst1 lst2 function)
  (cond
    [(not (= (length lst1) (length lst2))) (error "LISTS MUST BE EQUAL SIZE")]
    [(empty? lst2) empty]
    [else (cons (function (first lst1) (first lst2)) (map-2list (rest lst1) (rest lst2) function))]))

;Excercise 3
(define-struct student [name nuid])
; A Student is a (make-student String Number)
; Interpretation: (make-student name nuid) represents a student.
 
(define EX-STUDENT-1 (make-student "Alice" 1))
(define EX-STUDENT-2 (make-student "Bob" 2))
(define EX-STUDENT-3 (make-student "Carol" 3))
 
(define (student-template s)
  (... (student-name s) ... (student-nuid s) ...))
 
(define-struct grade [nuid course value])
; A Grade is a (make-grade Number String Number)
; Interpretation: (make-grade nuid course grade) represents the grade that
; a student received in a course.
 
(define (grade-template g)
  (... (grade-nuid g) ... (grade-course g) ... (grade-value g) ...))
 
(define EX-GRADE-1 (make-grade 1 "Fundies 1" 95))
(define EX-GRADE-2 (make-grade 1 "Psychoceramics" 65))
(define EX-GRADE-3 (make-grade 2 "Programming Languages" 85))
(define EX-GRADE-4 (make-grade 2 "Fundies 1" 75))
(define EX-GRADE-5 (make-grade 3 "Fundies 1" 68))
(define EX-GRADE-6 (make-grade 3 "Cybernetics" 82))
(define EX-GRADE-7 (make-grade 3 "Phonology" 89))
(define EX-GRADE-8 (make-grade 4 "Fundies 1" 55))
 
(define-struct student-grades [name grades])
; A StudentGrades is a (make-student-grades String [List-of Number]).
; Interpretation: (make-student-grades name grades) represents the grades
; that a student has received in all courses.
 
(define (student-grades-template sg)
  (... (student-grades-name sg) ...
       ; i.e., template for [List-of Number]
       (lon-template (student-grades-grades sg)) ...))
 
(define EX-STUDENT-GRADES-1 (make-student-grades "Alice" (list 95 65)))

(define EX-STUDENT-GRADES-2 (make-student-grades "Bob" (list 85 75)))

(define EX-STUDENT-GRADES-3 (make-student-grades "Carol" (list 68 82 89)))

(define EX-STUDENT-4 (make-student "Zara" 99))

(define EX-STUDENT-5 (make-student "Finn" 4))

(define EX-STUDENT-GRADES-4 (make-student-grades "Zara" (list)))

(define EX-STUDENT-GRADES-5 (make-student-grades "Finn" (list 55)))

(define loS2 (list EX-STUDENT-4))

(define loS1 (list EX-STUDENT-1 EX-STUDENT-2 EX-STUDENT-3))

(define loS3 (list EX-STUDENT-5))

(define loG1 (list EX-GRADE-1 EX-GRADE-2
                   EX-GRADE-3 EX-GRADE-4 EX-GRADE-5
                   EX-GRADE-6 EX-GRADE-7 EX-GRADE-8))

(check-expect (student->student-grades loS1 loG1)
              (list EX-STUDENT-GRADES-1 EX-STUDENT-GRADES-2 EX-STUDENT-GRADES-3))
(check-expect (student->student-grades loS2 loG1)
              (list EX-STUDENT-GRADES-4))
(check-expect (student->student-grades loS3 loG1)
              (list EX-STUDENT-GRADES-5))

;students->student-grades:[List of Students] [List of Grades] -> [List of StudentGrades]
;creates list of student grades from list of students and list of grades
(define (student->student-grades los log)
  (map (lambda (x) (grade-helper x log)) los))

;grade-helper: Student [List of Grades]--> Student grades
;produces student grades from a student
;by looking through list of grades and seeing which ones belong to the student
(check-expect
 (grade-helper EX-STUDENT-1 loG1)
 EX-STUDENT-GRADES-1)
(check-expect
 (grade-helper EX-STUDENT-2 loG1)
 EX-STUDENT-GRADES-2)
(check-expect
 (grade-helper EX-STUDENT-4 loG1)
 EX-STUDENT-GRADES-4)

(define (grade-helper x log)
  (make-student-grades (student-name x) (map grade-value
                                             (filter (lambda (s)
                                                       (= (grade-nuid s)
                                                          (student-nuid x))) log))))
                                            
