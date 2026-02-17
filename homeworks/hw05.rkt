;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM5 3|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
;HM5 Excercise 3 a)
(define-struct student [firstname lastname gpa on-coop])
; A Student is a (make-student String String Number Boolean)
; Interpretation: A (make-student fn ln g c) represents a
; Northeastern student whose first name is fn and last name is ln, with
; cumulative grade point average g, and for whom c is #true if they are
; currently doing a coop experience this term and #false otherwise.
(define student1 (make-student "Jane" "Smith" 4.0 #true))
(define student2 (make-student "Ashok" "Singhal" 0.0 #false))
(define student3 (make-student "Jane" "Wood" 2.90 #true))
(define student4 (make-student "Jane" "Smith" 4.0 #false))
(define student5 (make-student "Ashok" "Singhal" 0.0 #true))
(define student6 (make-student "Jane" "Wood" 2.90 #false))

(define (student-templ st)
  (... (student-firstname st) ...
       (student-lastname st) ...
       (student-gpa st) ...
       (student-on-coop st) ...))
; A List of Students is one of
;- '() 66
; - (cons Student LOS)
;Interpreation: Represation of students in list
(define LOS0 '())
(define LOS1 (cons student1 LOS0))
(define LOS2 (cons student2 LOS1))
(define LOS3 (cons student3 LOS2))              
(define LOS4 (cons student4 LOS0))
;(define (LOS-temp l)
;  (cond [(empty? l) ...]
;        [(cons? l) (... (first l) ...¡
;                          (LOS-temp (rest l)) ...)]))

;Excercise 3 b)
; count-coop-students : LOS -> Number
; Counts amount of students doing co-op
(check-expect (count-coop-students LOS0) 0)
(check-expect (count-coop-students LOS1) 1)
(check-expect (count-coop-students LOS2) 1)
(check-expect (count-coop-students LOS3) 2)                                
(define (count-coop-students l)
  (cond [(empty? l) 0]
        [(cons? l)
         (cond
           [(student-on-coop (first l)) (+ 1 (count-coop-students (rest l)))]
           [else (count-coop-students (rest l))])]))

;Excercise 3 c)
; exchange-coop-students : Los -> Los
;takes a ListOfStudents and flips each Student’s coop status
;so that students who are currently doing a coop
;will now be listed as back at school,
;and students who are currently not doing a coop
;will now be listed as doing a coop.
(check-expect (exchange-coop-students LOS0) LOS0)
(check-expect (exchange-coop-students LOS1) (cons student4 LOS0))
(check-expect (exchange-coop-students LOS2) (cons student5 LOS4))
(define (exchange-coop-students l)
  (cond
    [(empty? l) '()]
    [(cons? l) (cons (make-student (student-firstname (first l))
                                   (student-lastname (first l))
                                   (student-gpa (first l))
                                   (not (student-on-coop (first l))))
                     (exchange-coop-students (rest l)))])) 
            



       
  



