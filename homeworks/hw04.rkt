;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-beginner-reader.ss" "lang")((modname |HM4 1|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
;HM 4
;; =========================================================================
;Excercise 1
(define-struct Name [fn mi ln])
; A name is a (make-name String String String)
;- Where fn is the persons first name
;-mi is the persons middle inital
;-and ln is the persons last name
(define name0 (make-Name "Tom" "i" "Smith"))
(define name1 (make-Name "Vedant" "l" "Swarup"))
(define name2 (make-Name "Liam" "g" "Prentice"))
; (define (name-templ n)
;   (...(Name-mi n)...(Name-fn n)...(Name-ln n)...))

;name->string: Name-->String
;Take a Name, and produces the name as a string with the format
;"<FIRSTNAME> <MIDDLE-INITIAL>. <LASTNAME>"
(check-expect (name->string name0) "Tom i Smith")
(check-expect (name->string name1) "Vedant l Swarup")
(check-expect (name->string name2) "Liam g Prentice")
(define (name->string n)
  (string-append (Name-fn n) " " (Name-mi n) " " (Name-ln n)))

(define-struct Month [name])
; A Month is a (make-month String)
; Where name is one of
;-"January"
;-"February"
;-"March"
;-"April"
;-"May"
;-"June"
;-"July"
;-"August"
;-"September"
;-"October"
;-"November"
;-"December"
(define month0 (make-Month "January"))
(define month1 (make-Month "February"))
(define month2 (make-Month "June"))
;(define (Month-templ m)
;  (cond
;    [(string=? "January")...]
;    [(string=? "February")...]
;    [(string=? "March")...]
;    [(string=? "April")...]
;    [(string=? "May")...]
;    [(string=? "June")...]
;    [(string=? "July")...]
;    [(string=? "September")...]
;    [(string=? "October")...]
;    [(string=? "November")...]
;    [(string=? "December")...]))

;month-abbrev: Month-->String
;This takes a Month
;and produces the month
;formatted as a 3-character abbreviation, like "Jan"
(check-expect (month-abbrev month0) "Jan")
(check-expect (month-abbrev month1) "Feb")
(check-expect (month-abbrev month2) "Jun")
(define (month-abbrev m)
  (substring (Month-name m) 0 3))

(define-struct Date [month day-of-year year])
; A Date is a (make-date Month Number Number)
;- Where month is the month of the date  
;-day-of-year is the day of the date
;-and year is the year of the date
(define date0 (make-Date month0 2 2022))
(define date1 (make-Date month1 22 2016))
(define date2 (make-Date month2 4 1999))
; (define (Date-templ d)
;   (...(Date-Month d)... (Date-day-of-year d) ... (Date-year d)...))

;date->string: Date-->String
;This takes a Date, and produces the date as a string with the format: "Jan. 1, 2025"
(check-expect (date->string date0) "Jan. 2 2022")
(check-expect (date->string date1) "Feb. 22 2016")
(check-expect (date->string date2) "Jun. 4 1999")
(define (date->string d)
  (string-append (month-abbrev (Date-month d)) ". "
                 (number->string (Date-day-of-year d)) " "
                 (number->string (Date-year d))))

;; =========================================================================
;Excercise 2
(define-struct Student [name date-of-enrollment tuition])
;A student is a make-student(Name Date Number)
;Where name is the name of the student
;date-of-enrollment is the date the student enrolled in the school
;And tution is the tution of the school
(define student0 (make-Student name0 date0 4000))
(define student1 (make-Student name1 date1 5000))
(define student2 (make-Student name2 date2 6000))
;(define (Student-templ s)
;   (...(Student-name s)...(Student-date-of-enrollment s)...(Student-tuition-cost s)...))

;end-of-enrollment: Studnet-->Date
;This produces the date the student’s 4-year stay ends
;starting from their enrollment date. This is not their graduation date.
(check-expect (end-of-enrollment student0) (make-Date month0 2 2026))
(check-expect (end-of-enrollment student1) (make-Date month1 22 2020))
(check-expect (end-of-enrollment student2) (make-Date month2 4 2003))
(define (end-of-enrollment s)
  (make-Date (Date-month (Student-date-of-enrollment s))
             (Date-day-of-year (Student-date-of-enrollment s))
             (+ (Date-year (Student-date-of-enrollment s)) 4)))

;annual-tution: Student--> Natural Number
;This produces the amount of tuition a student pays per year
;assuming they register for that standard fall and spring semesters.
(check-expect (annual-tuition student0) 8000)
(check-expect (annual-tuition student1) 10000)
(check-expect (annual-tuition student2) 12000)
(define (annual-tuition s)
  (* (Student-tuition s) 2))

(define-struct Faculty [name date-of-employment contract-term annualized-salary])
;A Faculty is a make-faculty(Name Date Number Number)
;Where name is the name of the faculty
;date-of-employment is the date the faculty was employed
;And annualized salary is the faculty´s annualized salary
(define faculty0 (make-Faculty name0 date0 2 10000))
(define faculty1 (make-Faculty name1 date1 3 30000))
(define faculty2 (make-Faculty name2 date2 10 90000))
;(define (Faculty-templ f)
;  (...(Faculty-name f)...
;      (Faculty-date-of-employment f)...
;      (Faculty-contract-term  f)...
;      (Faculty-annualized-salary f)...))

;end-of-contract: Faculty-->Date
;Produces a Date representing
;when their current employment contract ends:
;contract-start-date + contract-term
(check-expect (end-of-contract faculty0) (make-Date month0 2 2024))
(check-expect (end-of-contract faculty1) (make-Date month1 22 2019))
(check-expect (end-of-contract faculty2) (make-Date month2 4 2009))
(define (end-of-contract f)
  (make-Date (Date-month
              (Faculty-date-of-employment f))
             (Date-day-of-year (Faculty-date-of-employment f))
             (+ (Date-year (Faculty-date-of-employment f)) (Faculty-contract-term f))))

;takehome-salary: Faculty--> Natural Number
;Calculates takehome-salary (75% of the annualized salary rate)
(check-expect (takehome-salary faculty0) 7500)
(check-expect (takehome-salary faculty1) 22500)
(check-expect (takehome-salary faculty2) 67500)                     
(define (takehome-salary f)
  (* 0.75 (Faculty-annualized-salary f)))

(define-struct Staff [name date-of-hire hourly-salary])
;A Staff is a make-Staff(Name Date Number)
;Where name is the name of the Staff
;date-of-hire is the date the Staff was employed
;And hourly-salary is the Staff ́s salary per hour
(define staff0 (make-Staff name0 date0 20))
(define staff1 (make-Staff name1 date1 30))
(define staff2 (make-Staff name2 date2 1000))
;(define (Staff-templ s)
;   (...(Staff-name s)...(Staff-date-of-hire s)...(Staff-hourly-salary s)...))

;annual-compensation: Staff-->Natural Number
; Calculates annual salary of staff
(check-expect (annual-compensation staff0) 40000)
(check-expect (annual-compensation staff1) 60000)
(check-expect (annual-compensation staff2) 2000000)
(define (annual-compensation s)
  (* 2000 (Staff-hourly-salary s)))
;; =========================================================================

;Excercise 3
; A NEUPeep is one of
;(make-student Name Date Number)
;(make-faculty Name Date Number Number)
;(make-staff name date number)
;Interpretation: People at Northeastern
;-Student is a student at northeastern
;-Faculty is a faculty member at northeastern
;-Staff is a staff member at northeastern
(define NEUPeep0 student0)
(define NEUPeep1 faculty0)
(define NEUPeep2 staff0)
;(define (NEUPeep-templ n)
;  (cond
;    [(Student? n)(student-temp...)]
;    [(Faculty? n)(faculty-temp)...]
;    [(Staff? n)(staff-temp...)]))

;NEUPeep-->Date
;end-date: produces a formatted string
;representing the date that the given NEUPeep’s current status at Northeastern ends
(check-expect (end-date NEUPeep0) "Jan. 2 2026")
(check-expect (end-date NEUPeep1) "Jan. 2 2024")
(check-expect (end-date NEUPeep2) "<UNKNOWN>")
(define (end-date n)
  (cond
    [(Staff? n) "<UNKNOWN>"]
    [(Student? n) (date->string (end-of-enrollment n))]
    [(Faculty? n) (date->string (end-of-contract n))]))

;NEUPeep-->Number
;annual-budget-cost: calculates the per-year cost of that person to the university
(check-expect (annual-budget-cost NEUPeep0) -8000)
(check-expect (annual-budget-cost NEUPeep1) 7500)
(check-expect (annual-budget-cost NEUPeep2) 40000)
(define (annual-budget-cost n)
  (cond
    [(Student? n) (* (annual-tuition n) -1)]
    [(Faculty? n) (takehome-salary n)]
    [(Staff? n) (annual-compensation n)])) 
;; =========================================================================











                            
                            
 






 



  


