;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname |HM7 2|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(define-struct user [username friends rating])
(define-struct proctor [username friends community rank])
 
; A SiteMember is one of:
; - (make-user String [List-of String] NatNum)
; - (make-proctor String [List-of String] String NatNum)
; and represents either:
; - a regular user's login username, friends' usernames, and community rating
; - a site supervisor's login user name, friends' usernames, community they manage,
;   and their supervisory rank
 
(define SM-USER-1
  (make-user "fundies1"
             (list "jo6n")
             2))
 
(define SM-USER-2
  (make-user "jo6n"
             (list "fundies1" "adam12")
             4))
 
(define SM-PROCTOR-1
  (make-proctor "agent86"
                (list "adam12" "agent99")
                "Control Agents"
                99))
 
(define SM-PROCTOR-2
  (make-proctor "adam12"
                (list "agent86" "fundies1")
                "CHIPs"
                12))
 
; sitemember-temp : SiteMember -> ?
(define (sitemember-temp sm)
  (... (cond [(user? sm)    (... (user-username sm)
                                 (los-temp (user-friends sm))
                                 (user-rating sm) ...)]
             [(proctor? sm) (... (proctor-username sm)
                                 (los-temp (proctor-friends sm))
                                 (proctor-community sm)
                                 (proctor-rank sm) ...)])))
;Excercise 2a
;only-procters: [List of SiteMembers]-->[List of Proctors]
;Returns the list of proctors from a list of site members
(check-expect (only-procters (list SM-USER-1 SM-PROCTOR-1 SM-PROCTOR-2))
              (list SM-PROCTOR-1 SM-PROCTOR-2))
(check-expect (only-procters '()) '())
(check-expect (only-procters (list SM-USER-1 SM-USER-2)) '())
(define (only-procters list)
  (filter proctor? list))


;Excercise b
;all-friends: [List of SiteMembers]-->[List of Strings]
;Returns a list of friends of all the site members
(check-expect (all-friends (list SM-USER-1 SM-PROCTOR-1)) (list "jo6n" "adam12" "agent99"))
(check-expect (all-friends empty) empty)
(check-expect (all-friends
               (list SM-USER-1 SM-PROCTOR-1 SM-USER-2 SM-PROCTOR-2))
              (list "jo6n" "adam12" "agent99" "fundies1" "adam12" "agent86" "fundies1"))
(define (all-friends list)
  (foldr append '() (map collect-friends list))) 

;collect-friends: Sitemember--> [List of Strings]
;Returns either the users friends list or the proctors friends list
(check-expect (collect-friends SM-USER-1) (list "jo6n"))
(check-expect (collect-friends SM-PROCTOR-1) (list "adam12" "agent99"))
(check-expect (collect-friends SM-USER-2) (list "fundies1" "adam12"))
(define (collect-friends member)
  (cond
    [(user? member) (user-friends member)]
    [(proctor? member) (proctor-friends member)]))   

;Excercise c
;num-users:[List of SiteMembers]--> Nat
;returns amount of users
(check-expect (num-users (list SM-PROCTOR-1)) 0)
(check-expect (num-users (list SM-USER-1)) 1)
(check-expect (num-users (list SM-PROCTOR-1 SM-USER-1 SM-USER-2)) 2)
(define (num-users list)
  (length (filter user? list)))

;Excercise d
;popular?: [List of SiteMembers]-->Boolean
;returns true if at least one sitemember has more than one friend
(check-expect (popular? (list SM-PROCTOR-1)) #true)
(check-expect (popular? (list SM-USER-1)) #false)
(check-expect (popular? empty) #false)
(define (popular? list)
  (ormap helper-function-popular? list))

;helper-function-popular?: Sitemember-->Boolean
;Runs through all SiteMembers and returns true if at least one has more than one friend
(check-expect (helper-function-popular? SM-PROCTOR-1) #true)
(check-expect (helper-function-popular? SM-USER-1) #false)
(check-expect (helper-function-popular? SM-USER-2) #true)
(define (helper-function-popular? member)
  (> (length (collect-friends member)) 1))

;Excercise e
;most-popular:[List of SiteMembers]-->Nat
;Returns number of friends of the most popular site member
(check-expect (most-popular (list SM-PROCTOR-1 SM-USER-1)) 2)
(check-expect (most-popular (list SM-PROCTOR-1 SM-USER-1 SM-PROCTOR-2)) 2)
(check-expect (most-popular '()) 0)
(define (most-popular list)
  (foldr max 0 (map length (map collect-friends list))))

;Excercise f
;highest-rating: [List of SiteMembers]-->Nat
;computes for a list of site members the rating of the user with the highest rating
(check-expect (highest-rating (list SM-USER-2 SM-USER-1)) 4)
(check-expect (highest-rating (list SM-USER-2 (make-user "sam3" (list "john" "sam") 5))) 5)
(check-expect (highest-rating empty) 0)
(define (highest-rating list)
  (foldr max 0 (map user-rating (filter user? list))))

    
