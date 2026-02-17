;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname HM12) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
;;;;; Data definitions ;;;;;

;;; Representation of memory ;;;

(define-struct hbs [bit left right])
; A HierarchicalBitmapSet (HBS) is one of:
; - #false
; - (make-hbs Boolean HBS HBS)
; representing a bit at some level of a hierarchical tree of bits,
; or a sentinel value representing an empty tree/subtree
#;
(define (hbs-temp hbs)
  (...
   (cond [(boolean? hbs) ...]
         [(hbs? hbs) (... (hbs-bit hbs) ...
                          (hbs-temp (hbs-left hbs)) ...
                          (hbs-temp (hbs-right hbs)) ...)])))

(define OLD-STYLE-HBS-1
  (list (list #f    #f)
        (list #t #f #t #f)))
; (list #t #f #t #t)

; From HW8:
(define HW8-HBS-1 (list (list #f                      #t)
                        (list #t          #f          #f          #f)
                        (list #f    #f    #t    #f    #f    #f    #f    #f)
                        (list #f #f #f #f #f #f #f #t #f #f #f #f #f #f #f #f)))
;                   (list #t #t #t #t #t #t #f #t #t #t #t #t #t #t #t #t))
;(check-expect (initialize-hbs (list #t #t #t #t #t #t #f #t #t #t #t #t #t #t #t #t))
;              HW8-HBS-1) ; TODO convert HW8-HBS-1 to this assignment's representation if you wanna use this test case

(define HBS-1
  (make-hbs #f
            (make-hbs #f
                      (make-hbs #t #f #f)        ; block 0
                      (make-hbs #f #f #f))       ; block 1
            (make-hbs #f
                      (make-hbs #t #f #f)        ; block 2
                      (make-hbs #f #f #f))))     ; block 3

;; 4 blocks of memory, where blocks 0, 2, and 3 are free.
(define HBS-2
  (make-hbs #f
            (make-hbs #f                    ; first half of memory, blocks 0-1
                      (make-hbs #t #f #f)   ; block 0
                      (make-hbs #f #f #f))  ; block 1
            (make-hbs #t                    ; second half of memory, blocks 2-3
                      (make-hbs #f #f #f)   ; block 2
                      (make-hbs #f #f #f)))); block 3

;; We assume that each of these represents ONE block:
(define FREE-BLOCK (make-hbs #t #f #f))
(define USED-BLOCK (make-hbs #f #f #f))

;; 8 blocks of memory, where blocks 1, 2, and 6-7 are free
(define HBS-3
  (make-hbs #f ; the whole memory is not entirely free
            (make-hbs #f                      ; blocks 0-3
                      (make-hbs #f            ;  blocks 0-1
                                USED-BLOCK    ;   block 0
                                FREE-BLOCK)   ;   block 1
                      (make-hbs #f            ;  blocks 2-3
                                FREE-BLOCK    ;   block 2 
                                USED-BLOCK))  ;   block 3
           (make-hbs #f                       ; blocks 4-7
                     (make-hbs #f             ;  blocks 4-5
                               USED-BLOCK     ;   4
                               USED-BLOCK)    ;   5
                     (make-hbs #t             ;  blocks 6-7 are both free
                               USED-BLOCK     ;   6
                               USED-BLOCK)))) ;   7

;; A fragmented 8 blocks of memory: blocks 1, 2, 4, 5, 7 are free. Illustration for
;; this question:
;; Do the results of find-chunk and similar functions need to be aligned to
;;    the tree?
;; Assume the answer is YES. Simpler.
(define HBS-FRAG
  (make-hbs #f
            (make-hbs #f
                      (make-hbs #f
                                USED-BLOCK    ; block 0
                                FREE-BLOCK)   ; 1
                      (make-hbs #f
                                FREE-BLOCK    ; 2
                                USED-BLOCK))  ; 3
            (make-hbs #f
                      (make-hbs #t
                                USED-BLOCK    ; 4
                                USED-BLOCK)   ; 5
                      (make-hbs #f
                                USED-BLOCK    ; 6
                                FREE-BLOCK)))); 7

;;; Result of querying to see if there's a free chunk: ;;;

(define-struct hbs-chunk [block size])
; A HBSChunk is one of:
; - #false
; - (make-hbs-chunk NatNum PosInt)
; Represents the result of a chunk query, where:
; - block is the starting block number for the chunk that was allocated;
; - size is the size chunk that is being taken or split
; or a sentinal value to indicate there was no eligible chunk
(define HBSC-1 (make-hbs-chunk 2 2))
#;
(define (hbs-chunk-temp chunk)
  (...
   (cond [(boolean? chunk) ...]
         [(hbs-chunk? chunk) (... (hbs-chunk-block chunk) ...
                                  (hbs-chunk-size chunk) ...)])))

;;; Result of requesting to allocate a chunk: ;;;

(define-struct hbs-alloc [block hbs])
; A HBSAllocResult is a (make-hbs-alloc Integer HBS)
; Represents the result of an allocation call, where:
; - block is the starting block number for the chunk that was allocated;
;   or -1 if no space available
; - hbs is the updated HBS after the allocation
(define HBSAR-1-OLD
  (make-hbs-alloc 2
                  OLD-STYLE-HBS-1))

(define HBSAR-1
  (make-hbs-alloc 1 HBS-1))

#;
(define (hbsar-temp hbsar)
  (... (hbs-alloc-block hbsar) ...
       (hbs-temp (hbs-alloc-hbs hbsar) ...)))


;; Notes
#|
In this data design, each level of the tree across all branches will represent the chunks at that level.
Because we want a single tree, that means our representation will always have to start at the very top--
the root of the tree--with a single bit representing a chunk spanning the entire storage space.
Then, its child nodes will represent each of the two half-sized chunks that the parent node can be
divided into. This division process keeps going until you reach nodes in each branch representing
single-block chunks. Each node will contain a Boolean value that represents a single bit, #true if that
chunk is free.

So, if the space being managed is 16 blocks, the node at the root will represent a 16-block
chunk, and its child nodes will represent the two chunks with blocks {0 - 7} and {8 - 15}, respectively.

Note that at the bottom of the tree, each node will represent a single block, with null child node fields
(#false, actually).
|#

; Assumptions:
; every request from the user will be for a chunk of some power-of-2 size
; the total number of blocks in your drive will be a power of 2
; your binary tree representation will be a perfect binary tree (every level complete)

;;;;;;;;;;;;; Implementation ;;;;;;;;;;;;;

;; Exercise 1 Support functions

;blocks-remaining: HBS-->Nat
;returns number of free blocks available on the drive
(check-expect (blocks-remaining (make-hbs #t
                                          (make-hbs #f #f #f)
                                          (make-hbs #f #f #f)))
              2)
;(reminder last 2 #f values dont mean anything because always false 
;(not represented in HW10's picture of an HBS tree)
(check-expect (blocks-remaining (make-hbs #f #f #f)) 
              0)
(check-expect (blocks-remaining (make-hbs #t #f #f))
              1)
(check-expect (blocks-remaining HBS-1) 2)
(check-expect (blocks-remaining HBS-2) 3)
(check-expect (blocks-remaining HBS-3) 4)
(define (blocks-remaining hbs)
   (cond [(boolean? hbs) 0]
         [(hbs? hbs) (if (hbs-bit hbs) 
                       (hbs-block-count hbs)
                       (+ (blocks-remaining (hbs-left hbs))
                          (blocks-remaining (hbs-right hbs))))]))

;; depth : HBS-->Nat
;; Returns number of layers in tree
(check-expect (depth #f) 0)
(check-expect (depth FREE-BLOCK) 1)
(check-expect (depth HBS-1) 3)
(check-expect (depth HBS-2) 3)
(check-expect (depth HBS-3) 4)
(define (depth hbs)
  (cond [(boolean? hbs) 0]
        [(hbs? hbs)
         (+ 1 (depth (hbs-left hbs)))])) ; note assumption that tree is balanced

#|
Design the function find-chunk that consumes a HBS and a chunk size (which
will always be a power-of-2) and produce the index of the first block of a
free chunk of the requested size. Note that this function only returns a
Integer, since it does not modify the HBS. This should report the exact same
chunk of blocks as what a true allocation would return, but without actually
making any changes to the HBS. Return -1 if no chunk of the appropriate size
could be found.
|#
;; find-chunk : HBS Int+ -> Integer
;; NOTE: size must be a power of two.
;; Produces the index of the first block of a free chunk of the requested size.
(check-expect (find-chunk HBS-1 1) 0)
(check-expect (find-chunk HBS-2 2) 2)
(check-expect (find-chunk HBS-3 2) 6) ; First free 2-chunk is actually blocks 1-2, but those
                                      ; aren't aligned to the tree.
(check-expect (find-chunk FREE-BLOCK 1) 0)
(check-expect (find-chunk FREE-BLOCK 2) -1)
(check-expect (find-chunk HBS-2 4) -1)

                      
#;
(define (find-chunk hbs size)
  -1) 

;; find-hbs-chunk : HBS Int+--> HBSCHUNK
;; Produces the first avaliable HBSCHUNK given requested size
(check-expect (find-hbs-chunk HBS-1 1) (make-hbs-chunk 1 0))
(check-expect (find-hbs-chunk HBS-2 2) (make-hbs-chunk 2 2))
(check-expect (find-hbs-chunk HBS-3 2) (make-hbs-chunk 6 2))
(check-expect (find-hbs-chunk FREE-BLOCK 1) (make-hbs-chunk 0 1))
(check-expect (find-hbs-chunk FREE-BLOCK 2) #false)
(check-expect (find-hbs-chunk HBS-2 4) #false)
(define (find-hbs-chunk hbs size)
   (cond [(boolean? hbs) #f]
         [(hbs? hbs)
          (local [(define L-result (find-hbs-chunk (hbs-left hbs) size))]
            (if (hbs-chunk? L-result)
              L-result
              (local [(define R-result (find-hbs-chunk (hbs-right hbs) size))]
                (if (hbs-chunk? R-result)
                  (make-hbs-chunk (+ (hbs-chunk-block R-result)
                                     (hbs-block-count hbs-left))
                                  (hbs-chunk-size R-result))
                  ; ...look at (hbs-bit hbs) to see if the whole tree is free:
                  (if (and (hbs-bit hbs) ;this is what creates our chunk. Each recursive call checks each bit to see if its correct size.
                           (>= (hbs-block-count hbs) size))
                    (make-hbs-chunk 0 size)
                    #false)))))]))

(define (find-hbs-chunk/rootfirst hbs size)
   (cond [(boolean? hbs) #f]
         [(hbs? hbs)
          (if (hbs-bit hbs)
            ; The whole memory is free:
            (if (>= (hbs-block-count hbs) size)
              (make-hbs-chunk 0 size)
              #false)
            ; Something less than the whole memory is free:
            (local [(define L-result (find-hbs-chunk/rootfirst (hbs-left hbs) size))]
              (if (hbs-chunk? L-result)
                L-result
                (local [(define R-result (find-hbs-chunk/rootfirst (hbs-right hbs) size))]
                  (if (hbs-chunk? R-result)
                    (make-hbs-chunk (+ (hbs-chunk-block R-result)
                                       (hbs-block-count hbs-left))
                                    (hbs-chunk-size R-result))
                    #false)))))]))

;; If (find-hbs-chunk (hbs-left hbs) size) produces a chunk (not #f), it's (make-hbs-chunk addr sz) where
;;    addr is the address of a free chunk in the L subtree, relative to the leftmost block in the L subtree
;;  & sz is the size of the free chunk (= the size argument that find-hbs-chunk was called with).
;;    So just produce that chunk.
;; If not...
;; If (find-hbs-chunk (hbs-right hbs) size) produces a chunk (not #f),
;; it's (make-hbs-chunk addr sz) where
;;    addr is the address of a free chunk in the R subtree, relative to the leftmost block in the R subtree
;;      sz is the size of the free chunk (= the size argument that find-hbs-chunk was called with).
;;    So, we need to make a new hbs-chunk where
;;     the address is addr + the number of blocks in the L subtree
;;     the size    is sz
;; If not...both recursions failed, so...
;;    if our tree hbs is free, produce a chunk with address 0 and size size.
;;    if our tree hbs is NOT free, fail (produce #f).

(define HBS-CHUNK2-FAIL ; tree with 2 free blocks at positions 3 & 4
    (make-hbs #f
            (make-hbs #f
                      (make-hbs #f
                                USED-BLOCK    ; block 0
                                USED-BLOCK)   ; 1
                      (make-hbs #f
                                USED-BLOCK    ; 2
                                FREE-BLOCK))  ; 3 free
            (make-hbs #f
                      (make-hbs #f
                                FREE-BLOCK    ; 4 free
                                USED-BLOCK)   ; 5
                      (make-hbs #f
                                USED-BLOCK    ; 6
                                USED-BLOCK)))); 7
;(find-hbs-chunk HBS-CHUNK2-FAIL 2) ; ==> #f

;; hbs-block-count : HBS -> Nat
;; produces the number of blocks in hbs
(check-expect (hbs-block-count HBS-1) 4)
(check-expect (hbs-block-count HBS-2) 4)
(check-expect (hbs-block-count HBS-3) 8)
(check-expect (hbs-block-count FREE-BLOCK) 1)
(define (hbs-block-count hbs)
  (expt 2 (- (depth hbs) 1)))

#| Using local:
local creates a name that's only visible inside one expression.
   Most common cases:
   1) name the result of your recursive call, so that you can reference it twice (without recomputing) e.g.
          (local [(define L-result (find-hbs-chunk (hbs-left hbs) size))]
            (if (hbs-chunk? L-result)
              L-result
              ...)
   2) create a local helper function that's only useful within the bigger function you're writing
      (possibly so that you can pass fewer arguments)
|# ;use to define something in define which normally cant do.

#|
Design the function initialize-hbs that consumes a single bitmap of the free
blocks on a drive, and produces the corresponding HBS, set up according to the
representation described earlier in this document. So, the signature for this
should be:
|#

;; initialize-hbs : [List-of Boolean] -> HBS
;; consumes a single bitmap of the free blocks on a drive, and produces the corresponding HBS
;; Assumes (length lob) is a power of 2.
(check-expect (initialize-hbs empty)     #false)
(check-expect (initialize-hbs (list #t)) FREE-BLOCK)
(check-expect (initialize-hbs (list #f)) USED-BLOCK)
(check-expect (initialize-hbs (list #t #f #t #f)) HBS-1)
(check-expect (initialize-hbs (list #t #f #t #t)) HBS-2)
(check-expect (initialize-hbs (list #f #t #t #f #f #f #t #t)) HBS-3)
(define (initialize-hbs lob)
  (cond [(empty? lob) #false]
        [(empty? (rest lob))
         (if (first lob) FREE-BLOCK USED-BLOCK)]
        [(cons? lob)
         (local [(define x (length lob)) ; note x is a power of 2, x > 1
                 (define x/2 (/ x 2))]
           (merge-two-hbs (initialize-hbs (take-n lob x/2))
                          (initialize-hbs (drop-n lob x/2))))]))

;; merge-two-hbs : hbs hbs -> hbs
;; merges two HBSes, each representing n blocks of memory, to produce an HBS
;; representing 2n blocks of memory.
;; (merge-two-hbs (initialize-hbs #t #t #t #t) (initialize-hbs #f #f #t #t))
(check-expect (merge-two-hbs USED-BLOCK USED-BLOCK)
              (make-hbs #f USED-BLOCK USED-BLOCK))
(check-expect (merge-two-hbs USED-BLOCK FREE-BLOCK)
              (make-hbs #f USED-BLOCK FREE-BLOCK))
(check-expect (merge-two-hbs FREE-BLOCK USED-BLOCK)
              (make-hbs #f FREE-BLOCK USED-BLOCK))
(check-expect (merge-two-hbs FREE-BLOCK FREE-BLOCK)
              (make-hbs #t USED-BLOCK USED-BLOCK))
(check-expect (merge-two-hbs (make-hbs #f USED-BLOCK USED-BLOCK)
                             (make-hbs #f USED-BLOCK USED-BLOCK))
              (make-hbs #f (make-hbs #f USED-BLOCK USED-BLOCK)
                           (make-hbs #f USED-BLOCK USED-BLOCK)))
(check-expect (merge-two-hbs (make-hbs #t USED-BLOCK USED-BLOCK)
                             (make-hbs #t USED-BLOCK USED-BLOCK))
              (make-hbs #t
                        (make-hbs #f USED-BLOCK USED-BLOCK)
                        (make-hbs #f USED-BLOCK USED-BLOCK)))
(check-expect (merge-two-hbs (make-hbs #f USED-BLOCK FREE-BLOCK)
                             (make-hbs #f FREE-BLOCK USED-BLOCK))
              (make-hbs #f
                        (make-hbs #f USED-BLOCK FREE-BLOCK)
                        (make-hbs #f FREE-BLOCK USED-BLOCK)))
#;
(check-expect (merge-two-hbs _ _)
              _)
(define (merge-two-hbs _ _)
  #false) ;; TODO

;; take-n : Listof[X] Nat -> Listof[X]
;; produces a list of the first n elements of ls
(check-expect (take-n (list 1 2 3 4) 3)
              (list 1 2 3))
(check-expect (take-n (list 7 8 9 4) 2)
              (list 7 8))
(define (take-n ls n)
  '()) ;; TODO

;; drop-n : Listof[X] Nat -> Listof[X]
;; produces a list of all but the first n elements of ls
(check-expect (drop-n (list 1 2 3 4) 3) 
              (list 4))
(check-expect (drop-n _ _)
              _)
(define (drop-n ls n)
  '()) ;; TODO

;First figure out length of list 
;then from there generate from top down
; because you can make each level knowing what the bottom is. Need simpe pattern to gen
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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Example of generative recursion: merge sort

;; merge-sort : Listof[Num] -> Listof[Num]
;; Sorts lon in ascending order.
;; Ex: (merge-sort (list 5 3 2 6 1 7 4)) ==> (list 1 2 3 4 5 6 7)
(define (merge-sort lon)
  (if (empty? lon)
    empty
    (merge-neighbors-repeatedly (map list lon))))
;; Note: (map list (list 5 3 2 6 1 7 4))
;;   ==   (list (list 5) (list 3) (list 2) (list 6) (list 1) (list 7) (list 4))
;;   ==   (list '(5) '(3) '(2) '(6) '(1) '(7) '(4))
;;   ==> '((5) (3) (2) (6) (1) (7) (4))

;; merge-neighbors-repeatedly : NonEmptyListof[SortedListof[Num]] -> SortedListof[Num]
;; combines neighboring lists, repeatedly, maintaining sort order, until only one remains;
;; then return it.
;; Ex:
;; (merge-neighbors-repeatedly '((5) (3) (2) (6) (1) (7) (4))) ==> (list 1 2 3 4 5 6 7)
(define (merge-neighbors-repeatedly ls)
  (cond [(empty? (rest ls)) (first ls)]
        [(cons? (rest ls))
         (merge-neighbors-repeatedly
           (merge-neighbors-once ls))]))

;; merge-neighbors-once : Listof[SortedListof[Num]] -> Listof[SortedListof[Num]]
;; merges neighboring lists in ls. Note that every sub-list in ls is already sorted.
;; Ex:
;; (merge-neighbors-once '((5) (3) (2) (6) (1) (7) (4))) ==> (list '(3 5) '(2 6) '(1 7) '(4))
;; (merge-neighbors-once '((3 5) '(2 6) '(1 7) '(4)))    ==> (list '(2 3 5 6) '(1 4 7))
;; (merge-neighbors-once '((2 3 5 6) (1 4 7)))           ==> (list '(1 2 3 4 5 6 7))
(define (merge-neighbors-once ls)
  (cond
    [(or (empty? ls) (empty? (rest ls)))
     ls]
    [else
     (cons (merge-sorted-lists (first ls) (second ls))
           (merge-neighbors-once (rest (rest ls))))]))

;; merge-sorted-lists : SortedListof[Num] SortedListof[Num] -> SortedListof[Num]
;; merges ls1 and ls2, maintaining sorted order
;; Ex:
;; (merge-sorted-lists '() '(1 2 3)) ==> '(1 2 3)
;; (merge-sorted-lists '(4 5 6) '()) ==> '(4 5 6)
;; (merge-sorted-lists '(3 5 7) '(1 4)) ==> '(1 3 4 5 7)
(define (merge-sorted-lists ls1 ls2)
  (cond
    [(empty? ls1) ls2]
    [(empty? ls2) ls1]
    [else (if (<= (first ls1) (first ls2))
            (cons (first ls1) (merge-sorted-lists (rest ls1) ls2))
            (cons (first ls2) (merge-sorted-lists ls1 (rest ls2))))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; HW8 version: ;;;;
#;
(define (hw8-initialize-hbs lob)
  (local [(define numblocks (length lob))
          ; create-hbs : PosInt -> HBS
          ; Creates an HBS up to and including a top level w/given chunksize
          ; HBS is correct minimal form, but all upper bitmaps are empty
          ; (create-hbs 2 (list #t #t #f #t)) returns (list (list #f #f) (list #t #t #f #t))
          ; (create-hbs 2 (list #t #t #f #t #t #t #f #t)) returns
          ;               (list (list #f #f #f #f) (list #t #t #f #t #t #t #f #t))
          ; (create-hbs 4 (list #t #t #f #t #t #t #f #t)) returns
          ;               (list (list #f #f) (list #f #f #f #f) (list #t #t #f #t #t #t #f #t))
          (define (create-hbs chunksize)
            (cond [(= chunksize 1) (list lob)]
                  [else (cons (build-list (/ numblocks chunksize) negative?)
                              (create-hbs (/ chunksize 2)))]))]
    (normalize-hbs (create-hbs (/ numblocks 2)) 1)))

;;; Generative recursion:
;; Opposite of structural recursion.
;; Template:
#;
(define (gen-rec-temp x)
  (cond [(trivial-input? x)           ; <-- trivial-input? checks if x is the "simplest" kind of instance of the problem.
         (make-trivial-solution x)]   ;     make-trivial-solution means: just produce the base-case result.
        [else
         (... (combine-recursion-results
                (gen-rec-temp (make-a-subproblem x)) ; <-- this is what makes it "generative": make-a-subproblem
                ...)                                 ;     is an arbitrary function, not an accessor for some subpart of x
              ...)]))

;; Generative recursion introduces the requirement that we have to prove termination.