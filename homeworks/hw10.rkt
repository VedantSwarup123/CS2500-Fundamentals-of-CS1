;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname |HM10 final|) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))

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
  (list (list #f    #t)
        (list #t #f #f #f)))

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
                       (expt 2 (- (depth hbs) 1))) ;; TODO use hbs-block-count to give the number of blocks in hbs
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
(check-expect (find-chunk HBS-1 1) (make-hbs-chunk 1 0))
(check-expect (find-chunk HBS-2 2) (make-hbs-chunk 2 2))
(check-expect (find-chunk HBS-3 2) (make-hbs-chunk 6 2))
(check-expect (find-chunk FREE-BLOCK 1) (make-hbs-chunk 0 1))
(check-expect (find-chunk FREE-BLOCK 2) #false)
(check-expect (find-chunk HBS-2 4) #false)
(define (find-hbs-chunk hbs size)
  (...
   (cond [(boolean? hbs) #f]
         [(hbs? hbs)
          (local [(define L-result (find-hbs-chunk (hbs-left hbs) size))]
            (if (hbs-chunk? L-result)
              L-result
              (local [(define R-result (find-hbs-chunk (hbs-right hbs) size))]
                (if (hbs-chunk? R-result)
                  (+ R-result
                     num-of-blocks-in-left-subtree) ;; TODO replace with code to calculate # of blocks in L subtree
                  ; ...look at (hbs-bit hbs) to see if the whole tree is free:
                  (if (and (hbs-bit hbs)
                           (>= (hbs-block-count hbs)) size))
                    (make-hbs-chunk 0 size)
                    #false)
          
          (if (and (hbs-bit hbs) (= (- (depth hbs) 1) size)) (make-hbs-chunk  (find-adress hbs) size)
              (find-hbs-chunk (hbs-left hbs) size)  ; an hbs-chunk of size size, if there is one in the left subtree; #f otherwise
              (find-hbs-chunk (hbs-right hbs) size) ; an hbs-chunk of size size, if there is one in the right subtree; #f otherwise
            )]))))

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
(find-hbs-chunk HBS-CHUNK2-FAIL 2) ; ==> #f

;; hbs-block-count : HBS -> Nat
;; produces the number of blocks in hbs
;; TODO write check-expects
(define (hbs-block-count hbs)
  0) ;; TODO write body; refer to line 170

#|
Design the function initialize-hbs that consumes a single bitmap of the free
blocks on a drive, and produces the corresponding HBS, set up according to the
representation described earlier in this document. So, the signature for this
should be:
|#
;; initialize-hbs : [List-of Boolean] -> HBS

;;; Exercise 2 Allocation Function ;;;
