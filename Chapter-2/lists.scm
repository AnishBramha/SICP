; list operations:
; ----------------
; !! : index
; <- : reverse
; deep-reverse : reverse all inner/sub-lists
; ++ : concat/append
; last : final element
; head : first element
; init : list of all elements except the last
; tail : list of all elements except the head
; foldr, foldl : accumulators
; map, filter : list manipulators
; enum : generate list between bounds
; *length : length of a list
; for-each loop
; flatmap : map on a list, fold the list and flatten it out
; memq? : check if an element exists and returns a sublist
; equal : check if two lists are equal


; nil - empty list

(define nil '())


; !! - defined primitively as list-ref
; index operator analogue

(define (!! xs n)

    (if (= n 0) (car xs)

        (if (null? xs) '()
          
            (!! (cdr xs) (- n 1))
        )
    )
)


; <-> - primitively defined

; recursive

(define (<-> xs)

    (if (null? xs) 0

        (+ 1 (<-> (cdr xs)))
    )
)

; iterative

(define (<--> xs)

    (define (iter ys n)

        (if (null? ys) n
            
            (iter (cdr ys) (+ n 1))
        )
    )

    (iter xs 0)
)


; ++ - primitively defined as append

(define (++ xs ys)

    (if (null? xs) ys

        (cons (car xs) (++ (cdr xs) ys))
    )
)


; last element in a list

(define (last xs)

    (if (null? xs) xs

        (if (null? (cdr xs)) (car xs)
            
            (last (cdr xs))
        )
    )
)

; primitively defined as reverse

; recursive - pure dotted lists

(define (<-. xs)

    (if (null? xs) '()

        (cons (<-- (cdr xs)) (car xs))
    )
)

; iterative

(define (<- xs)

    (define (iter old new)

        (if (null? old) new

            (iter (cdr old) (cons (car old) new))
        )
    )

    (iter xs '())
)

; deep-reverse - reverses all sub elements also

; recursive

(define (deep-reverse xs)

    (if (not (pair? xs)) xs

        (map deep-reverse (reverse xs))
    )
)


; iterative
; ?????????

; head - first element of list

(define (head xs)

    (if (null? xs) '()

        (car xs)
    )
)

; tail - everything except the head

(define (tail xs)

    (if (null? xs) '()

        (cdr xs)
    )
)

; init - everything except the last

(define (init xs)

    (cond
    
        ((null? xs) '())

        ((null? (cdr xs)) '())

        (else

            (cons (car xs) (init (cdr xs)))
        )
    )
)


; map - not the data structure
; primitively defined as map

(define (&map f xs)

    (if (null? xs) '()

        (cons (f (car xs)) (&map f (cdr xs)))
    )
)


; for each loop
; primitively defined as for-each

(define (for_each f xs)

    (if (null? xs) #f

        (begin

            (f (car xs))

            (for_each f (cdr xs))
        )
    )
)



; filter

(define (filter pred xs)

    (cond

        ((null? xs) '())

        ((pred (car xs)) (cons (car xs) (filter pred (cdr xs))))

        (else

            (filter pred (cdr xs))
        )
    )
)


; fold-right

(define (foldr f def xs)

    (if (null? xs) def

        (f (car xs) (foldr f def (cdr xs)))
    )
)


; fold-left

(define (foldl f def xs)

    (define (iter result rest)

        (if (null? rest) result
            
            (iter (f result (car rest)) (cdr rest))
        )
    )

    (iter def xs)
)


; enumerate between range

(define (enum lo hi)

    (if (> lo hi) '()

        (cons lo (enum (+ lo 1) hi))
    )
)


; basic implementations in accumulator terms

(define (*map f xs)

    (foldr (lambda (x acc) (cons (f x) acc)) () xs)
)


(define (*append xs ys)

    (if ((null? xs) ys)

        (foldr cons ys xs)
    )
)


(define (*length xs)

    (foldr (lambda (x acc) (+ 1 acc)) 0 xs)
)


; foldr for list of lists, list of foldrs applied to each list

(define (nfoldr f def xss)

    (if (null? (car xss)) '()

        (cons (foldr f def (map car xss)) (nfoldr f def (map cdr xss)))
    )
)


; reverse - in terms of folds

(define (reverse-r xs)

    (foldr (lambda (x acc) (append acc (list x))) '() xs)
)

(define (reverse-l xs)

    (foldl (lambda (acc x) (cons x acc)) '() xs)
)


; automate the process of prefix summation

(define (flatmap f xs)

    (foldr append nil (map f xs))
)


; check if a member exists in a list and returns a sublist

(define (memq? x xs)

    (cond

        ((null? xs) #f)

        ((eq? xs (car xs)) xs)

        (else
        
            (memq? x (cdr xs))
        )
    )
)


; check if two lists are equal

(define (equal xs ys)

    (cond

        ((null? xs) (null? ys))

        ((not (pair? xs)) (eq? xs ys))

        (else

            (and
    
                (pair? ys)

                (equal (car xs) (car ys))

                (equal (cdr xs) (cdr ys))
            )
        )
    )
)














