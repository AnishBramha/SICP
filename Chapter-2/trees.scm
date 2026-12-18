; count leaves in a tree


(load "lists.scm")


(define (count-leaves xs)

    (cond

        ((null? xs) 0)
        
        ((not (pair? xs)) 1)

        (else
        
            (+ (count-leaves (car xs)) (count-leaves (cdr xs)))
        )
    )
)


; list of leaves of tree

(define (fringe xs)

    (cond

        ((null? xs) xs)

        ((not (pair? xs)) (list xs))

        (else

            (append (fringe (car xs)) (fringe (cdr xs)))
        )
    )
)

; alternate implementation

(define (fringe2 xs)

    (cond

        ((null? xs) xs)

        ((pair? (car xs)) (append (fringe (car xs)) (fringe (cdr xs))))

        (else

            (cons (car xs) (fringe (cdr xs)))
        )
    )
)


; tree maps

(define (tree-map f xs)

    (cond

        ((null? xs) '())

        ((pair? xs) (cons (tree-map f (car xs)) (tree-map f (cdr xs))))

        (else
        
            (f xs)
        )
    )
)


; enumerate all the leaves

(define (tree-enum xs)

    (cond

        ((null? xs) '())

        ((not (pair? xs)) (list xs))

        (else

            (append (tree-enum (car xs)) (tree-enum (cdr xs)))
        )
    )
)


; count leaves of a tree using foldr

(define (count-leaves-folded xs)

    (foldr + 0 (map (lambda (x) 1) (tree-enum xs)))
)
















