; direct implementation

(load "lists.scm")
(load "trees.scm")

(define square

    (lambda (x) (* x x))
)

(define (square-tree xs)

    (cond

        ((null? xs) '())

        ((not (pair? xs)) (square xs))

        (else

            (cons (square-tree (car xs)) (square-tree (cdr xs)))
        )
    )
)


; higher-order implementation

(define (square-tree-hof xs)
    
    (map

        (lambda (sub-tree)

            (if (pair? sub-tree)
                
                (square-tree-hof sub-tree)

                (square sub-tree)
            )
        ) xs
    )
)


; functional implementations

(define (sum-odd-squares tree)

    (foldr + 0 (map square (filter odd? (tree-enum tree))))
)








