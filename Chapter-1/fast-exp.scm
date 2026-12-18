; fast exponentiation algorithm


; recursive - O(lg n)

(define (exp1 x n)

    (define (is-even? k)
    
        (= (remainder k 2) 0)
    )

    (define (square k)
    
        (* k k)
    )

    (if (= n 0) 1

        (if (is-even? n)
        
            (square (exp1 x (/ n 2)))

            (* x (exp1 x (- n 1)))
        )
    )
)


; iterative - O(lg n)

(define (exp2 a b n)

    (define (square x)

        (* x x)
    )

    (if (= n 0) a

        (if (even? n)

            (exp2 a (square b) (/ n 2))

            (exp2 (* a b) b (- n 1))
        )
    )
)



