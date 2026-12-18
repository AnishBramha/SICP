; recursive version is trivial, so this is the iterative version



(define (fact1 x)

    (define (for x! i)
    
        (if (> i x)

            x!

            (for (* x! i) (+ i 1))
        )
    )

    (if (= x 0) 1 (for 1 1))
)



(define (fact2 x)

    (define (for x! i)

        (if (= i 0)
            
            x!

            (for (* x! i) (- i 1))
        )
    )

    (for 1 x)
)



