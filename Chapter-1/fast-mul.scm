; fast multiplication in O(lg n)


(define (halve x)

    (if (even? x)

        (/ x 2)

        (/ (+ x 1) 2)
    )
)

(define (double x)

    (* 2 x)
)


; recursive

(define (fast-mul x y)
    
    (if (= 0 y) 0
    
        (if (even? y)

            (double (fast-mul x (halve y)))

            (+ x (fast-mul x (- y 1)))
        )
    )
)


; iterative

(define (fast-mul2 a x y)

    (if (= y 0) a
    
        (if (even? y)
        
            (fast-mul2 a (double x) (halve y))

            (fast-mul2 (+ a x) x (- y 1))
        )
    )
)




