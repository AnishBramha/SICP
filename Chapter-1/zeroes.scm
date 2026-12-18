; find zeroes of an expression using the half-interval method

(define (search f neg-point pos-point)

    (let (

            (mid-point (/ (+ neg-point pos-point) 2.0))

            (epsilon 1e-4)
         )

        
        (define (close-enough? x y)

            (< (abs (- x y)) epsilon)
        )

        
        (if (close-enough? neg-point pos-point) mid-point

            (let (

                    (test-value (f mid-point))
                 )

                
                (cond

                    ((positive? test-value) (search f neg-point mid-point))

                    ((negative? test-value) (search f mid-point pos-point))

                    (else mid-point)
                )
            )
        )
    )
)


; prevent input of unsafe values

(define (half-interval-method f a b)

    (let (

            (fa (f a))
            (fb (f b))
         )
            
        (cond 

            ((and (negative? fa) (positive? fb)) (search f a b))

            ((and (negative? fb) (positive? fa)) (search f b a))

            (else

                (error "Function values do not have opposite signs" a b)
            )
        )
    )
)






