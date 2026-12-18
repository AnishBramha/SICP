; fixed point of a function


(define (fixed-point f first-guess)

    (let (
            (epsilon 1e-10)
         )
    
        (define (close-enough? v1 v2)
            
            (< (abs (- v1 v2)) epsilon)
        )

        (define (try? guess)
            
            (let (
    
                    (next (f guess))
                 )
                
                (if (close-enough? guess next) next

                    (begin

                        (newline)
                        (display guess)

                        (try? next)
                    )
                )
            )
        )

        (try? first-guess)
    )
)


(define (sq_root x)

    (fixed-point (lambda (y) (/ (+ y (/ x y)) 2.)) 1.)
)


(define (phi)

    (fixed-point (lambda (x) (+ 1. (/ 1. x))) 1.6)
)


