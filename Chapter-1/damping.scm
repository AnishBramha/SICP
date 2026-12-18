; average damping to find square root


(load "fixed-point.scm") ; for the fixed-point function


(define (avg-damp f)

    (let (
    
            (average (lambda (x y) (/ (+ x y) 2.)))
         )

        (lambda (x) (average x (f x)))
    )
)


(define (sq_rt x)

    (fixed-point (avg-damp (lambda (y) (/ x y)) 1.))
)


(define (cbrt x)

    (fixed-point (avg-damp (lambda (y) (/ x (* y y)))) 1.)
)




