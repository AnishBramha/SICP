; fixed-point method to find zeroes of any differentiable function


(load "fixed-point.scm") ; for fixed-point function
(load "damping.scm") ; for average damping function

(define (deriv g)

    (let (
            (dx 1e-5)
         )

        (lambda (x) (/ (- (g (+ x dx)) (g x)) dx))
    )
)


(define (newton g)

    (lambda (x) (- x (/ (g x) ((deriv g) x))))
)


(define (newton-method g guess)

    (fixed-point (newton g) guess)
)



; generalise to any transform


(define (fixed-point-of-transform g transform guess)

    (fixed-point (transform g) guess)
)






