; nth root of a number

(load "damping.scm") ; for average damping function
(load "fixed-point.scm") ; for fixed-point function

(define (compose f g)

    (lambda (x) (f (g x)))
)

(define (repeated f n)

    (if (= n 1) f
        
        (compose f (repeated f (- n 1)))
    )
)


(define (pow x n)

    (if (= n 0) 1

        (* x (pow x (- n 1)))
    )
)


(define (nroot x n)

    (fixed-point 

        ((repeated avg-damp (floor (/ (log n) (log 2))))

        (lambda (y) (/ x (pow y (- n 1)))))

        1.
    )
)





