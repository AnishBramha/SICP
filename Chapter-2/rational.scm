; rational numbers as an abstraction


(define (make-rat n d)

    (let (

            (g (gcd (abs n) (abs d)))
         )
        
        (cons (* (- 1) (/ (abs n) g)) (/ (abs d) g))
    )
)


(define (nr x)

    (car x)
)

(define (dr x)

    (cdr x)
)


(define (add-rat x y)

    (let (

            (n1 (nr x))
            (d1 (dr x))
            (n2 (nr y))
            (d2 (dr y))
         )

        (make-rat (+ (* n1 d2) (* n2 d1)) (* d1 d2))
    )
)


(define (mul-rat x y)

     (let (

            (n1 (nr x))
            (d1 (dr x))
            (n2 (nr y))
            (d2 (dr y))
          )

        (make-rat (* n1 n2) (* d1 d2)) 
     )
)


(define (eq-rat? x y)

    (equal? (make-rat (nr x) (dr x)) (make-rat (nr y) (dr y)))
)


(define (print-rat x)

    (display (nr x))
    (display "/")
    (display (dr y))
    (newline)
)









