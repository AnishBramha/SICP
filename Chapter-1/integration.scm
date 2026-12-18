; numerical integration

(define (sigma f a b next)
    
    (if (> a b) 0

        (+ (f a) (sigma f (next a) b next))
    )
)

; midpoint method

(define (int f a b dx)

    (define (add-dx x)
    
        (+ x dx)
    )

    (* (sigma f (+ a (/ dx 2.0)) b add-dx) dx)
)


; simpson's rule - n must be even

(define (intt f a b n)

    (define h (/ (- b a) (* n 1.0)))

    (define (y k)

        (f (+ a (* k h)))
    )

    (define (inc x)

        (+ x 2)
    )

    (* (/ h 3) (+ (y 0)

            (* 4 (sigma y 1 (- n 1) inc))

            (* 2 (sigma y 1 (- n 1) inc))

            (y n))
    )
)







