; input: 3 numbers
; output: sum of squares of the larger two

(define (square x)
        
        (* x x)
)


(define (<= x y) (

        (not (> x y))
    )
)


(define (fun x y z) (

        cond

           ((and (<= x y) (<= x z)) (+ (square y) (square z)))

           ((and (<= y x) (<= y z)) (+ (square x) (square z))) 

           (else (+ (square x) (square y))) 
    )
)


(display (fun 3 4 5))
(newline)

(display (fun 3 3 5))
(newline)

(display (fun 3 3 3))
(newline)



