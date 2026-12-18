; calculate pi using madhava series


(define (pi-sum a b)

    (if (> a b) 0
        
        (+ (/ 1.0 (* a (+ a 2))) (pi-sum (+ a 4) b))
    )
)

(define (pi limit)

    (* 8.0 (pi-sum 1 limit))
)



