; sum - recursive

(define (sigma f a b next)
    
    (if (> a b) 0

        (+ (f a) (sigma f (next a) b next))
    )
)

; sum - iterative

(define (sum f a b next)

    (define (iter a acc)

        (if (> a b) acc

            (iter (next a) (+ acc (f a)))
        )
    )

    (iter a 0)
)


; product - recursive

(define (ppi f a b next)

    (if (> a b) 0

        (* (f a) (ppi f (next a) b next))
    )
)

; product - iterative

(define (prod f a b next)

    (define (iter a acc)

        (if (> a b) acc

            (iter (next a) (* acc (f a)))
        )
    )

    (iter a 1)
)


; accumulator - recursive

(define (accumulate combiner null-value f a b next)

    (if (> a b) null-value
        
        (combiner (f a) (accumulate combiner null-value f (next a) b next))
    )
)

; accumulate - iterative

(define (accumulator combiner null-value f a b next)

    (define (iter a acc)

        (if (> a b) acc

            (iter (next a) (combiner acc (f a)))
        )
    )

    (iter a null-value)
)


; filter - recursive

(define (filtered-accumulate combiner null-value f a b next filter?)

    (if (> a b) null-value

        (combiner

            (if (filter? a) (f a) null-value)

            (filtered-accumulate combiner null-value f (next a) b next filter?)
        )
    )
)


; filter - iterative

(define (filtered-accumulator combiner null-value f a b next filter?)

    (define (iter a acc)

        (if (> a b) acc

            (iter (next a)

                (combiner acc

                    (if (filter? a) (f a) null-value)
                )
            )
        )
    )

    (iter a null-value)
)





