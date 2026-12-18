; find smallest divisors iteratively


(define (divides? k n)

    (= (remainder n k) 0)
)

(define (square x)

    (* x x)
)

(define (next n)

    (if

        ((= n 2) 3)

        (+ n 2)
    )
)


(define (divisors n test-divisor)

    (cond

        ((> (square test-divisor) n) n)

        ((divides? test-divisor n) test-divisor)

        (else

            (divisors n (next test-divisor))
        )
    )
)


(define (smallest-divisor n)

    (divisors n 2)
)








