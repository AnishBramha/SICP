; benchmarking runtime in real-time


(load "divisor.scm") ; for smallest-divisor function

(define (prime? n)

    (and (> n 1) (= (smallest-divisor n) n))
)


(define (report-prime elapsed-time)

    (display " <---> ")

    (display elapsed-time)
)


(define (start-prime-test n start-time)

    (if (prime? n)

        (begin

            (newline)
            (display n)

            (report-prime (- (real-time-clock) start-time))
        )
    )
)


(define (timed-prime-test n)

    (start-prime-test n (real-time-clock))
)


(define (search-primes start end)

    (if (even? start)

        (search-primes (+ 1 start) end)

        (cond

            ((> start end)
               
                (newline)
                (display "DONE")
                (newline)
            )

            (else

                (timed-prime-test start)

                (search-primes (+ 2 start) end)
            )
        )
    )
)





