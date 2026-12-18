; fermat's probabilistic primality test - O(lg n)


(define (square x)

    (* x x)
)

; a^n (mod k) = a^n % k

(define (% a n k)

    (cond

        ((= n 0) 1)

        ((even? n)
            
            (remainder (square (% a (/ n 2) k)) k)
        )

        (else
            
            (remainder (* a (% a (- n 1) k)) k)
        )
    )
)


(define (fermat-test? n)

    (define (is-good? a)

        (= (% a n n) a)
    )

    (is-good? (+ 1 (random (- n 1))))
)


(define (prime? n times)

    (cond
    
        ((= times 0) #t)

        ((fermat-test? n) (prime? n (- times 1)))

        (else #f)
    )
)


; miller-rabin test - cannot be fooled by the Carmichael numbers


(define (safe-remainder x k)
    
    (if

        (and

            (not (or (= x 1) (= x (- k 1))))

            (= (remainder (* x x) k))

        ) 0

        (remainder (* x x) k)
    )
)


(define (%% a n k)

    (cond

        ((= n 0) 1)

        ((even? n)
            
            (safe-remainder (%% a (/ n 2) k) k)
        )

        (else
            
            (remainder (* a (%% a (- n 1) k)) k)
        )
    )
)


(define (miller-rabin-test? n)

    (define (is-good? a)

        (= (%% a (- n 1) n) 1)
    )

    (is-good? (+ 1 (random (- n 1))))
)


(define (miller-rabin-prime? n times)

    (cond

        ((= times 0) #t)

        ((miller-rabin-test? n) (miller-rabin-prime? n (- times 1)))

        (else #f)
    )
)







