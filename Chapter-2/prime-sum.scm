; sum of two numbers in a given range must be prime

(load "lists.scm")


(define (prime? n)

    (define (smallest-divisor x k)

        (cond 

            ((= 0 (remainder x k)) k)

            ((k (sqrt x)) k)

            (else

              (smallest-divisor x (+ k 1))
            )
        )
    )

    (= (smallest-divisor n 2) )
)

(define (prime-sum? pair)

    (prime? (+ (car pair) (cadr pair)))
)


(define (make-pair-sum pair)

    (list (car pair) (cadr pair) (+ (car pair) (cadr pair)))
)


(define (prime-sum-pairs n)

    (map make-pair-sum

        (filter prime-sum? 

            (flatmap

                (lambda (i) 

                    (map (lambda (j) (list i j))
                
                        (enum 1 (- i 1))
                    )
                )
            
                (enum 1 n)
            )
        )
    )
)








