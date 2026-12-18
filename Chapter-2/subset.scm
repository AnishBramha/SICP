; compute the power set of a given input set
; null set (phi) := '()


(define (power-set s)

    (if (null? s) (list '())

        (let

            (
                (curr (car s))
                (rest (power-set (cdr s)))
            )

            (append rest
                
                (map

                    (lambda (subset)

                        (cons curr subset)

                    ) rest
                )
            )
        )
    )
)




