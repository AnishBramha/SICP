; custom implementation for pairs


(define (_cons x y)

    (define (dispatch m)

        (cond

            ((= m 0) x)
            ((= m 1) y)

            (else

                (error "Argument neither 0 nor 1 -- CONS" m)
            )
        )
    )

    dispatch
)


(define (_car z) (z 0))
(define (_cdr z) (z 1))





