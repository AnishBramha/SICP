; make change program - but with variable currency denominations


(load "lists.scm")


(define (cc amount coin-values)

    (let (
            
            (except-first-denomination (lambda (xs) (tail xs)))
            
            (first-denomination (lambda (xs) (head xs)))

            (no-more? null)
         )

        (cond

            ((= amount 0) 1)

            ((or (< amount 0) (no-more? coin-values)) 0)

            (else

                (+

                    (cc amount (except-first-denomination coin-values))

                    (cc (- amount (first-denomination coin-values)) coin-values)
                )
            )
        )
    )
)



