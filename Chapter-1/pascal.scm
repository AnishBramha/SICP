; recursively generate pascal's triangle


(define (pascal row col)

    (cond
    
        ((or (= row 1) (= col 1) (= row col)) 1)

        (else

            (+ (pascal (- row 1) (- col 1)) (pascal (- row 1) col))
        )
    )
)


(define (print-pascal n)


    (define (print-row i)
    
        (define (print-col j)

            (display (pascal i j))
            (display "\t")

            (if (= j i)

                (newline)

                (print-col (+ j 1))
            )
        )

        (print-col 1)
    )


    (define (for i)

        (print-row i)

        (if (= n i)

            (newline)

            (for (+ i 1))
        )
    )


    (newline)
    (for 1)
)




