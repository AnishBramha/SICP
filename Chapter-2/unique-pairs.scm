; generate unique pairs of sequences within a given range


(load "lists.scm")


(define (unique-pairs n)

    (flatmap
        
        (lambda (i)

            (map
            
                (lambda (j) (list i j))
            
                (enum 1 (- i 1))

            )

        ) (enum 1 n)
    )
)



(define (unique-triples-sum n s)

    (filter

        (lambda (xs)

            (= (+ (car xs) (cadr xs) (caddr xs)) s)
        )

        (flatmap

            (lambda (i)

                (flatmap

                    (lambda (j)

                        (map
        
                            (lambda (k)

                                (list i j k)

                            ) (enum 1 (- j 1))
                        )

                    ) (enum 1 (- i 1))
                )

            ) (enum 1 n)
        )
    )
)









