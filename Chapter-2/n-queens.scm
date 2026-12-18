; n-queens problem


(load "lists.scm")


(define (queens board-size)

    (define empty-board nil)

    (define (adjoin-position row col board)
    
        (cons (list row col) board)
    )

    (define (safe? positions)

        (let (
    
                (row1 (caar positions))
             )
            
            (define (safe rest-of-queens cols-apart)

                (or (null? rest-of-queens)

                    (let (

                            (row2 (caar rest-of-queens))
                         )

                        (and

                            (not (= row1 row2))

                            (not (= row1 (- row2 cols-apart)))

                            (not (= row1 (+ row2 cols-apart)))

                            (safe (cdr rest-of-queens) (+ cols-apart 1))
                        )
                    )
                )
            )

            (safe (cdr positions) 1)
        )
    )

    (define (queen-cols k)

        (if (= k 0) (list empty-board)

            (filter safe?

                (flatmap ; returns positions of the queens based on call depth

                    (lambda (rest-of-queens)

                        (map

                            (lambda (new-row)
            
                                (adjoin-position new-row k rest-of-queens)
                            
                            ) (enum 1 board-size)
                        )
                    
                    ) (queen-cols (- k 1))
                )
            )
        )
    )

    (queen-cols board-size)
)






