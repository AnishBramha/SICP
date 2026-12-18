; ordered sets

(load "lists.scm")


(define (element? x set)

    (cond

        ((null? set) #f)

        ((= x (car set)) #t)

        ((< x (car set)) #f)

        (else

            (element? x (cdr set))
        )
    )
)


(define (adjoin x set)

    (cond

        ((null? set) (list x))

        ((= x (car set)) set)

        ((< x (car set)) (cons x set))

        (else

            (cons (car set) (adjoin x (cdr set)))
        )
    )
)


(define (intersection set1 set2)

    (if (or (null? set1) (null? set2)) nil

        (let (
                
                (x1 (car set1))

                (x2 (car set2))
             )

            (cond

                ((= x1 x2) (cons x1 (intersection (cdr set1) (cdr set2))))

                ((< x1 x2) (intersection (cdr set1) set2))

                (else

                    (intersection set1 (cdr set2))
                )
            )
        )
    )
)


(define (union set1 set2)

    (cond

        ((null? set1) set2)

        ((null? set2) set1)

        (else

            (let (

                    (x1 (car set1))

                    (x2 (car set2))
                 )

                (cond

                    ((< x1 x2) (cons x1 (union (cdr set1) set2)))

                    ((> x1 x2) (cons x2 (union set1 (cdr set2))))

                    (else

                        (cons x1 (union (cdr set1) (cdr set2)))
                    )
                )
            )
        )
    )
)









