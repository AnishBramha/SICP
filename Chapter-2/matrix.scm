; some basic matrix and vector operations


(load "lists.scm")


(define (dot v w)

    (foldr + 0 (map * v w))
)


(define (Mx M x)

    (map (lambda (mi) (dot mi x)) M)
)


(define (T M)

    (nfoldr cons '() M)
)


(define (MN M N)

    (let

        (
            (cols (T N))
        )

        (map (lambda (row) (map (lambda (col) (dot row col)) cols)) M)
    )
)






