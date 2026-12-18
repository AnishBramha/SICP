; interval arithmetic


(define (make-interval a b)

    (cons (min a b) (max a b))
)

(define (upper-bound i)

    (cdr i)
)

(define (lower-bound i)

    (car i)
)

(define (add-interval i j)

    (make-interval (+ (lower-bound i) (lower-bound j)) (+ (upper-bound i) (upper-bound j)))
)

(define (sub-interval i j)

    (make-interval (- (upper-bound x) (lower-bound y)) (- (upper-bound y) (lower-bound x)))
)

(define (mul-interval i j)

    (let (

            (l1 (lower-bound i))
            (l2 (lower-bound j))
            (u1 (upper-bound i))
            (u2 (upper-bound j))

            (p1 (* l1 l2))
            (p2 (* l1 u2))
            (p3 (* u1 l1))
            (p4 (* u1 u2))
         )
        
        (max p1 p2 p3 p4)
    )
)


(define (prod-interval i j)

    (let (

            (l1 (lower-bound i))
            (l2 (lower-bound j))
            (u1 (upper-bound i))
            (u2 (upper-bound j))
         )

        (cond

            ((> l1 0)

                (cond

                    ((> l2 0) (make-interval (* l1 l2) (* u1 u2)))

                    ((> u2 0) (make-interval (* u1 l2) (* u1 u2)))

                    (else

                        (make-interval (* u1 l2) (* u1 u2))
                    )
                )
            )

            ((> u1 0)

                (cond

                    ((> l2 0) (make-interval (* l1 u2) (* u1 u2)))

                    ((< u2 0) (make-interval (* u1 l2) (* l1 l2)))

                    (else
                        
                        (make-interval (min (* l1 u2) (* l2 u1)) (max (* l1 l2) (* u1 u2)))
                    )
                )
            )

            (else

                (cond

                    ((> l2 0) make-interval (* l1 u2) (* u1 l2))

                    ((< u2 0) make-interval (* u1 u2) (* l1 l2))

                    (else
                    
                        (make-interval (* l1 u2) (* l1 l2))
                    )
                )
            )
        )
    )
)


(define (div-interval i j)

    (if (or (= (lower-bound j) 0) (= (upper-bound i) 0))
        
        (error "CANNOT DIVIDE BY ZERO -- DIV-INTERVAL")

        (mul-interval i (make-interval (/ 1. (upper-bound j)) (/ 1. (lower-bound j))))
    )
)





