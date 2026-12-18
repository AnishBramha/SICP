; binary mobile - SICP Ex 2.29


(define (make-mobile left right)

    (list left right)
)

(define (make-branch len struct) ; struct - may be a number (weight) or another binary mobile

    (list len struct)
)

(define (left-branch mobile)

    (car mobile)
)

(define (right-branch mobile)

    (cadr mobile)
)

(define (branch-length branch)

    (car branch)
)

(define (branch-struct branch)

    (cadr branch)
)


(define (total-weight mobile)

    (if (not (pair? mobile)) mobile

        (+

            (total-weight (branch-struct (left-branch mobile)))

            (total-weight (branch-struct (right-branch mobile)))
        )
    )
)


(define (torque branch)

    (* (branch-length branch) (total-weight (branch-struct branch)))
)

(define (balanced? mobile)

    (if (not (pair? mobile)) #t

        (and 
            
            (= (torque (left-branch mobile)) (torque (right-branch mobile)))

            (balanced? (branch-struct (left-branch mobile)))

            (balanced? (branch-struct (right-branch mobile)))
        )
    )
)








