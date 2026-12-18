; return a list of elements of tail of list with same odd-even parity as its head


(define (same-parity x . xs)

    (define remx (remainder x 2))

    (define (iter ys new)

        (if (null? ys) new

            (if (= remx (remainder (car ys) 2))
            
                (iter (cdr ys) (append new (list (car ys))))

                (iter (cdr ys) new)
            )
        )
    )
    
    (if (null? xs) '()

        (append (list x) (iter xs '()))
    )
)




