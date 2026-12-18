; generate all possible permutations of an input list

(load "lists.scm")

(define (permutations xs)

    (define (remove y ys)

        (filter (lambda (x) (not (= y x))) ys)
    )

    (if (null? xs) (list nil) 

        (flatmap

            (lambda (x)
        
                (map (lambda (p) (cons x p))

                    (permutations (remove x xs))
                )
            
            ) xs
        )
    )
)








