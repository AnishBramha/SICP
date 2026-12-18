; information stores as a binary tree of key-value pairs, ordered by key


(load "binary-trees.scm")


(define (lookup search-key dict)

    (if (null? dict) #f

        (let* (

                (key car)

                (val (entry dict))

                (val-key (key val))
             )

            (cond

                ((< search-key val-key) (lookup search-key (left-branch dict)))

                ((> search-key val-key) (lookup search-key (right-branch dict)))

                (else val)
            )
        )
    )
)






