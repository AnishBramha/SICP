; sets optimised by representation using binary trees

(load "binary-trees.scm")


(define (element? x set)

    (cond

        ((null? set) #f)

        ((= x (entry set)) #t)

        ((< x (entry set)) (element? x (left-branch set)))

        (else

            (element? x (right-branch set))
        )
    )
)


(define (adjoin x set)

    (cond

        ((null? set) (make-tree x nil nil))

        ((= x (entry set)) set)

        ((< x (entry set))

            (make-tree (entry set) (adjoin x (left-branch set)) (right-branch set))
        )

        (else
        
            (make-tree (entry set) (left-branch set) (adjoin x (right-branch set)))
        )
    )
)


(define (intersection-helper set1 set2)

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


(define (intersection set1 set2)

    (list->tree (intersection-helper (tree->list set1) (tree->list set2)))
)


(define (union-helper set1 set2)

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


(define (union set1 set2)

    (list->tree (union-helper (tree->list set1) (tree->list set2)))
)













