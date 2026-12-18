; binary trees

(load "lists.scm")


(define entry car)
(define left-branch cadr)
(define right-branch caddr)


(define (make-tree entry left right)

    (list entry left right)
)


(define (list->tree elements)

    (define (partial-tree elts n)

        (if (= n 0) (cons nil elts)

            (let* (

                    (left-size (quotient (- n 1) 2))

                    (left-result (partial-tree elts left-size))

                    (left-tree (car left-result))

                    (non-left-elts (cdr left-result))

                    (right-size (- n (+ left-size 1)))

                    (this-entry (car non-left-elts))

                    (right-result (partial-tree (cdr non-left-elts) right-size))

                    (right-tree (car right-result))

                    (remaining-elts (cdr right-result))
                 )

                (cons (make-tree this-entry left-tree right-tree) remaining-elts)
            )
        )
    )

    (car (partial-tree elements (length elements)))
)


; (define (tree->list tree)
; 
;     (if (null? tree) nil
; 
;         (append
; 
;             (tree->list (left-branch tree))
; 
;             (cons (entry tree) (tree->list (right-branch tree)))
;         )
;     )
; )


(define (tree->list tree)

    (define (copy-to-list tree acc)

        (if (null? tree) acc

            (copy-to-list

                (left-branch tree)

                (cons (entry tree) (copy-to-list (right-branch tree) acc))
            )
        )
    )

    (copy-to-list tree nil)
)













