; huffman trees implementation


(load "lists.scm")


(define (make-leaf symbol weight)

    (list 'leaf symbol weight)
)


(define (leaf? object)

    (eq? (car object) 'leaf)
)


(define symbol-leaf cadr)
(define weight-leaf caddr)


(define left-branch car)
(define right-branch cadr)


(define (symbols tree)

    (if (leaf? tree)

        (list (symbol-leaf tree))

        (caddr tree)
    )
 )


(define (weight tree)

    (if (leaf? tree)

        (weight-leaf tree)

        (cadddr tree)
    )
)


(define (make-code-tree left right)

    (list

        left

        right

        (append (symbols left) (symbols right)) (+ (weight left) (weight right))
    )
)


(define (choose-branch bit branch)

    (cond

        ((= bit 0) (left-branch branch))

        ((= bit 1) (right-branch branch))

        (else

            (error "bad bit -- CHOOSE BRANCH")
        )
    )
)


(define (decode bits tree)

    (define (decode-helper bits current-branch)

        (if (null? bits) nil

            (let (

                    (next-branch (choose-branch (car bits) current-branch))
                 )
    
                (if (leaf? next-branch)

                    (cons (symbol-leaf next-branch) (decode-helper (cdr bits) tree))

                    (decode-helper (cdr bits) next-branch)
                )
            )
        )
    )

    (decode-helper bits tree) 
)


(define (adjoin x set)

    (cond

        ((null? set) (list x))

        ((< (weight x) (weight (car set))) (cons x set))

        (else ; no need to check for equality, because any element being added to a Huffman symbol set is never in it

            (cons (car set) (adjoin x (cdr set)))
        )
    )
)


(define (make-leaf-set pairs)

    (if (null? pairs) nil

        (let (
    
                (pair (car pairs))
             )

            (adjoin

                (make-leaf

                    (car pair) ; symbol

                    (cadr pair) ; frequency
                )

                (make-leaf-set (cdr pairs))
            )
        ) 
    )
)


(define (encode-symbol symbol tree)

    (cond

        ((leaf? tree) nil)

        ((memq symbol (symbols (left-branch tree)))

            (cons 0 (encode-symbol symbol (left-branch tree)))
        )

        ((memq symbol (symbols (right-branch tree)))

            (cons 1 (encode-symbol symbol (right-branch tree)))
        )

        (else
    
            (error "bad symbol -- ENCODE-SYMBOL" symbol)
        )
    )
)


(define (encode message tree)

    (if (null? message) nil

        (append

            (encode-symbol (car message) tree)

            (encode (cdr message) tree)
        )
    )
)


(define (successive-merge leaves-set)

    (cond

        ((null? (cdr leaves-set)) (car leaves-set))

        (successive-merge

            (adjoin 

                (make-code-tree (car leaves-set) (cadr leaves-set)) 

                (cddr leaves-set)
            )
        )
    )
)


(define (generate-huffman-tree pairs) ; (symbol, frequency) pairs - unique

    (successive-merge (make-leaf-set pairs))
)








