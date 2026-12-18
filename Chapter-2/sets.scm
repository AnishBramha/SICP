; sets

(load "lists.scm")

(define (element? x set)

    (cond

        ((null? set) #f)

        ((equal? x (car set)) #t)

        (else

            (element? x (cdr set))
        )
    )
)


(define (adjoin x set)

    (if (element? x set) set

        (cons x set)
    )
)


(define (intersection set1 set2)

    (cond

        ((or (null? set1) (null? set2)) nil)

        ((element? (car set1) set2)

            (cons (car set1) (intersection (cdr set1) set2))
        )

        (else

            (intersection (cdr set1) set2)
        )
    )
)


; (define (union s1 s2)
; 
;     (define (iter set1 set2 acc)
; 
;         (cond
;     
;             ((null? set1)
; 
;                 (if (null? set2) acc
; 
;                     (iter set1 (cdr set2) (adjoin (car set2) acc))
;                 )
;             )
; 
;             ((null? set2) (iter (cdr set1) set2 (adjoin (car set1) acc)))
; 
;             (else
; 
;                 (iter (cdr set1) (cdr set2) (adjoin (car set1) (adjoin (car set2) acc)))
;             )
;         )
;     )
; 
;     (iter s1 s2 nil)
; )


(define (union set1 set2)

    (foldr adjoin set2 set1)
)


; for multisets:

; (define adjoin cons)

; (define union append)










