; symbolic (quoted) differentiation

(load "lists.scm")


(define (=number? expr num)

    (and (number? expr) (= expr num))
)


(define (variable? e)

    (symbol? e)
)


(define (same-variable? e1 e2)

    (and

        (variable? e1)

        (variable? e2)

        (eq? e1 e2)
    )
)


; infix without brackets
(define (has op expr)

    (and (pair? expr) (memq op expr))
)


; infix without brackets
(define (unwrap expr)

    (if (and (pair? expr) (null? (cdr expr)))

        (car expr)

        expr
    )
)


; infix without brackets
(define (before op expr)

    (define (iter expr)

        (if (eq? op (car expr)) nil

            (cons (car expr) (iter (cdr expr)))
        )
    )

    (unwrap (iter expr))
)


; infix without brackets
(define (after op expr)

    (unwrap (cdr (memq op expr)))
)


(define (sum? e)

    (and (pair? e) (eq? (car e) '+))
)


; infix
(define (sum-ix? e)

    (and (pair? e) (eq? (cadr e) '+))
)


; infix without brackets
(define (sum-ix-b? e)

    (has '+ e)
)


(define addend cadr)

(define (augend expr)

    (foldr make-sum 0 (cddr expr))
)


; infix
(define addend-ix car)
(define augend-ix caddr)

; infix without brackets
(define (addend-ix-b expr)

    (before '+ expr)
)

; infix without brackets
(define (augend-ix-b expr)

    (after '+ expr)
)


(define (make-sum e1 e2)

    (cond

        ((=number? e1 0) e2)

        ((=number? e2 0) e1)

        ((and (number? e1) (number? e2)) (+ e1 e2))

        (else

            (list '+ e1 e2)
        )
    )
)


; infix
(define (make-sum-ix e1 e2)

    (cond

        ((=number? e1 0) e2)

        ((=number? e2 0) e1)

        ((and (number? e1) (number? e2)) (+ e1 e2))

        (else

            (list e1 '+ e2)
        )
    )
)



(define (product? e)

    (and (pair? e) (eq? (car e) '*))
)


; infix
(define (product-ix? e)

    (and (pair? e) (eq? (cadr e) '*))
)


; infix without brackets
(define (product-ix-b? e)

    (and (not (sum-ix-b? e)) (has '* e))
)


(define multiplier cadr)

(define (multiplicand expr)

    (foldr make-product 1 (cddr expr))
)


; infix
(define multiplier-ix car)
(define multiplicand-ix caddr)


; infix without brackets
(define (multiplier-ix-b expr)

    (before '* expr)
)


; infix without brackets
(define (multiplicand-ix-b expr)

    (after '* expr)
)


(define (make-product e1 e2)

    (cond

        ((or (=number? e1 0) (=number? e2 0)) 0)

        ((=number? e1 1) e2)

        ((=number? e2 1) e1)

        ((and (number? e1) (number? e2)) (* e1 e2))

        (else

            (list '* e1 e2)
        )
    )
)


; infix
(define (make-product-ix e1 e2)

    (cond

        ((or (=number? e1 0) (=number? e2 0)) 0)

        ((=number? e1 1) e2)

        ((=number? e2 1) e1)

        ((and (number? e1) (number? e2)) (* e1 e2))

        (else

            (list e1 '* e2)
        )
    )
)


(define (exponentation? e)

    (and (pair? e) (eq? (car e) '**))
)


(define base cadr)
(define exponent caddr)


(define (make-exponentiation b e)

    (cond

        ((or (=number? e 0) (=number? b 1)) 1)

        ((=number? e 1) b)

        (else

            (list '** b e)
        )
    )
)


(define (derivative expr var)

    (cond

        ((number? expr) 0)

        ((variable? expr)

            (if (same-variable? expr var) 1 0)
        )

        ((sum? expr)

            (make-sum (derivative (addend expr) var) (derivative (augend expr) var))
        )

        ((product? expr)

            (make-sum

                (make-product (multiplier expr) (derivative (multiplicand expr) var))

                (make-product (derivative (multiplier expr) var) (multiplicand expr))
            )
        )

        ((exponentation? expr)
       
            (make-product

                (make-product

                    (exponent expr)

                    (make-exponentiation

                        (base expr)

                        (make-sum (exponent expr) '(- 1))
                    )
                )

                (derivative (base expr) var)
            )
        )

        (else

            (error "Unknown expression type -- DERIVATIVE" expr)
        )
    )
)


; infix
(define (deriv-ix expr var)

    (cond

        ((number? expr) 0)

        ((variable? expr)

            (if (same-variable? expr var) 1 0)
        )

        ((sum-ix? expr)

            (make-sum-ix (deriv-ix (addend-ix expr) var) (deriv-ix (augend-ix expr) var))
        )

        ((product-ix? expr)

            (make-sum-ix

                (make-product-ix (multiplier-ix expr) (deriv-ix (multiplicand-ix expr) var))

                (make-product-ix (deriv-ix (multiplier-ix expr) var) (multiplicand-ix expr))
            )
        )

        (else

            (error "Unknown expression type -- DERIVATIVE-INFIX" expr)
        )
    )
)


; infix without brackets
(define (deriv-ix-b expr var)

    (cond

        ((number? expr) 0)

        ((variable? expr)

            (if (same-variable? expr var) 1 0)
        )

        ((sum-ix-b? expr)

            (make-sum-ix (deriv-ix-b (addend-ix-b expr) var) (deriv-ix-b (augend-ix-b expr) var))
        )

        ((product-ix-b? expr)

            (make-sum-ix

                (make-product-ix (multiplier-ix-b expr) (deriv-ix-b (multiplicand-ix-b expr) var))

                (make-product-ix (deriv-ix-b (multiplier-ix-b expr) var) (multiplicand-ix-b expr))
            )
        )

        (else

            (error "Unknown expression type -- DERIVATIVE-INFIX" expr)
        )
    )
)



















