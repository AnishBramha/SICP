; horner's rule to evaluate a polynomial


(load "lists.scm")


(define (horner x as)

    (foldr (lambda (curr-coeff higher-terms) (+ curr-coeff (* higher-terms x)))  0 as)
)




