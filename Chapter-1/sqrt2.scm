; approximating square roots using Newton's method
 
; method to find sqrt(n):
; 0. check if guess and answer are close enough
; 1. make a guess y
; 2. divide n to get quotient q
; 3. Take the average of y and q 
; 4. Next, make y = average and repeat


(define (sqrt-iter previous-guess guess x)

    (if (good-enough? previous-guess guess)
    
        guess

        (sqrt-iter guess (improve guess x) x)
    )
)


(define (improve guess x)

    (average guess (/ x guess))
)


(define (average x y)

    (/ (+ x y) 2)
)


(define epsilon 1e-6)

(define (good-enough? previous-guess guess)

    (< (abs (- previous-guess guess)) epsilon)
)


(define (square x)

  (* x x)
)


(define (my-sqrt x)

    (if (= x 0) 0 (sqrt-iter 1e6 1.0 x))
)



