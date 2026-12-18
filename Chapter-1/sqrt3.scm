; approximating square roots using Newton's method
 
; method to find sqrt(n):
; 0. check if the two consecutive guesses only change by a fraction
; 1. make a guess y
; 2. divide n to get quotient q
; 3. Take the average of y and q 
; 4. Next, make y = average and repeat


(define (sqrt-iter guess x)

    (if (good-enough? guess (improve guess x))
    
        guess

        (sqrt-iter (improve guess x) x)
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

    (< (/ (abs (- previous-guess guess)) guess) epsilon)
)


(define (square x)

  (* x x)
)


(define (my-sqrt x)

    (if (= x 0) 0 (sqrt-iter 1.0 x))
)



