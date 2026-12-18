; find cube root of a number

; method to find cbrt(n):
; Start with y = 1 as a guess
; Check if the previous guess and the new guess differ by a small fraction
; if not, then improve guess
; set y = improved guess and repeat


(define (cbrt x)


    (define (square y)
    
        (* y y)
    )


    (define (improve guess)
        
        (/ (+ (/ x (square guess)) (* 2 guess)) 3)
    )

   
    (define epsilon 1e-10)

    (define (good-enough? previous-guess guess)
    
        (< (/ (abs (- previous-guess guess)) guess) epsilon)
    )

    
    (define (cbrt-iter guess)
    
        (if (good-enough? guess (improve guess)) 

            guess

            (cbrt-iter (improve guess))
        )
    )


    (if (= x 0) 0 (cbrt-iter 1.0))
)





