; number of ways to make change for amount 'a' using 'n' kinds of coins
; = number of ways to make change 'a' without using any one kind of coin (set denomination 'd')
; + number of ways to make change 'a' using at least one coin with denomination 'd'
; = number of ways to make change 'a' without using any one kind of coin (set denomination 'd')
; + number of ways to make change 'a - d' using any coin(s)

; This is because the 'compulsory' factor d can be discarded, effectively reducing the amount to 'a - d'


; available coin denominations (in paise): 1, 5, 10, 25, 50
; input amount is in rupees


(define (first-denomination number-of-kinds-of-coins)

    (cond
    
        ((= number-of-kinds-of-coins 1) 1)
        ((= number-of-kinds-of-coins 2) 5)
        ((= number-of-kinds-of-coins 3) 10)
        ((= number-of-kinds-of-coins 4) 25)
        ((= number-of-kinds-of-coins 5) 50)
    )
)


; O(n^5) solution:

(define (cc amount number-of-kinds-of-coins)

    (cond 
    
        ((= amount 0) 1)

        ((or (< amount 0) (= number-of-kinds-of-coins 0)) 0)

        (else
        
            (+ (cc amount (- number-of-kinds-of-coins 1)) 

               (cc (- amount (first-denomination number-of-kinds-of-coins)) number-of-kinds-of-coins)
            )
        )
    )
)


; O(n^2) solution: Eliminate the subtrees for 1, 2 and 3 kinds of coins left

(define (square x)

    (* x x)
)

(define (cc2 amount no.-of-kinds-of-coins)

  (cond

        ((= no.-of-kinds-of-coins 3) (+ (* (quotient amount 10) (quotient amount 5))
                                        (- (square (quotient amount 10)))
                                        (quotient amount 5)
                                        1))

        ((= no.-of-kinds-of-coins 2) (+ 1 (quotient amount 5)))

        ((or (= no.-of-kinds-of-coins 1) (= amount 0)) 1)

        ((or (< amount 0) (= no.-of-kinds-of-coins 0)) 0)

        (else (+ 
                (cc amount (- no.-of-kinds-of-coins 1))
                (cc (- amount (first-denomination no.-of-kinds-of-coins)) no.-of-kinds-of-coins))
              )
        )
  )


