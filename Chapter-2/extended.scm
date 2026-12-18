; extended interval arithmetic with tolerance system


(load "interval.scm")


(define (make-centre-width c w)

    (make-interval (- c w) (+ c w))
)


(define (centre i)

    (/ (+ (lower-bound i) (upper-bound i)) 2)
)


(define (width i)

    (/ (- (upper-bound i) (lower-bound i)) 2)
)


(define (make-centre-percent c p)

    (make-centre-width c (* c (/ p 100)))
)

(define (percent i)

    (* (/ (width i) (centre i)) 100)
)








