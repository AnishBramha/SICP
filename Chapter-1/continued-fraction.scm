; estimating a k-term finite truncated continued fraction


; recursive

(define (cont-frac n d k)

    (if (= 1 k) (/ (n 1) (d 1))

        (/ (n k) (+ (d k) (cont-frac n d (- k 1))))
    )
)


; iterative

(define (cfrac n d k)

    (define (iter k acc)

        (if (= k 0) acc

            (iter (- k 1) (/ (n k) (+ acc (d k))))
        )
    )

    (iter (- k 1) (/ (n k) (d k)))
)







