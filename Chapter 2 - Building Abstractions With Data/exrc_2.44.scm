#lang sicp
(#%require sicp-pict)
(#%require (only racket/class send))

(define (save-painter painter filename)
  (send (send (paint painter) get-bitmap) save-file filename 'png))

(define (right-split painter n)
  (if (= n 0)
    painter 
    (let ((smaller (right-split painter (- n 1))))
          (beside painter (below smaller smaller)))))

(define (up-split painter n)
  (if (= n 0)
    painter 
    (let ((smaller (up-split painter (- n 1))))
      (below painter (beside smaller smaller)))))

(save-painter (right-split einstein 4) "right-split.png")
(save-painter (up-split einstein 4) "up-split.png")
