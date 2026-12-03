#lang sicp
(#%require sicp-pict)
(#%require (only racket/class send))

(define (save-painter painter filename)
  (send (send (paint painter) get-bitmap) save-file filename 'png))

(define (split first-split second-split) 
  (define (split-helper painter n) 
    (if (= n 0)
      painter 
      (let ((smaller (split-helper painter (- n 1)))) 
        (first-split painter (second-split smaller smaller)))))
  split-helper)

(define right-split (split beside below))
(define up-split (split below beside))

(save-painter (right-split einstein 4) "right-split.png")
(save-painter (up-split einstein 4) "up-split.png")
