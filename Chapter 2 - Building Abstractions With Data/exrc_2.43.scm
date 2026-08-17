#lang sicp

(define (filter predicate sequence)
  (cond ((null? sequence) nil)
        ((predicate (car sequence))
         (cons (car sequence)
               (filter predicate (cdr sequence))))
        (else
          (filter predicate (cdr sequence)))))

(define (accumulate op initial sequence)
  (if (null? sequence)
      initial
      (op (car sequence)
          (accumulate op initial (cdr sequence)))))

(define (flatmap proc seq)
  (accumulate append nil (map proc seq)))

(define empty-board nil)

(define (safe? k positions)
  (let ((current_queen (car positions)))
    (define (safe-iter n positions)
      (cond
        ((null? positions) #t)
        ((and (not (= current_queen (car positions))) ;; current_queen row has to be unique
              (not (= (abs (- n k)) (abs (- current_queen (car positions)))))) ;; diagonal condition abs(column_difference) != abs(row_difference)
         (safe-iter (- n 1) (cdr positions)))
        (else #f)
        ))
    (safe-iter (- k 1) (cdr positions))
    ))

(define (adjoin-position new-row k rest-of-queens)
  (cons new-row rest-of-queens))

(define (enumerate-interval low high)
  (if (> low high)
      nil
      (cons low (enumerate-interval (+ low 1) high))))

;; Exercise 2.43 Why is Louis Reasoner version of queens slower?
(define (queens board-size)
  (define (queen-cols k)
    (if (= k 0)
        (list empty-board)
        (filter
          (lambda (positions) (safe? k positions))
          (flatmap
            (lambda (new-row)
              (map (lambda (rest-of-queens)
                     (adjoin-position new-row k rest-of-queens))
                   ;;queen-cols is being recursively called deep inside the flatmap lambda function
                   ;;essentally it gets called (N=board-size) N times, total time T*N
                   (queen-cols (- k 1))))
            (enumerate-interval 1 board-size)))))
  (queen-cols board-size))

(queens 1)
(queens 2)
(queens 3)
(queens 4)
