#lang racket/base
;; Piece shapes: parsing the ASCII pictures used in the DSL and computing
;; the four rotations of each shape.

(provide (struct-out piece-def)
         make-piece-def
         piece-cells)

;; name: symbol; color: string; size: side of the square box;
;; rotations: vector of 4 lists of (cons row col), relative to the box.
(struct piece-def (name color size rotations) #:transparent)

(define (make-piece-def name color rows)
  (define size (length rows))
  (for ([r rows] #:unless (= (string-length r) size))
    (error 'piece "shape must be square: every row must be ~a characters long, got ~s" size r))
  (define cells
    (for*/list ([(row r) (in-indexed rows)]
                [(ch c) (in-indexed row)]
                #:unless (memv ch '(#\. #\space)))
      (cons r c)))
  (when (null? cells) (error 'piece "shape has no blocks"))
  ;; A quarter turn clockwise maps (r, c) to (c, size-1-r); rotation k is k turns.
  (define (turn cs) (for/list ([rc cs]) (cons (cdr rc) (- size 1 (car rc)))))
  (piece-def name color size
             (for/vector ([k 4]) (for/fold ([cs cells]) ([_ k]) (turn cs)))))

;; Cells of a piece in rotation `rot` with its box at (row, col).
(define (piece-cells def rot row col)
  (for/list ([rc (in-list (vector-ref (piece-def-rotations def) (modulo rot 4)))])
    (cons (+ row (car rc)) (+ col (cdr rc)))))
