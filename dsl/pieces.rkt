#lang racket/base
;; Piece shapes: parsing the ASCII pictures used in the DSL and computing
;; the four rotations of each shape.

(require racket/list racket/string)

(provide (struct-out piece-def)
         make-piece-def
         piece-cells)

;; name: symbol; color: string; size: side of the square box;
;; rotations: vector of 4 lists of (cons row col), relative to the box.
(struct piece-def (name color size rotations) #:transparent)

(define (parse-shape rows)
  (define size (length rows))
  (for ([r rows])
    (unless (= (string-length r) size)
      (error 'piece "shape must be square: every row must be ~a characters long, got ~s"
             size r)))
  (define cells
    (for*/list ([(row r) (in-parallel rows (in-naturals))]
                [(ch c) (in-parallel (string->list row) (in-naturals))]
                #:unless (memv ch '(#\. #\space)))
      (cons r c)))
  (when (null? cells) (error 'piece "shape has no blocks"))
  (values size cells))

(define (rotate-cw cells size)
  (sort-cells (for/list ([rc cells]) (cons (cdr rc) (- size 1 (car rc))))))

(define (sort-cells cells)
  (sort cells (λ (a b) (or (< (car a) (car b))
                           (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))

(define (make-piece-def name color rows)
  (define-values (size cells) (parse-shape rows))
  (define r0 (sort-cells cells))
  (define r1 (rotate-cw r0 size))
  (define r2 (rotate-cw r1 size))
  (define r3 (rotate-cw r2 size))
  (piece-def name color size (vector r0 r1 r2 r3)))

;; Cells of a piece in rotation `rot` with its box at (row, col).
(define (piece-cells def rot row col)
  (for/list ([rc (in-list (vector-ref (piece-def-rotations def) (modulo rot 4)))])
    (cons (+ row (car rc)) (+ col (cdr rc)))))
