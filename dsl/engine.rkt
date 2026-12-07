#lang racket/base
;; Gameplay rules. A game is an immutable value; every operation returns a
;; new game. Things that happened (for sound effects) are recorded as events.
;;
;; Time is driven from outside with `game-advance`, so the same code runs in
;; the real game and in the tests.

(require racket/list
         "spec.rkt"
         "pieces.rkt")

(provide (struct-out game)
         (struct-out active)
         new-game
         make-bag-refill
         make-sequence-refill
         game-board-ref
         game-active-cells
         game-next-piece
         game-interval
         game-move
         game-rotate
         game-hard-drop
         game-set-soft-drop
         game-tick
         game-advance
         game-take-events
         game-with-board
         game-with-piece
         deal-pieces)

;; board: vector of rows (top first), each a vector of #f or a piece name.
;; Boards are never mutated after creation.
(struct game
  (spec board piece queue refill
   score level lines start-level
   elapsed      ; ms accumulated toward the next gravity tick
   soft?        ; soft drop held
   over?
   events)      ; most recent first
  #:transparent)

(struct active (def rot row col) #:transparent)

;; ---------------------------------------------------------------------------
;; Piece supply

;; "Bag of 7": each refill is every shape once, shuffled.
(define (make-bag-refill s)
  (λ () (shuffle (map piece-def-name (spec-pieces s)))))

;; Repeats a fixed sequence (used by tests).
(define (make-sequence-refill names)
  (λ () names))

(define (fill-queue g)
  (if (< (length (game-queue g)) 2)
      (fill-queue (struct-copy game g [queue (append (game-queue g) ((game-refill g)))]))
      g))

(define (deal-pieces s refill n)
  (let loop ([queue '()] [out '()] [n n])
    (cond [(zero? n) (reverse out)]
          [(null? queue) (loop (refill) out n)]
          [else (loop (cdr queue) (cons (car queue) out) (sub1 n))])))

;; ---------------------------------------------------------------------------
;; Board helpers

(define (empty-board s)
  (for/vector ([_ (spec-rows s)]) (make-vector (spec-columns s) #f)))

(define (game-board-ref g r c)
  (vector-ref (vector-ref (game-board g) r) c))

(define (cells-of a)
  (piece-cells (active-def a) (active-rot a) (active-row a) (active-col a)))

(define (game-active-cells g)
  (if (game-piece g) (cells-of (game-piece g)) '()))

(define (fits? g a)
  (define s (game-spec g))
  (for/and ([rc (cells-of a)])
    (define r (car rc))
    (define c (cdr rc))
    (and (<= 0 r) (< r (spec-rows s))
         (<= 0 c) (< c (spec-columns s))
         (not (game-board-ref g r c)))))

(define (emit g . evs)
  (struct-copy game g [events (append (reverse evs) (game-events g))]))

(define (game-take-events g)
  (values (reverse (game-events g)) (struct-copy game g [events '()])))

;; ---------------------------------------------------------------------------
;; Spawning

(define (spawn-position s def)
  (define cells (vector-ref (piece-def-rotations def) 0))
  (define top (apply min (map car cells)))
  (values (- top) (quotient (- (spec-columns s) (piece-def-size def)) 2)))

;; Column offsets 0, -1, +1, -2, +2, ... wide enough to cover every column.
(define (spawn-offsets s def)
  (cons 0 (append* (for/list ([k (in-range 1 (+ (spec-columns s) (piece-def-size def)))])
                     (list (- k) k)))))

(define (spawn g)
  (define g1 (fill-queue g))
  (define name (car (game-queue g1)))
  (define g2 (fill-queue (struct-copy game g1 [queue (cdr (game-queue g1))])))
  (define s (game-spec g2))
  (define def (spec-piece s name))
  (define-values (row col) (spawn-position s def))
  (define placed
    (for/first ([dx (spawn-offsets s def)]
                #:when (fits? g2 (active def 0 row (+ col dx))))
      (active def 0 row (+ col dx))))
  (if placed
      (struct-copy game g2 [piece placed] [elapsed 0])
      (emit (struct-copy game g2 [piece #f] [over? #t]) 'game-over)))

(define (game-next-piece g)
  (and (pair? (game-queue g)) (car (game-queue g))))

;; ---------------------------------------------------------------------------
;; Creating a game

(define (new-game s
                  #:start-level [start-level 0]
                  #:refill [refill (make-bag-refill s)])
  (spawn (game s (empty-board s) #f '() refill
               0 start-level 0 start-level
               0 #f #f '())))

;; For tests: replace the locked blocks.
(define (game-with-board g board)
  (struct-copy game g [board board]))

;; For tests: replace the falling piece with a freshly spawned one.
(define (game-with-piece g name)
  (spawn (struct-copy game g [queue (cons name (game-queue g))])))

;; ---------------------------------------------------------------------------
;; Player actions

(define (playing? g) (and (game-piece g) (not (game-over? g))))

(define (try-place g a event)
  (if (fits? g a)
      (emit (struct-copy game g [piece a]) event)
      g))

(define (game-move g dx)
  (if (playing? g)
      (let ([a (game-piece g)])
        (try-place g (struct-copy active a [col (+ (active-col a) dx)]) 'move))
      g))

;; dir: +1 clockwise, -1 counter-clockwise
(define (game-rotate g dir)
  (cond
    [(not (playing? g)) g]
    [else
     (define a (game-piece g))
     (define turned (struct-copy active a [rot (modulo (+ (active-rot a) dir) 4)]))
     (define placed
       (for/first ([dx (spec-kicks (game-spec g))]
                   #:when (fits? g (struct-copy active turned [col (+ (active-col a) dx)])))
         (struct-copy active turned [col (+ (active-col a) dx)])))
     (if placed (emit (struct-copy game g [piece placed]) 'rotate) g)]))

(define (game-hard-drop g)
  (cond
    [(not (playing? g)) g]
    [else
     (define a (game-piece g))
     (define rows
       (let loop ([n 0])
         (if (fits? g (struct-copy active a [row (+ (active-row a) n 1)]))
             (loop (add1 n))
             n)))
     (define dropped
       (struct-copy game g
                    [piece (struct-copy active a [row (+ (active-row a) rows)])]
                    [score (+ (game-score g) (* rows (spec-hard-drop-points (game-spec g))))]))
     (lock dropped)]))

(define (game-set-soft-drop g on?)
  (struct-copy game g [soft? on?]))

;; ---------------------------------------------------------------------------
;; Gravity and locking

(define (game-interval g)
  (define s (game-spec g))
  (define normal (spec-gravity-ms s (game-level g)))
  (if (game-soft? g) (min normal (spec-soft-drop-ms s)) normal))

;; One gravity tick: fall one row, or lock if the piece can't move down.
(define (game-tick g)
  (cond
    [(not (playing? g)) g]
    [else
     (define a (game-piece g))
     (define down (struct-copy active a [row (add1 (active-row a))]))
     (if (fits? g down)
         (struct-copy game g
                      [piece down]
                      [score (if (game-soft? g)
                                 (+ (game-score g) (spec-soft-drop-points (game-spec g)))
                                 (game-score g))])
         (lock g))]))

(define (game-advance g ms)
  (let loop ([g (struct-copy game g [elapsed (+ (game-elapsed g) ms)])])
    (define interval (game-interval g))
    (if (and (playing? g) (>= (game-elapsed g) interval))
        (let* ([remaining (- (game-elapsed g) interval)]
               [g2 (game-tick g)])
          ;; a lock spawns a new piece with a fresh clock; carry over the rest
          (loop (struct-copy game g2 [elapsed remaining])))
        g)))

(define (lock g)
  (define s (game-spec g))
  (define cells (cells-of (game-piece g)))
  (define name (piece-def-name (active-def (game-piece g))))
  (define placed
    (for/vector ([row (game-board g)] [r (in-naturals)])
      (define mine (filter (λ (rc) (= (car rc) r)) cells))
      (if (null? mine)
          row
          (let ([v (vector-copy* row)])
            (for ([rc mine]) (vector-set! v (cdr rc) name))
            v))))
  (define kept (for/list ([row placed] #:unless (for/and ([x row]) x)) row))
  (define cleared (- (spec-rows s) (length kept)))
  (define board
    (list->vector (append (for/list ([_ cleared]) (make-vector (spec-columns s) #f)) kept)))
  (define old-level (game-level g))
  (define lines (+ (game-lines g) cleared))
  (define new-level (+ (game-start-level g) (quotient lines (spec-lines-per-level s))))
  (define points
    (if (zero? cleared)
        0
        (* (hash-ref (spec-line-points s) cleared
                     (λ () (hash-ref (spec-line-points s)
                                     (apply max (hash-keys (spec-line-points s))))))
           ((spec-multiplier s) old-level))))
  (define g2
    (struct-copy game g
                 [board board] [piece #f]
                 [score (+ (game-score g) points)]
                 [lines lines] [level new-level]))
  (define g3
    (apply emit g2
           (append (list 'lock)
                   (cond [(zero? cleared) '()]
                         [(>= cleared 4) '(clear-4)]
                         [else '(clear)])
                   (if (> new-level old-level) '(level-up) '()))))
  (spawn g3))

(define (vector-copy* v)
  (define n (make-vector (vector-length v) #f))
  (vector-copy! n 0 v)
  n)
