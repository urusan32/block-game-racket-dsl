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
         game-level
         game-over?
         game-board-ref
         game-active-cells
         game-ghost-cells
         game-next-piece
         game-interval
         game-move
         game-rotate
         game-hard-drop
         game-set-soft-drop
         game-advance
         game-take-events
         game-with-piece
         deal-pieces)

;; board: immutable hash from (cons row col) to the name of the piece that
;; left a block there; empty cells are absent.
;; piece: the falling piece, or #f once the game is over.
(struct game
  (spec board piece queue refill
   score lines start-level
   elapsed      ; ms accumulated toward the next gravity tick
   soft?        ; soft drop on (held since this piece spawned)
   events)      ; most recent first
  #:transparent)

(struct active (def rot row col) #:transparent)

(define (game-level g)
  (+ (game-start-level g) (quotient (game-lines g) (spec-lines-per-level (game-spec g)))))

(define (game-over? g) (not (game-piece g)))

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

;; The first n pieces a refill deals (every refill gives at least one).
(define (deal-pieces refill n)
  (take (append* (for/list ([_ n]) (refill))) n))

(define (game-next-piece g)
  (and (pair? (game-queue g)) (car (game-queue g))))

;; ---------------------------------------------------------------------------
;; Positions

(define (game-board-ref g r c)
  (hash-ref (game-board g) (cons r c) #f))

(define (cells-of a)
  (piece-cells (active-def a) (active-rot a) (active-row a) (active-col a)))

(define (game-active-cells g)
  (if (game-piece g) (cells-of (game-piece g)) '()))

;; How many rows the piece can fall before it would hit the stack or floor.
(define (drop-distance g a)
  (let loop ([n 0]) (if (fits? g (shift a (add1 n) 0)) (loop (add1 n)) n)))

;; Where a hard drop would place the falling piece (the ghost piece).
(define (game-ghost-cells g)
  (define a (game-piece g))
  (if a (cells-of (shift a (drop-distance g a) 0)) '()))

;; The piece moved down dr rows, right dc columns and turned drot quarter turns.
(define (shift a dr dc [drot 0])
  (active (active-def a) (+ (active-rot a) drot) (+ (active-row a) dr) (+ (active-col a) dc)))

(define (fits? g a)
  (define s (game-spec g))
  (for/and ([rc (cells-of a)])
    (and (< -1 (car rc) (spec-rows s))
         (< -1 (cdr rc) (spec-columns s))
         (not (hash-ref (game-board g) rc #f)))))

;; The first sideways offset of `a` that fits, or #f.
(define (first-fit g a offsets)
  (for*/first ([dx offsets] [b (in-value (shift a 0 dx))] #:when (fits? g b)) b))

;; ---------------------------------------------------------------------------
;; Events and score

(define (emit g . evs)
  (struct-copy game g [events (append (reverse (filter values evs)) (game-events g))]))

(define (game-take-events g)
  (values (reverse (game-events g)) (struct-copy game g [events '()])))

(define (add-score g points)
  (struct-copy game g [score (+ (game-score g) points)]))

;; ---------------------------------------------------------------------------
;; Spawning

(define (spawn g)
  (define g1 (fill-queue g))
  (define g2 (fill-queue (struct-copy game g1 [queue (cdr (game-queue g1))])))
  (define s (game-spec g))
  (define def (spec-piece s (car (game-queue g1))))
  (define cols (spec-columns s))
  ;; Starting rotation, top blocks in the top row, horizontally centred.
  (define start (active def 0 (- (apply min (map car (vector-ref (piece-def-rotations def) 0))))
                        (quotient (- cols (piece-def-size def)) 2)))
  ;; Offsets 0, -1, +1, -2, +2, ... far enough to try every column.
  (define offsets
    (cons 0 (for*/list ([k (in-range 1 (+ cols (piece-def-size def)))] [sign '(-1 1)]) (* sign k))))
  (define placed (first-fit g2 start offsets))
  (if placed
      ;; soft drop doesn't carry over: the player presses Down again for the new piece
      (struct-copy game g2 [piece placed] [elapsed 0] [soft? #f])
      (emit (struct-copy game g2 [piece #f]) 'game-over)))

(define (new-game s
                  #:start-level [start-level 0]
                  #:refill [refill (make-bag-refill s)])
  (spawn (game s (hash) #f '() refill 0 0 start-level 0 #f '())))

;; For tests: replace the falling piece with a freshly spawned one.
(define (game-with-piece g name)
  (spawn (struct-copy game g [queue (cons name (game-queue g))])))

;; ---------------------------------------------------------------------------
;; Player actions (they do nothing once the game is over)

(define ((while-playing f) g . args)
  (if (game-over? g) g (apply f g args)))

(define (try-place g a event)
  (if a (emit (struct-copy game g [piece a]) event) g))

(define game-move
  (while-playing
   (λ (g dx)
     (define b (shift (game-piece g) 0 dx))
     (try-place g (and (fits? g b) b) 'move))))

;; dir: +1 clockwise, -1 counter-clockwise
(define game-rotate
  (while-playing
   (λ (g dir)
     (try-place g (first-fit g (shift (game-piece g) 0 0 dir) (spec-kicks (game-spec g))) 'rotate))))

(define game-hard-drop
  (while-playing
   (λ (g)
     (define a (game-piece g))
     (define rows (drop-distance g a))
     (lock (add-score (struct-copy game g [piece (shift a rows 0)])
                      (* rows (spec-hard-drop-points (game-spec g))))))))

;; Time already waited toward the normal tick is capped at the new, shorter
;; interval, so starting a soft drop late in a tick moves the piece one row,
;; not many rows at once.
(define (game-set-soft-drop g on?)
  (define g2 (struct-copy game g [soft? on?]))
  (struct-copy game g2 [elapsed (min (game-elapsed g2) (game-interval g2))]))

;; ---------------------------------------------------------------------------
;; Gravity and locking

(define (game-interval g)
  (define s (game-spec g))
  (define normal (spec-gravity-ms s (game-level g)))
  (if (game-soft? g) (min normal (spec-soft-drop-ms s)) normal))

;; One gravity tick: fall one row, or lock if the piece can't move down.
(define game-tick
  (while-playing
   (λ (g)
     (define down (shift (game-piece g) 1 0))
     (if (fits? g down)
         (add-score (struct-copy game g [piece down])
                    (if (game-soft? g) (spec-soft-drop-points (game-spec g)) 0))
         (lock g)))))

(define (game-advance g ms)
  (let loop ([g (struct-copy game g [elapsed (+ (game-elapsed g) ms)])])
    (define interval (game-interval g))
    (if (and (not (game-over? g)) (>= (game-elapsed g) interval))
        ;; a lock spawns a new piece with a fresh clock; carry over the rest
        (loop (struct-copy game (game-tick g) [elapsed (- (game-elapsed g) interval)]))
        g)))

;; Lock the piece into the board, clear full rows and spawn the next piece.
;; Each surviving block falls by the number of cleared rows below it.
(define (lock g)
  (define s (game-spec g))
  (define name (piece-def-name (active-def (game-piece g))))
  (define placed (for/fold ([b (game-board g)]) ([rc (game-active-cells g)]) (hash-set b rc name)))
  (define full
    (for/list ([r (spec-rows s)]
               #:when (for/and ([c (spec-columns s)]) (hash-ref placed (cons r c) #f)))
      r))
  (define board
    (for/hash ([(rc v) placed] #:unless (memv (car rc) full))
      (values (cons (+ (car rc) (count (λ (f) (> f (car rc))) full)) (cdr rc)) v)))
  (define cleared (length full))
  (define line-points (spec-line-points s))
  (define points (* (hash-ref line-points (min cleared (apply max (hash-keys line-points))) 0)
                    ((spec-multiplier s) (game-level g))))
  (define g2 (add-score (struct-copy game g [board board] [lines (+ (game-lines g) cleared)])
                        points))
  (spawn (emit g2
               'lock
               (cond [(zero? cleared) #f] [(>= cleared 4) 'clear-4] [else 'clear])
               (and (> (game-level g2) (game-level g)) 'level-up))))
