#lang racket/base
;; Drawing every screen of the application onto a racket/draw dc.

(require racket/class
         racket/draw
         racket/list
         racket/format
         "spec.rkt"
         "pieces.rkt"
         "engine.rkt"
         "app.rkt"
         "scores.rkt")

(provide render-app
         window-size)

(define cell 28)
(define margin 30)
(define panel-width 190)

(define (window-size s)
  (values (+ margin (* cell (spec-columns s)) margin panel-width margin)
          (+ margin (* cell (spec-rows s)) margin)))

(define default-colors
  (hash 'background "#12141c" 'well "#1a1d29" 'grid "#232738" 'frame "#5a6180"
        'text "#e6e8f0" 'dim "#7d8399" 'accent "#ffd166" 'overlay "#0c0d12"))

(define color-cache (make-hash))

;; "#rrggbb" (or a colour name) -> color%
(define (color str [alpha 1.0])
  (hash-ref! color-cache (cons str alpha)
             (λ ()
               (define m (regexp-match #px"^#([0-9a-fA-F]{2})([0-9a-fA-F]{2})([0-9a-fA-F]{2})$" str))
               (if m
                   (apply make-object color%
                          (append (map (λ (h) (string->number h 16)) (cdr m)) (list alpha)))
                   (let ([c (make-object color% str)])
                     (make-object color% (send c red) (send c green) (send c blue) alpha))))))

(define (ui a key)
  (color (hash-ref (spec-colors (app-spec a)) key (λ () (hash-ref default-colors key)))))

(define (font size [weight 'bold])
  (make-font #:size size #:family 'modern #:weight weight #:size-in-pixels? #t))

(define big-font (font 44))
(define title-font (font 28))
(define text-font (font 18))
(define small-font (font 14 'normal))

(define (text dc str x y fnt clr)
  (send dc set-font fnt)
  (send dc set-text-foreground clr)
  (send dc draw-text str x y))

(define (text-width dc str fnt)
  (define-values (w h d a) (send dc get-text-extent str fnt))
  w)

(define (centered dc str cx y fnt clr)
  (text dc str (- cx (/ (text-width dc str fnt) 2)) y fnt clr))

(define (rect dc x y w h fill [border #f])
  (send dc set-brush fill 'solid)
  (if border (send dc set-pen border 2 'solid) (send dc set-pen fill 1 'transparent))
  (send dc draw-rectangle x y w h))

;; A block with a simple bevel.
(define (block dc x y size hex)
  (define base (color hex))
  (define (shade k)
    (define (f v) (max 0 (min 255 (exact-round (* v k)))))
    (make-object color% (f (send base red)) (f (send base green)) (f (send base blue))))
  (rect dc x y size size (shade 0.55))
  (rect dc (+ x 2) (+ y 2) (- size 4) (- size 4) base)
  (rect dc (+ x 2) (+ y 2) (- size 4) 3 (shade 1.35)))

(define (exact-round x) (inexact->exact (round x)))

;; ---------------------------------------------------------------------------

(define (render-app dc a)
  (define s (app-spec a))
  (define-values (w h) (window-size s))
  (send dc set-smoothing 'aligned)
  (rect dc 0 0 w h (ui a 'background))
  (case (app-screen a)
    [(main-menu) (draw-main-menu dc a w h)]
    [(options) (draw-options dc a w h)]
    [(high-scores) (draw-high-scores dc a w h)]
    [(playing) (draw-play dc a #t)]
    [(paused) (draw-play dc a #f) (draw-paused dc a)]
    [(game-over) (draw-play dc a #t) (draw-game-over dc a)]))

(define (board-x) margin)
(define (board-y) margin)

(define (draw-play dc a visible?)
  (define s (app-spec a))
  (define g (app-game a))
  (define cols (spec-columns s))
  (define rows (spec-rows s))
  (define bw (* cell cols))
  (define bh (* cell rows))
  (rect dc (- (board-x) 3) (- (board-y) 3) (+ bw 6) (+ bh 6) (ui a 'well) (ui a 'frame))
  (when (and visible? g)
    ;; grid
    (send dc set-pen (ui a 'grid) 1 'solid)
    (for ([c (in-range 1 cols)])
      (define x (+ (board-x) (* c cell)))
      (send dc draw-line x (board-y) x (+ (board-y) bh -1)))
    (for ([r (in-range 1 rows)])
      (define y (+ (board-y) (* r cell)))
      (send dc draw-line (board-x) y (+ (board-x) bw -1) y))
    ;; locked blocks
    (for* ([r rows] [c cols])
      (define name (game-board-ref g r c))
      (when name
        (block dc (+ (board-x) (* c cell)) (+ (board-y) (* r cell)) cell
               (piece-def-color (spec-piece s name)))))
    ;; falling piece
    (define p (game-piece g))
    (when p
      (for ([rc (game-active-cells g)])
        (block dc (+ (board-x) (* (cdr rc) cell)) (+ (board-y) (* (car rc) cell)) cell
               (piece-def-color (active-def p))))))
  (draw-panel dc a visible?))

(define (draw-panel dc a visible?)
  (define s (app-spec a))
  (define g (app-game a))
  (define x (+ margin (* cell (spec-columns s)) margin))
  (define y margin)
  (text dc "NEXT" x y text-font (ui a 'dim))
  (define box 4)
  (define small 24)
  (rect dc x (+ y 30) (* box small) (* box small) (ui a 'well) (ui a 'frame))
  (when (and visible? g (game-next-piece g))
    (define def (spec-piece s (game-next-piece g)))
    (define cells (vector-ref (piece-def-rotations def) 0))
    (define rs (map car cells))
    (define cs (map cdr cells))
    (define pw (* small (add1 (- (apply max cs) (apply min cs)))))
    (define ph (* small (add1 (- (apply max rs) (apply min rs)))))
    (define ox (+ x (/ (- (* box small) pw) 2) (- (* small (apply min cs)))))
    (define oy (+ y 30 (/ (- (* box small) ph) 2) (- (* small (apply min rs)))))
    (for ([rc cells])
      (block dc (+ ox (* small (cdr rc))) (+ oy (* small (car rc))) small (piece-def-color def))))
  (when g
    (for ([label '("SCORE" "LEVEL" "LINES")]
          [value (list (game-score g) (game-level g) (game-lines g))]
          [i (in-naturals)])
      (define ty (+ y 160 (* i 70)))
      (text dc label x ty text-font (ui a 'dim))
      (text dc (number->string value) x (+ ty 24) title-font (ui a 'text))))
  (define hint-y (- (+ margin (* cell (spec-rows s))) 110))
  (for ([line '("Arrows move/drop" "Space hard drop" "Z/X rotate" "Esc/P pause")]
        [i (in-naturals)])
    (text dc line x (+ hint-y (* i 22)) small-font (ui a 'dim))))

(define (board-center-x a) (+ margin (/ (* cell (spec-columns (app-spec a))) 2)))

(define (overlay-box dc a top height)
  (define s (app-spec a))
  (rect dc (- (board-x) 3) top (+ (* cell (spec-columns s)) 6) height
        (color (hash-ref (spec-colors s) 'overlay (hash-ref default-colors 'overlay)) 0.88)
        (ui a 'frame)))

(define (draw-paused dc a)
  (define cx (board-center-x a))
  (define y (+ margin 200))
  (overlay-box dc a y 150)
  (centered dc "PAUSED" cx (+ y 25) title-font (ui a 'accent))
  (centered dc "Esc / P: resume" cx (+ y 80) small-font (ui a 'text))
  (centered dc "Q: quit to menu" cx (+ y 105) small-font (ui a 'text)))

(define (draw-game-over dc a)
  (define cx (board-center-x a))
  (define y (+ margin 170))
  (define g (app-game a))
  (overlay-box dc a y 230)
  (centered dc "GAME OVER" cx (+ y 20) title-font (ui a 'accent))
  (centered dc (format "Score ~a" (if g (game-score g) 0)) cx (+ y 65) text-font (ui a 'text))
  (cond
    [(app-entry a)
     (define e (app-entry a))
     (centered dc "New high score!" cx (+ y 105) text-font (ui a 'accent))
     (centered dc "Enter your initials" cx (+ y 132) small-font (ui a 'text))
     (define shown (list->string (for/list ([i 3])
                                   (if (< i (string-length e)) (string-ref e i) #\_))))
     (centered dc (regexp-replace* #rx"(.)(?=.)" shown "\\1 ") cx (+ y 155) title-font (ui a 'text))
     (centered dc "Enter: confirm" cx (+ y 200) small-font (ui a 'dim))]
    [else
     (centered dc "Enter or Esc: main menu" cx (+ y 150) small-font (ui a 'dim))]))

(define (draw-main-menu dc a w h)
  (define cx (/ w 2))
  (centered dc (spec-title (app-spec a)) cx 120 big-font (ui a 'accent))
  (draw-sample-blocks dc a cx 200)
  (for ([label (app-menu-labels a)] [i (in-naturals)])
    (define sel? (= i (app-menu-index a)))
    (centered dc (if sel? (string-append "> " label " <") label)
              cx (+ 300 (* i 48)) title-font (if sel? (ui a 'accent) (ui a 'text))))
  (centered dc "Up/Down: choose   Enter: select" cx (- h 50) small-font (ui a 'dim)))

(define (draw-sample-blocks dc a cx y)
  (define pieces (spec-pieces (app-spec a)))
  (define size 18)
  (define total (* (length pieces) (+ size 6)))
  (for ([p pieces] [i (in-naturals)])
    (block dc (+ (- cx (/ total 2)) (* i (+ size 6))) y size (piece-def-color p))))

(define (draw-options dc a w h)
  (define s (app-spec a))
  (define cx (/ w 2))
  (centered dc "OPTIONS" cx 100 title-font (ui a 'accent))
  (for ([o (spec-options s)] [i (in-naturals)])
    (define sel? (= i (app-option-index a)))
    (define y (+ 200 (* i 56)))
    (define clr (if sel? (ui a 'accent) (ui a 'text)))
    (text dc (string-append (if sel? "> " "  ") (option-def-label o)) 90 y text-font clr)
    (define v (app-option-display a (option-def-key o)))
    (text dc (if sel? (string-append "< " v " >") v) (- w 190) y text-font clr))
  (centered dc "Left/Right or Enter: change   Esc: back" cx (- h 50) small-font (ui a 'dim)))

(define (draw-high-scores dc a w h)
  (define cx (/ w 2))
  (centered dc "HIGH SCORES" cx 70 title-font (ui a 'accent))
  (define cols (list 90 150 (- w 250) (- w 130)))
  (for ([hdr '("#" "NAME" "SCORE" "LEVEL")] [x cols])
    (text dc hdr x 140 small-font (ui a 'dim)))
  (define scores (app-scores a))
  (for ([i (in-range (spec-score-keep (app-spec a)))])
    (define y (+ 175 (* i 38)))
    (define e (and (< i (length scores)) (list-ref scores i)))
    (define clr (if (eqv? i (app-highlight a)) (ui a 'accent) (ui a 'text)))
    (text dc (number->string (add1 i)) (first cols) y text-font clr)
    (cond
      [e (text dc (score-entry-initials e) (second cols) y text-font clr)
         (text dc (number->string (score-entry-score e)) (third cols) y text-font clr)
         (text dc (number->string (score-entry-level e)) (fourth cols) y text-font clr)]
      [else (text dc "---" (second cols) y text-font (ui a 'dim))]))
  (centered dc "Enter or Esc: main menu" cx (- h 50) small-font (ui a 'dim)))
