#lang racket/base
;; Drawing every screen of the application onto a racket/draw dc.

(require racket/class
         racket/draw
         racket/string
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
               (define n (and (regexp-match? #px"^#[[:xdigit:]]{6}$" str)
                              (string->number (substring str 1) 16)))
               (define c (if n
                             (make-object color% (bitwise-bit-field n 16 24)
                                          (bitwise-bit-field n 8 16) (bitwise-bit-field n 0 8))
                             (make-object color% str)))
               (make-object color% (send c red) (send c green) (send c blue) alpha))))

(define (ui a key [alpha 1.0])
  (color (hash-ref (spec-colors (app-spec a)) key (λ () (hash-ref default-colors key))) alpha))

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

(define (centered dc str cx y fnt clr)
  (define-values (w _h _d _a) (send dc get-text-extent str fnt))
  (text dc str (- cx (/ w 2)) y fnt clr))

(define (rect dc x y w h fill [border #f])
  (send dc set-brush fill 'solid)
  (if border (send dc set-pen border 2 'solid) (send dc set-pen fill 1 'transparent))
  (send dc draw-rectangle x y w h))

;; A block with a simple bevel.
(define (block dc x y size hex)
  (define base (color hex))
  (define (shade k)
    (apply make-object color%
           (for/list ([v (list (send base red) (send base green) (send base blue))])
             (max 0 (min 255 (inexact->exact (round (* v k))))))))
  (rect dc x y size size (shade 0.55))
  (rect dc (+ x 2) (+ y 2) (- size 4) (- size 4) base)
  (rect dc (+ x 2) (+ y 2) (- size 4) 3 (shade 1.35)))

;; A ghost block: a faint fill with an outline in the piece's colour.
(define (ghost-block dc x y size rc hex)
  (define bx (+ x (* size (cdr rc)) 2))
  (define by (+ y (* size (car rc)) 2))
  (send dc set-brush (color hex 0.18) 'solid)
  (send dc set-pen (color hex 0.7) 2 'solid)
  (send dc draw-rectangle bx by (- size 4) (- size 4)))

;; The block for cell (row . col) of a grid whose top left is at (x, y).
(define (grid-block dc x y size rc hex)
  (block dc (+ x (* size (cdr rc))) (+ y (* size (car rc))) size hex))

;; ---------------------------------------------------------------------------

(define (render-app dc a)
  (define-values (w h) (window-size (app-spec a)))
  (send dc set-smoothing 'aligned)
  (rect dc 0 0 w h (ui a 'background))
  (case (app-screen a)
    [(main-menu) (draw-main-menu dc a w h)]
    [(options) (draw-options dc a w h)]
    [(high-scores) (draw-high-scores dc a w h)]
    [(playing) (draw-play dc a #t)]
    [(paused) (draw-play dc a #f) (draw-paused dc a)]
    [(game-over) (draw-play dc a #t) (draw-game-over dc a)]))

(define (draw-play dc a visible?)
  (define s (app-spec a))
  (define g (app-game a))
  (define bw (* cell (spec-columns s)))
  (define bh (* cell (spec-rows s)))
  (rect dc (- margin 3) (- margin 3) (+ bw 6) (+ bh 6) (ui a 'well) (ui a 'frame))
  (when (and visible? g)
    (send dc set-pen (ui a 'grid) 1 'solid)
    (for ([c (in-range 1 (spec-columns s))])
      (define x (+ margin (* c cell)))
      (send dc draw-line x margin x (+ margin bh -1)))
    (for ([r (in-range 1 (spec-rows s))])
      (define y (+ margin (* r cell)))
      (send dc draw-line margin y (+ margin bw -1) y))
    (for ([(rc name) (game-board g)])
      (grid-block dc margin margin cell rc (piece-def-color (spec-piece s name))))
    ;; the ghost goes first so the falling piece covers it where they overlap
    (define piece-color (and (game-piece g) (piece-def-color (active-def (game-piece g)))))
    (for ([rc (game-ghost-cells g)])
      (ghost-block dc margin margin cell rc piece-color))
    (for ([rc (game-active-cells g)])
      (grid-block dc margin margin cell rc (piece-def-color (active-def (game-piece g))))))
  (draw-panel dc a visible?))

(define (draw-panel dc a visible?)
  (define s (app-spec a))
  (define g (app-game a))
  (define x (+ margin (* cell (spec-columns s)) margin))
  (define y margin)
  (define small 24)
  (define box (* 4 small))
  (text dc "NEXT" x y text-font (ui a 'dim))
  (rect dc x (+ y 30) box box (ui a 'well) (ui a 'frame))
  (when (and visible? g (game-next-piece g))
    (define def (spec-piece s (game-next-piece g)))
    (define cells (vector-ref (piece-def-rotations def) 0))
    ;; centre the piece's bounding box in the preview box
    (define (offset f) (- (/ box 2) (* small (/ (+ (apply min (map f cells)) (apply max (map f cells)) 1) 2))))
    (for ([rc cells])
      (grid-block dc (+ x (offset cdr)) (+ y 30 (offset car)) small rc (piece-def-color def))))
  (when g
    (for ([label '("SCORE" "LEVEL" "LINES")]
          [value (list (game-score g) (game-level g) (game-lines g))]
          [i (in-naturals)])
      (define ty (+ y 160 (* i 70)))
      (text dc label x ty text-font (ui a 'dim))
      (text dc (number->string value) x (+ ty 24) title-font (ui a 'text))))
  (for ([line '("Arrows move/drop" "Space hard drop" "Z/X rotate" "Esc/P pause")]
        [i (in-naturals)])
    (text dc line x (+ margin (* cell (spec-rows s)) -110 (* i 22)) small-font (ui a 'dim))))

;; A translucent box across the play area; returns the board's centre x.
(define (overlay-box dc a top height)
  (define w (* cell (spec-columns (app-spec a))))
  (rect dc (- margin 3) top (+ w 6) height (ui a 'overlay 0.88) (ui a 'frame))
  (+ margin (/ w 2)))

(define (draw-paused dc a)
  (define y (+ margin 200))
  (define cx (overlay-box dc a y 150))
  (centered dc "PAUSED" cx (+ y 25) title-font (ui a 'accent))
  (centered dc "Esc / P: resume" cx (+ y 80) small-font (ui a 'text))
  (centered dc "Q: quit to menu" cx (+ y 105) small-font (ui a 'text)))

(define (draw-game-over dc a)
  (define y (+ margin 170))
  (define cx (overlay-box dc a y 230))
  (define g (app-game a))
  (define e (app-entry a))
  (centered dc "GAME OVER" cx (+ y 20) title-font (ui a 'accent))
  (centered dc (format "Score ~a" (if g (game-score g) 0)) cx (+ y 65) text-font (ui a 'text))
  (cond
    [e
     (centered dc "New high score!" cx (+ y 105) text-font (ui a 'accent))
     (centered dc "Enter your initials" cx (+ y 132) small-font (ui a 'text))
     (define shown (for/list ([i 3]) (if (< i (string-length e)) (substring e i (add1 i)) "_")))
     (centered dc (string-join shown " ") cx (+ y 155) title-font (ui a 'text))
     (centered dc "Enter: confirm" cx (+ y 200) small-font (ui a 'dim))]
    [else
     (centered dc "Enter or Esc: main menu" cx (+ y 150) small-font (ui a 'dim))]))

(define (draw-main-menu dc a w h)
  (define cx (/ w 2))
  (define pieces (spec-pieces (app-spec a)))
  (centered dc (spec-title (app-spec a)) cx 120 big-font (ui a 'accent))
  ;; a row of sample blocks, one per piece colour
  (for ([p pieces] [i (in-naturals)])
    (block dc (+ (- cx (* 12 (length pieces))) (* i 24)) 200 18 (piece-def-color p)))
  (for ([label (app-menu-labels a)] [i (in-naturals)])
    (define sel? (= i (app-menu-index a)))
    (centered dc (if sel? (string-append "> " label " <") label)
              cx (+ 300 (* i 48)) title-font (ui a (if sel? 'accent 'text))))
  (centered dc "Up/Down: choose   Enter: select" cx (- h 50) small-font (ui a 'dim)))

(define (draw-options dc a w h)
  (centered dc "OPTIONS" (/ w 2) 100 title-font (ui a 'accent))
  (for ([o (spec-options (app-spec a))] [i (in-naturals)])
    (define sel? (= i (app-option-index a)))
    (define y (+ 200 (* i 56)))
    (define clr (ui a (if sel? 'accent 'text)))
    (define v (app-option-display a (option-def-key o)))
    (text dc (string-append (if sel? "> " "  ") (option-def-label o)) 90 y text-font clr)
    (text dc (if sel? (string-append "< " v " >") v) (- w 190) y text-font clr))
  (centered dc "Left/Right or Enter: change   Esc: back" (/ w 2) (- h 50) small-font (ui a 'dim)))

(define (draw-high-scores dc a w h)
  (define xs (list 90 150 (- w 250) (- w 130)))
  (centered dc "HIGH SCORES" (/ w 2) 70 title-font (ui a 'accent))
  (for ([hdr '("#" "NAME" "SCORE" "LEVEL")] [x xs])
    (text dc hdr x 140 small-font (ui a 'dim)))
  (define scores (app-scores a))
  (for ([i (spec-score-keep (app-spec a))])
    (define y (+ 175 (* i 38)))
    (define clr (ui a (if (eqv? i (app-highlight a)) 'accent 'text)))
    (cond
      [(< i (length scores))
       (define e (list-ref scores i))
       (for ([v (list (add1 i) (score-entry-initials e) (score-entry-score e) (score-entry-level e))]
             [x xs])
         (text dc (format "~a" v) x y text-font clr))]
      [else
       (text dc (number->string (add1 i)) (car xs) y text-font clr)
       (text dc "---" (cadr xs) y text-font (ui a 'dim))]))
  (centered dc "Enter or Esc: main menu" (/ w 2) (- h 50) small-font (ui a 'dim)))
