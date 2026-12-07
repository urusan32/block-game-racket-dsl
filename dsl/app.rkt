#lang racket/base
;; The whole application as a value: screens, menus, options, high scores
;; and the game in progress. Input comes in as key presses/releases and
;; elapsed time; side effects (sounds, saving scores, quitting) are returned
;; as a list of effects for the front end to carry out.
;;
;; Keys are symbols: left right up down space enter escape backspace,
;; and lowercase letters a..z.

(require racket/list
         racket/string
         "spec.rkt"
         "engine.rkt"
         "scores.rkt")

(provide (struct-out app)
         make-app
         app-key-down
         app-key-up
         app-advance
         app-take-effects
         app-set-scores
         app-set-piece-order
         app-set-option
         app-option-value
         app-option-display
         app-music
         app-play-area-visible?
         app-menu-labels
         app-qualified?)

(struct app
  (spec
   screen        ; main-menu playing paused game-over high-scores options
   menu-index option-index
   game          ; current game or #f
   held          ; keys held during play
   das           ; #f or (vector key dx ms-until-next-move)
   scores        ; list of score-entry
   entry         ; initials being typed on the game over screen, or #f
   highlight     ; index of the new high score, or #f
   options       ; hash option-key -> value
   piece-order   ; #f for the random bag, or a list of piece names (tests)
   effects)      ; most recent first
  #:transparent)

(define (make-app s #:scores [scores '()])
  (app s 'main-menu 0 0 #f '() #f
       (rank-scores scores (spec-score-keep s))
       #f #f
       (for/hash ([o (spec-options s)]) (values (option-def-key o) (option-def-default o)))
       #f '()))

(define (effect a . e) (struct-copy app a [effects (cons e (app-effects a))]))

(define (app-take-effects a)
  (values (reverse (app-effects a)) (struct-copy app a [effects '()])))

(define (app-set-scores a entries)
  (struct-copy app a [scores (rank-scores entries (spec-score-keep (app-spec a)))]))

(define (app-set-piece-order a names) (struct-copy app a [piece-order names]))

(define (app-option-value a key) (hash-ref (app-options a) key))

(define (app-set-option a key v)
  (struct-copy app a [options (hash-set (app-options a) key v)]))

(define (app-option-display a key)
  (define v (app-option-value a key))
  (cond [(eq? v #t) "On"] [(eq? v #f) "Off"] [else (number->string v)]))

(define (app-menu-labels a) (map menu-item-label (spec-main-menu (app-spec a))))

(define (app-play-area-visible? a)
  (and (app-game a) (memq (app-screen a) '(playing game-over)) #t))

(define (app-qualified? a) (and (app-entry a) #t))

;; Which music should play: (values song-name-or-#f volume-0-to-1 running?)
(define (app-music a)
  (define s (app-spec a))
  (define vol (/ (app-option-value a 'music-volume) 10.0))
  (cond
    [(not (app-option-value a 'music)) (values #f vol #f)]
    [else
     (case (app-screen a)
       [(playing) (values (spec-game-song s) vol #t)]
       [(paused) (values (spec-game-song s) vol #f)]
       [(game-over) (values #f vol #f)]
       [else (values (spec-menu-song s) vol #t)])]))

;; ---------------------------------------------------------------------------
;; Helpers

(define (sfx a name)
  (if (and (app-option-value a 'sound-effects)
           (hash-ref (spec-sounds (app-spec a)) name #f))
      (effect a 'sfx name)
      a))

(define (key-action a key)
  (for/first ([c (spec-controls (app-spec a))] #:when (eq? (control-key c) key))
    (control-action c)))

(define (letter? key)
  (define s (symbol->string key))
  (and (= (string-length s) 1) (char<=? #\a (string-ref s 0) #\z)))

(define (go a screen) (struct-copy app a [screen screen]))

;; ---------------------------------------------------------------------------
;; Starting and ending a game

(define (start-game a)
  (define s (app-spec a))
  (define refill (if (app-piece-order a)
                     (make-sequence-refill (app-piece-order a))
                     (make-bag-refill s)))
  (sync-game
   (struct-copy app a
                [screen 'playing]
                [game (new-game s #:start-level (app-option-value a 'starting-level)
                                #:refill refill)]
                [held '()] [das #f] [entry #f] [highlight #f])))

;; Turn game events into sound effects and notice the end of the game.
(define (sync-game a)
  (define-values (events g) (game-take-events (app-game a)))
  (define a2 (for/fold ([a (struct-copy app a [game g])]) ([ev events]) (sfx a ev)))
  (if (and (game-over? g) (eq? (app-screen a2) 'playing))
      (let ([keep (spec-score-keep (app-spec a2))])
        (struct-copy app a2
                     [screen 'game-over] [held '()] [das #f]
                     [entry (and (qualifies? (app-scores a2) (game-score g) keep) "")]))
      a2))

(define (with-game a f . args)
  (sync-game (struct-copy app a [game (apply f (app-game a) args)])))

;; ---------------------------------------------------------------------------
;; Key presses

(define (app-key-down a key)
  (case (app-screen a)
    [(main-menu) (main-menu-key a key)]
    [(playing) (playing-key-down a key)]
    [(paused) (paused-key a key)]
    [(game-over) (game-over-key a key)]
    [(high-scores) (if (memq key '(enter escape))
                       (struct-copy app a [screen 'main-menu] [highlight #f])
                       a)]
    [(options) (options-key a key)]
    [else a]))

(define (app-key-up a key)
  (cond
    [(and (eq? (app-screen a) 'playing) (memq key (app-held a)))
     (define held (remq key (app-held a)))
     (define a2 (struct-copy app a [held held]))
     (define a3
       (if (and (app-das a2) (eq? (vector-ref (app-das a2) 0) key))
           (struct-copy app a2 [das (resume-das a2 held)])
           a2))
     (if (and (eq? (key-action a key) 'soft-drop)
              (not (for/or ([k held]) (eq? (key-action a k) 'soft-drop))))
         (with-game a3 game-set-soft-drop #f)
         a3)]
    [else a]))

;; When one direction key is released while the other is still held,
;; the held one takes over (after the usual delay).
(define (resume-das a held)
  (for/first ([k held] #:when (memq (key-action a k) '(move-left move-right)))
    (vector k (if (eq? (key-action a k) 'move-left) -1 1) (spec-repeat-delay (app-spec a)))))

(define (playing-key-down a key)
  (define action (key-action a key))
  (cond
    [(memq key (app-held a)) a] ; keyboard auto-repeat: ignore
    [else
     (define a2 (struct-copy app a [held (cons key (app-held a))]))
     (case action
       [(move-left move-right)
        (define dx (if (eq? action 'move-left) -1 1))
        (with-game (struct-copy app a2 [das (vector key dx (spec-repeat-delay (app-spec a)))])
                   game-move dx)]
       [(soft-drop) (with-game a2 game-set-soft-drop #t)]
       [(hard-drop) (with-game a2 game-hard-drop)]
       [(rotate-cw) (with-game a2 game-rotate 1)]
       [(rotate-ccw) (with-game a2 game-rotate -1)]
       [(pause)
        (define g (game-set-soft-drop (app-game a) #f))
        (struct-copy app a [screen 'paused] [held '()] [das #f] [game g])]
       [else a2])]))

(define (paused-key a key)
  (cond
    [(eq? (key-action a key) 'pause) (go a 'playing)]
    [(eq? key 'q) (struct-copy app a [screen 'main-menu] [game #f])]
    [else a]))

(define (game-over-key a key)
  (define entry (app-entry a))
  (cond
    [(not entry)
     (if (memq key '(enter escape)) (struct-copy app a [screen 'main-menu] [game #f]) a)]
    [(and (letter? key) (< (string-length entry) 3))
     (struct-copy app a [entry (string-append entry (string-upcase (symbol->string key)))])]
    [(and (eq? key 'backspace) (positive? (string-length entry)))
     (struct-copy app a [entry (substring entry 0 (sub1 (string-length entry)))])]
    [(and (eq? key 'enter) (= (string-length entry) 3))
     (define g (app-game a))
     (define-values (scores idx)
       (insert-score (app-scores a) (score-entry entry (game-score g) (game-level g))
                     (spec-score-keep (app-spec a))))
     (effect (struct-copy app a [screen 'high-scores] [scores scores] [highlight idx]
                          [entry #f] [game #f])
             'save-scores scores)]
    [else a]))

(define (main-menu-key a key)
  (define items (spec-main-menu (app-spec a)))
  (define n (length items))
  (define i (app-menu-index a))
  (case key
    [(up) (struct-copy app a [menu-index (modulo (sub1 i) n)])]
    [(down) (struct-copy app a [menu-index (modulo (add1 i) n)])]
    [(enter)
     (case (menu-item-action (list-ref items i))
       [(start-game) (start-game a)]
       [(high-scores) (struct-copy app a [screen 'high-scores] [highlight #f])]
       [(options) (struct-copy app a [screen 'options] [option-index 0])]
       [(exit) (effect a 'quit)]
       [else a])]
    [else a]))

(define (options-key a key)
  (define opts (spec-options (app-spec a)))
  (define n (length opts))
  (define i (app-option-index a))
  (define o (list-ref opts i))
  (case key
    [(up) (struct-copy app a [option-index (modulo (sub1 i) n)])]
    [(down) (struct-copy app a [option-index (modulo (add1 i) n)])]
    [(left) (change-option a o -1 #f)]
    [(right) (change-option a o 1 #f)]
    [(enter) (change-option a o 1 #t)]
    [(escape) (go a 'main-menu)]
    [else a]))

(define (change-option a o delta wrap?)
  (define key (option-def-key o))
  (define v (app-option-value a key))
  (define range (option-def-range o))
  (define new
    (cond
      [(eq? range 'on-off) (not v)]
      [else
       (define lo (car range))
       (define hi (cdr range))
       (define x (+ v delta))
       (cond [(<= lo x hi) x]
             [wrap? (if (> x hi) lo hi)]
             [else v])]))
  (app-set-option a key new))

;; ---------------------------------------------------------------------------
;; Time

(define (app-advance a ms)
  (cond
    [(eq? (app-screen a) 'playing)
     (define a2 (advance-das a ms))
     (if (eq? (app-screen a2) 'playing)
         (with-game a2 game-advance ms)
         a2)]
    [else a]))

(define (advance-das a ms)
  (define das (app-das a))
  (cond
    [(not das) a]
    [else
     (define interval (spec-repeat-interval (app-spec a)))
     (let loop ([a a] [t (- (vector-ref das 2) ms)])
       (if (and (<= t 0) (eq? (app-screen a) 'playing))
           (loop (with-game a game-move (vector-ref das 1)) (+ t interval))
           (struct-copy app a [das (vector (vector-ref das 0) (vector-ref das 1) t)])))]))
