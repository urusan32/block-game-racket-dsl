#lang racket/base
;; Step definitions for the feature files. Each scenario gets a fresh world:
;; the application at the main menu, with a private high score file.

(require racket/list
         racket/string
         racket/file
         "gherkin.rkt"
         "../dsl/spec.rkt"
         "../dsl/pieces.rkt"
         "../dsl/engine.rkt"
         "../dsl/app.rkt"
         "../dsl/scores.rkt"
         (rename-in "../game/block-game.rkt" [game the-spec]))

(provide make-world)

(struct world ([app #:mutable]
               [log #:mutable]        ; effects since the current When steps began
               scores-path
               [dealt #:mutable])
  #:transparent)

(define (make-world)
  (define path (make-temporary-file "block-game-scores-~a.txt"))
  (delete-file path)
  (world (make-app the-spec) '() path '()))

;; ---------------------------------------------------------------------------
;; Helpers

(define (update! w f . args)
  (define-values (effects a) (app-take-effects (apply f (world-app w) args)))
  (set-world-app! w a)
  (for ([e effects])
    (when (eq? (car e) 'save-scores)
      (save-scores! (world-scores-path w) (cadr e))))
  (set-world-log! w (append (world-log w) effects)))

;; When steps start a fresh effects log, so Then steps see what they caused.
(define (When* rx proc)
  (When rx (λ (w . rest)
             (unless (eq? (previous-step-kind) 'when) (set-world-log! w '()))
             (apply proc w rest))))

(define (cur-game w)
  (or (app-game (world-app w)) (fail! "there is no game in progress")))

(define (set-game! w g)
  (set-world-app! w (struct-copy app (world-app w) [game g]))
  ;; let the app notice the change (e.g. a game over), without time passing
  (update! w app-advance 0))

(define (key-name->symbol name)
  (define k (string-downcase name))
  (case k
    [("esc") 'escape]
    [("return") 'enter]
    [else (string->symbol k)]))

(define (press! w name)
  (define k (key-name->symbol name))
  (update! w app-key-down k)
  (update! w app-key-up k))

(define screen-names
  (hash "main menu" 'main-menu "playing" 'playing "paused" 'paused
        "game over" 'game-over "high scores" 'high-scores "options" 'options))

(define (screen-symbol name)
  (hash-ref screen-names name (λ () (fail! "unknown screen name ~s" name))))

(define (num s) (string->number s))

(define (board-lines g)
  (define s (game-spec g))
  (define active (game-active-cells g))
  (for/list ([r (spec-rows s)])
    (list->string
     (for/list ([c (spec-columns s)])
       (cond [(member (cons r c) active) #\@]
             [(game-board-ref g r c) #\#]
             [else #\.])))))

(define (doc-lines doc)
  (map string-trim (string-split doc "\n")))

(define (choose-menu! w label)
  (define labels (app-menu-labels (world-app w)))
  (define idx (index-of labels label))
  (unless idx (fail! "no menu item ~s (items: ~a)" label labels))
  (let loop ([n 0])
    (when (> n 20) (fail! "could not reach menu item ~s" label))
    (unless (= (app-menu-index (world-app w)) idx)
      (press! w "down")
      (loop (add1 n))))
  (press! w "enter"))

(define (option-key-for w label)
  (or (for/first ([o (spec-options the-spec)] #:when (string=? (option-def-label o) label))
        (option-def-key o))
      (fail! "no option labelled ~s" label)))

(define (start-game! w)
  (unless (eq? (app-screen (world-app w)) 'main-menu)
    (fail! "a new game starts from the main menu, but the screen is ~a" (app-screen (world-app w))))
  (choose-menu! w "Start"))

(define (played-sounds w)
  (for/list ([e (world-log w)] #:when (eq? (car e) 'sfx)) (cadr e)))

(define (table->entries table)
  (for/list ([row (cdr table)])
    (score-entry (first row) (num (second row)) (num (third row)))))

;; ---------------------------------------------------------------------------
;; Given

(Given #px"^the pieces come in the order \"([A-Z ]+)\"$"
       (λ (w order)
         (update! w app-set-piece-order (map string->symbol (string-split order)))))

(Given #px"^the option \"([^\"]+)\" is \"([^\"]+)\"$"
       (λ (w label value)
         (define v (cond [(equal? value "On") #t] [(equal? value "Off") #f] [else (num value)]))
         (update! w app-set-option (option-key-for w label) v)))

(Given #px"^a new game$" (λ (w) (start-game! w)))

(Given #px"^a new game at level (\\d+)$"
       (λ (w lvl)
         (update! w app-set-option 'starting-level (num lvl))
         (start-game! w)))

(define (set-board-rows! w lines where)
  (define g (cur-game w))
  (define s (game-spec g))
  (define filler (piece-def-name (car (spec-pieces s))))
  (for ([line lines] #:unless (= (string-length line) (spec-columns s)))
    (fail! "board row ~s should be ~a characters wide" line (spec-columns s)))
  (define top (if (eq? where 'top) 0 (- (spec-rows s) (length lines))))
  (set-game! w (struct-copy game g
                            [board (for*/hash ([(line r) (in-indexed lines)]
                                               [(ch c) (in-indexed line)]
                                               #:unless (char=? ch #\.))
                                     (values (cons (+ top r) c) filler))])))

(Given #px"^the bottom rows of the board are:$"
       (λ (w doc) (set-board-rows! w (doc-lines doc) 'bottom)))

(Given #px"^the top rows of the board are:$"
       (λ (w doc) (set-board-rows! w (doc-lines doc) 'top)))

(Given #px"^the bottom (\\d+) rows? (?:is|are) full except column (\\d+)$"
       (λ (w n col)
         (define cols (spec-columns (game-spec (cur-game w))))
         (define line (list->string (for/list ([c cols]) (if (= c (num col)) #\. #\#))))
         (set-board-rows! w (for/list ([_ (num n)]) line) 'bottom)))

(Given #px"^the current piece is \"([A-Z])\"$"
       (λ (w name)
         (set-game! w (game-with-piece (cur-game w) (string->symbol name)))))

(Given #px"^the player has scored (\\d+) points$"
       (λ (w pts) (set-game! w (struct-copy game (cur-game w) [score (num pts)]))))

(Given #px"^the player has cleared (\\d+) lines$"
       (λ (w n)
         (set-game! w (struct-copy game (cur-game w) [lines (num n)]))))

;; Ends the game: the stack is filled to the top (no complete rows, so
;; nothing clears), the falling piece locks on the next tick and the next
;; piece has nowhere to appear.
(define (end-game! w score level)
  (define s the-spec)
  (set-board-rows! w (for/list ([_ (spec-rows s)])
                       (string-append "." (make-string (sub1 (spec-columns s)) #\#)))
                   'top)
  (define g (cur-game w))
  (set-game! w (struct-copy game g
                            [score (or score (game-score g))]
                            [start-level (or level (game-start-level g))]
                            [lines (if level 0 (game-lines g))]))
  (update! w app-advance (game-interval (cur-game w))))

(Given #px"^the game ended with a score of (\\d+) at level (\\d+)$"
       (λ (w score level)
         (start-game! w)
         (end-game! w (num score) (num level))))

(Given #px"^the high score file contains:$"
       (λ (w doc)
         (call-with-output-file (world-scores-path w) #:exists 'truncate/replace
           (λ (out) (write-string (string-append doc "\n") out)))
         (update! w app-set-scores (load-scores (world-scores-path w) (spec-score-keep the-spec)))))

(Given #px"^the high score list is:$"
       (λ (w table) (update! w app-set-scores (table->entries table))))

(Given #px"^there is no high score file$"
       (λ (w)
         (when (file-exists? (world-scores-path w)) (delete-file (world-scores-path w)))
         (update! w app-set-scores (load-scores (world-scores-path w) (spec-score-keep the-spec)))))

(Given #px"^I am on the \"([^\"]+)\" screen$"
       (λ (w name)
         (case (screen-symbol name)
           [(main-menu) (void)]
           [(high-scores) (choose-menu! w "High Scores")]
           [(options) (choose-menu! w "Options")]
           [(playing) (start-game! w)]
           [(paused) (start-game! w) (press! w "Esc")]
           [else (fail! "can't go to the ~a screen directly" name)])
         (expect-equal (app-screen (world-app w)) (screen-symbol name) "screen")))

(Given #px"^I press \"([^\"]+)\"$" (λ (w key) (press! w key)))

;; ---------------------------------------------------------------------------
;; When

(When* #px"^I press \"([^\"]+)\"$" (λ (w key) (press! w key)))

(When* #px"^I press \"([^\"]+)\" (\\d+) times$"
       (λ (w key n) (for ([_ (num n)]) (press! w key))))

(When* #px"^I hold \"([^\"]+)\"$"
       (λ (w key) (update! w app-key-down (key-name->symbol key))))

(When* #px"^I release \"([^\"]+)\"$"
       (λ (w key) (update! w app-key-up (key-name->symbol key))))

(When* #px"^I hold \"([^\"]+)\" for (\\d+) ms$"
       (λ (w key ms)
         (update! w app-key-down (key-name->symbol key))
         (update! w app-advance (num ms))
         (update! w app-key-up (key-name->symbol key))))

(When* #px"^(\\d+) ms pass(?:es)?$"
       (λ (w ms) (update! w app-advance (num ms))))

(When* #px"^(\\d+) gravity ticks? pass(?:es)?$"
       (λ (w n)
         (for ([_ (num n)])
           (update! w app-advance (game-interval (cur-game w))))))

(When* #px"^I choose \"([^\"]+)\" from the main menu$"
       (λ (w label) (choose-menu! w label)))

(When* #px"^I type \"([^\"]*)\"$"
       (λ (w text)
         (for ([ch text])
           (press! w (string ch)))))

(When* #px"^I start a new game$" (λ (w) (start-game! w)))

(When* #px"^the stack reaches the top$" (λ (w) (end-game! w #f #f)))

(When* #px"^(\\d+) pieces are dealt$"
       (λ (w n) (set-world-dealt! w (deal-pieces (make-bag-refill the-spec) (num n)))))

;; ---------------------------------------------------------------------------
;; Then

(define (check-board-rows w doc which)
  (define want (doc-lines doc))
  (define all (board-lines (cur-game w)))
  (define got (if (eq? which 'top)
                  (take all (length want))
                  (take-right all (length want))))
  (expect-equal (string-join got "\n") (string-join want "\n")
                (format "~a rows of the board (@ = falling piece, # = locked)" which)))

(Then #px"^the bottom rows of the board are:$" (λ (w doc) (check-board-rows w doc 'bottom)))
(Then #px"^the top rows of the board are:$" (λ (w doc) (check-board-rows w doc 'top)))

(Then #px"^the score is (\\d+)$"
      (λ (w n) (expect-equal (game-score (cur-game w)) (num n) "score")))
(Then #px"^the level is (\\d+)$"
      (λ (w n) (expect-equal (game-level (cur-game w)) (num n) "level")))
(Then #px"^the lines cleared count is (\\d+)$"
      (λ (w n) (expect-equal (game-lines (cur-game w)) (num n) "lines cleared")))

(Then #px"^the current piece is \"([A-Z])\"$"
      (λ (w name)
        (define p (game-piece (cur-game w)))
        (expect-equal (and p (symbol->string (piece-def-name (active-def p)))) name "current piece")))

(Then #px"^the next piece is \"([A-Z])\"$"
      (λ (w name)
        (expect-equal (symbol->string (game-next-piece (cur-game w))) name "next piece")))

(define (piece-cells w which)
  ((if (equal? which "ghost") game-ghost-cells game-active-cells) (cur-game w)))

(Then #px"^the (current|ghost) piece is in columns (\\d+) to (\\d+)$"
      (λ (w which lo hi)
        (define cols (map cdr (piece-cells w which)))
        (expect-equal (list (apply min cols) (apply max cols)) (list (num lo) (num hi))
                      (format "columns of the ~a piece" which))))

(Then #px"^the (current|ghost) piece is in rows (\\d+) to (\\d+)$"
      (λ (w which lo hi)
        (define rows (map car (piece-cells w which)))
        (expect-equal (list (apply min rows) (apply max rows)) (list (num lo) (num hi))
                      (format "rows of the ~a piece" which))))

(Then #px"^the ghost piece has the same shape as the current piece$"
      (λ (w)
        (define (normalize cells)
          (define r0 (apply min (map car cells)))
          (sort (for/list ([rc cells]) (cons (- (car rc) r0) (cdr rc)))
                (λ (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))
        (expect-equal (normalize (piece-cells w "ghost")) (normalize (piece-cells w "current"))
                      "ghost shape")))

(Then #px"^there is no ghost piece$"
      (λ (w) (expect-equal (piece-cells w "ghost") '() "ghost cells")))

(Then #px"^the gravity interval is (\\d+) ms$"
      (λ (w ms) (expect-equal (game-interval (cur-game w)) (num ms) "gravity interval")))

(Then #px"^the game is over$"
      (λ (w)
        (expect-equal (game-over? (cur-game w)) #t "game over")
        (expect-equal (app-screen (world-app w)) 'game-over "screen")))

(Then #px"^the game is not over$"
      (λ (w) (expect-equal (game-over? (cur-game w)) #f "game over")))

(Then #px"^the screen is \"([^\"]+)\"$"
      (λ (w name) (expect-equal (app-screen (world-app w)) (screen-symbol name) "screen")))

(Then #px"^the play area is (hidden|shown)$"
      (λ (w which)
        (expect-equal (app-play-area-visible? (world-app w)) (equal? which "shown")
                      "play area visible")))

(Then #px"^the sound \"([^\"]+)\" is played$"
      (λ (w name)
        (unless (member (string->symbol name) (played-sounds w))
          (fail! "sound ~a was not played; played: ~a" name (played-sounds w)))))

(Then #px"^the sound \"([^\"]+)\" is not played$"
      (λ (w name)
        (when (member (string->symbol name) (played-sounds w))
          (fail! "sound ~a was played" name))))

(Then #px"^no sound is played$"
      (λ (w) (expect-equal (played-sounds w) '() "sounds played")))

(Then #px"^the music is \"([^\"]+)\"$"
      (λ (w name)
        (define-values (song vol running?) (app-music (world-app w)))
        (expect-equal (and song running? (symbol->string song)) name "music playing")))

(Then #px"^the music is paused$"
      (λ (w)
        (define-values (song vol running?) (app-music (world-app w)))
        (expect-equal (and song (not running?)) #t "music paused")))

(Then #px"^no music plays$"
      (λ (w)
        (define-values (song vol running?) (app-music (world-app w)))
        (expect-equal (and song running? #t) #f "music playing")))

(Then #px"^the music volume is (\\d+)%$"
      (λ (w pct)
        (define-values (song vol running?) (app-music (world-app w)))
        (expect-equal (inexact->exact (round (* 100 vol))) (num pct) "music volume")))

(Then #px"^the menu selection is \"([^\"]+)\"$"
      (λ (w label)
        (expect-equal (list-ref (app-menu-labels (world-app w)) (app-menu-index (world-app w)))
                      label "selected menu item")))

(Then #px"^the main menu items are \"([^\"]+)\"$"
      (λ (w items)
        (expect-equal (string-join (app-menu-labels (world-app w)) ", ") items "menu items")))

(Then #px"^the option \"([^\"]+)\" is \"([^\"]+)\"$"
      (λ (w label value)
        (expect-equal (app-option-display (world-app w) (option-key-for w label)) value
                      (format "option ~a" label))))

(Then #px"^the selected option is \"([^\"]+)\"$"
      (λ (w label)
        (define o (list-ref (spec-options the-spec) (app-option-index (world-app w))))
        (expect-equal (option-def-label o) label "selected option")))

(Then #px"^the player is asked for initials$"
      (λ (w) (expect-equal (app-qualified? (world-app w)) #t "asked for initials")))

(Then #px"^the player is not asked for initials$"
      (λ (w) (expect-equal (app-qualified? (world-app w)) #f "asked for initials")))

(Then #px"^the initials entered so far are \"([A-Z]*)\"$"
      (λ (w s) (expect-equal (app-entry (world-app w)) s "initials")))

(Then #px"^the high score list is:$"
      (λ (w table)
        (define got (for/list ([e (app-scores (world-app w))])
                      (list (score-entry-initials e)
                            (number->string (score-entry-score e))
                            (number->string (score-entry-level e)))))
        (expect-equal got (cdr table) "high score list")))

(Then #px"^the high score list is empty$"
      (λ (w) (expect-equal (app-scores (world-app w)) '() "high score list")))

(Then #px"^entry (\\d+) of the high score list is highlighted$"
      (λ (w n) (expect-equal (app-highlight (world-app w)) (sub1 (num n)) "highlighted entry")))

(Then #px"^the high score file contains:$"
      (λ (w doc)
        (unless (file-exists? (world-scores-path w)) (fail! "the high score file was not written"))
        (expect-equal (string-join (map string-trim (file->lines (world-scores-path w))) "\n")
                      (string-join (doc-lines doc) "\n")
                      "high score file")))

(Then #px"^the high score file is not written$"
      (λ (w)
        (expect-equal (for/or ([e (world-log w)]) (eq? (car e) 'save-scores)) #f
                      "high scores saved")))

(Then #px"^the game exits$"
      (λ (w)
        (unless (member '(quit) (world-log w)) (fail! "the game did not exit"))))

(Then #px"^every group of 7 dealt pieces contains each shape exactly once$"
      (λ (w)
        (define shapes (sort (map piece-def-name (spec-pieces the-spec)) symbol<?))
        (define dealt (world-dealt w))
        (when (null? dealt) (fail! "no pieces were dealt"))
        (for ([i (in-range 0 (length dealt) 7)])
          (define group (take (drop dealt i) 7))
          (expect-equal (sort group symbol<?) shapes (format "pieces ~a to ~a" (+ i 1) (+ i 7))))))

(Then #px"^the dealt pieces are not all in the same order$"
      (λ (w)
        (define dealt (world-dealt w))
        (define groups (for/list ([i (in-range 0 (length dealt) 7)]) (take (drop dealt i) 7)))
        (when (andmap (λ (g) (equal? g (car groups))) groups)
          (fail! "every group came in the same order: ~a" (car groups)))))
