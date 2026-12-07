#lang racket/base
;; Starts Block Game.
;;   racket main.rkt            run from source
;;   raco exe -o block-game main.rkt && ./block-game

(require racket/path
         "dsl/spec.rkt"
         "dsl/gui.rkt"
         "game/block-game.rkt")

;; The directory containing this file.
(define here
  (let ([src (variable-reference->module-source (#%variable-reference))])
    (if (path? src)
        (let-values ([(base _n _d) (split-path src)]) base)
        (current-directory))))

;; High scores live next to the game executable. When run with `racket`
;; that's the directory of this file; for a built executable it's the
;; executable's directory.
(define (scores-path)
  (define run-file (find-system-path 'run-file))
  (define name (path->string (or (file-name-from-path run-file) (string->path "racket"))))
  (define dir
    (if (regexp-match? #rx"^(racket|gracket|mred)(-[a-z]+)?(\\.exe)?$" name)
        here
        (let-values ([(base _n _d) (split-path (path->complete-path run-file))])
          (if (path? base) base here))))
  (simplify-path (build-path dir (spec-score-file game))))

(module+ main
  (run-game game #:scores-path (scores-path)))
