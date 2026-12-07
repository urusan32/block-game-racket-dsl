#lang racket/base
;; The window: turns keyboard events and a frame timer into calls on the
;; app value, draws it, and carries out its effects.

(require racket/class
         racket/gui/base
         "spec.rkt"
         "app.rkt"
         "render.rkt"
         "scores.rkt"
         "audio.rkt")

(provide run-game)

(define (translate-key code)
  (cond
    [(char? code)
     (case code
       [(#\space) 'space]
       [(#\return #\newline) 'enter]
       [(#\backspace #\rubout) 'backspace]
       [(#\u1B) 'escape]
       [else (and (char-alphabetic? code)
                  (char<=? #\a (char-downcase code) #\z)
                  (string->symbol (string (char-downcase code))))])]
    [(memq code '(left right up down escape)) code]
    [(eq? code 'numpad-enter) 'enter]
    [else #f]))

(define (run-game s #:scores-path scores-path)
  (define state (make-app s #:scores (load-scores scores-path (spec-score-keep s))))
  (define audio (start-audio s))
  (define done (make-semaphore 0))
  (define-values (w h) (window-size s))

  (define (shutdown!)
    (audio-stop! audio)
    (semaphore-post done))

  (define frame
    (new (class frame%
           (super-new)
           (define/augment (on-close) (shutdown!)))
         [label (spec-title s)]
         [width w] [height h]
         [style '(no-resize-border)]))

  (define (update! f . args)
    (set! state (apply f state args))
    (define-values (effects next) (app-take-effects state))
    (set! state next)
    (for ([e effects])
      (case (car e)
        [(sfx) (audio-play-sfx! audio (cadr e))]
        [(save-scores) (save-scores! scores-path (cadr e))]
        [(quit) (send frame show #f) (shutdown!)]))
    (define-values (song vol running?) (app-music state))
    (audio-set-music! audio song vol running?))

  (define canvas
    (new (class canvas%
           (super-new)
           (define/override (on-char e)
             (define code (send e get-key-code))
             (if (eq? code 'release)
                 (let ([k (translate-key (send e get-key-release-code))])
                   (when k (update! app-key-up k)))
                 (let ([k (translate-key code)])
                   (when k (update! app-key-down k))))
             (send this refresh)))
         [parent frame]
         [min-width w] [min-height h]
         [paint-callback (λ (c dc) (render-app dc state))]))

  (define last-time (current-inexact-milliseconds))
  (define timer
    (new timer%
         [interval 10]
         [notify-callback
          (λ ()
            (define now (current-inexact-milliseconds))
            (define dt (min 100.0 (- now last-time)))
            (set! last-time now)
            (update! app-advance dt)
            (send canvas refresh))]))

  (update! values)
  (send frame center)
  (send frame show #t)
  (send canvas focus)
  (yield done)
  (send timer stop)
  (exit 0))
