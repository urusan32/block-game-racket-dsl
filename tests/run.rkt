#lang racket/base
;; Runs the Gherkin feature files.
;;   racket tests/run.rkt                       all features
;;   racket tests/run.rkt features/x.feature    selected features

(require racket/runtime-path
         racket/list
         racket/path
         "gherkin.rkt"
         "steps.rkt")

(define-runtime-path features-dir "../features")

(define (all-features)
  (sort (for/list ([f (directory-list features-dir #:build? #t)]
                   #:when (equal? (path-get-extension f) #".feature"))
          f)
        path<?))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define paths (if (null? args) (all-features) args))
  (exit (if (run-features paths make-world) 0 1)))

(module+ test
  (unless (run-features (all-features) make-world)
    (error 'features "some scenarios failed")))
