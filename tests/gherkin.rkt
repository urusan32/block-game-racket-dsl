#lang racket/base
;; A small Gherkin runner: parses .feature files and runs their scenarios
;; against step definitions.
;;
;; Supported: Feature, Background, Scenario / Example, Scenario Outline /
;; Scenario Template with Examples, Given / When / Then / And / But / *,
;; doc strings ("""), data tables (| a | b |), tags and comments.
;;
;; Step definitions are registered per keyword (Given, When or Then); And and
;; But steps use the keyword of the step before them.

(require racket/list
         racket/string
         racket/port
         racket/format)

(provide Given When Then
         current-step-kind previous-step-kind
         parse-feature-file
         run-features
         fail!
         expect-equal)

;; ---------------------------------------------------------------------------
;; Step definitions

(struct step-def (kind rx proc))
(define step-defs '())

(define (register! kind rx proc)
  (set! step-defs (append step-defs (list (step-def kind rx proc)))))

(define (Given rx proc) (register! 'given rx proc))
(define (When rx proc) (register! 'when rx proc))
(define (Then rx proc) (register! 'then rx proc))

(define current-step-kind (make-parameter #f))
(define previous-step-kind (make-parameter #f))

(struct exn:step-failed exn:fail ())

(define (fail! fmt . args)
  (raise (exn:step-failed (apply format fmt args) (current-continuation-marks))))

(define (expect-equal actual expected what)
  (unless (equal? actual expected)
    (fail! "~a: expected ~a but got ~a" what (show expected) (show actual))))

(define (show v)
  (if (and (string? v) (regexp-match? #rx"\n" v))
      (string-append "\n" (indent v) "\n")
      (~s v)))

(define (indent s)
  (string-join (map (λ (l) (string-append "        " l)) (string-split s "\n" #:trim? #f)) "\n"))

;; ---------------------------------------------------------------------------
;; Parsing

(struct feature (name file background scenarios) #:transparent)
(struct scenario (name line steps) #:transparent)
(struct step (keyword kind text arg line) #:transparent)
;; arg: #f, a doc string, or a table (list of rows, each a list of strings)

(define step-keywords '("Given" "When" "Then" "And" "But" "*"))

(define (parse-feature-file path)
  (define lines (list->vector (call-with-input-file path port->lines)))
  (define n (vector-length lines))
  (define name #f)
  (define background '())
  (define scenarios '())       ; reversed; each (vector kind name line steps examples)
  (define target #f)           ; 'background or 'scenario
  (define in-examples? #f)
  (define last-kind #f)

  (define (current-steps)
    (if (eq? target 'background) background (vector-ref (car scenarios) 3)))
  (define (set-current-steps! s)
    (if (eq? target 'background)
        (set! background s)
        (vector-set! (car scenarios) 3 s)))

  (define (add-step! st) (set-current-steps! (append (current-steps) (list st))))

  (define (update-last-step! f)
    (define steps (current-steps))
    (when (null? steps) (error 'gherkin "~a:~a: table or doc string without a step" path))
    (set-current-steps! (append (drop-right steps 1) (list (f (last steps))))))

  (define (table-row str)
    (define inner (substring str 1 (max 1 (- (string-length str) 1))))
    (map string-trim (string-split inner "|" #:trim? #f)))

  (let loop ([i 0])
    (when (< i n)
      (define raw (vector-ref lines i))
      (define line (string-trim raw))
      (define lineno (add1 i))
      (define (starts? p) (string-prefix? line p))
      (define (after p) (string-trim (substring line (string-length p))))
      (cond
        [(or (string=? line "") (starts? "#") (starts? "@")) (loop (add1 i))]
        [(starts? "\"\"\"")
         ;; doc string
         (define col (- (string-length raw) (string-length (string-trim raw #:right? #f))))
         (define-values (body next)
           (let collect ([j (add1 i)] [acc '()])
             (when (>= j n) (error 'gherkin "~a:~a: unterminated doc string" path lineno))
             (define l (vector-ref lines j))
             (if (string-prefix? (string-trim l) "\"\"\"")
                 (values (reverse acc) (add1 j))
                 (collect (add1 j)
                          (cons (if (>= (string-length l) col)
                                    (let ([lead (substring l 0 col)])
                                      (if (string=? (string-trim lead) "")
                                          (substring l col)
                                          (string-trim l #:right? #f)))
                                    (string-trim l))
                                acc)))))
         (update-last-step! (λ (st) (struct-copy step st [arg (string-join body "\n")])))
         (loop next)]
        [(starts? "|")
         (define row (table-row line))
         (cond
           [in-examples?
            (define sc (car scenarios))
            (vector-set! sc 4 (append (vector-ref sc 4) (list row)))]
           [else
            (update-last-step!
             (λ (st) (struct-copy step st [arg (append (or (step-arg st) '()) (list row))])))])
         (loop (add1 i))]
        [(starts? "Feature:") (set! name (after "Feature:")) (loop (add1 i))]
        [(starts? "Rule:") (loop (add1 i))]
        [(starts? "Background:") (set! target 'background) (set! in-examples? #f) (loop (add1 i))]
        [(or (starts? "Scenario Outline:") (starts? "Scenario Template:"))
         (set! scenarios (cons (vector 'outline (after (if (starts? "Scenario Outline:")
                                                           "Scenario Outline:"
                                                           "Scenario Template:"))
                                       lineno '() '())
                               scenarios))
         (set! target 'scenario) (set! in-examples? #f) (loop (add1 i))]
        [(or (starts? "Scenario:") (starts? "Example:"))
         (set! scenarios (cons (vector 'plain (after (if (starts? "Scenario:") "Scenario:" "Example:"))
                                       lineno '() '())
                               scenarios))
         (set! target 'scenario) (set! in-examples? #f) (loop (add1 i))]
        [(or (starts? "Examples:") (starts? "Scenarios:"))
         (set! in-examples? #t) (loop (add1 i))]
        [(for/first ([k step-keywords] #:when (string-prefix? line (string-append k " "))) k)
         => (λ (k)
              (unless target (error 'gherkin "~a:~a: step outside a scenario" path lineno))
              (define kind
                (case k
                  [("Given") 'given] [("When") 'when] [("Then") 'then]
                  [else (or last-kind 'given)]))
              (set! last-kind kind)
              (add-step! (step k kind (after k) #f lineno))
              (loop (add1 i)))]
        [else (loop (add1 i))]))) ; description text

  (feature name path background
           (append*
            (for/list ([sc (reverse scenarios)])
              (case (vector-ref sc 0)
                [(plain) (list (scenario (vector-ref sc 1) (vector-ref sc 2) (vector-ref sc 3)))]
                [(outline) (expand-outline sc)])))))

(define (expand-outline sc)
  (define table (vector-ref sc 4))
  (when (null? table) (error 'gherkin "scenario outline ~s has no examples" (vector-ref sc 1)))
  (define header (car table))
  (for/list ([row (cdr table)] [i (in-naturals 1)])
    (define (subst s)
      (for/fold ([s s]) ([h header] [v row])
        (string-replace s (string-append "<" h ">") v)))
    (define (subst-arg a)
      (cond [(string? a) (subst a)]
            [(list? a) (map (λ (r) (map subst r)) a)]
            [else a]))
    (scenario (format "~a (example ~a: ~a)" (vector-ref sc 1) i (string-join row ", "))
              (vector-ref sc 2)
              (for/list ([st (vector-ref sc 3)])
                (struct-copy step st [text (subst (step-text st))] [arg (subst-arg (step-arg st))])))))

;; ---------------------------------------------------------------------------
;; Running

(define (find-def st)
  (define matches
    (for*/list ([d step-defs]
                #:when (eq? (step-def-kind d) (step-kind st))
                [m (in-value (regexp-match (step-def-rx d) (step-text st)))]
                #:when m)
      (cons d (cdr m))))
  (cond
    [(null? matches) (fail! "undefined step: ~a ~a" (step-keyword st) (step-text st))]
    [(> (length matches) 1) (fail! "ambiguous step: ~a" (step-text st))]
    [else (car matches)]))

(define (run-step world st prev-kind)
  (define m (find-def st))
  (define proc (step-def-proc (car m)))
  (define args (append (list world) (cdr m) (if (step-arg st) (list (step-arg st)) '())))
  (unless (procedure-arity-includes? proc (length args))
    (fail! "step ~s takes ~a arguments but was given ~a~a"
           (step-text st) (procedure-arity proc) (length args)
           (if (step-arg st) " (including its doc string or table)" "")))
  (parameterize ([current-step-kind (step-kind st)]
                 [previous-step-kind prev-kind])
    (apply proc args)))

;; Runs every scenario; make-world creates fresh state for each one.
;; Returns #t when everything passed.
(define (run-features paths make-world #:out [out (current-output-port)])
  (define passed 0)
  (define failed 0)
  (define step-count 0)
  (for ([path paths])
    (define f (parse-feature-file path))
    (fprintf out "\nFeature: ~a\n" (feature-name f))
    (for ([sc (feature-scenarios f)])
      (define world (make-world))
      (define all-steps (append (feature-background f) (scenario-steps sc)))
      (define failure
        (let loop ([steps all-steps] [prev #f])
          (cond
            [(null? steps) #f]
            [else
             (define st (car steps))
             (set! step-count (add1 step-count))
             (define err
               (with-handlers ([exn:fail? (λ (e) e)])
                 (run-step world st prev)
                 #f))
             (if err (cons st err) (loop (cdr steps) (step-kind st)))])))
      (cond
        [failure
         (set! failed (add1 failed))
         (define st (car failure))
         (define e (cdr failure))
         (fprintf out "  FAIL  ~a  (~a:~a)\n" (scenario-name sc) path (scenario-line sc))
         (fprintf out "        at step: ~a ~a  (line ~a)\n" (step-keyword st) (step-text st) (step-line st))
         (fprintf out "        ~a\n" (exn-message e))
         (unless (exn:step-failed? e)
           (for ([ctx (continuation-mark-set->context (exn-continuation-marks e))]
                 [_ (in-range 6)])
             (fprintf out "          ~s\n" ctx)))]
        [else
         (set! passed (add1 passed))
         (fprintf out "  ok    ~a\n" (scenario-name sc))])))
  (fprintf out "\n~a scenarios: ~a passed, ~a failed (~a steps run)\n"
           (+ passed failed) passed failed step-count)
  (zero? failed))
