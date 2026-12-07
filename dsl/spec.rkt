#lang racket/base
;; The game specification: the data structure that a program written in the
;; Block Game DSL produces. The engine, renderer and audio code read their
;; rules and content from here.

(require racket/list
         racket/string
         "pieces.rkt"
         "music.rkt")

(provide (struct-out decl)
         (struct-out spec)
         (struct-out option-def)
         (struct-out menu-item)
         (struct-out control)
         (struct-out gravity-band)
         build-spec
         spec-piece
         spec-gravity-ms
         spec-option
         known-actions
         known-menu-actions
         known-option-keys)

;; One top-level declaration from a DSL program.
(struct decl (kind value srcloc) #:transparent)

(struct option-def (key label range default) #:transparent)
;; range: 'on-off, or (cons low high) for a numeric option
(struct menu-item (label action) #:transparent)
(struct control (key action) #:transparent)
(struct gravity-band (low high ms) #:transparent) ; high may be +inf.0

(struct spec
  (title
   columns rows
   pieces           ; list of piece-def, in declaration order
   piece-table      ; hash name -> piece-def
   kicks            ; list of column offsets tried on rotation
   gravity          ; list of gravity-band
   soft-drop-ms soft-drop-points hard-drop-points
   line-points      ; hash lines -> base points
   multiplier       ; level -> number
   lines-per-level
   controls         ; list of control
   repeat-delay repeat-interval
   main-menu        ; list of menu-item
   options          ; list of option-def
   score-file score-keep
   sounds           ; hash name -> sfx-def
   songs            ; hash name -> song-def
   menu-song game-song
   colors)          ; hash name -> color string (ui colours)
  #:transparent)

(define known-actions
  '(move-left move-right soft-drop hard-drop rotate-cw rotate-ccw pause))
(define known-menu-actions '(start-game high-scores options exit))
(define known-option-keys '(music music-volume sound-effects starting-level))

(define (spec-piece s name)
  (or (hash-ref (spec-piece-table s) name #f)
      (error 'spec-piece "unknown piece: ~a" name)))

(define (spec-gravity-ms s level)
  (or (for/first ([b (in-list (spec-gravity s))]
                  #:when (<= (gravity-band-low b) level (gravity-band-high b)))
        (gravity-band-ms b))
      (error 'spec-gravity-ms "no gravity interval for level ~a" level)))

(define (spec-option s key)
  (for/first ([o (in-list (spec-options s))] #:when (eq? (option-def-key o) key)) o))

;; ---------------------------------------------------------------------------
;; Building and checking a spec from declarations

(define (dsl-error d fmt . args)
  (define loc (and d (decl-srcloc d)))
  (raise-user-error
   (string-append
    (if loc (format "~a:~a: " (or (srcloc-source loc) "?") (or (srcloc-line loc) "?")) "")
    "block game DSL: "
    (apply format fmt args))))

(define (build-spec decls)
  (define (all kind) (filter (λ (d) (eq? (decl-kind d) kind)) decls))
  (define (one kind [default (void)])
    (define ds (all kind))
    (cond [(> (length ds) 1) (dsl-error (second ds) "~a is declared more than once" kind)]
          [(null? ds)
           (if (void? default)
               (dsl-error #f "missing required declaration: ~a" kind)
               default)]
          [else (decl-value (first ds))]))

  (define title (one 'title "Block Game"))
  (define board (one 'board))
  (define columns (hash-ref board 'columns))
  (define rows (hash-ref board 'rows))

  ;; pieces
  (define piece-decls (all 'piece))
  (when (null? piece-decls) (dsl-error #f "at least one piece must be declared"))
  (define pieces
    (for/list ([d (in-list piece-decls)])
      (define v (decl-value d))
      (with-handlers ([exn:fail? (λ (e) (dsl-error d "~a" (exn-message e)))])
        (make-piece-def (hash-ref v 'name) (hash-ref v 'color) (hash-ref v 'shape)))))
  (define piece-table (for/hash ([p pieces]) (values (piece-def-name p) p)))
  (unless (= (hash-count piece-table) (length pieces))
    (dsl-error #f "two pieces share a name"))

  ;; gravity
  (define gravity (one 'gravity))
  (for ([lvl (in-range 0 30)])
    (unless (for/or ([b gravity]) (<= (gravity-band-low b) lvl (gravity-band-high b)))
      (dsl-error #f "gravity table has no interval for level ~a" lvl)))

  (define soft (one 'soft-drop))
  (define hard (one 'hard-drop))
  (define lines (one 'line-clears))
  (define levels (one 'levels))

  ;; controls
  (define controls-decl (one 'controls))
  (for ([c (hash-ref controls-decl 'bindings)])
    (unless (memq (control-action c) known-actions)
      (dsl-error #f "unknown control action ~a (known: ~a)" (control-action c) known-actions)))

  ;; menu and options
  (define menu (one 'main-menu))
  (for ([m menu])
    (unless (memq (menu-item-action m) known-menu-actions)
      (dsl-error #f "unknown menu action ~a (known: ~a)" (menu-item-action m) known-menu-actions)))
  (define options (one 'options))
  (for ([k known-option-keys])
    (unless (for/or ([o options]) (eq? (option-def-key o) k))
      (dsl-error #f "options must include ~a" k)))

  (define scores (one 'high-scores))

  ;; audio
  (define sounds
    (for/hash ([d (all 'sound)])
      (values (sfx-def-name (decl-value d)) (decl-value d))))
  (define songs
    (for/hash ([d (all 'song)])
      (define s (decl-value d))
      (with-handlers ([exn:fail? (λ (e) (dsl-error d "~a" (exn-message e)))])
        (check-song s))
      (values (song-def-name s) s)))
  (define music (one 'music (hash)))
  (for ([(k name) music])
    (unless (hash-ref songs name #f)
      (dsl-error #f "music for ~a refers to unknown song ~a" k name)))

  (spec title columns rows pieces piece-table
        (one 'rotation-kicks '(0))
        gravity
        (hash-ref soft 'interval) (hash-ref soft 'points)
        (hash-ref hard 'points)
        (hash-ref lines 'points) (hash-ref lines 'multiplier)
        (hash-ref levels 'lines-per-level)
        (hash-ref controls-decl 'bindings)
        (hash-ref controls-decl 'repeat-delay) (hash-ref controls-decl 'repeat-interval)
        menu options
        (hash-ref scores 'file) (hash-ref scores 'keep)
        sounds songs
        (hash-ref music 'menu #f) (hash-ref music 'playing #f)
        (one 'colors (hash))))
