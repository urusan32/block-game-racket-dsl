#lang racket/base
;; The game specification: the data structure that a program written in the
;; Block Game DSL produces. The engine, renderer and audio code read their
;; rules and content from here.

(require racket/list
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

(define (spec-gravity-ms s level) (gravity-ms (spec-gravity s) level))

;; The interval of the band containing level, or #f.
(define (gravity-ms bands level)
  (for/first ([b (in-list bands)] #:when (<= (gravity-band-low b) level (gravity-band-high b)))
    (gravity-band-ms b)))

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

;; Calls f, reporting any error at declaration d.
(define (blame d f . args)
  (with-handlers ([exn:fail? (λ (e) (dsl-error d "~a" (exn-message e)))])
    (apply f args)))

(define (check-known what names known)
  (for ([n names] #:unless (memq n known))
    (dsl-error #f "unknown ~a ~a (known: ~a)" what n known)))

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
  ;; A field of a required declaration whose value is a hash.
  (define (field kind key) (hash-ref (one kind) key))

  ;; pieces
  (define piece-decls (all 'piece))
  (when (null? piece-decls) (dsl-error #f "at least one piece must be declared"))
  (define pieces
    (for/list ([d (in-list piece-decls)])
      (define v (decl-value d))
      (blame d make-piece-def (hash-ref v 'name) (hash-ref v 'color) (hash-ref v 'shape))))
  (define piece-table (for/hash ([p pieces]) (values (piece-def-name p) p)))
  (unless (= (hash-count piece-table) (length pieces))
    (dsl-error #f "two pieces share a name"))

  ;; gravity
  (define gravity (one 'gravity))
  (for ([lvl 30] #:unless (gravity-ms gravity lvl))
    (dsl-error #f "gravity table has no interval for level ~a" lvl))

  (check-known "control action" (map control-action (field 'controls 'bindings)) known-actions)

  (define menu (one 'main-menu))
  (check-known "menu action" (map menu-item-action menu) known-menu-actions)
  (define options (one 'options))
  (for ([k known-option-keys] #:unless (memq k (map option-def-key options)))
    (dsl-error #f "options must include ~a" k))

  ;; audio
  (define sounds
    (for/hash ([d (all 'sound)])
      (values (sfx-def-name (decl-value d)) (decl-value d))))
  (define songs
    (for/hash ([d (all 'song)])
      (define s (decl-value d))
      (blame d check-song s)
      (values (song-def-name s) s)))
  (define music (one 'music (hash)))
  (for ([(k name) music] #:unless (hash-ref songs name #f))
    (dsl-error #f "music for ~a refers to unknown song ~a" k name))

  (spec (one 'title "Block Game")
        (field 'board 'columns) (field 'board 'rows)
        pieces piece-table
        (one 'rotation-kicks '(0))
        gravity
        (field 'soft-drop 'interval) (field 'soft-drop 'points)
        (field 'hard-drop 'points)
        (field 'line-clears 'points) (field 'line-clears 'multiplier)
        (field 'levels 'lines-per-level)
        (field 'controls 'bindings)
        (field 'controls 'repeat-delay) (field 'controls 'repeat-interval)
        menu options
        (field 'high-scores 'file) (field 'high-scores 'keep)
        sounds songs
        (hash-ref music 'menu #f) (hash-ref music 'playing #f)
        (one 'colors (hash))))
