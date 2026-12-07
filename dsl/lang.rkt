#lang racket/base
;; The Block Game DSL.
;;
;; A game is a module written as
;;
;;     #lang s-exp "path/to/dsl/lang.rkt"
;;     (title "...")
;;     (board #:columns 10 #:rows 20)
;;     (piece T #:color "#9b6bdf" ".#." "###" "...")
;;     ...
;;
;; Each top-level declaration describes one part of the game: the board,
;; the pieces, timing, scoring, controls, menus, options, high scores, sound
;; effects and music. The module collects its declarations into a checked
;; game specification and exports it as `game`. Ordinary Racket definitions
;; can be mixed in (e.g. to share a melody between voices).
;;
;; See game/block-game.rkt for the complete game written in this language.

(require (for-syntax racket/base racket/list syntax/parse)
         "spec.rkt"
         "pieces.rkt"
         "music.rkt")

(provide (except-out (all-from-out racket/base) #%module-begin)
         (rename-out [module-begin #%module-begin])
         title board piece rotation-kicks gravity soft-drop hard-drop
         line-clears levels controls main-menu options high-scores
         sound song music colors)

(begin-for-syntax
  (define (declaration-head? stx)
    (syntax-case stx ()
      [(head . _)
       (and (identifier? #'head)
            (for/or ([id (list #'title #'board #'piece #'rotation-kicks #'gravity
                               #'soft-drop #'hard-drop #'line-clears #'levels
                               #'controls #'main-menu #'options #'high-scores
                               #'sound #'song #'music #'colors)])
              (free-identifier=? #'head id)))]
      [_ #f]))

  (define (loc stx)
    #`(srcloc #,(format "~a" (syntax-source stx)) #,(syntax-line stx) #,(syntax-column stx)
              #,(syntax-position stx) #,(syntax-span stx))))

(define-syntax (module-begin stx)
  (syntax-case stx ()
    [(_ form ...)
     (let-values ([(decls others) (partition declaration-head? (syntax->list #'(form ...)))])
       (with-syntax ([(d ...) decls]
                     [(o ...) others]
                     [game (datum->syntax stx 'game)])
         #'(#%module-begin
            (provide game)
            o ...
            (define game (build-spec (list d ...))))))]))

;; ---------------------------------------------------------------------------
;; Declarations

;; (title "Block Game")
(define-syntax (title stx)
  (syntax-parse stx
    [(_ name:str) #`(decl 'title name #,(loc stx))]))

;; (board #:columns 10 #:rows 20)
(define-syntax (board stx)
  (syntax-parse stx
    [(_ #:columns c:nat #:rows r:nat)
     #`(decl 'board (hash 'columns c 'rows r) #,(loc stx))]))

;; (piece T #:color "#9b6bdf"
;;   ".#."
;;   "###"
;;   "...")
;; The picture is the piece's starting rotation inside a square box; the
;; other rotations are found by turning the box.
(define-syntax (piece stx)
  (syntax-parse stx
    [(_ piece-name:id #:color hex:str row:str ...+)
     #`(decl 'piece (hash 'name 'piece-name 'color hex 'shape (list row ...)) #,(loc stx))]))

;; (rotation-kicks 0 -1 +1 -2 +2)
;; Column offsets tried, in order, when a rotated piece doesn't fit.
(define-syntax (rotation-kicks stx)
  (syntax-parse stx
    [(_ offset:integer ...+) #`(decl 'rotation-kicks (list offset ...) #,(loc stx))]))

;; (gravity [0 800] [10 to 12 80] [16 and-up 50])
;; Milliseconds between gravity ticks for each level.
(define-syntax (gravity stx)
  (define-syntax-class band
    #:datum-literals (to and-up)
    (pattern [lvl:nat ms:nat] #:with lo #'lvl #:with hi #'lvl)
    (pattern [lo:nat to hi:nat ms:nat])
    (pattern [lo:nat and-up ms:nat] #:with hi #'+inf.0))
  (syntax-parse stx
    [(_ b:band ...+)
     #`(decl 'gravity (list (gravity-band b.lo b.hi b.ms) ...) #,(loc stx))]))

;; (soft-drop #:interval 50 #:points-per-row 1)
(define-syntax (soft-drop stx)
  (syntax-parse stx
    [(_ #:interval ms:nat #:points-per-row pts:nat)
     #`(decl 'soft-drop (hash 'interval ms 'points pts) #,(loc stx))]))

;; (hard-drop #:points-per-row 2)
(define-syntax (hard-drop stx)
  (syntax-parse stx
    [(_ #:points-per-row pts:nat)
     #`(decl 'hard-drop (hash 'points pts) #,(loc stx))]))

;; (line-clears [1 100] [2 300] #:times (+ level 1))
;; Base points by number of lines cleared at once, multiplied by the
;; #:times expression, in which `level` is the level before the clear.
(define-syntax (line-clears stx)
  (syntax-parse stx
    [(_ [n:nat pts:nat] ...+ #:times expr:expr)
     (with-syntax ([level (datum->syntax #'expr 'level)])
       #`(decl 'line-clears
               (hash 'points (hash (~@ n pts) ...)
                     'multiplier (λ (level) expr))
               #,(loc stx)))]))

;; (levels #:lines-per-level 10)
(define-syntax (levels stx)
  (syntax-parse stx
    [(_ #:lines-per-level n:nat)
     #`(decl 'levels (hash 'lines-per-level n) #,(loc stx))]))

;; (controls #:repeat-delay 170 #:repeat-interval 50
;;   [left move-left] [space hard-drop] ...)
(define-syntax (controls stx)
  (syntax-parse stx
    [(_ #:repeat-delay delay:nat #:repeat-interval interval:nat [key:id action:id] ...+)
     #`(decl 'controls
             (hash 'repeat-delay delay 'repeat-interval interval
                   'bindings (list (control 'key 'action) ...))
             #,(loc stx))]))

;; (main-menu ["Start" start-game] ["Exit" exit])
(define-syntax (main-menu stx)
  (syntax-parse stx
    [(_ [label:str action:id] ...+)
     #`(decl 'main-menu (list (menu-item label 'action) ...) #,(loc stx))]))

;; (options
;;   [music "Music" on-off on]
;;   [music-volume "Music volume" (0 10) 7])
(define-syntax (options stx)
  (define-syntax-class opt
    #:datum-literals (on-off on off)
    (pattern [key:id label:str on-off on] #:with range #''on-off #:with default #'#t)
    (pattern [key:id label:str on-off off] #:with range #''on-off #:with default #'#f)
    (pattern [key:id label:str (lo:nat hi:nat) default:nat] #:with range #'(cons lo hi)))
  (syntax-parse stx
    [(_ o:opt ...+)
     #`(decl 'options (list (option-def 'o.key o.label o.range o.default) ...) #,(loc stx))]))

;; (high-scores #:file "scores.txt" #:keep 10)
(define-syntax (high-scores stx)
  (syntax-parse stx
    [(_ #:file path:str #:keep n:nat)
     #`(decl 'high-scores (hash 'file path 'keep n) #,(loc stx))]))

;; (sound lock triangle 0.4 [300 -> 150 60] [rest 20] [660 40])
;; A sound effect: a wave, a volume and a list of tones. Each tone is
;; [hz ms], a slide [from-hz -> to-hz ms], or [rest ms].
(define-syntax (sound stx)
  (define-syntax-class tone
    #:datum-literals (-> rest)
    (pattern [rest ms:number] #:with seg #'(vector #f #f ms))
    (pattern [from:number -> to:number ms:number] #:with seg #'(vector from to ms))
    (pattern [hz:number ms:number] #:with seg #'(vector hz hz ms)))
  (syntax-parse stx
    [(_ name:id wave:id volume:number t:tone ...+)
     #`(decl 'sound (sfx-def 'name 'wave volume (list t.seg ...)) #,(loc stx))]))

;; (song theme #:tempo 120
;;   [square 0.2 "C5:4 E5:4 G5:8 | ..."]
;;   [triangle 0.4 bass-line])
;; Voices are played together and the song loops. Notes are written as
;; NAME:STEPS (see music.rkt); every bar has 16 steps.
(define-syntax (song stx)
  (syntax-parse stx
    [(_ name:id #:tempo tempo:nat [wave:id volume:number notes:expr] ...+)
     #`(decl 'song
             (song-def 'name tempo (list (make-voice 'wave volume notes) ...))
             #,(loc stx))]))

;; (music #:menu menu-theme #:playing game-theme)
(define-syntax (music stx)
  (syntax-parse stx
    [(_ #:menu menu-song:id #:playing game-song:id)
     #`(decl 'music (hash 'menu 'menu-song 'playing 'game-song) #,(loc stx))]))

;; (colors [background "#12141c"] [accent "#ffd166"])
(define-syntax (colors stx)
  (syntax-parse stx
    [(_ [key:id value:str] ...)
     #`(decl 'colors (hash (~@ 'key value) ...) #,(loc stx))]))
