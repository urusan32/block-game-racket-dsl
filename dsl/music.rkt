#lang racket/base
;; Chiptune music and sound effects: the note notation used by the DSL and
;; synthesis of songs and sound effects into sample buffers.
;;
;; Note notation (one string per voice):
;;   C4:4   note C in octave 4 held for 4 steps (a step is a sixteenth note)
;;   F#5:2  sharps with #, flats with b (Bb3:2)
;;   R:4    rest for 4 steps
;;   x:1    a hit (for noise voices; any note works there too)
;;   |      bar line; every bar must add up to 16 steps

(require racket/flonum racket/math racket/list racket/string)

(provide (struct-out sfx-def)
         (struct-out song-def)
         (struct-out voice-def)
         sample-rate
         parse-notes
         make-voice
         check-song
         song-steps
         render-song
         render-sfx
         note-frequency)

(define sample-rate 22050)
(define steps-per-bar 16)

;; segments: list of (vector from-hz to-hz ms); from-hz #f means silence
(struct sfx-def (name wave volume segments) #:transparent)
(struct voice-def (wave volume notes bars) #:transparent)
;; notes: list of (cons hz-or-#f steps); bars: list of step counts per bar
(struct song-def (name tempo voices) #:transparent)

(define note-offsets
  (hash "C" 0 "D" 2 "E" 4 "F" 5 "G" 7 "A" 9 "B" 11))

(define (note-frequency name)
  (define m (regexp-match #px"^([A-Ga-g])([#b]?)(-?[0-9])$" name))
  (unless m (error 'notes "bad note name: ~s" name))
  (define base (hash-ref note-offsets (string-upcase (cadr m))))
  (define acc (case (caddr m) [("#") 1] [("b") -1] [else 0]))
  (define octave (string->number (cadddr m)))
  (define midi (+ (* 12 (+ octave 1)) base acc))
  (* 440.0 (expt 2.0 (/ (- midi 69) 12.0))))

;; Returns (values notes bars)
(define (parse-notes str)
  (define bars '())
  (define current 0)
  (define notes
    (for/fold ([acc '()] #:result (reverse acc))
              ([tok (in-list (string-split str))])
      (cond
        [(equal? tok "|")
         (set! bars (cons current bars))
         (set! current 0)
         acc]
        [else
         (define m (regexp-match #px"^([^:]+):([0-9]+)$" tok))
         (unless m (error 'notes "bad note token ~s (expected NAME:STEPS, e.g. C4:2)" tok))
         (define name (cadr m))
         (define steps (string->number (caddr m)))
         (define hz (cond [(member name '("R" "r" "-")) #f]
                          [(member name '("x" "X")) 1000.0]
                          [else (note-frequency name)]))
         (set! current (+ current steps))
         (cons (cons hz steps) acc)])))
  (values notes (reverse (if (zero? current) bars (cons current bars)))))

(define (make-voice wave volume str)
  (unless (memq wave '(square pulse triangle noise))
    (error 'voice "unknown wave ~a (use square, pulse, triangle or noise)" wave))
  (define-values (notes bars) (parse-notes str))
  (voice-def wave volume notes bars))

(define (voice-steps v) (for/sum ([n (voice-def-notes v)]) (cdr n)))

(define (song-steps s)
  (apply max 0 (map voice-steps (song-def-voices s))))

(define (check-song s)
  (define name (song-def-name s))
  (for ([v (song-def-voices s)] [i (in-naturals 1)])
    (for ([b (voice-def-bars v)] [j (in-naturals 1)])
      (unless (= b steps-per-bar)
        (error 'song "song ~a, voice ~a, bar ~a has ~a steps; a bar needs ~a"
               name i j b steps-per-bar))))
  (define lengths (map voice-steps (song-def-voices s)))
  (unless (or (null? lengths) (andmap (λ (l) (= l (car lengths))) lengths))
    (error 'song "song ~a: voices have different lengths ~a" name lengths)))

;; ---------------------------------------------------------------------------
;; Synthesis

(define (osc wave phase)
  (case wave
    [(square) (if (fl< phase 0.5) 1.0 -1.0)]
    [(pulse) (if (fl< phase 0.25) 1.0 -1.0)]
    [(triangle) (fl- (fl* 4.0 (flabs (fl- phase 0.5))) 1.0)]
    [else 0.0]))

(define rng (make-pseudo-random-generator))

;; Adds one note into buf starting at sample `start` for `n` samples.
(define (add-note! buf wave volume hz start n phase0)
  (define attack (exact-round (* 0.004 sample-rate)))
  (define release (min (exact-round (* 0.03 sample-rate)) (quotient n 3)))
  (define len (vector-length* buf))
  (define step (fl/ hz (->fl sample-rate)))
  (let loop ([i 0] [phase phase0])
    (cond
      [(or (>= i n) (>= (+ start i) len)) phase]
      [else
       (define env
         (cond [(eq? wave 'noise)
                (flexp (fl/ (->fl (- i)) (fl* 0.035 (->fl sample-rate))))]
               [(< i attack) (fl/ (->fl i) (->fl attack))]
               [(> i (- n release)) (fl/ (->fl (- n i)) (->fl (max 1 release)))]
               [else 1.0]))
       (define s (if (eq? wave 'noise)
                     (fl- (fl* 2.0 (random rng)) 1.0)
                     (osc wave phase)))
       (define k (+ start i))
       (flvector-set! buf k (fl+ (flvector-ref buf k) (fl* volume (fl* env s))))
       (define p (fl+ phase step))
       (loop (add1 i) (if (fl>= p 1.0) (fl- p 1.0) p))])))

(define (vector-length* buf) (flvector-length buf))

(define (render-song s)
  (define step-samples (/ (* sample-rate 60.0) (song-def-tempo s) 4.0))
  (define total (exact-round (* (song-steps s) step-samples)))
  (define buf (make-flvector total 0.0))
  (for ([v (song-def-voices s)])
    (for/fold ([pos 0] [phase 0.0] #:result (void))
              ([note (voice-def-notes v)])
      (define start (exact-round (* pos step-samples)))
      (define end (exact-round (* (+ pos (cdr note)) step-samples)))
      (define new-phase
        (if (car note)
            (add-note! buf (voice-def-wave v) (real->double-flonum (voice-def-volume v))
                       (car note) start (- end start) phase)
            phase))
      (values (+ pos (cdr note)) new-phase)))
  buf)

(define (render-sfx sd)
  (define segs (sfx-def-segments sd))
  (define total (for/sum ([g segs]) (exact-round (* sample-rate (vector-ref g 2) 1/1000))))
  (define buf (make-flvector total 0.0))
  (define vol (real->double-flonum (sfx-def-volume sd)))
  (define wave (sfx-def-wave sd))
  (define fade (min total (exact-round (* 0.008 sample-rate))))
  (let loop ([segs segs] [start 0] [phase 0.0])
    (unless (null? segs)
      (define g (car segs))
      (define n (exact-round (* sample-rate (vector-ref g 2) 1/1000)))
      (define from (vector-ref g 0))
      (define to (vector-ref g 1))
      (define end-phase
        (if from
            (for/fold ([phase phase]) ([i (in-range n)])
              (define hz (+ from (* (- to from) (/ i (max 1 n)))))
              (define s (if (eq? wave 'noise)
                            (fl- (fl* 2.0 (random rng)) 1.0)
                            (osc wave phase)))
              (flvector-set! buf (+ start i) (fl* vol s))
              (define p (fl+ phase (fl/ (real->double-flonum hz) (->fl sample-rate))))
              (if (fl>= p 1.0) (fl- p 1.0) p))
            phase))
      (loop (cdr segs) (+ start n) end-phase)))
  ;; short fade in and out to avoid clicks
  (for ([i (in-range fade)])
    (define f (fl/ (->fl i) (->fl fade)))
    (flvector-set! buf i (fl* f (flvector-ref buf i)))
    (define j (- total 1 i))
    (flvector-set! buf j (fl* f (flvector-ref buf j))))
  buf)
