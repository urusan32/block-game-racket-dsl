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
         make-voice
         check-song
         render-song
         render-sfx)

(define sample-rate 22050)
(define steps-per-bar 16)

;; segments: list of (vector from-hz to-hz ms); from-hz #f means silence
(struct sfx-def (name wave volume segments) #:transparent)
;; bars: list of bars, each a list of notes (cons hz-or-#f steps)
(struct voice-def (wave volume bars) #:transparent)
(struct song-def (name tempo voices) #:transparent)

;; Equal temperament: A4 (MIDI note 69) is 440 Hz, and each semitone
;; multiplies the frequency by the twelfth root of 2.
(define (note-frequency name)
  (define m (regexp-match #px"^([A-Ga-g])([#b]?)(-?[0-9])$" name))
  (unless m (error 'notes "bad note name: ~s" name))
  (define-values (letter acc octave) (apply values (cdr m)))
  (define midi (+ (* 12 (+ (string->number octave) 1))
                  (hash-ref #hash(("C" . 0) ("D" . 2) ("E" . 4) ("F" . 5) ("G" . 7) ("A" . 9) ("B" . 11))
                            (string-upcase letter))
                  (case acc [("#") 1] [("b") -1] [else 0])))
  (* 440.0 (expt 2.0 (/ (- midi 69) 12.0))))

(define (parse-note tok)
  (define m (regexp-match #px"^([^:]+):([0-9]+)$" tok))
  (unless m (error 'notes "bad note token ~s (expected NAME:STEPS, e.g. C4:2)" tok))
  (define name (cadr m))
  (cons (cond [(member name '("R" "r" "-")) #f]
              [(member name '("x" "X")) 1000.0]
              [else (note-frequency name)])
        (string->number (caddr m))))

(define (make-voice wave volume str)
  (unless (memq wave '(square pulse triangle noise))
    (error 'voice "unknown wave ~a (use square, pulse, triangle or noise)" wave))
  (voice-def wave volume (for/list ([bar (string-split str "|")])
                           (map parse-note (string-split bar)))))

(define (steps notes) (for/sum ([n notes]) (cdr n)))
(define (voice-notes v) (append* (voice-def-bars v)))

(define (check-song s)
  (define name (song-def-name s))
  (for* ([(v i) (in-indexed (song-def-voices s))]
         [(bar j) (in-indexed (voice-def-bars v))]
         #:unless (= (steps bar) steps-per-bar))
    (error 'song "song ~a, voice ~a, bar ~a has ~a steps; a bar needs ~a"
           name (add1 i) (add1 j) (steps bar) steps-per-bar))
  (define lengths (map (λ (v) (steps (voice-notes v))) (song-def-voices s)))
  (unless (or (null? lengths) (apply = lengths))
    (error 'song "song ~a: voices have different lengths ~a" name lengths)))

;; ---------------------------------------------------------------------------
;; Synthesis

(define rng (make-pseudo-random-generator))

;; One sample of a wave at phase 0 <= phase < 1.
(define (osc wave phase)
  (case wave
    [(square) (if (fl< phase 0.5) 1.0 -1.0)]
    [(pulse) (if (fl< phase 0.25) 1.0 -1.0)]
    [(triangle) (fl- (fl* 4.0 (flabs (fl- phase 0.5))) 1.0)]
    [(noise) (fl- (fl* 2.0 (random rng)) 1.0)]
    [else 0.0]))

;; Adds a tone of n samples into buf at `start`, sliding linearly from hz0
;; to hz1, with sample i scaled by (env i). Returns the oscillator's phase
;; at the end, so the next tone of the voice continues smoothly.
(define (add-tone! buf wave volume hz0 hz1 start n phase env)
  (define vol (real->double-flonum volume))
  (define step0 (real->double-flonum (/ hz0 sample-rate)))       ; phase step per sample
  (define slope (real->double-flonum (/ (- hz1 hz0) (max 1 n) sample-rate)))
  (for/fold ([phase phase]) ([i (in-range n)])
    (define k (+ start i))
    (flvector-set! buf k (fl+ (flvector-ref buf k) (fl* vol (fl* (env i) (osc wave phase)))))
    (define p (fl+ phase (fl+ step0 (fl* slope (->fl i)))))
    (if (fl>= p 1.0) (fl- p 1.0) p)))

;; A note's envelope: a short attack and release, or a decay for noise hits.
(define (note-envelope wave n)
  (define attack (exact-round (* 0.004 sample-rate)))
  (define release (max 1 (min (exact-round (* 0.03 sample-rate)) (quotient n 3))))
  (λ (i)
    (cond [(eq? wave 'noise) (flexp (fl/ (->fl (- i)) (* 0.035 sample-rate)))]
          [(< i attack) (fl/ (->fl i) (->fl attack))]
          [(> i (- n release)) (fl/ (->fl (- n i)) (->fl release))]
          [else 1.0])))

;; Plays tones (hz0 hz1 length) one after another; a rest has hz0 #f.
;; (at t) converts a time in the tones' units to a sample index.
(define (add-tones! buf wave volume tones at env)
  (for/fold ([t 0] [phase 0.0] #:result buf) ([tone tones])
    (define-values (hz0 hz1 len) (apply values tone))
    (define start (at t))
    (define n (- (at (+ t len)) start))
    (values (+ t len)
            (if hz0 (add-tone! buf wave volume hz0 hz1 start n phase (env start n)) phase))))

;; Songs are timed in steps (sixteenth notes).
(define (render-song s)
  (define step-samples (/ (* sample-rate 60.0) (song-def-tempo s) 4.0))
  (define (at step) (exact-round (* step step-samples)))
  (define voices (song-def-voices s))
  (define buf (make-flvector (at (apply max 0 (map (λ (v) (steps (voice-notes v))) voices))) 0.0))
  (for ([v voices])
    (define wave (voice-def-wave v))
    (add-tones! buf wave (voice-def-volume v)
                (for/list ([note (voice-notes v)]) (list (car note) (car note) (cdr note)))
                at
                (λ (start n) (note-envelope wave n))))
  buf)

;; Sound effects are timed in samples, and fade in and out over 8 ms to
;; avoid clicks.
(define (render-sfx sd)
  (define tones (for/list ([g (sfx-def-segments sd)])
                  (list (vector-ref g 0) (vector-ref g 1)
                        (exact-round (* sample-rate (vector-ref g 2) 1/1000)))))
  (define total (for/sum ([t tones]) (caddr t)))
  (define fade (min total (exact-round (* 0.008 sample-rate))))
  (add-tones! (make-flvector total 0.0) (sfx-def-wave sd) (sfx-def-volume sd) tones values
              (λ (start n)
                (λ (i)
                  (define k (+ start i))
                  (real->double-flonum (* (min 1 (/ k fade)) (min 1 (/ (- total 1 k) fade))))))))
