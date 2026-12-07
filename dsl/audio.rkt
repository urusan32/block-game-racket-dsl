#lang racket/base
;; Audio output. Songs and sound effects are synthesized in code (see
;; music.rkt) and mixed here, then streamed as raw 16-bit PCM to a system
;; player process (pacat for PulseAudio/PipeWire, or aplay for ALSA).
;; If neither is available the game runs silently.

(require racket/flonum
         racket/math
         "music.rkt"
         "spec.rkt")

(provide start-audio
         audio-play-sfx!
         audio-set-music!
         audio-stop!)

(struct audio (proc out lock
               songs sounds                       ; name -> flvector
               [music #:mutable] [music-pos #:mutable]
               [music-vol #:mutable] [music-running? #:mutable]
               [voices #:mutable]                 ; playing effects: list of (cons flvector pos)
               [stopped? #:mutable]))

(define chunk-samples (quotient sample-rate 50)) ; 20 ms
(define lead-seconds 0.06)

(define (player-command)
  (define rate (number->string sample-rate))
  (cond
    [(find-executable-path "pacat")
     (string-append "exec pacat --playback --raw --format=s16le --channels=1 --rate=" rate
                    " --latency-msec=40 >/dev/null 2>&1")]
    [(find-executable-path "aplay")
     (string-append "exec aplay -q -t raw -f S16_LE -c 1 -r " rate
                    " --buffer-time=80000 >/dev/null 2>&1")]
    [else #f]))

;; Returns an audio object, or #f if no player is available.
(define (start-audio s)
  (define cmd (player-command))
  (define sh (find-executable-path "sh"))
  (cond
    [(not (and cmd sh)) #f]
    [else
     (with-handlers ([exn:fail? (λ (e) (log-error "audio disabled: ~a" (exn-message e)) #f)])
       (define-values (proc stdout stdin stderr)
         (subprocess #f #f #f sh "-c" cmd))
       (close-input-port stdout)
       (close-input-port stderr)
       (define a (audio proc stdin (make-semaphore 1)
                        (for/hash ([(name song) (spec-songs s)]) (values name (render-song song)))
                        (for/hash ([(name sd) (spec-sounds s)]) (values name (render-sfx sd)))
                        #f 0 0.7 #f '() #f))
       (thread (λ () (mixer-loop a)))
       a)]))

(define-syntax-rule (locked a body ...)
  (call-with-semaphore (audio-lock a) (λ () body ...)))

(define (audio-play-sfx! a name)
  (when a
    (define buf (hash-ref (audio-sounds a) name #f))
    (when buf
      (locked a (set-audio-voices! a (cons (cons buf 0) (audio-voices a)))))))

;; name: song name or #f; volume 0..1; running?: #f holds the song's position
(define (audio-set-music! a name volume running?)
  (when a
    (locked a
      (define buf (and name (hash-ref (audio-songs a) name #f)))
      (unless (eq? buf (audio-music a))
        (set-audio-music! a buf)
        (set-audio-music-pos! a 0))
      (set-audio-music-vol! a volume)
      (set-audio-music-running?! a running?))))

(define (audio-stop! a)
  (when a
    (set-audio-stopped?! a #t)
    (with-handlers ([exn:fail? void]) (close-output-port (audio-out a)))
    (with-handlers ([exn:fail? void]) (subprocess-kill (audio-proc a) #t))))

(define (mix-chunk! a out-bytes)
  (define mix (make-flvector chunk-samples 0.0))
  ;; Adds samples pos, pos+1, ... of buf (scaled by vol) into the mix.
  (define (add! buf pos vol [loop? #f])
    (define len (flvector-length buf))
    (for ([i (in-range (if loop? chunk-samples (max 0 (min chunk-samples (- len pos)))))])
      (define x (flvector-ref buf (if loop? (modulo (+ pos i) len) (+ pos i))))
      (flvector-set! mix i (fl+ (flvector-ref mix i) (fl* vol x)))))
  (locked a
    (define m (audio-music a))
    (when (and m (audio-music-running? a) (> (flvector-length m) 0))
      (add! m (audio-music-pos a) (fl* 0.6 (real->double-flonum (audio-music-vol a))) #t)
      (set-audio-music-pos! a (modulo (+ (audio-music-pos a) chunk-samples) (flvector-length m))))
    (for ([v (audio-voices a)]) (add! (car v) (cdr v) 1.0))
    (set-audio-voices! a (for/list ([v (audio-voices a)]
                                    #:when (< (+ (cdr v) chunk-samples) (flvector-length (car v))))
                           (cons (car v) (+ (cdr v) chunk-samples)))))
  (for ([i (in-range chunk-samples)])
    (define x (flmax -1.0 (flmin 1.0 (flvector-ref mix i))))
    (integer->integer-bytes (exact-truncate (fl* x 32000.0)) 2 #t #f out-bytes (* 2 i))))

;; Generate audio just ahead of real time so effects play with little delay.
(define (mixer-loop a)
  (define out-bytes (make-bytes (* 2 chunk-samples)))
  (define start (current-inexact-milliseconds))
  (with-handlers ([exn:fail? (λ (e) (unless (audio-stopped? a)
                                      (log-error "audio stopped: ~a" (exn-message e))))])
    (let loop ([written 0])
      (unless (audio-stopped? a)
        (define now-samples
          (* sample-rate (/ (- (current-inexact-milliseconds) start) 1000.0)))
        (define target (+ now-samples (* lead-seconds sample-rate)))
        (cond
          [(< written (- now-samples (* 0.5 sample-rate)))
           ;; fell far behind (e.g. the machine was busy): resynchronise
           (loop (exact-round now-samples))]
          [(< written target)
           (mix-chunk! a out-bytes)
           (write-bytes out-bytes (audio-out a))
           (flush-output (audio-out a))
           (loop (+ written chunk-samples))]
          [else
           (sleep 0.005)
           (loop written)])))))
