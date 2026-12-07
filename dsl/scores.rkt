#lang racket/base
;; High score list: parsing, ranking and storage.
;; File format: one entry per line, "INITIALS SCORE LEVEL", e.g. "ABC 12400 7".

(require racket/list racket/string racket/file)

(provide (struct-out score-entry)
         parse-scores
         scores->string
         rank-scores
         qualifies?
         insert-score
         load-scores
         save-scores!)

(struct score-entry (initials score level) #:transparent)

(define (parse-line line)
  (define m (regexp-match #px"^\\s*([A-Z]{3})\\s+([0-9]+)\\s+([0-9]+)\\s*$" line))
  (and m (score-entry (cadr m) (string->number (caddr m)) (string->number (cadddr m)))))

;; The top `keep` entries, highest score first; equal scores keep their order.
(define (rank-scores entries keep)
  (define sorted (sort entries > #:key score-entry-score))
  (take sorted (min keep (length sorted))))

(define (parse-scores text keep)
  (rank-scores (filter-map parse-line (string-split text "\n")) keep))

(define (scores->string entries)
  (string-append*
   (for/list ([e entries])
     (format "~a ~a ~a\n" (score-entry-initials e) (score-entry-score e) (score-entry-level e)))))

(define (qualifies? entries score keep)
  (or (< (length entries) keep)
      (> score (score-entry-score (last entries)))))

;; Returns (values new-entries index-of-new-entry-or-#f).
;; Ranking is stable, so a new score goes below existing equal scores.
(define (insert-score entries e keep)
  (define new (rank-scores (append entries (list e)) keep))
  (values new (index-of new e eq?)))

;; A missing or unreadable file is an empty list.
(define (load-scores path keep)
  (with-handlers ([exn:fail? (λ (_) '())])
    (parse-scores (file->string path) keep)))

(define (save-scores! path entries)
  (with-handlers ([exn:fail? (λ (e) (log-error "could not save high scores: ~a" (exn-message e)))])
    (call-with-output-file path #:exists 'truncate/replace
      (λ (out) (write-string (scores->string entries) out)))))
