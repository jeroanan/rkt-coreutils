#lang s-exp "repl-program.rkt"

(provide (all-from-out "repl-program.rkt")
         file-by-file-processor
         process-file-by-file
         attribute)

(require (for-syntax racket/base))

(require racket/list)

(require "../attribute.rkt")

(define-syntax-rule (file-by-file-processor name file-processor finished-handler read-files?)
  (begin
    (provide name)
    (define name
      (λ (f . fs)
        (define files (cons f fs))
        (process-file-by-file files file-processor finished-handler read-files?)))))

(define (process-file-by-file files file-processor finished-handler read-files?)
  (if (empty? files)
      (process-stdin file-processor finished-handler)      
      (process-files files file-processor finished-handler read-files?)))

(define (process-stdin fp fh)
  (fp "-" (current-input-port))
  (fh))

(define (process-files files fp fh read-files?)
  ;; Runs file-processing function on supplied list of files.
  ;; files: list of files to run function on
  ;; fp: file-processing function
  ;; fh: finished handler. If non-null, runs after the last file in the list was processed.
  ;; read-files?: if true, read files from disk. Otherwise, current-input-port (stdin)
  (for ([f files])
    (if read-files?
        (read-and-process-file f fp)
        (process-file f fp))
    (unless (null? fh) (fh))))

(define (read-and-process-file filename fp)
  (let* ([ip (open-input-file filename #:mode 'text)])
    (fp filename ip)
    (close-input-port ip)))

(define (process-file filename fp)
  (let ([ip (current-input-port)])
    (fp filename ip)))

