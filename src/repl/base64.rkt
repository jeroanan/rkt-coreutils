#lang s-exp "util/program/file-by-file-processor-program.rkt"

(require racket/list)

(require/typed net/base64
	       [base64-encode-stream (Input-Port Output-Port -> Void)])

(file-by-file-processor base64 process-file null #t)

(: process-file (-> String Input-Port Void))
(define (process-file filename ip)
  (base64-encode-stream ip (current-output-port)))
