#lang racket/base 

; Copyright 2020, 2021 David Wilson
; See COPYING for details

(provide nproc)

(require "../../lib/nproc/main.rkt")

(define nproc
  (λ ()
    (get-number-of-processors)))
