#lang at-exp racket/base

(require racket/match
         racket/place
         racket/runtime-path)

(define-logger review)
(define n-procs (processor-count))

(define-runtime-module-path review/lint review/lint)
(define-runtime-module-path review/problem review/problem)

(define (go filename)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define lint (dynamic-require review/lint 'lint))
    (define report (dynamic-require review/problem 'report))
    (define problems (lint filename))
    (unless (null? problems)
      (report problems))
    (null? problems)))

(define (go-parallel filenames [n-places (quotient n-procs 2)])
  (define-values (place-work-in-ch place-work-out-ch)
    (place-channel))
  (define-values (place-in-ch place-out-ch)
    (place-channel))
  (define place-chs
    (for/vector ([_ (in-range n-places)])
      (place ch
        (match-define (list place-id work-ch out-ch)
          (place-channel-get ch))
        (let loop ()
          (define filename (place-channel-get work-ch))
          (log-review-debug "[~a] received ~s" place-id filename)
          (unless (eq? filename '🛑)
            (with-handlers ([exn:fail? (λ (e) (place-channel-put out-ch (list 'err (exn-message e))))])
              (place-channel-put out-ch (list 'ok filename (go filename))))
            (loop)))
        (log-review-debug "[~a] done" place-id)
        (place-channel-put out-ch '☠️))))
  (for ([(place-ch place-id) (in-indexed (in-vector place-chs))])
    (place-channel-put place-ch (list place-id place-work-out-ch place-out-ch)))
  (for ([filename (in-list filenames)])
    (place-channel-put place-work-in-ch filename))
  (for ([_ (in-range n-places)])
    (place-channel-put place-work-in-ch '🛑))
  (let loop ([live n-places]
             [ok?s null])
    (cond
      [(zero? live) ok?s]
      [else
       (define message (place-channel-get place-in-ch))
       (log-review-debug "[main] received ~s (~a live)" message live)
       (match message
         ['☠️ (loop (sub1 live) ok?s)]
         [`(err ,message) (error message)]
         [`(ok ,_ ,ok?) (loop live (cons ok? ok?s))])])))

(define (go-sequential filenames)
  (for/list ([filename (in-list filenames)])
    (null? (go filename))))

(module+ main
  (require racket/cmdline
           raco/command-name)
  (define num-places 0)
  (define filenames
    (command-line
     #:program (short-program+command-name)
     #:once-each
     [("-j" "--jobs")
      N "Review up to <N> files in parallel"
      (define n (string->number N))
      (unless (positive? n)
        (error "N must be >= 1"))
      (set! num-places n)]
     #:args (filename . filenames)
     (map path->complete-path (cons filename filenames))))
  (define ok?s
    (if (num-places . > . 1)
        (go-parallel filenames num-places)
        (go-sequential filenames)))
  (unless (andmap values ok?s)
    (exit 1)))
