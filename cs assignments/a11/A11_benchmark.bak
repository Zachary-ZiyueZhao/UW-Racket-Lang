#lang racket
(require racket/file racket/port racket/runtime-path)

;; A11a local performance benchmark -- do not submit to Marmoset.
;; Put this file beside IO.rkt and the original IOStream.rkt.
;; Run in DrRacket, or: racket A11_benchmark.rkt [seconds]
;; The default is 120 seconds of wall-clock time, including startup.
;; Count complete output lines, without displaying or storing all pairs.
;; The submitted IO.rkt is never modified.

(define-runtime-path folder ".")
(define source (build-path folder "IO.rkt"))
(define args (current-command-line-arguments))
(define seconds
  (if (zero? (vector-length args))
      120
      (string->number (vector-ref args 0))))

;; Set this to a full path if racket is not on PATH, for example:
;; (define racket-override "C:/Program Files/Racket/racket.exe")
(define racket-override "D:/Racket/Racket.exe")
(define racket-exe
  (or racket-override
      (find-executable-path "racket")
      (let* ([root (simplify-path (build-path (find-system-path 'collects-dir) 'up))]
             [candidates (list (build-path root "racket.exe")
                               (build-path root "racket")
                               (build-path root "bin" "racket"))])
        (for/first ([p (in-list candidates)] #:when (file-exists? p)) p))))

(unless (and (real? seconds) (> seconds 0) (< seconds +inf.0))
  (error 'benchmark "The duration must be a positive finite number of seconds."))
(unless racket-exe
  (error 'benchmark "Cannot find Racket. Set racket-override to the full racket executable path."))
(unless (and (file-exists? source)
             (file-exists? (build-path folder "IOStream.rkt")))
  (error 'benchmark "Place this file beside IO.rkt and IOStream.rkt."))

;; Keeping the temporary module in the same directory preserves relative requires.
(define temporary (make-temporary-file "A11-bench-~a.rkt" #f folder))
(define proc #f)
(define output-port #f)
(define error-port #f)

(dynamic-wind
 void
 (lambda ()
   (call-with-output-file temporary #:exists 'truncate
     (lambda (out)
       (call-with-input-file source
         (lambda (in) (copy-port in out)))
       (display "\n\n(outstream twinprimes)\n" out)))

   (printf "Benchmark: ~a seconds (wall-clock time).\n" seconds)
   (printf "Counting output from (outstream twinprimes)...\n")
   (flush-output)

   (define count 0)
   (define last-line #f)
   (define malformed 0)
   (define diagnostic "")
   (define started (current-inexact-monotonic-milliseconds))

   (define-values (child stdout stdin stderr)
     (parameterize ([current-directory folder])
       (subprocess #f #f #f racket-exe temporary)))
   (set! proc child)
   (set! output-port stdout)
   (set! error-port stderr)
   (close-output-port stdin)

   ;; Read complete lines without retaining the entire stream in memory.
   ;; The regexp checks only the output shape, not primality.
   (define reader
     (thread
      (lambda ()
        (let loop ()
          (define line (read-line stdout 'any))
          (unless (eof-object? line)
            (if (regexp-match? #px"^\\([0-9]+ +[0-9]+\\)$" line)
                (begin (set! count (add1 count))
                       (set! last-line line))
                (set! malformed (add1 malformed)))
            (loop))))))
   ;; Drain stderr too, so that a full pipe cannot block the child.
   (define error-reader
     (thread (lambda () (set! diagnostic (port->string stderr)))))

   (define remaining
     (max 0 (- seconds (/ (- (current-inexact-monotonic-milliseconds) started) 1000.0))))
   (define finished (sync/timeout remaining child))
   (define elapsed (/ (- (current-inexact-monotonic-milliseconds) started) 1000.0))
   (unless finished (subprocess-kill child #t))
   (subprocess-wait child)
   ;; Drain bytes already written to the pipe before reporting the score.
   (thread-wait reader)
   (thread-wait error-reader)

   (printf "\n========== A11a benchmark ==========\n")
   (printf "Status: ~a\n"
           (if finished
               (format "Exited early (exit code ~a)" (subprocess-status child))
               "Time limit reached"))
   (printf "Elapsed wall time: ~a seconds\n" (real->decimal-string elapsed 3))
   (printf "Twin prime pairs printed: ~a\n" count)
   (printf "Pairs per second: ~a\n"
           (real->decimal-string (/ count (max elapsed 0.001)) 2))
   (printf "Last pair: ~a\n" (or last-line "none"))
   (printf "Malformed/non-pair lines: ~a\n" malformed)
   (unless (string=? diagnostic "")
     (printf "\nChild stderr:\n~a\n" diagnostic))
   (printf "====================================\n"))
 (lambda ()
   (when proc
     (when (eq? (subprocess-status proc) 'running)
       (subprocess-kill proc #t))
     (subprocess-wait proc))
   (when output-port (close-input-port output-port))
   (when error-port (close-input-port error-port))
   (when (file-exists? temporary) (delete-file temporary))))


