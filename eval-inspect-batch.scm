(add-to-load-path (getcwd))
(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (eval-inspect-batch)
  #:declarative? #f
  #:use-module (lambda-validator)
  #:use-module (lambda-evaluator)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 ftw))

(define (print-step n dag)
  (display (format #f "=== Step ~a ===\n" n))
  (pretty-print dag)
  (newline))

(define (load-batch-dags)
  (if (file-exists? "batch-dags.scm")
      (begin
        (load "batch-dags.scm")
        (let ((mod (resolve-module '(batch-dags) #f)))
          (if mod
              (module-ref mod 'batch-dags)
              '())))
      '()))

(define test-dags
  (list
   (cons "identity"
         '((1 "@" ((2 3)))
           (2 "λ" ((4) (4)))
           (3 "O" (()))
           (4 "O" (()))))
   (cons "duplicate-use"
         '((1 "@" ((2 6)))
           (2 "λ" ((3) (4)))
           (3 "@" ((4 5)))
           (4 "O" (()))
           (5 "O" (()))
           (6 "O" (()))))
   (cons "no-reduction"
         '((1 "O" ())))))

(define (run-eval name dag max-steps)
  (display (format #f "\n######## DAG: ~a ########\n" name))
  (let ((errors (validate-lambda-dag-errors dag)))
    (if (not (null? errors))
        (begin
          (display "Validation errors found:\n")
          (for-each (lambda (e) (display "  - ") (display e) (newline)) errors)
          (display "Validation failed, skipping evaluation.\n"))
        (let ((steps (evaluation-steps dag max-steps)))
          (let loop ((remaining steps) (step 0))
            (unless (null? remaining)
              (print-step step (car remaining))
              (if (and (= step max-steps)
                       (not (equal? (beta-reduce-once (car remaining))
                                    (car remaining))))
                  (display (format #f "Stopped at max-steps (~a).\n" max-steps))
                  (when (and (null? (cdr remaining))
                             (equal? (beta-reduce-once (car remaining))
                                     (car remaining)))
                    (display "No more reductions.\n")))
              (loop (cdr remaining) (+ step 1))))))))

(define (main args)
  (let* ((option-spec `((max-steps (single-char #\n) (value #t))
                        (help      (single-char #\?) (value #f))))
         (options (getopt-long args option-spec))
         (help-wanted (option-ref options 'help #f)))
    (if help-wanted
        (begin
          (display "Usage: guile eval-inspect-batch.scm [options]\n")
          (display "Options:\n")
          (display "  -n, --max-steps=N Max evaluation steps, default: 10\n"))
        (let* ((max-steps (string->number (option-ref options 'max-steps "10")))
               (custom (load-batch-dags))
               (dags (if (null? custom) test-dags custom)))
          (for-each
           (lambda (entry)
             (run-eval (car entry) (cdr entry) max-steps))
           dags)))))

(main (command-line))
