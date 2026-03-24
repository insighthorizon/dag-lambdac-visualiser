(add-to-load-path (getcwd))
(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (eval-visualize-batch)
  #:declarative? #f
  #:use-module (cli-utils)
  #:use-module (visualizer)
  #:use-module (lambda-validator)
  #:use-module (lambda-evaluator)
  #:use-module (lambda-pre-evaluator)
  #:use-module (ice-9 ftw))

(define (print-step n dag width height)
  (display (format #f "\n=== Step ~a ===\n" n))
  (visualize dag width height))

(define (print-pre-step n dag width height)
  (display (format #f "\n=== Pre-Step ~a -> ~a ===\n" n (+ n 1)))
  (visualize dag width height))

(define (run-eval name dag width height max-steps)
  (display (format #f "\n######## DAG: ~a ########\n" name))
  (if (not (validate-lambda-dag dag))
      (display "Validation failed, skipping evaluation.\n")
      (let loop ((current dag) (step 0))
        (print-step step current width height)
        (if (>= step max-steps)
            (display (format #f "\nStopped at max-steps (~a).\n" max-steps))
            (let* ((pre-dag (pre-evaluate-once current))
                   (next (beta-reduce-once current)))
              (if (equal? next current)
                  (display "\nNo more reductions.\n")
                  (begin
                    (when pre-dag
                      (print-pre-step step pre-dag width height))
                    (loop next (+ step 1)))))))))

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
	   (6 "O" ())))
   (cons "no-reduction"
         '((1 "O" (()))))))

(define (main)
  (let* ((term-size (get-terminal-size))
         (width (car term-size))
         (height (- (cdr term-size) 2))
         (custom (load-batch-dags))
         (dags (if (null? custom) test-dags custom)))
    (for-each
     (lambda (entry)
       (run-eval (car entry) (cdr entry) width height 10))
     dags)))

(main)
