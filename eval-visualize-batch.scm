(add-to-load-path (getcwd))
(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (eval-visualize-batch)
  #:use-module (visualizer)
  #:use-module (lambda-validator)
  #:use-module (lambda-evaluator)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 ftw))

(define (get-terminal-size)
  (let* ((port (open-input-pipe "stty size 2>/dev/null"))
         (size-str (read-line port)))
    (close-pipe port)
    (if (and (string? size-str) (not (string-null? size-str)))
        (let ((parts (string-split size-str #\space)))
          (cons (string->number (cadr parts))
                (string->number (car parts))))
        (cons 80 40))))

(define (print-step n dag width height)
  (display (format #f "\n=== Step ~a ===\n" n))
  (visualize dag width height))

(define (run-eval name dag width height max-steps)
  (display (format #f "\n######## DAG: ~a ########\n" name))
  (if (not (validate-lambda-dag dag))
      (display "Validation failed, skipping evaluation.\n")
      (let loop ((current dag) (step 0))
        (print-step step current width height)
        (if (>= step max-steps)
            (display (format #f "\nStopped at max-steps (~a).\n" max-steps))
            (let ((next (beta-reduce-once current)))
              (if (equal? next current)
                  (display "\nNo more reductions.\n")
                  (loop next (+ step 1))))))))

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
