(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (lambda-validator)
  #:use-module (dag)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (validate-lambda-dag
            validate-lambda-dag-errors))

;; Labels:
;; "O" - Variable
;; "@" - Application
;; "λ" - Abstraction (Lambda)

(define (reachable-set g root)
  (dag-reachable-nodes g root))

(define (variable-errors g n)
  (let* ((succs (dag-successors g n))
         (incoming (dag-incoming-edges g n))
         (color0-incoming
          (filter (lambda (edge) (= (cadr edge) 0)) incoming))
         (color1-incoming
          (filter (lambda (edge) (= (cadr edge) 1)) incoming))
         (binding-incoming
          (filter (lambda (edge)
                    (and (= (cadr edge) 1)
                         (equal? (dag-symbol g (car edge)) "λ")))
                  incoming))
         (non-binding-color1
          (filter (lambda (edge)
                    (and (= (cadr edge) 1)
                         (not (equal? (dag-symbol g (car edge)) "λ"))))
                  incoming))
         (errors '()))
    (unless (null? succs)
      (set! errors
            (cons (format #f "Node ~a (Variable 'O') must have no successors." n)
                  errors)))
    (when (> (length color0-incoming) 1)
      (set! errors
            (cons (format #f "Variable node ~a may have at most one incoming edge of color 0, found ~a."
                          n
                          (length color0-incoming))
                  errors)))
    (when (> (length color1-incoming) 1)
      (set! errors
            (cons (format #f "Variable node ~a may have at most one incoming edge of color 1, found ~a."
                          n
                          (length color1-incoming))
                  errors)))
    (when (> (length binding-incoming) 1)
      (set! errors
            (cons (format #f "Variable node ~a may be bound by at most one abstraction, found ~a binding edges."
                          n
                          (length binding-incoming))
                  errors)))
    (for-each
     (lambda (edge)
       (set! errors
             (cons (format #f "Variable node ~a may only receive color 1 edges from abstractions, found from node ~a (~a)."
                           n
                           (car edge)
                           (dag-symbol g (car edge)))
                   errors)))
     non-binding-color1)
    (reverse errors)))

(define (application-errors g n)
  (let* ((succs (dag-successors g n))
         (color0 (dag-successors-by-color g n 0))
         (errors '()))
    (unless (= (length color0) 2)
      (set! errors
            (cons (format #f "Node ~a (Application '@') must have exactly 2 successors of color 0, found ~a."
                          n
                          (length color0))
                  errors)))
    (unless (= (length succs) (length color0))
      (set! errors
            (cons (format #f "Node ~a (Application '@') must only have successors of color 0." n)
                  errors)))
    (when (= (length color0) 2)
      (let* ((left (car color0))
             (right (cadr color0))
             (left-reachable (reachable-set g left))
             (right-reachable (reachable-set g right))
             (overlap (lset-intersection equal? left-reachable right-reachable)))
        (unless (null? overlap)
          (set! errors
                (cons (format #f "Node ~a (Application '@') must point to two distinct DAGs, but its branches overlap at ~a."
                              n
                              overlap)
                      errors)))))
    (reverse errors)))

(define (abstraction-errors g n)
  (let* ((succs (dag-successors g n))
         (color0 (dag-successors-by-color g n 0))
         (color1 (dag-successors-by-color g n 1))
         (errors '()))
    (unless (= (length color0) 1)
      (set! errors
            (cons (format #f "Node ~a (Abstraction 'λ') must have exactly 1 body successor (color 0), found ~a."
                          n
                          (length color0))
                  errors)))
    (unless (= (length succs) (+ (length color0) (length color1)))
      (set! errors
            (cons (format #f "Node ~a (Abstraction 'λ') must only have successors of color 0 and 1." n)
                  errors)))
    (when (= (length color0) 1)
      (let* ((body-root (car color0))
             (reachable-from-body (reachable-set g body-root)))
        (for-each
         (lambda (target)
           (let ((target-sym (dag-symbol g target)))
             (if (equal? target-sym "O")
                 (unless (member target reachable-from-body)
                   (set! errors
                         (cons (format #f "Node ~a (Abstraction 'λ') binds variable ~a which is not in its body (node ~a)."
                                       n
                                       target
                                       body-root)
                               errors)))
                 (set! errors
                       (cons (format #f "Node ~a (Abstraction 'λ') binding (color 1) points to non-variable node ~a (~a)."
                                     n
                                     target
                                     target-sym)
                             errors)))))
         color1)))
    (reverse errors)))

(define (node-errors g n)
  (let ((sym (dag-symbol g n)))
    (cond
     ((equal? sym "O") (variable-errors g n))
     ((equal? sym "@") (application-errors g n))
     ((equal? sym "λ") (abstraction-errors g n))
     (else
      (list (format #f "Node ~a has invalid label '~a'. Only 'O', '@', 'λ' are allowed." n sym))))))

(define (validate-lambda-dag-errors adjacency-list)
  (let ((structural-errors (dag-validation-errors adjacency-list)))
    (if (not (null? structural-errors))
        structural-errors
        (let* ((g (make-dag adjacency-list))
               (nodes (dag-nodes g)))
          (append-map (lambda (n) (node-errors g n)) nodes)))))

(define (validate-lambda-dag adjacency-list)
  (let ((errors (validate-lambda-dag-errors adjacency-list)))
    (if (null? errors)
        (begin
          (display "DAG is a valid Lambda Calculus representation.\n")
          #t)
        (begin
          (display "Validation errors found:\n")
          (for-each (lambda (e) (display "  - ") (display e) (newline)) errors)
          #f))))

;; Simple CLI for validator
(define (main args)
  (if (null? (cdr args))
      (display "Usage: guile lambda-validator.scm <adjacency-list-file>\n")
      (let* ((file (cadr args))
             (input (call-with-input-file file read)))
        (validate-lambda-dag input))))

(let ((args (command-line)))
  (when (and (pair? args) (string-suffix? "lambda-validator.scm" (car args)))
    (main args)))
