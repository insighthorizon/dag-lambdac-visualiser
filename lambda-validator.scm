(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (lambda-validator)
  #:use-module (dag)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (ice-9 hash-table)
  #:export (validate-lambda-dag))

;; Labels:
;; "O" - Variable
;; "@" - Application
;; "λ" - Abstraction (Lambda)

(define (validate-lambda-dag adjacency-list)
  (let* ((g (make-dag adjacency-list))
         (nodes (dag-nodes g))
         (errors '())
         (add-error! (lambda (msg) (set! errors (cons msg errors))))
         (binding-count (make-hash-table)))

    ;; Initialize binding count for all variable nodes
    (for-each (lambda (n)
                (let ((sym (dag-symbol g n)))
                  (when (equal? sym "O")
                    (hash-set! binding-count n 0))))
              nodes)

    (for-each (lambda (n)
                (let* ((sym (dag-symbol g n))
                       (succs (dag-successors g n)))
                  (cond
                   ((equal? sym "O")
                    (unless (null? succs)
                      (add-error! (format #f "Node ~a (Variable 'O') must have no successors." n))))
                   
                   ((equal? sym "@")
                    (let ((color0 (filter (lambda (s) (= (cadr s) 0)) succs)))
                      (unless (= (length color0) 2)
                        (add-error! (format #f "Node ~a (Application '@') must have exactly 2 successors of color 0, found ~a." n (length color0))))
                      (unless (= (length succs) (length color0))
                        (add-error! (format #f "Node ~a (Application '@') must only have successors of color 0." n)))))

                   ((equal? sym "λ")
                    (let ((color0 (filter (lambda (s) (= (cadr s) 0)) succs))
                          (color1 (filter (lambda (s) (= (cadr s) 1)) succs)))
                      (unless (= (length color0) 1)
                        (add-error! (format #f "Node ~a (Abstraction 'λ') must have exactly 1 body successor (color 0), found ~a." n (length color0))))
                      (unless (= (length succs) (+ (length color0) (length color1)))
                        (add-error! (format #f "Node ~a (Abstraction 'λ') must only have successors of color 0 and 1." n)))
                      
                      ;; Scope check: color1 targets must be reachable from color0 target
                      (when (= (length color0) 1)
                        (let* ((body-root (car (car color0)))
                               (reachable-from-body (make-hash-table)))
                          (define (mark-reachable m)
                            (unless (hash-ref reachable-from-body m)
                              (hash-set! reachable-from-body m #t)
                              (for-each (lambda (v-info) (mark-reachable (car v-info))) (dag-successors g m))))
                          (mark-reachable body-root)

                          (for-each (lambda (s)
                                      (let* ((target (car s))
                                             (target-sym (dag-symbol g target)))
                                        (if (equal? target-sym "O")
                                            (begin
                                              (hash-set! binding-count target (+ 1 (hash-ref binding-count target 0)))
                                              (unless (hash-ref reachable-from-body target)
                                                (add-error! (format #f "Node ~a (Abstraction 'λ') binds variable ~a which is not in its body (node ~a)." n target body-root))))
                                            (add-error! (format #f "Node ~a (Abstraction 'λ') binding (color 1) points to non-variable node ~a (~a)." n target target-sym)))))
                                    color1)))))
                   
                   (else
                    (add-error! (format #f "Node ~a has invalid label '~a'. Only 'O', '@', 'λ' are allowed." n sym))))))
              nodes)

    ;; Check for over-bound variables
    (hash-for-each (lambda (n count)
                     (when (> count 1)
                       (add-error! (format #f "Variable node ~a is bound by ~a abstraction nodes. Each variable can be bound by at most one." n count))))
                   binding-count)

    (if (null? errors)
        (begin
          (display "DAG is a valid Lambda Calculus representation.\n")
          #t)
        (begin
          (display "Validation errors found:\n")
          (for-each (lambda (e) (display "  - ") (display e) (newline)) (reverse errors))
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
