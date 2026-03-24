(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(use-modules (dag))

(define (assert-equal name got expected)
  (display (format #f "Testing ~a...\n" name))
  (if (equal? got expected)
      (display "PASS\n")
      (begin
        (display "FAIL\n")
        (display "Expected:\n")
        (write expected)
        (newline)
        (display "Got:\n")
        (write got)
        (newline)))
  (newline))

(define acyclic-dag
  (make-dag '((1 "A" ((2)))
              (2 "B" ((3)))
              (3 "C" (())))))

(define cyclic-dag
  (make-dag '((1 "A" ((2)))
              (2 "B" ((1))))))

(assert-equal "Acyclic DAG passes cycle check" (dag? acyclic-dag) #t)
(assert-equal "Cyclic DAG fails cycle check" (dag? cyclic-dag) #f)
(assert-equal "Reachable nodes preserve traversal order"
              (dag-reachable-nodes acyclic-dag 1)
              '(1 2 3))
(assert-equal "Structural validation catches duplicates, missing nodes, and cycles"
              (dag-validation-errors '((1 "A" ((2)))
                                       (1 "B" ((3)))
                                       (2 "C" ((5)))
                                       (4 "D" ((1)))))
              '("Node 1 is defined more than once."
                "Node 2 points to missing node 5."))
