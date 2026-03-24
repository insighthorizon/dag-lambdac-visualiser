(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(add-to-load-path (getcwd))
(use-modules (lambda-evaluator))
(use-modules (lambda-pre-evaluator))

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

;; 1. Beta-reduce identity: (@ (λ x. x) y) => y
;; DAG: 1 is application, 2 is λ, 4 is bound variable, 3 is argument.
(define dag-id
  '((1 "@" ((2 3)))
    (2 "λ" ((4) (4)))
    (3 "O" (()))
    (4 "O" (()))))

;; Right branch is copied to fresh id 5 and everything else is removed.
(define expected-id
  '((5 "O" (()))))

(assert-equal "Beta reduce identity" (beta-reduce-once dag-id) expected-id)

;; 2. No reduction if root is not application.
(define dag-noop
  '((1 "O" (()))))

(assert-equal "No reduction for non-application root" (beta-reduce-once dag-noop) dag-noop)

;; 3. Abstraction with body not equal to bound var.
;; (@ (λ x. (@ x x)) y) => (@ y y)
(define dag-dup
  '((1 "@" ((2 5)))
    (2 "λ" ((3) (4)))
    (3 "@" ((4 4)))
    (4 "O" (()))
    (5 "O" (()))))

;; Argument (node 5) is copied once and shared by both edges.
(define expected-dup
  '((3 "@" ((6 6)))
    (6 "O" (()))))

(assert-equal "Beta reduce duplicate use" (beta-reduce-once dag-dup) expected-dup)

;; 4. Leftmost-outermost redex not at root.
;; (@ (@ (λ x. x) y) z) => (@ y z)
(define dag-leftmost
  '((1 "@" ((2 6)))
    (2 "@" ((3 5)))
    (3 "λ" ((4) (4)))
    (4 "O" (()))
    (5 "O" (()))
    (6 "O" (()))))

(define expected-leftmost
  '((1 "@" ((7 6)))
    (6 "O" (()))
    (7 "O" (()))))

(assert-equal "Leftmost-outermost redex" (beta-reduce-once dag-leftmost) expected-leftmost)

;; 5. Evaluation sequence includes step 0 and the final irreducible DAG.
(assert-equal "Evaluation steps"
              (evaluation-steps dag-id 25)
              (list dag-id expected-id))

;; 6. Pre-evaluation highlights the next redex using an extra edge color.
(define expected-pre-id
  '((1 "@" ((2 3) () (2 3)))
    (2 "λ" ((4) (4) (4)))
    (3 "O" (()))
    (4 "O" (()))))

(assert-equal "Pre-evaluation DAG" (pre-evaluate-once dag-id) expected-pre-id)

;; 7. Pre-evaluation should not color body-internal application edges.
(define dag-self-apply
  '((1 "@" ((2 3)))
    (2 "λ" ((4) (6 7)))
    (3 "λ" ((5) (8 9)))
    (4 "@" ((6 7)))
    (5 "@" ((8 9)))
    (6 "O" ())
    (7 "O" ())
    (8 "O" ())
    (9 "O" ())))

(define expected-pre-self-apply
  '((1 "@" ((2 3) () (2 3)))
    (2 "λ" ((4) (6 7) (4 6 7)))
    (3 "λ" ((5) (8 9)))
    (4 "@" ((6 7)))
    (5 "@" ((8 9)))
    (6 "O" ())
    (7 "O" ())
    (8 "O" ())
    (9 "O" ())))

(assert-equal "Pre-evaluation does not color body edges"
              (pre-evaluate-once dag-self-apply)
              expected-pre-self-apply)

;; Tinker section: define your own DAGs below and call beta-reduce-once.
;; Example:
;; (define my-dag '((1 "@" ((2 3))) (2 "λ" ((4) (4))) (3 "O" (())) (4 "O" (()))))
;; (write (beta-reduce-once my-dag)) (newline)
