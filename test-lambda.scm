(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(add-to-load-path (getcwd))
(use-modules (lambda-validator))

(define (test name adj expected)
  (display (format #f "Testing ~a...\n" name))
  (let ((res (validate-lambda-dag adj)))
    (if (eq? res expected)
        (display "PASS\n")
        (display "FAIL\n"))
    (newline)))

;; 1. Valid: Identity function \x.x
(test "Identity Function"
      '((1 "λ" ((2) (2)))
        (2 "O" (())))
      #t)

;; 2. Valid: Application (\x.x) (\y.y)
(test "Application"
      '((1 "@" ((2 4)))
        (2 "λ" ((3) (3)))
        (3 "O" (()))
        (4 "λ" ((5) (5)))
        (5 "O" (())))
      #t)

;; 3. Invalid: Wrong label
(test "Invalid Label"
      '((1 "X" (())))
      #f)

;; 4. Invalid: Variable with successors
(test "Variable with Successors"
      '((1 "O" ((2))))
      #f)

;; 5. Invalid: Application with wrong successors count
(test "Application wrong successors"
      '((1 "@" ((2)))
        (2 "O" (())))
      #f)

;; 6. Invalid: Over-bound variable
(test "Over-bound variable"
      '((1 "λ" ((3) (3)))
        (2 "λ" ((3) (3)))
        (3 "O" (())))
      #f)

;; 7. Invalid: Out-of-scope binding
(test "Out-of-scope binding"
      '((1 "λ" ((2) (3)))
        (2 "O" (()))
        (3 "O" (())))
      #f)

;; 8. Invalid: Missing target
(test "Missing target"
      '((1 "@" ((2 3)))
        (2 "λ" ((4) (4)))
        (4 "O" (())))
      #f)

;; 9. Invalid: Cycle
(test "Cycle"
      '((1 "@" ((2 3)))
        (2 "λ" ((1) (4)))
        (3 "O" (()))
        (4 "O" (())))
      #f)

;; 10. Invalid: Application branches overlap
(test "Application branch overlap"
      '((1 "@" ((2 4)))
        (2 "λ" ((3) (3)))
        (3 "O" (()))
        (4 "@" ((3 5)))
        (5 "O" (())))
      #f)

;; 11. Invalid: color 1 edge to variable from non-abstraction
(test "Non-abstraction color 1 to variable"
      '((1 "@" (() (2)))
        (2 "O" (())))
      #f)

;; 12. Invalid: variable with two incoming color 0 edges
(test "Two incoming color 0 edges to variable"
      '((1 "@" ((2 3)))
        (2 "O" (()))
        (3 "O" (()))
        (4 "@" ((5 3)))
        (5 "O" (())))
      #f)

;; 13. Invalid: variable with two incoming color 1 edges
(test "Two incoming color 1 edges to variable"
      '((1 "λ" ((3) (3)))
        (2 "λ" ((4) (3)))
        (3 "O" (()))
        (4 "O" (())))
      #f)
