(add-to-load-path (getcwd))
(use-modules (visualizer))

(define (run-test name dag)
  (display "========================================\n")
  (format #t "Test: ~a\n" name)
  (display "========================================\n")
  (visualize dag 80 40)
  (newline))

;; 1. Long crossing edges (skipping layers)
(define long-crossing-dag
  '((1 "Start" ((2)))
    (2 "Layer1" ((3)))
    (3 "Layer2" ((4)))
    (4 "Layer3" ((5)))
    (5 "End" (()))
    ;; Edge skipping Layer1, Layer2
    (1 "Jump" (() (4)))))

;; 2. Multiple initial nodes pointing to common descendant
(define multi-init-dag
  '((1 "S1" ((4)))
    (2 "S2" ((4)))
    (3 "S3" ((4)))
    (4 "Mid" ((5 6)))
    (5 "E1" (()))
    (6 "E2" (()))))

;; 3. Complex multi-layered DAG with different colors
(define complex-dag
  '((1 "Root" ((2 3) (4 5)))
    (2 "A1" ((6)))
    (3 "A2" ((6 7)))
    (4 "B1" ((7)))
    (5 "B2" ((8)))
    (6 "C1" ((9)))
    (7 "C2" ((9)))
    (8 "C3" ((10)))
    (9 "D1" ((11)))
    (10 "D2" ((11)))
    (11 "Sink" (()))))

;; 4. Parallel independent graphs + Orphan
(define parallel-dag
  '((1 "G1-1" ((2)))
    (2 "G1-2" (()))
    (3 "G2-1" ((4)))
    (4 "G2-2" (()))
    (5 "Orphan" (()))))

;; 5. Very complex DAG with multi-layer crossings and fan-in/fan-out
(define very-complex-dag
  '((1 "Start" ((2 3 4)))
    (2 "A" ((5 6)))
    (3 "B" ((6 7)))
    (4 "C" ((5 7)))
    ;; Nodes 5, 6, 7 are in Layer 2
    (5 "D1" ((8)))
    (6 "D2" ((9)))
    (7 "D3" ((8 9)))
    ;; Node 1 (Layer 0) points to 8 (Layer 3) - skipping layers 1 and 2
    (1 "Jump1" (() () (8)))
    ;; Node 2 (Layer 1) points to 10 (Layer 4) - skipping layers 2 and 3
    (2 "Jump2" (() () () (10)))
    (8 "E1" ((10)))
    (9 "E2" ((10)))
    (10 "End" (()))))

;; 6. Multi-level Vertical Skips
(define vertical-skip-dag
  '((1 "L0" ((2) (3) (4) (5)))
    (2 "L1" ((6)))
    (3 "L2" ((7)))
    (4 "L3" ((8)))
    (5 "L4" ((9)))
    ;; Node 1 (L0) skips to L5
    (1 "S_L0_L5" (() () () () () (10)))
    ;; Node 2 (L1) skips to L4
    (2 "S_L1_L4" (() () () () (9)))
    (6 "L2b" ((7)))
    (7 "L3b" ((8)))
    (8 "L4b" ((9)))
    (9 "L5" ((10)))
    (10 "L6" (()))))

(define realistic-example-dag
  '((1 "()" ((2 3)))
    (2 "()" ((4 5)))
    (3 λ ((6)))
    (4 λ ((7) (10)))
    (5 λ ((8)))
    (6 λ ((9) (15 17 18)))
    (7 λ ((10)))
    (8 λ ((11) (11)))
    (9 λ ((12) (16)))
    (10 "O" ())
    (11 "O" ())
    (12 "()" ((13 14)))
    (13 "()" ((15 16)))
    (14 "()" ((17 18)))
    (15 "O" ())
    (16 "O" ())
    (17 "O" ())
    (18 "O" ())
    (18 "O" ())
    (18 "Ooo" ())))

;; (run-test "Long Crossing Edges" long-crossing-dag)
;; (run-test "Multiple Initial Nodes" multi-init-dag)
;; (run-test "Complex Multi-layered" complex-dag)
;; (run-test "Parallel and Orphans" parallel-dag)
;; (run-test "Very Complex with Multi-layer Jumps" very-complex-dag)
;; (run-test "Multi-level Vertical Skips" vertical-skip-dag)
(visualize realistic-example-dag 100 60)

