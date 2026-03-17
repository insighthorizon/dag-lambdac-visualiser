(define-module (dag)
  #:use-module (srfi srfi-1) ;; for fold, find, etc.
  #:export (make-dag dag-nodes dag-successors dag-predecessors dag-symbol dag? topological-sort dag-validate pair-up))
(define (make-dag adjacency-list)
  ;; adjacency-list: ((id label ((neighbor-id ...) (neighbor-id ...) ...)) ...)
  (let loop ((entries adjacency-list) (seen '()) (acc '()))
    (if (null? entries)
        (reverse acc)
        (let* ((entry (car entries))
               (id (car entry))
               (sym (cadr entry))
               (edge-lists (caddr entry)))
          (if (member id seen)
              (loop (cdr entries) seen acc)
              (let* ((processed-edges
                      (let edge-loop ((lists edge-lists) (color 0) (e-acc '()))
                        (if (null? lists)
                            (reverse e-acc)
                            (edge-loop (cdr lists)
                                       (+ color 1)
                                       (let inner ((items (car lists)) (i-acc e-acc))
                                         (if (null? items)
                                             i-acc
                                             (inner (cdr items)
                                                    (cons (list (car items) color) i-acc)))))))))
                (loop (cdr entries)
                      (cons id seen)
                      (cons (list id sym processed-edges) acc))))))))

(define (dag-validate dag)
  ;; Returns a list of (source-id missing-target-id) pairs
  (let ((defined-nodes (dag-nodes dag)))
    (append-map (lambda (entry)
                  (let ((src (car entry))
                        (successors (map car (list-ref entry 2))))
                    (filter-map (lambda (target)
                                  (if (member target defined-nodes)
                                      #f
                                      (list src target))) ;; This will be concatenated by append-map
                                successors)))
                dag)))

;; Helper to group a flat list into pairs
(define (pair-up lst)
  (if (or (null? lst) (null? (cdr lst)))
      '()
      (cons (list (car lst) (cadr lst)) (pair-up (cddr lst)))))


(define (dag-nodes dag)
  (map car dag))

(define (dag-symbol dag node-id)
  (let ((found (assoc node-id dag)))
    (if found (list-ref found 1) #f)))

(define (dag-successors dag node-id)
  ;; Returns ((neighbor-id color-idx) ...)
  (let ((found (assoc node-id dag)))
    (if found (list-ref found 2) '())))

(define (dag-predecessors dag node-id)
  (filter-map (lambda (entry)
                (if (member node-id (map car (list-ref entry 2)))
                    (car entry)
                    #f))
              dag))

(define (dag? dag)
  ;; Check for cycles using DFS
  (let ((visited '())
        (stack '()))
    (define (has-cycle? node)
      (cond
       ((member node stack) #t)
       ((member node visited) #f)
       (else
        (begin
          (set! stack (cons node stack))
          (let ((result (any has-cycle? (dag-successors dag node))))
            (set! stack (cdr stack))
            (set! visited (cons node visited))
            result)))))
    (not (any has-cycle? (dag-nodes dag)))))

(define (topological-sort dag)
  ;; Kahn's algorithm or DFS based
  (let ((visited '())
        (sorted '()))
    (define (visit node)
      (unless (member node visited)
        (set! visited (cons node visited))
        (for-each (lambda (v-info) (visit (car v-info))) (dag-successors dag node))
        (set! sorted (cons node sorted))))
    (for-each visit (dag-nodes dag))
    sorted))
