(add-to-load-path (string-append (getcwd) "/dag-visualiser"))
(define-module (lambda-pre-evaluator)
  #:use-module (dag)
  #:use-module (lambda-evaluator)
  #:use-module (srfi srfi-1)
  #:export (pre-evaluate-once
            pre-evaluation-highlight-color))

(define (entry-edge-lists entry)
  (if entry (caddr entry) '()))

(define (pre-evaluation-highlight-color adjacency-list)
  (let* ((g (make-dag adjacency-list))
         (used-colors
          (delete-duplicates
           (append-map (lambda (n) (map cadr (dag-successors g n)))
                       (dag-nodes g)))))
    (or (find (lambda (c) (not (member c used-colors))) '(2 3 4 5))
        5)))

(define (ensure-length edge-lists idx)
  (let loop ((lists edge-lists))
    (if (> (length lists) idx)
        lists
        (loop (append lists (list '()))))))

(define (add-highlight-target edge-lists idx target)
  (let* ((prepared (ensure-length edge-lists idx))
         (current (list-ref prepared idx))
         (updated (if (member target current) current (append current (list target)))))
    (let loop ((i 0) (lists prepared) (acc '()))
      (if (null? lists)
          (reverse acc)
          (loop (+ i 1)
                (cdr lists)
                (cons (if (= i idx) updated (car lists)) acc))))))

(define (update-entry-highlight entry idx targets)
  (let loop ((remaining targets)
             (edge-lists (entry-edge-lists entry)))
    (if (null? remaining)
        (list (car entry) (cadr entry) edge-lists)
        (loop (cdr remaining)
              (add-highlight-target edge-lists idx (car remaining))))))

(define (pre-evaluate-once adjacency-list)
  (let ((info (next-reduction-info adjacency-list)))
    (if (not info)
        #f
        (let* ((g (make-dag adjacency-list))
               (highlight-color (pre-evaluation-highlight-color adjacency-list))
               (app (cdr (assoc 'app info)))
               (abstraction (cdr (assoc 'abstraction info)))
               (argument-root (cdr (assoc 'argument-root info)))
               (body-root (cdr (assoc 'body-root info)))
               (bound-vars (cdr (assoc 'bound-vars info)))
               (highlight-edges
                (append
                 (list (cons app abstraction)
                       (cons app argument-root)
                       (cons abstraction body-root))
                 (map (lambda (target) (cons abstraction target)) bound-vars))))
          (map
           (lambda (entry)
             (let* ((id (car entry))
                    (targets (map cdr (filter (lambda (pair) (equal? (car pair) id)) highlight-edges))))
               (if (null? targets)
                   entry
                   (update-entry-highlight entry highlight-color targets))))
           adjacency-list)))))
