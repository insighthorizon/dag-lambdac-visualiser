(add-to-load-path (getcwd))
(define-module (visualizer)
  #:use-module (braille-canvas)
  #:use-module (dag)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 hash-table)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:export (visualize main))

(define (visualize adjacency-list width height)
  (let* ((warnings '())
         (add-warning! (lambda (msg) (set! warnings (cons msg warnings))))
         ;; Pre-check duplicates and filter them for make-dag
         (deduplicated-list 
          (let loop ((entries adjacency-list) (seen '()) (acc '()))
            (if (null? entries)
                (reverse acc)
                (let* ((entry (car entries))
                       (id (car entry)))
                  (if (member id seen)
                      (begin
                        (add-warning! (format #f "Warning: Node ~a defined more than once. Using first definition." id))
                        (loop (cdr entries) seen acc))
                      (loop (cdr entries) (cons id seen) (cons entry acc)))))))
         (g (make-dag deduplicated-list))
         (nodes (dag-nodes g)))

    (if (not (dag? g))
        (begin
          (display "Error: Not a DAG (cycle detected)\n" (current-error-port))
          (force-output (current-error-port)))
        (let* ((memo-levels (make-hash-table))
               (predecessor-table (make-hash-table)))
          
          ;; Pre-build predecessor table for faster lookup
          (for-each (lambda (n) (hash-set! predecessor-table n '())) nodes)
          (for-each (lambda (u)
                      (for-each (lambda (v-info)
                                  (let ((v (car v-info)))
                                    (let ((current (hash-ref predecessor-table v)))
                                      (when current
                                        (hash-set! predecessor-table v (cons u current))))))
                                (dag-successors g u)))
                    nodes)

          ;; Recursive function with memoization to find node level
          (define (get-level node)
            (or (hash-ref memo-levels node)
                (let* ((preds (hash-ref predecessor-table node '()))
                       (lv (if (null? preds)
                               0
                               (+ 1 (apply max (map get-level (cons -1 preds)))))))
                  (hash-set! memo-levels node lv)
                  lv)))

          ;; Initialize memo
          (hash-set! memo-levels -1 -1)
          (for-each get-level nodes)

          (let* ((all-lvs (hash-map->list (lambda (k v) v) memo-levels))
                 (max-level (apply max (cons 0 all-lvs))))

            (let* ((level-buckets (make-vector (+ max-level 1) '())))
              (for-each (lambda (n)
                          (let ((l (hash-ref memo-levels n)))
                            (vector-set! level-buckets l (cons n (vector-ref level-buckets l)))))
                        nodes)

              (let* ((canvas (make-canvas width height))
                     (dot-width (* width 2))
                     (dot-height (* height 4))
                     ;; Use cell-based steps to avoid collisions and improve smoothness
                     (cell-y-step (if (= max-level 0) 0 (max 1 (quotient (- height 1) max-level))))
                     (node-coords (make-hash-table))
                     (leaf-indices (make-hash-table))
                     (next-leaf 1))

                (when (>= max-level height)
                  (add-warning! (format #f "Warning: DAG too deep for canvas height (~a levels > ~a lines). Bottom nodes will be cut off. Use -h to increase height." (+ max-level 1) height)))

                ;; DFS to visit leaves in left-to-right order and assign indices
                (let* ((visited (make-hash-table))
                       (roots (filter (lambda (n) (null? (hash-ref predecessor-table n))) nodes)))
                  (define (visit-leaves n)
                    (unless (hash-ref visited n)
                      (hash-set! visited n #t)
                      (let ((succs (dag-successors g n)))
                        (if (null? succs)
                            (begin
                              (hash-set! leaf-indices n next-leaf)
                              (set! next-leaf (+ next-leaf 1)))
                            (for-each (lambda (v-info) (visit-leaves (car v-info))) succs)))))
                  (for-each visit-leaves roots))

                ;; Calculate ideal X for all nodes
                (let ((ideal-x (make-hash-table)))
                  (define (get-ideal-x n)
                    (or (hash-ref ideal-x n)
                        (let* ((succs (dag-successors g n))
                               (ix (if (null? succs)
                                       (hash-ref leaf-indices n 0) ;; 0 for safety, but nodes with no succs are leaves
                                       (/ (apply + (map (lambda (v) (get-ideal-x (car v))) succs))
                                          (length succs)))))
                          (hash-set! ideal-x n ix)
                          ix)))
                  (for-each get-ideal-x nodes)

                  ;; For each level, resolve collisions and assign final horizontal slots
                  (let ((final-slots (make-hash-table))
                        (max-slots next-leaf)) ;; Initial estimate
                    (do ((l 0 (+ l 1)))
                        ((= l (+ max-level 1)))
                      (let* ((nodes-at-level (vector-ref level-buckets l))
                             ;; Sort by ideal-x, then by ID to break ties
                             (sorted (sort nodes-at-level (lambda (a b)
                                                            (let ((xa (hash-ref ideal-x a))
                                                                  (xb (hash-ref ideal-x b)))
                                                              (if (= xa xb)
                                                                  (let ((sa (or (dag-symbol g a) a))
                                                                        (sb (or (dag-symbol g b) b)))
                                                                    (string<? (object->string sa) (object->string sb)))
                                                                  (< xa xb)))))))
                        ;; Assign slots 1..N based on sorted order, but try to stay vertical if possible?
                        ;; Actually, the simplest way is to give each node a unique lane 1..max-nodes
                        ;; or map the sorted nodes at this level to lanes.
                        ;; To satisfy "everything can stay vertical", we use a global lane assignment.
                        ;; Let's use the ideal-x to assign lanes.
                        (let loop ((ns sorted) (last-lane -100))
                          (unless (null? ns)
                            (let* ((n (car ns))
                                   (lane (hash-ref ideal-x n))
                                   ;; If collision, nudge right
                                   (final-lane (if (<= lane last-lane) (+ last-lane 1) lane)))
                              (hash-set! final-slots n final-lane)
                              (set! max-slots (max max-slots final-lane))
                              (loop (cdr ns) final-lane))))))

                    (let* ((global-x-step (quotient width (+ max-slots 1))))
                      (for-each (lambda (n)
                                  (let* ((l (hash-ref memo-levels n))
                                         (lane (hash-ref final-slots n))
                                         (cell-x (max 1 (floor (* lane global-x-step))))
                                         (cell-y (* l cell-y-step))
                                         (x (* cell-x 2))
                                         (y (+ (* cell-y 4) 2)))
                                    (hash-set! node-coords n (cons x y))))
                                nodes))))

                ;; Draw edges
                (for-each (lambda (u)
                            (let* ((u-pos (hash-ref node-coords u))
                                   (u-x (car u-pos))
                                   (u-y (cdr u-pos)))
                              (for-each (lambda (v-info)
                                          (let* ((v (car v-info))
                                                 (color (cadr v-info))
                                                 (v-pos (hash-ref node-coords v)))
                                            (if v-pos
                                                (draw-line canvas u-x u-y (car v-pos) (cdr v-pos) color)
                                                (add-warning! (format #f "Warning: Target node ~a of node ~a not found in DAG (edge skipped)." v u)))))
                                        (dag-successors g u))))
                          nodes)

                ;; Draw nodes
                (for-each (lambda (n)
                            (let* ((pos (hash-ref node-coords n))
                                   (nx (car pos))
                                   (ny (cdr pos))
                                   (symbol (or (dag-symbol g n) n))
                                   (label (cond ((char? symbol) (string symbol))
                                                ((string? symbol) symbol)
                                                (else (object->string symbol))))
                                   (label-len (string-length label))
                                   (nx-shifted (- nx (* 2 (quotient label-len 2)))))
                              (canvas-set-char! canvas nx-shifted ny label)))
                          nodes)

                ;; Print warnings first
                (for-each (lambda (w) (display w) (newline)) (reverse warnings))
                (canvas-render canvas))))))))

(define (get-terminal-size)
  (let* ((port (open-input-pipe "stty size 2>/dev/null"))
         (size-str (read-line port)))
    (close-pipe port)
    (if (and (string? size-str) (not (string-null? size-str)))
        (let ((parts (string-split size-str #\space)))
          (cons (string->number (cadr parts))  ;; width
                (string->number (car parts)))) ;; height
        (cons 80 40))))

(define (main args)
  (let* ((term-size (get-terminal-size))
         (option-spec `((width  (single-char #\w) (value #t))
                        (height (single-char #\h) (value #t))
                        (file   (single-char #\f) (value #t))
                        (help   (single-char #\?) (value #f))))
         (options (getopt-long args option-spec))
         (help-wanted (option-ref options 'help #f))
         (width (string->number (option-ref options 'width (number->string (car term-size)))))
         (height (string->number (option-ref options 'height (number->string (- (cdr term-size) 2)))))
         (file (option-ref options 'file #f))
         (remaining (option-ref options '() '())))

    (cond
     (help-wanted
      (display "Usage: guile visualizer.scm [options] [adjacency-list]\n")
      (display "Options:\n")
      (display "  -w, --width=N   Canvas width (chars), default: auto\n")
      (display "  -h, --height=N  Canvas height (chars), default: auto\n")
      (display "  -f, --file=FILE Read adjacency list from file\n")
      (display "\nTip: For very wide graphs, use '-w 300 | less -RS' to scroll horizontally with colors.\n"))
     (file
      (let ((input (call-with-input-file file read)))
        (visualize input width height)))
     ((not (null? remaining))
      (let ((input (read (open-input-string (car remaining)))))
        (visualize input width height)))
     (else
      (display "No input provided. Use -f or provide adjacency list as argument.\n")))))

(let ((args (command-line)))
  (when (not (null? (cdr args)))
    (main args)))
