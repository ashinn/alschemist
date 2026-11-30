
(define learning-rate (make-parameter 0.01))
(define max-learning-iterations (make-parameter 10000000))
(define learning-batch-size (make-parameter 1000))
(define loss-epsilon (make-parameter 0.0))
(define velocity-retained (make-parameter .9))
(define gradient-decay-rate (make-parameter .9))
(define gradient-stabilizer (make-parameter 1e-8))

;;> Normalize the numbered \var{column-indices} of \var{a} by
;;> subtracting their mean and dividing by their stdev, a common
;;> preprocessing step in machine learning.
(define (array-normalize-columns a column-indices)
  (let* ((res (array-copy a))
         (columns (array-columns res)))
    (let lp ((cols column-indices))
      (cond
       ((null? cols)
        res)
       (else
        (let ((col (array-ref columns (car cols))))
          (array-! col (mean col))
          (array/! col (stdev col))
          (lp (cdr cols))))))))

;; aka MSE
(define (l2-loss target . o)
  (let ((debug (and (pair? o) (car o))))
    (lambda (xs ys)
      (lambda (weights)
        (let ((pred-ys ((target (const xs)) weights)))
          (if debug
              (debug xs ys pred-ys)
              (dbg "pred-ys: " pred-ys))
          (.mean (.sum-axis (.square (.- pred-ys ys)))))))))

(define (sampling-loss expectant xs ys . o)
  (let* ((random-source (if (pair? o) (car o) default-random-source))
         (n (interval-width (array-domain xs) 0))
         (dist (discrete-uniform-distribution 0 (- n 1) 1 random-source)))
    (lambda (weights)
      (let* ((indices (random-multi-sample (learning-batch-size) dist))
             (sample-xs (array-select/copy xs 0 indices))
             (sample-ys (array-select/copy ys 0 indices)))
        (dbg "sample-xs: " sample-xs " sample-ys: " sample-ys)
        ((expectant sample-xs sample-ys)
         weights)))))

;; There are various differences but tentatively using the signature
;; of The Little Learner, allowing us to orthogonally control aspects
;; of gradient descent such as stochastic or velocity.

(define (gradient-descent inflate deflate update)
  ;; Ensure the weights are duals and all have a label for debugging.
  (define (label-weights weights)
    (let lp ((i 0) (ls weights) (res '()))
      (cond
       ((null? ls) (reverse res))
       ;;((dual-label (car ls)) (lp (+ i 1) (cdr ls) (cons (car ls) res)))
       (else
        (let ((label (string->symbol (string-append "w" (number->string i)))))
          (lp (+ i 1) (cdr ls) (cons (dual-with-label (car ls) label) res)))))))
  (lambda (obj-fn weights)
    (let lp ((weights (map inflate (label-weights (map as-dual weights))))
             (revs 0))
      (let ((deflated-weights (map deflate weights)))
        (if (>= revs (max-learning-iterations))
            deflated-weights
            (let ((loss (obj-fn deflated-weights)))
              (info "gradient-descent " (number->string revs) " "
                    (map dual-label deflated-weights)
                    " loss: " (dual-value loss))
              (if (<= (abs (dual-value loss)) (loss-epsilon))
                  deflated-weights
                  (lp (force-updates
                       (map update weights (gradient loss deflated-weights)))
                      (+ revs 1)))))))))

;; The updates leave the new weights and optimizer state as lazy
;; arrays, computed here together, so that on the device the updates
;; of all the weights are done by a single kernel.
(define (force-updates states)
  (define (items state) (if (pair? state) state (list state)))
  (define (force x)
    (cond
     ((and (dual? x) (lazy-array? (dual-value x)))
      (dual-with-label (as-dual (array-force (dual-value x))) (dual-label x)))
     ((lazy-array? x) (array-force x))
     (else x)))
  (array-force-groups
   (map (lambda (state) (map dual-value (items state))) states))
  (map (lambda (state)
         (if (pair? state) (map force state) (force state)))
       states))

;; Each update applies proc to lazy views of the arrays, leaving the
;; result lazy, to be computed by force-updates into the storage of
;; like, so the weights and optimizer state keep the storage they
;; started with (e.g. f32).
(define (update-map like proc . args)
  (let ((like (dual-value like))
        (res (apply proc (map (lambda (x) (array-lazy (dual-value x)))
                              args))))
    (if (and (specialized-array? like) (array? res))
        (array-lazy res (array-storage-class like))
        res)))

(define (naked-i w) w)
(define (naked-d w) w)
(define (naked-u w g)
  (let* ((rate (learning-rate))
         (res (update-map w (lambda (w g) (array- w (array* rate g))) w g)))
    (dbg "update: " (dual-label w) " => " `(- ,w (* ,rate ,g))
         " => " res)
    (dual-with-label (as-dual res) (dual-label w))))

(define naked-gradient-descent
  (gradient-descent naked-i naked-d naked-u))

(define (velocity-i w)
  (list w (if (array? (dual-value w)) (zeros (dual-value w)) 0.)))
(define (velocity-d w)
  (car w))
(define (velocity-u w g)
  (let* ((mu (velocity-retained))
         (rate (learning-rate))
         (v (update-map (car w) (lambda (v g) (array- (array* mu v) (array* rate g)))
                        (cadr w) g)))
    (list (dual-with-label (as-dual (update-map (car w)
                                                array+
                                                (car w) v))
                           (dual-label (car w)))
          v)))

(define velocity-gradient-descent
  (gradient-descent velocity-i velocity-d velocity-u))

(define (smooth decay-rate average x)
  (array+ (array* (dual-value decay-rate) (dual-value average))
          (array* (array- 1. (dual-value decay-rate)) (dual-value x))))

;; As smooth, the decaying average of x, for an update-map.
(define (smooth-of decay)
  (let ((keep (dual-value decay)))
    (lambda (average x)
      (array+ (array* keep average) (array* (- 1. keep) x)))))

(define (rms-i w)
  (list w (if (array? (dual-value w)) (zeros (dual-value w)) 0.)))
(define (rms-d w)
  (car w))
(define (rms-u w g)
  (let* ((rate (learning-rate))
         (eps (gradient-stabilizer))
         (smooth-r (smooth-of (gradient-decay-rate)))
         (r (update-map (car w) (lambda (r g) (smooth-r r (array-square g)))
                        (cadr w) g)))
    (list (dual-with-label
           (as-dual (update-map (car w)
                                (lambda (w g r)
                                  (array- w (array/ (array* rate g)
                                                    (array+ (array-sqrt r) eps))))
                                (car w) g r))
           (dual-label (car w)))
          r)))

(define rms-gradient-descent
  (gradient-descent rms-i rms-d rms-u))

(define (adam-i w)
  (let ((z (if (array? (dual-value w)) (zeros (dual-value w)) 0.)))
    (list w z z)))
(define (adam-d w)
  (car w))
(define (adam-u w g)
  (let* ((rate (learning-rate))
         (eps (gradient-stabilizer))
         (smooth-r (smooth-of (gradient-decay-rate)))
         (smooth-v (smooth-of (velocity-retained)))
         (r (update-map (car w) (lambda (r g) (smooth-r r (array-square g)))
                        (car (cddr w)) g))
         (v (update-map (car w) smooth-v (cadr w) g)))
    (list (dual-with-label
           (as-dual (update-map (car w)
                                (lambda (w v r)
                                  (array- w (array/ (array* rate v)
                                                    (array+ (array-sqrt r) eps))))
                                (car w) v r))
           (dual-label (car w)))
          v
          r)))

(define adam-gradient-descent
  (gradient-descent adam-i adam-d adam-u))

(define-record-type Block
  (make-block fn shape-list name)
  block?
  (fn block-fn)
  (shape-list block-ls)
  (name block-name))

(define (block fn shape-list . o)
  (make-block fn shape-list (and (pair? o) (car o))))

(define (linear t)
  (lambda (weights)
    (.+ (.@ t (.transpose (first weights)))
        (second weights))))

(define (relu t)
  (lambda (weights)
    (.rectify ((linear t) weights))))

(define (block-compose f g j)
  (lambda (t)
    (lambda (weights)
      ((g ((f t) weights))
       (drop weights j)))))

(define (stack2 ba bb)
  (block
   (block-compose
    (block-fn ba)
    (block-fn bb)
    (length (block-ls ba)))
   (append
    (block-ls ba)
    (block-ls bb))
   `(compose ,(length (block-ls ba)) ,(block-name ba) ,(block-name bb))))

(define (flip f) (lambda (a b) (f b a)))

(define (stack-blocks blocks)
  (fold (flip stack2) (car blocks) (cdr blocks)))

(define (dense-block n m)
  (block relu
         (list (list m n)
               (list m))
         'relu))

;; A dense block without the rectifier, e.g. for an output layer,
;; where a rectified unit that goes negative for every input gets no
;; gradient and can never recover.
(define (dense-block/linear n m)
  (block linear
         (list (list m n)
               (list m))
         'linear))

(define (init-weights shapes . o)
  (let ((storage (if (pair? o) (car o) generic-storage-class))
        (random-source (if (and (pair? o) (pair? (cdr o)))
                           (cadr o)
                           default-random-source)))
    (map (lambda (s) (init-shape s storage random-source)) shapes)))

(define (init-shape shape . o)
  (let ((storage (if (pair? o) (car o) generic-storage-class))
        (random-source (if (and (pair? o) (pair? (cdr o)))
                           (cadr o)
                           default-random-source)))
    (if (= 1 (length shape))
        (zeros (make-interval (vector (first shape))) storage)
        (random-array 0. (/ 2. (second shape)) shape storage random-source))))

(define (random-array mean variance shape . o)
  (let ((storage (if (pair? o) (car o) generic-storage-class))
        (random-source (if (and (pair? o) (pair? (cdr o)))
                           (cadr o)
                           default-random-source)))
    ;; random-sample returns a vector, which is only valid data for
    ;; the generic storage class, so copy it into the storage.
    (vector->array
     (make-interval (list->vector shape))
     (random-sample (fold * 1 shape)
                    (normal-distribution mean variance random-source))
     storage)))

(define (model target weights)
  (lambda (t)
    ((target t) weights)))

(define-syntax grid-search
  (syntax-rules ()
    ((grid-search done? ((param val ...) ...) . body)
     (gridsearch done? 0 () ((param val ...) ...) . body))))

(define (next-params ls params)
  (let lp ((ls (reverse ls)) (params (reverse params)) (res '()))
    (cond
     ((null? ls) (error "out of params"))
     ((pair? (cdar ls)) (append (reverse (cdr ls)) (cons (cdar ls) res)))
     (else (lp (cdr ls) (cdr params) (cons (car params) res))))))

(define-syntax gridsearch
  (syntax-rules ()
    ((gridsearch done? i (params ...) ((param val ...) . rest) . body)
     (gridsearch done? (+ i 1) (params ... (param tmp i val ...)) rest . body))
    ((gridsearch done? next-i ((param tmp i val ...) ...) () . body)
     (let ((params (list (list val ...) ...)))
       (let lp ((ls params))
         (let ((tmp (car (list-ref params i))) ...)
           (parameterize ((param tmp) ...)
             (let ((res (begin . body)))
               (if (done? res)
                   res
                   (lp (next-params ls params)))))))))))

(define (array-index-of-max a)
  (let ((getter (array-getter a))
        (start (interval-lower-bound (array-domain a) 0))
        (end (interval-upper-bound (array-domain a) 0)))
    (let lp ((i (+ start 1))
             (max-i start)
             (max-elt (getter start)))
      (cond
       ((>= i end)
        max-i)
       ((> (getter i) max-elt)
        (lp (+ i 1) i (getter i)))
       (else
        (lp (+ i 1) max-i max-elt))))))

(define (class= a1 a2)
  (let ((dim (array-dimension a1)))
    (if (not (= dim (array-dimension a2)))
        (error "class= dimensions don't match" dim (array-dimension a2)
               'test: (interval-widths (array-domain a1))
               'pred: (interval-widths (array-domain a2)))
        (case dim
          ((0) (error "not a one-hot-like array" a1))
          ((1) (if (= (array-index-of-max a1) (array-index-of-max a2)) 1. 0.))
          (else
           ;;(write `(class= ,(array->list* (array-curry a1 (- dim 1))) (array->list* (array-curry a2 (- dim 1))))) (newline)
           (array-copy
            (array-map class=
                       (array-curry a1 (- dim 1))
                       (array-curry a2 (- dim 1)))))))))

(define (accuracy model xs ys . o)
  (let ((debug (and (pair? o) (car o)))
        (pred-ys (dual-value (model xs))))
    (if debug
        (debug xs ys pred-ys)
        (dbg "pred-ys: " pred-ys))
    (/ (array-sum (class= ys pred-ys))
       (interval-width (array-domain ys) 0))))

;;> \section{Transformers}

;;> Returns the softmax of each row of the 2-dimensional \var{t}, so
;;> that each row is non-negative and sums to 1.
(define (softmax t)
  (let* ((t (as-dual t))
         ;; The row maxima don't change the result, they just keep
         ;; exp from overflowing, so needn't be differentiated.
         (e (.exp (.- t (const (array-max-axis (dual-value t) 1))))))
    (./ e (.sum-axis e 1))))

;;> Returns an \var{n} x \var{n} array to add to attention scores
;;> over \var{n} rows made of consecutive sequences of
;;> \var{seq-len} rows each, so that rows only attend to rows in the
;;> same sequence.
(define (attention-mask n seq-len)
  (array-copy
   (make-array (make-interval (vector n n))
               (lambda (i j)
                 (if (= (quotient i seq-len) (quotient j seq-len)) 0. -1e9)))))

;;> Single-head scaled dot-product self-attention with a residual
;;> connection.  The rows of the input are consecutive sequences of
;;> \var{seq-len} rows each, and the weights are the query, key and
;;> value projections.
(define (self-attention seq-len)
  ;; The mask only depends on the number of rows, so is built once for
  ;; each number of rows and storage class of the input (on the device
  ;; for device inputs) rather than on every forward pass.
  (let ((masks '()))
    (define (mask n like)
      (let ((storage (if (specialized-array? like)
                         (array-storage-class like)
                         generic-storage-class)))
        (cond
         ((find (lambda (x) (and (= n (car x)) (eq? storage (cadr x)))) masks)
          => (lambda (x) (car (cddr x))))
         (else
          (let ((res (array+! (zeros (make-interval (vector n n)) storage)
                              (attention-mask n seq-len))))
            (set! masks (cons (list n storage res) masks))
            res)))))
    (lambda (t)
      (lambda (weights)
        (let* ((t (as-dual t))
               (domain (array-domain (dual-value t)))
               (n (interval-width domain 0))
               (d (interval-width domain 1))
               (q (.@ t (.transpose (first weights))))
               (k (.@ t (.transpose (second weights))))
               (v (.@ t (.transpose (third weights))))
               (scores (.+ (.* (.@ q (.transpose k)) (/ 1. (sqrt d)))
                           (const (mask n (dual-value t))))))
          (.+ t (.@ (softmax scores) v)))))))

;;> A position-wise two-layer network with a residual connection.
(define (feed-forward t)
  (lambda (weights)
    (.+ t ((linear ((relu t) weights)) (cddr weights)))))

;;> A block of \scheme{self-attention} over rows of width \var{d}.
(define (self-attention-block d seq-len)
  (block (self-attention seq-len)
         (list (list d d) (list d d) (list d d))
         'self-attention))

;;> A block of \scheme{feed-forward} over rows of width \var{d}, with
;;> a hidden layer of width \var{h}.
(define (feed-forward-block d h)
  (block feed-forward
         (list (list h d) (list h) (list d h) (list d))
         'feed-forward))

;;> A minimal transformer block, self-attention followed by a
;;> feed-forward network, each with a residual connection.  Layer
;;> normalization and multiple heads are omitted.
(define (transformer-block d h seq-len)
  (stack-blocks (list (self-attention-block d seq-len)
                      (feed-forward-block d h))))
