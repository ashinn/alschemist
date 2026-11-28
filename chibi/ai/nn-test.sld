
(define-library (chibi ai nn-test)
  (import (scheme base) (scheme list) (scheme write)
          (srfi 27) (srfi 231)
          (chibi math autodiff) (chibi math linalg)
          (chibi math array-test-utils)
          (chibi ai nn) (chibi test))
  (export run-tests)
  (begin
    (define test-random-source
      (let ((rs (make-random-source)))
        (random-source-pseudo-randomize! rs 23 42)
        rs))
    (define (line x)
      (lambda (weights)
        (.+ (.@ x (.transpose (list-ref weights 0)))
            (list-ref weights 1))))
    (define (plane x)
      (lambda (weights)
        (.+ (.@ x (.transpose (list-ref weights 0)))
            (list-ref weights 1))))
    (define (run-tests)
      (test-begin "(chibi ai nn)")
      (let ((line-xs (tensor '((2.) (1.) (4.) (3.))))
            (line-ys (tensor '((1.8) (1.2) (4.2) (3.3)))))
        (test 8.3025 ;; 33.21 for sum instead of mean
            (dual-value
             (((l2-loss line) line-xs line-ys)
              (list (tensor '(0.)) (tensor '(0.))))))
        (test 1.3801626 ;; 5.52 for sum instead of mean
            (dual-value
             (((l2-loss line) line-xs line-ys)
              (list (tensor '(0.6263)) (tensor '(0.))))))
        (parameterize ((max-learning-iterations 25)
                       (current-test-epsilon 1.))
          (let ((weights (naked-gradient-descent
                          ((l2-loss line) line-xs line-ys)
                          (list (tensor '(0.)) 0.))))
            (test-array (tensor '(1.05)) (dual-value (first weights)))
            (test 1.87e-6 (dual-value (second weights))))))
      (let ((plane-xs (tensor '((1. 2.05)
                                (1. 3.)
                                (2. 2.)
                                (2. 3.91)
                                (3. 6.13)
                                (4. 8.09))))
            (plane-ys (tensor '((13.99) (15.99) (18.) (22.4) (30.2) (37.94)))))
        (parameterize ((max-learning-iterations 25)
                       (current-test-epsilon 1.))
          (let ((weights (naked-gradient-descent
                          ((l2-loss plane) plane-xs plane-ys)
                          (list (tensor '(0. 0.)) 0.))))
            (test-array (tensor '(3.98 1.97))
              (dual-value (first weights)))
            (test 6.16
                (dual-value (second weights))))))
      (let ((plane-xs (tensor '((1. 2.05)
                                (1. 3.)
                                (2. 2.)
                                (2. 3.91)
                                (3. 6.13)
                                (4. 8.09))))
            (plane-ys (tensor '((13.99) (15.99) (18.) (22.4) (30.2) (37.94)))))
        (parameterize ((max-learning-iterations 25)
                       (current-test-epsilon 1.))
          (let ((weights (naked-gradient-descent
                          ((l2-loss plane) plane-xs plane-ys)
                          (list (tensor '(0. 0.)) 0.))))
            (test-array (tensor '(3.98 1.97))
              (dual-value (first weights)))
            (test 6.16
                (dual-value (second weights)))))
        ;; Half the loss in the same number of iterations.
        (parameterize ((max-learning-iterations 25)
                       (current-test-epsilon .5))
          (let ((weights (velocity-gradient-descent
                          ((l2-loss plane) plane-xs plane-ys)
                          (list (tensor '(0. 0.)) 0.))))
            (test-array (tensor '(3.98 1.97))
              (dual-value (first weights)))
            (test 6.16
                (dual-value (second weights)))))
        ;; Ideally sampling should reduce the time/memory.
        (parameterize ((max-learning-iterations 25)
                       (learning-batch-size 3)
                       (current-test-epsilon 1.))
          (let ((weights (velocity-gradient-descent
                          (sampling-loss (l2-loss plane)
                                         plane-xs
                                         plane-ys
                                         test-random-source)
                          (list (tensor '(0. 0.)) 0.))))
            (test-array (tensor '(3.98 1.97))
              (dual-value (first weights)))
            (test 6.16
                (dual-value (second weights)))))
        (parameterize ((max-learning-iterations 25)
                       (current-test-epsilon 1.))
          (let ((weights (adam-gradient-descent
                          ((l2-loss plane) plane-xs plane-ys)
                          (list (tensor '(0. 0.)) 0.))))
            (test-array (tensor '(3.98 1.97))
              (dual-value (first weights)))
            (test 6.16
                (dual-value (second weights)))))
        )
      (let ((w (tensor '((2. 1. 3.1) (3.7 4. 6.1))))
            (t (tensor '((1.3 .4 3.3)))))
        (test-array (tensor '((1.3) (.4) (3.3)))
          (dual-value (.transpose t)))
        (test-array (tensor '((13.23 26.54)))
          (dual-value ((linear t) (list w 0.)))))
      (let ((layer1 (dense-block 32 64))
            (layer2 (dense-block 64 45))
            (layer3 (dense-block 45 26)))
        (let ((block (stack-blocks (list layer1 layer2 layer3))))
          (test '((64 32)
                  (64)
                  (45 64)
                  (45)
                  (26 45)
                  (26))
              (block-ls block))))
      (let* ((block (dense-block/linear 2 1))
             (weights (list (tensor '((1. 2.))) (tensor '(-10.)))))
        (test '((1 2) (1)) (block-ls block))
        ;; negative outputs pass through, unlike dense-block
        (test-array (tensor '((-5.)))
          (dual-value (((block-fn block) (tensor '((1. 2.)))) weights)))
        (test-array (tensor '((0.)))
          (dual-value (((block-fn (dense-block 2 1)) (tensor '((1. 2.))))
                       weights))))
      ;; weights in each storage class, with the same random values
      (let ((weights (map (lambda (storage)
                            (let ((rs (make-random-source)))
                              (random-source-pseudo-randomize! rs 1 2)
                              (init-weights '((2 3) (2)) storage rs)))
                          (list generic-storage-class f64-storage-class))))
        (test (list f64-storage-class f64-storage-class)
            (map array-storage-class (second weights)))
        (test '((2 3) (2))
            (map (lambda (w) (vector->list (interval-widths (array-domain w))))
                 (second weights)))
        (test-array (first (first weights)) (first (second weights))))
      ;; transformers
      (test-array (tensor '((.5 .5) (.7310586 .2689414) (.5 .5)))
        (dual-value (softmax (tensor '((0. 0.) (1. 0.) (1000. 1000.))))))
      (test-array (tensor '((0. -1e9 -1e9) (-1e9 0. -1e9) (-1e9 -1e9 0.)))
        (attention-mask 3 1))
      (test-array (tensor '((0. 0. -1e9 -1e9) (0. 0. -1e9 -1e9)
                            (-1e9 -1e9 0. 0.) (-1e9 -1e9 0. 0.)))
        (attention-mask 4 2))
      (let ((xs (tensor '((1. 0.) (0. 1.) (2. 2.) (0. 0.))))
            (zero (tensor '((0. 0.) (0. 0.))))
            (id (tensor '((1. 0.) (0. 1.)))))
        ;; with zero query and key projections each row attends evenly
        ;; to the rows of its own sequence
        (test-array (tensor '((1.5 .5) (.5 1.5) (3. 3.) (1. 1.)))
          (dual-value (((self-attention 2) xs) (list zero zero id))))
        ;; each row attends only to itself
        (test-array (tensor '((2. 0.) (0. 2.) (4. 4.) (0. 0.)))
          (dual-value (((self-attention 1) xs) (list zero zero id))))
        ;; queries and keys that match rows to themselves strongly, except
        ;; the zero row, which still attends evenly
        (test-array (tensor '((2. 0.) (0. 2.) (4. 4.) (1. 1.)))
          (let ((big (tensor '((100. 0.) (0. 100.)))))
            (dual-value
             (((self-attention 2) (tensor '((1. 0.) (0. 1.) (2. 2.) (0. 0.))))
              (list big id id)))))
        (let ((block (transformer-block 2 3 2)))
          (test '((2 2) (2 2) (2 2) (3 2) (3) (2 3) (2)) (block-ls block))
          ;; the feed-forward residual adds the zero-weighted network
          (test-array (tensor '((1.5 .5) (.5 1.5) (3. 3.) (1. 1.)))
            (dual-value
             (((block-fn block) xs)
              (list zero zero id
                    (tensor '((0. 0.) (0. 0.) (0. 0.))) (tensor '(0. 0. 0.))
                    (tensor '((0. 0. 0.) (0. 0. 0.))) (tensor '(0. 0.))))))))
      ;; a transformer learns to swap pairs, which needs attention to
      ;; the other position in the sequence
      (let* ((pairs '((0 1) (1 0) (0 0) (1 1)))
             (one-hot (lambda (i) (if (= i 0) '(1. 0.) '(0. 1.))))
             (xs (tensor (append-map
                          (lambda (p)
                            (list (append (one-hot (car p)) '(1. 0.))
                                  (append (one-hot (cadr p)) '(0. 1.))))
                          pairs)
                         generic-storage-class))
             (ys (tensor (append-map (lambda (p) (map one-hot (reverse p)))
                                     pairs)
                         generic-storage-class))
             (network (stack-blocks (list (transformer-block 4 8 2)
                                          (dense-block/linear 4 2))))
             (weights
              (parameterize ((max-learning-iterations 100)
                             (learning-rate .01))
                (adam-gradient-descent
                 ((l2-loss (block-fn network) (lambda _ #f)) xs ys)
                 (init-weights (block-ls network) generic-storage-class
                               test-random-source)))))
        (test 1. (accuracy (model (block-fn network) weights) xs ys
                          (lambda _ #f))))
      (test 1. (class= (tensor '(0. 1. 0.)) (tensor '(0.1 0.8 0.1))))
      (test 0. (class= (tensor '(0. 0. 1.)) (tensor '(0.1 0.8 0.1))))
      (test-array (tensor '(0. 1. 1.))
        (class= (tensor '((0. 0. 1.) (0. 1. 0.) (1. 0. 0.)))
                (tensor '((4. 3. 3.) (0.1 0.8 0.1) (4. 3. 3.)))))
      (test-end))))
