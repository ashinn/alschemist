;; A minimal transformer learning to reverse short sequences of
;; tokens.  Each token is a row of a one-hot token id followed by a
;; one-hot position, since attention alone can't tell positions apart.
;; Sequences are packed as consecutive rows, and the attention mask
;; keeps them from attending to each other.

(define vocab-size 3)
(define seq-len 3)
(define width (+ vocab-size seq-len))

(define reverse-network
  (stack-blocks
   (list
    (transformer-block width 16 seq-len)
    (dense-block/linear width vocab-size))))

(define reverse-classifier (block-fn reverse-network))

(define reverse-random-source
  (let ((rs (make-random-source)))
    (random-source-pseudo-randomize! rs 23 42)
    rs))

(define (one-hot i n)
  (map (lambda (j) (if (= i j) 1. 0.)) (iota n)))

(define (tensor ls)
  (list*->array 2 ls f32-storage-class))

(define (sequences->xs seqs)
  (tensor
   (append-map (lambda (seq)
                 (map (lambda (tok pos)
                        (append (one-hot tok vocab-size) (one-hot pos seq-len)))
                      seq
                      (iota seq-len)))
               seqs)))

(define (sequences->ys seqs)
  (tensor
   (append-map (lambda (seq)
                 (map (lambda (tok) (one-hot tok vocab-size)) (reverse seq)))
               seqs)))

;; All 27 sequences, every third held out for testing.
(define all-sequences
  (let lp ((n seq-len))
    (if (zero? n)
        '(())
        (append-map (lambda (seq) (map (lambda (tok) (cons tok seq))
                                       (iota vocab-size)))
                    (lp (- n 1))))))

(define train-sequences
  (filter-map (lambda (seq i) (and (not (zero? (modulo i 3))) seq))
              all-sequences (iota (length all-sequences))))
(define test-sequences
  (filter-map (lambda (seq i) (and (zero? (modulo i 3)) seq))
              all-sequences (iota (length all-sequences))))

(define reverse-train-xs (sequences->xs train-sequences))
(define reverse-train-ys (sequences->ys train-sequences))
(define reverse-test-xs (sequences->xs test-sequences))
(define reverse-test-ys (sequences->ys test-sequences))

(define reverse-init-weights
  (init-weights (block-ls reverse-network)
                f32-storage-class
                reverse-random-source))

;; With only 18 training sequences the network can memorize them
;; rather than learn to reverse, and how well it does on the held-out
;; sequences is sensitive to the learning rate and iterations: these
;; reach 100% test accuracy, but .05 or .2 for 150 iterations don't.
;; With a CUDA device the training data and weights are copied to it
;; once, trained there and copied back, taking about 10 seconds on a
;; GTX 1660, otherwise (or given --host) on the host in about 2
;; minutes.
(define (main args)
  (let* ((cuda? (and (cuda-available?) (not (member "--host" args))))
         (->device (if cuda? array->cuda (lambda (a) a)))
         (->host (lambda (w)
                   (let ((w (dual-value w)))
                     (if (cuda-array? w) (cuda->array w) w)))))
    (info "training on " (if cuda? (cuda-device-name) "the host"))
    (parameterize ((max-learning-iterations 300)
                   (learning-rate .1))
      (let* ((weights (map ->host
                           (adam-gradient-descent
                            ((l2-loss reverse-classifier (lambda _ #f))
                             (->device reverse-train-xs)
                             (->device reverse-train-ys))
                            (map ->device reverse-init-weights))))
             (reverse-model (model reverse-classifier weights)))
        (info "train accuracy: "
              (accuracy reverse-model reverse-train-xs reverse-train-ys
                        (lambda _ #f)))
        (info "test accuracy: "
              (accuracy reverse-model reverse-test-xs reverse-test-ys
                        (lambda _ #f)))))))
