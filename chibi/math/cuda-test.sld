
(define-library (chibi math cuda-test)
  (import (scheme base) (scheme list) (srfi 160 base)
          (chibi math cuda) (chibi test))
  (export run-tests)
  (begin
    ;; Element (i, j) of a matrix stored in order with leading
    ;; dimension ld, at offset 0 of vec.
    (define (index row-major? ld i j)
      (if row-major? (+ (* i ld) j) (+ (* j ld) i)))
    ;; A vector for a rows x cols matrix with leading dimension ld
    ;; whose element (i, j) is (f i j), and -99 in the padding.
    (define (make-matrix make vec-set! row-major? rows cols ld f)
      (let ((vec (make (if (or (zero? rows) (zero? cols))
                           0
                           (+ (* (- (if row-major? rows cols) 1) ld)
                              (if row-major? cols rows)))
                       -99.)))
        (do ((i 0 (+ i 1))) ((= i rows) vec)
          (do ((j 0 (+ j 1))) ((= j cols))
            (vec-set! vec (index row-major? ld i j) (inexact (f i j)))))))
    ;; Runs gemm on small integer-valued matrices, whose products are
    ;; exact in both precisions, and checks every element of C,
    ;; including that the padding is untouched.
    (define (gemm-ok? gemm make vec-ref vec-set! row-major? ta tb M N K
                      alpha beta pad)
      (let* ((order (if row-major? cuda-row-major cuda-col-major))
             (a-rows (if ta K M)) (a-cols (if ta M K))
             (b-rows (if tb N K)) (b-cols (if tb K N))
             (ld (lambda (rows cols)
                   (+ pad (max 1 (if row-major? cols rows)))))
             (lda (ld a-rows a-cols)) (ldb (ld b-rows b-cols)) (ldc (ld M N))
             (fa (lambda (i j) (- (modulo (+ (* 3 i) j) 5) 2)))
             (fb (lambda (i j) (- (modulo (+ i (* 2 j)) 7) 3)))
             (fc (lambda (i j) (- i j)))
             (A (make-matrix make vec-set! row-major? a-rows a-cols lda fa))
             (B (make-matrix make vec-set! row-major? b-rows b-cols ldb fb))
             (C (make-matrix make vec-set! row-major? M N ldc fc))
             (expected (lambda (i j)
                         (+ (* alpha
                               (fold + 0
                                     (map (lambda (k)
                                            (* (if ta (fa k i) (fa i k))
                                               (if tb (fb j k) (fb k j))))
                                          (iota K))))
                            (* beta (fc i j))))))
        (gemm order (if ta cuda-trans cuda-no-trans)
              (if tb cuda-trans cuda-no-trans)
              M N K alpha A lda B ldb beta C ldc)
        (let ((expect (make-matrix make vec-set! row-major? M N ldc expected)))
          (let lp ((i 0))
            (or (= i (if (or (zero? M) (zero? N)) 0
                         (+ (* (- (if row-major? M N) 1) ldc)
                            (if row-major? N M))))
                (and (= (vec-ref C i) (vec-ref expect i))
                     (lp (+ i 1))))))))
    (define (run-tests)
      (test-begin "(chibi math cuda)")
      (cond
       ((not (cuda-available?))
        (write-string "no CUDA device, skipping the tests\n"
                      (current-error-port)))
       (else
        (test-assert (string? (cuda-device-name)))
        (test #f (cuda-device-name (cuda-device-count)))
        (for-each
         (lambda (prec)
           (apply
            (lambda (name gemm make vec-ref vec-set!)
              (for-each
               (lambda (row-major?)
                 (for-each
                  (lambda (dims)
                    (for-each
                     (lambda (tt)
                       (for-each
                        (lambda (pad)
                          (test-assert
                              (list name (if row-major? 'row 'col) dims tt pad)
                            (apply gemm-ok? gemm make vec-ref vec-set!
                                   row-major? (car tt) (cadr tt)
                                   (append dims
                                           (if (zero? pad) '(1 0) '(2 -1))
                                           (list pad)))))
                        '(0 2)))
                     '((#f #f) (#t #f) (#f #t) (#t #t))))
                  '((3 4 5) (1 4 5) (3 1 5) (3 4 1) (1 1 1) (17 33 9))))
               '(#t #f)))
            prec))
         (list (list 'f32 cuda-sgemm make-f32vector f32vector-ref f32vector-set!)
               (list 'f64 cuda-dgemm make-f64vector f64vector-ref f64vector-set!)))
        ;; with K = 0, C is just scaled by beta
        (let ((C (f64vector 1. 2. 3. 4.)))
          (cuda-dgemm cuda-row-major cuda-no-trans cuda-no-trans 2 2 0
                      1. (f64vector) 1 (f64vector) 2 3. C 2)
          (test-assert (equal? C (f64vector 3. 6. 9. 12.))))
        (test-error
         (cuda-sgemm cuda-row-major cuda-no-trans cuda-no-trans 2 2 2
                     1. (f32vector 1. 2. 3.) 2 (f32vector 1. 2. 3. 4.) 2
                     0. (make-f32vector 4 0.) 2))
        (test-error
         (cuda-sgemm cuda-row-major cuda-no-trans cuda-no-trans 2 2 2
                     1. (make-f32vector 4 0.) 1 (make-f32vector 4 0.) 2
                     0. (make-f32vector 4 0.) 2))
        (cuda-release!)
        ;; usable again after releasing
        (let ((C (make-f32vector 1 0.)))
          (cuda-sgemm cuda-row-major cuda-no-trans cuda-no-trans 1 1 1
                      1. (f32vector 2.) 1 (f32vector 3.) 1 0. C 1)
          (test 6. (f32vector-ref C 0)))))
      (test-end))))
