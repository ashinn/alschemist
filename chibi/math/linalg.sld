
;;> Linear algebra and extended array routines.

(define-library (chibi math linalg)
  (import (scheme base) (scheme inexact) (scheme list) (scheme write)
          (srfi 33) (srfi 69) (srfi 229) (srfi 231)
          (chibi assert) (chibi optional))
  (export array= array-append array-stack identity-array
          array-to-origin array-transpose array-first
          array-inverse determinant
          array-broadcast array-squeeze
          array-mul array-mul! array-mul-expt
          array-div-left array-div-right
          array+ array+! array- array-!
          array* array*! array/ array/!
          array-map-elements array-map-elements!
          array-exp array-exp! array-log array-log!
          array-expt array-expt! array-square array-square!
          array-sqrt array-sqrt!
          array-min! array-max! array-min array-max
          array-rectify array-step array-dot array-convolve
          device-array? array-free!
          array-lazy array-force array-force-groups
          lazy-array? lazy-array-expression
          array-sum array-1norm array-2norm
          array-inf-norm array-norm array-max-norm
          array-mean array-rows array-columns
          array-select-columns array-unselect-columns
          array-select array-select/copy
          array-diag array-sum-axis array-sum-axis/squeeze array-max-axis
          array-sum-rows array-normalize-rows
          array-of zeros ones step
          write-array pretty-print-array
          storage-class-fit widest-storage-class)
  ;; old names for backwards compatibility
  (export (rename array* array-mul-elements)
          (rename array/ array-div-elements)
          (rename array+ array-add-elements)
          (rename array- array-sub-elements)
          (rename array*! array-mul-elements!)
          (rename array/! array-div-elements!)
          (rename array+! array-add-elements!)
          (rename array-! array-sub-elements!))
  ;; Arrays on a CUDA device are computed on there.
  (cond-expand
   ((library (chibi math cuda))
    (import (only (chibi math cuda)
                  cuda-array? cuda->array cuda-free! cuda-map cuda-map!
                  cuda-reduce cuda-reduce-axis cuda-array-mul cuda-array-mul!
                  cuda-map-segments cuda-segment-array?
                  cuda-f32-storage-class cuda-f64-storage-class)))
   (else
    (begin
      (define (cuda-array? x) #f)
      (define (cuda-free! x) #f)
      (define (cuda-segment-array? x) #f)
      (define cuda-f32-storage-class #f)
      (define cuda-f64-storage-class #f)
      (define (no-cuda . args) (error "CUDA support not available"))
      (define cuda->array no-cuda)
      (define cuda-map no-cuda)
      (define cuda-map! no-cuda)
      (define cuda-reduce no-cuda)
      (define cuda-reduce-axis no-cuda)
      (define cuda-array-mul no-cuda)
      (define cuda-array-mul! no-cuda)
      (define cuda-map-segments no-cuda))))
  (begin
    ;;> Returns true iff \var{a} is an array on a device such as a GPU,
    ;;> where computations should be done with whole-array operations
    ;;> rather than \scheme{array-map}.
    (define (device-array? a)
      (or (cuda-array? a)
          (and (lazy-array? a) (device-storage? (array-storage a)))))
    ;;> Frees the device memory of \var{a} if it's a device array,
    ;;> without waiting for it to be garbage collected, after which it
    ;;> and any arrays sharing its memory can't be used.  Does nothing
    ;;> for other arrays.
    (define (array-free! a) (cuda-free! a)))
  (include "linalg.scm")
  (cond-expand
   ((and chibi (not no-ffi))
    (import (srfi 160 base) (srfi 231 base))
    (include-shared "blas")
    (cond-expand
     ((library (chibi math cuda))
      (import (scheme lazy)
              (only (chibi math cuda) cuda-available? cuda-sgemm cuda-dgemm))
      (begin
        ;; Copying to and from the device only pays off for large
        ;; products, from about these numbers of multiply-adds (M*N*K)
        ;; on a GTX 1660, which like most consumer cards is much
        ;; slower in double precision.
        (define cuda-f32-gemm-volume (* 64 64 64))
        (define cuda-f64-gemm-volume (* 128 128 128))
        ;; Checking for a device initializes the CUDA runtime, so is
        ;; only done for the first product large enough to use it.
        (define cuda? (delay (cuda-available?)))
        ;; If CUDA fails, e.g. when another process holds the device
        ;; memory, warn once and use BLAS from then on.
        (define (cuda-or-blas cuda-gemm blas-gemm)
          (lambda args
            (guard (e (#t
                       (set! cuda? (delay #f))
                       (let ((err (current-error-port)))
                         (write-string
                          "WARNING: CUDA failed, using BLAS instead: " err)
                         (write-string (if (error-object? e)
                                           (error-object-message e)
                                           "unknown error")
                                       err)
                         (for-each (lambda (x) (write-char #\space err)
                                     (write x err))
                                   (if (error-object? e)
                                       (error-object-irritants e)
                                       (list e)))
                         (newline err))
                       (apply blas-gemm args)))
              (apply cuda-gemm args))))
        (define cuda-sgemm/blas (cuda-or-blas cuda-sgemm cblas-sgemm))
        (define cuda-dgemm/blas (cuda-or-blas cuda-dgemm cblas-dgemm))
        ;; The cuBLAS gemm for an M x K by K x N product, or #f to use
        ;; BLAS.  It takes the same arguments as the cblas gemm.
        (define (storage->cuda-gemm storage M N K)
          (let ((volume (* M N K)))
            (cond
             ((and (eq? storage f32-storage-class)
                   (>= volume cuda-f32-gemm-volume)
                   (force cuda?))
              cuda-sgemm/blas)
             ((and (eq? storage f64-storage-class)
                   (>= volume cuda-f64-gemm-volume)
                   (force cuda?))
              cuda-dgemm/blas)
             (else #f))))))
     (else
      (begin
        (define (storage->cuda-gemm storage M N K) #f))))
    (begin
      (define (storage->zero storage)
        (cond ((eq? storage c64-storage-class) (make-c64vector 1 0.0))
              ((eq? storage c128-storage-class) (make-c128vector 1 0.0))
              ((eq? storage f64-storage-class) 0.0)
              ((eq? storage f32-storage-class) 0.0)
              (else 0)))
      (define (storage->unit storage)
        (cond ((eq? storage c64-storage-class) (make-c64vector 1 1.0))
              ((eq? storage c128-storage-class) (make-c128vector 1 1.0))
              ((eq? storage f64-storage-class) 1.0)
              ((eq? storage f32-storage-class) 1.0)
              (else 1)))
      (define storage->unit-vec
        (let ((f32-unit (make-f32vector 1 1.0))
              (f64-unit (make-f64vector 1 1.0))
              (c64-unit (make-c64vector 1 1.0))
              (c128-unit (make-c128vector 1 1.0)))
          (lambda (storage)
            (cond ((eq? storage f32-storage-class) f32-unit)
                  ((eq? storage f64-storage-class) f64-unit)
                  ((eq? storage c64-storage-class) c64-unit)
                  ((eq? storage c128-storage-class) c128-unit)
                  (else #f)))))
      (define storage->neg-unit-vec
        (let ((f32-unit (make-f32vector 1 -1.0))
              (f64-unit (make-f64vector 1 -1.0))
              (c64-unit (make-c64vector 1 -1.0))
              (c128-unit (make-c128vector 1 -1.0)))
          (lambda (storage)
            (cond ((eq? storage f32-storage-class) f32-unit)
                  ((eq? storage f64-storage-class) f64-unit)
                  ((eq? storage c64-storage-class) c64-unit)
                  ((eq? storage c128-storage-class) c128-unit)
                  (else #f)))))
      (define (scalar->uvector x storage)
        (cond ((eq? storage c64-storage-class) (c64vector x))
              ((eq? storage c128-storage-class) (c128vector x))
              (else x)))
      (define (uvector->scalar x)
        (cond ((c64vector? x) (c64vector-ref x 0))
              ((c128vector? x) (c128vector-ref x 0))
              (else x)))
      (define (storage->gemm storage)
        (cond ((eq? storage f32-storage-class) cblas-sgemm)
              ((eq? storage f64-storage-class) cblas-dgemm)
              ((eq? storage c64-storage-class) cblas-cgemm)
              ((eq? storage c128-storage-class) cblas-zgemm)
              (else #f)))
      (define (storage->scal storage)
        (cond ((eq? storage f32-storage-class) cblas-sscal)
              ((eq? storage f64-storage-class) cblas-dscal)
              ((eq? storage c64-storage-class) cblas-cscal)
              ((eq? storage c128-storage-class) cblas-zscal)
              (else #f)))
      (define storage->add-info
        (let ((info (map
                     (lambda (ls)
                       (append ls (list (storage->unit (car ls))
                                        (storage->unit-vec (car ls)))))
                     `((,f32-storage-class ,cblas-saxpy)
                       (,f64-storage-class ,cblas-daxpy)
                       (,c64-storage-class ,cblas-caxpy)
                       (,c128-storage-class ,cblas-zaxpy)))))
          (lambda (storage)
            (cond ((assq storage info) => cdr)
                  (else #f)))))
      (define storage->sub-info
        (let ((info (map
                     (lambda (ls)
                       (append ls (list (scalar->uvector -1.0 (car ls))
                                        (storage->neg-unit-vec (car ls)))))
                     `((,f32-storage-class ,cblas-saxpy)
                       (,f64-storage-class ,cblas-daxpy)
                       (,c64-storage-class ,cblas-caxpy)
                       (,c128-storage-class ,cblas-zaxpy)))))
          (lambda (storage)
            (cond ((assq storage info) => cdr)
                  (else #f)))))
      (define (storage->dot storage)
        (cond ((eq? storage f32-storage-class) cblas-sdot)
              ((eq? storage f64-storage-class) cblas-ddot)
              (else #f)))
      ;; How gemm can read the 2-dimensional specialized array a in
      ;; place: CblasNoTrans if its rows are contiguous, CblasTrans
      ;; if its columns are (e.g. it's an array-transpose of an
      ;; array with contiguous rows), or #f if neither.  The second
      ;; value is the leading dimension.  Strides along an axis of
      ;; width 1 are never used, so don't matter.
      (define (gemm-layout a)
        (let* ((domain (array-domain a))
               (coeffs (array-coeffs a))
               (rows (interval-width domain 0))
               (cols (interval-width domain 1))
               (c1 (vector-ref coeffs 1))
               (c2 (vector-ref coeffs 2)))
          (cond
           ((not (and (zero? (interval-lower-bound domain 0))
                      (zero? (interval-lower-bound domain 1))
                      (zero? (vector-ref coeffs 0))))
            (values #f 0))
           ((and (or (= cols 1) (= c2 1)) (or (= rows 1) (>= c1 cols)))
            (values CblasNoTrans (max 1 (if (= rows 1) cols c1))))
           ((and (or (= rows 1) (= c1 1)) (or (= cols 1) (>= c2 rows)))
            (values CblasTrans (max 1 (if (= cols 1) rows c2))))
           (else
            (values #f 0)))))
      ;; Returns a, or a copy of it, in a form gemm can read with the
      ;; given storage, and its gemm layout.  Lazy arrays and arrays
      ;; with other storage or strides are copied once here, which
      ;; is cheap compared to the multiplication.
      (define (gemm-operand a storage)
        (let ((a (if (and (specialized-array? a)
                          (eq? storage (array-storage-class a)))
                     a
                     (array-copy (array-to-origin a) storage))))
          (call-with-values (lambda () (gemm-layout a))
            (lambda (trans ld)
              (if trans
                  (values a trans ld)
                  (let ((a (array-copy (array-to-origin a) storage)))
                    (call-with-values (lambda () (gemm-layout a))
                      (lambda (trans ld) (values a trans ld)))))))))
      ;; The storage to multiply a and b in with gemm, or #f to use the
      ;; general multiplication.  Lazy arrays have no storage of
      ;; their own, so take that of the other operand.
      (define (gemm-storage a b)
        (let ((ls (filter specialized-array? (list a b))))
          (and (pair? ls)
               (let ((storage (widest-storage-class ls)))
                 (and (storage->gemm storage) storage)))))
      ;; c must have gemm-layout CblasNoTrans, with leading dimension ldc.
      (define (specialized-array-mul! alpha a b beta c ldc)
        (let ((storage (array-storage-class c)))
          (call-with-values (lambda () (gemm-operand a storage))
            (lambda (a trans-a lda)
              (call-with-values (lambda () (gemm-operand b storage))
                (lambda (b trans-b ldb)
                  (let ((M (interval-width (array-domain a) 0))
                        (N (interval-width (array-domain b) 1))
                        (K (interval-width (array-domain a) 1)))
                    (assert (= K (interval-width (array-domain b) 0)))
                    ((or (storage->cuda-gemm storage M N K)
                         (storage->gemm storage))
                     CblasRowMajor trans-a trans-b
                     M N K
                     alpha (array-body a) lda
                     (array-body b) ldb
                     beta (array-body c) ldc)
                    c)))))))
      (define (array-mul2 a b)
        (assert (and (array? a) (array? b)))
        (let ((a-dim (array-dimension a))
              (b-dim (array-dimension b)))
          (assert (= 2 a-dim b-dim)
                  "can only multiply 2 dimensional arrays" a-dim b-dim))
        (cond
         ((gemm-storage a b)
          => (lambda (storage)
               (let ((res (make-specialized-array
                           (make-interval
                            (vector (interval-width (array-domain a) 0)
                                    (interval-width (array-domain b) 1)))
                           storage)))
                 (specialized-array-mul! (storage->unit storage) a b
                                         (storage->zero storage) res
                                         (max 1 (interval-width
                                                 (array-domain b) 1))))))
         (else
          (general-array-mul2 a b))))
      (define (host-array-mul! c a b . o)
        (let* ((storage (array-storage-class c))
               (alpha (if (pair? o)
                          (scalar->uvector (car o) storage)
                          (storage->unit storage)))
               (beta (if (and (pair? o) (pair? (cdr o)))
                         (scalar->uvector (cadr o) storage)
                         (storage->zero storage))))
          (call-with-values (lambda () (gemm-layout c))
            (lambda (trans ldc)
              (if (and (storage->gemm storage) (eqv? trans CblasNoTrans))
                  (specialized-array-mul! alpha a b beta c ldc)
                  (general-array-mul! (uvector->scalar alpha) a b
                                      (uvector->scalar beta) c))))))
      (define (vectorizable-array? a)
        (and (specialized-array? a)
             (or (= 1 (array-dimension a))
                 (array-packed? a))
             (zero? (vector-ref (array-coeffs a) 0))))
      (define (array-vectorized-step a)
        (vector-ref (array-coeffs a) (- (vector-length (array-coeffs a)) 1)))
      (define (fast-array-inc! a b get-info)
        (cond
         ((and (vectorizable-array? a)
               (get-info (array-storage-class a)))
          =>
          (lambda (info)
            (let ((axpy (car info))
                  (unit (cadr info))
                  (unit-vec (car (cddr info)))
                  (volume (interval-volume (array-domain a)))
                  (a-step (array-vectorized-step a)))
              (cond ((not (array? b))
                     ;; a = b*unit + a
                     (axpy volume (inexact b) unit-vec 0 (array-body a) a-step)
                     a)
                    ((and (vectorizable-array? b)
                          (eq? (array-storage-class a)
                               (array-storage-class b))
                          ;; TODO: broadcasting in blas
                          (equal? (array-domain a)
                                  (array-domain b)))
                     ;; a = unit*b + a
                     (axpy volume unit
                           (array-body b)
                           (array-vectorized-step b)
                           (array-body a)
                           a-step)
                     a)
                    (else
                     #f)))))
         (else
          #f)))
      (define (fast-array+! a b)
        (fast-array-inc! a b storage->add-info))
      (define (fast-array-! a b)
        (fast-array-inc! a b storage->sub-info))
      (define (fast-array*! a b)
        (cond
         ((and (vectorizable-array? a)
               (not (array? b))
               (storage->scal (array-storage-class a)))
          =>
          (lambda (scal)
            (let ((volume (interval-volume (array-domain a)))
                  (a-step (array-vectorized-step a)))
              (scal volume (inexact b) (array-body a) a-step)
              a)))
         (else
          #f)))
      (define (fast-array/! a b)
        (cond
         ((and (vectorizable-array? a)
               (not (array? b))
               (storage->scal (array-storage-class a)))
          =>
          (lambda (scal)
            (let ((volume (interval-volume (array-domain a)))
                  (a-step (array-vectorized-step a)))
              (scal volume (/ (inexact b)) (array-body a) a-step)
              a)))
         (else
          #f)))
      (define (host-array-dot a b)
        (cond
         ((and (vectorizable-array? a)
               (vectorizable-array? b)
               (eq? (array-storage-class a) (array-storage-class b))
               (equal? (interval-widths (array-domain a))
                       (interval-widths (array-domain b)))
               (storage->dot (array-storage-class a)))
          => (lambda (dot)
               (dot (interval-volume (array-domain a))
                    (array-body a) (array-vectorized-step a)
                    (array-body b) (array-vectorized-step b))))
         (else (general-array-dot a b))))
      ))
   (else
    (begin
      (define array-mul2 general-array-mul2)
      (define (host-array-mul! c a b . o)
        (let ((alpha (if (pair? o) (car o) 1))
              (beta (if (and (pair? o) (pair? (cdr o))) (cadr o) 0)))
          (general-array-mul! alpha a b beta c)))
      (define (fast-array+! a b) #f)
      (define (fast-array-! a b) #f)
      (define (fast-array*! a b) #f)
      (define (fast-array/! a b) #f)
      (define host-array-dot general-array-dot)
      ))))
