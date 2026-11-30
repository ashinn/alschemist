
;;> A minimal CUDA binding: device queries, BLAS-style matrix
;;> multiplication with cuBLAS, and arrays on the device.
;;>
;;> \scheme{cuda-sgemm} and \scheme{cuda-dgemm} take the same arguments
;;> as \scheme{cblas_sgemm} and \scheme{cblas_dgemm}, including
;;> row-major order, on host f32vectors and f64vectors, so they can be
;;> used in place of BLAS.  Each call copies the operands to the
;;> device and the result back, so it only pays off for large
;;> matrices.  The device buffers are reused across calls and can be
;;> freed with \scheme{cuda-release!}.

(define-library (chibi math cuda)
  (import (scheme base) (scheme list) (srfi 69) (srfi 160 base)
          (srfi 231) (srfi 231 base)
          (only (chibi ast) gc) (chibi assert))
  (export cuda-available? cuda-device-count cuda-device-name cuda-release!
          cuda-sgemm cuda-dgemm
          cuda-row-major cuda-col-major cuda-no-trans cuda-trans
          cuda-conj-trans
          ;; device arrays
          cuda-f32-storage-class cuda-f64-storage-class
          cuda-storage-class? cuda-array? array->cuda cuda->array
          cuda-free! cuda-synchronize cuda-memory-used cuda-memory-cached
          cuda-map cuda-map! cuda-reduce cuda-reduce-axis
          cuda-map-segments cuda-segment-array?
          cuda-array-mul cuda-array-mul!)
  ;; Without cuda.so there are just no devices.
  (include-shared-optionally "cuda" "cuda-unavailable.scm")
  (include "cuda.scm")
  (begin
    ;;> The CBLAS order and transpose values, so the CblasRowMajor
    ;;> and similar constants of a BLAS binding also work.
    (define cuda-row-major 101)
    (define cuda-col-major 102)
    (define cuda-no-trans 111)
    (define cuda-trans 112)
    (define cuda-conj-trans 113)

    ;;> Returns the number of CUDA devices, 0 if there are none or the
    ;;> driver can't be used.
    (define (cuda-device-count)
      (%cuda-device-count))

    ;;> Returns true iff there's a usable CUDA device.
    (define (cuda-available?)
      (positive? (cuda-device-count)))

    ;;> Returns the name of CUDA device \var{i}, default 0, or #f if
    ;;> there's no such device.
    (define (cuda-device-name . o)
      (%cuda-device-name (if (pair? o) (car o) 0)))

    ;; The number of elements a rows x cols matrix with leading
    ;; dimension ld spans, checking ld as BLAS does.
    (define (matrix-span who name row-major? rows cols ld)
      (let ((lines (if row-major? rows cols))
            (width (if row-major? cols rows)))
        (if (< ld (max 1 width))
            (error "leading dimension too small" who name ld width))
        (if (or (zero? lines) (zero? width))
            0
            (+ (* (- lines 1) ld) width))))

    (define (check-gemm who len order trans-a trans-b M N K
                        A lda B ldb C ldc)
      (let ((row-major?
             (cond ((eqv? order cuda-row-major) #t)
                   ((eqv? order cuda-col-major) #f)
                   (else (error "invalid order" who order))))
            (trans? (lambda (t)
                      (cond ((eqv? t cuda-no-trans) #f)
                            ((or (eqv? t cuda-trans) (eqv? t cuda-conj-trans))
                             #t)
                            (else (error "invalid transpose" who t))))))
        (if (or (negative? M) (negative? N) (negative? K))
            (error "negative dimension" who M N K))
        (let ((check (lambda (name vec rows cols ld)
                       (let ((span (matrix-span who name row-major?
                                                rows cols ld)))
                         (if (> span (len vec))
                             (error "matrix extends past the end of its vector"
                                    who name span (len vec)))))))
          (if (trans? trans-a) (check 'A A K M lda) (check 'A A M K lda))
          (if (trans? trans-b) (check 'B B N K ldb) (check 'B B K N ldb))
          (check 'C C M N ldc))))

    ;;> C <- alpha op(A) op(B) + beta C in single precision, where
    ;;> op(A) is \var{M} x \var{K}, op(B) is \var{K} x \var{N}, and
    ;;> \var{C} is \var{M} x \var{N}.
    (define (cuda-sgemm order trans-a trans-b M N K
                        alpha A lda B ldb beta C ldc)
      (check-gemm 'cuda-sgemm f32vector-length order trans-a trans-b M N K
                  A lda B ldb C ldc)
      (check-status 'cuda-sgemm
                    (%cuda-sgemm order trans-a trans-b M N K
                                 (inexact alpha) A lda B ldb
                                 (inexact beta) C ldc)))

    ;;> As \scheme{cuda-sgemm} in double precision.
    (define (cuda-dgemm order trans-a trans-b M N K
                        alpha A lda B ldb beta C ldc)
      (check-gemm 'cuda-dgemm f64vector-length order trans-a trans-b M N K
                  A lda B ldb C ldc)
      (check-status 'cuda-dgemm
                    (%cuda-dgemm order trans-a trans-b M N K
                                 (inexact alpha) A lda B ldb
                                 (inexact beta) C ldc)))))
