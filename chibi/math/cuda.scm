
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;> \section{Device arrays}
;;>
;;> Arrays on the device are ordinary SRFI 231 specialized arrays
;;> whose storage class is \scheme{cuda-f32-storage-class} or
;;> \scheme{cuda-f64-storage-class}, with a device buffer as the
;;> body.  Sharing, transposing, reshaping and broadcasting work as
;;> for any specialized array, without copying.  Reading or setting
;;> single elements works but copies to or from the device each
;;> time, so whole arrays should be moved with \scheme{array->cuda}
;;> and \scheme{cuda->array}, and computed on with \scheme{cuda-map},
;;> \scheme{cuda-reduce}, \scheme{cuda-reduce-axis} and
;;> \scheme{cuda-array-mul}, which (chibi math linalg) uses for device
;;> arrays.
;;>
;;> Device memory is reused through a caching allocator.  A buffer
;;> is returned to it when its array is garbage collected, or
;;> explicitly with \scheme{cuda-free!}.  Since device buffers take
;;> little room on the Scheme heap, the GC is also run when the device
;;> memory in use has doubled since the last collection, and when the
;;> device runs out of memory.

(define (check-status who status . irritants)
  (if (not (zero? status))
      (apply error "CUDA error" who (%cuda-status-string status) irritants)))

;; Collect garbage (and so free unreachable buffers) once the memory
;; in use reaches this, which is then at least twice what survived.
(define cuda-gc-minimum (* 256 1024 1024))
(define cuda-gc-limit cuda-gc-minimum)

(define (cuda-alloc bytes)
  (when (> (+ (cuda-memory-used) bytes) cuda-gc-limit)
    (gc)
    (set! cuda-gc-limit (max cuda-gc-minimum (* 2 (cuda-memory-used)))))
  (or (%cuda-buffer-alloc bytes)
      (begin (gc) (%cuda-buffer-alloc bytes))
      (error "CUDA error" 'cuda-alloc
             (%cuda-status-string (%cuda-last-status)) bytes)))

;; Set to make the storage class maker leave the next buffer
;; uninitialized, for results that are about to be overwritten.
(define skip-fill? #f)

(define (make-cuda-buffer elt n init)
  (let ((skip? skip-fill?))
    (set! skip-fill? #f)
    (let ((buf (cuda-alloc (* n elt))))
      (cond
       ((or skip? (zero? n)))
       ((and (number? init) (zero? init))
        (check-status 'make-cuda-buffer (%cuda-buffer-zero! buf 0 (* n elt))))
       (else
        (run-kernel 'map "x0" #f
                    (vector buf (elt->ctype elt) 0 '(1) 0)
                    (list init) (list n) 0)))
      buf)))

(define (elt->ctype elt) (if (= elt 8) "double" "float"))

(define (check-args-live who args)
  (for-each (lambda (x) (if (cuda-array? x) (check-live who (array-body x))))
            args))

(define (check-live who buf)
  (if (cuda-buffer-freed? buf)
      (error "use of a freed device array" who)))

(define (make-cuda-storage-class elt)
  (make-storage-class
   ;; getter
   (lambda (buf i)
     (check-live 'array-ref buf)
     (%cuda-buffer-ref buf elt i))
   ;; setter
   (lambda (buf i v)
     (check-status 'array-set! (%cuda-buffer-set! buf elt i (inexact v))))
   ;; checker
   real?
   ;; maker
   (lambda (n init) (make-cuda-buffer elt n init))
   ;; copier, as vector-copy!
   (lambda (to at from start end)
     (if (< start end)
         (check-status 'cuda-copy
                       (%cuda-buffer-copy! to (* at elt) from (* start elt)
                                           (* (- end start) elt)))))
   ;; length
   (lambda (buf) (quotient (cuda-buffer-bytes buf) elt))
   ;; default
   0.
   cuda-buffer?
   (lambda (data) data)))

;;> Storage classes for single and double precision arrays on the
;;> CUDA device.
(define cuda-f32-storage-class (make-cuda-storage-class 4))
(define cuda-f64-storage-class (make-cuda-storage-class 8))

;;> Returns true iff \var{storage} is a CUDA storage class.
(define (cuda-storage-class? storage)
  (or (eq? storage cuda-f32-storage-class)
      (eq? storage cuda-f64-storage-class)))

;;> Returns true iff \var{x} is an array on the CUDA device.
(define (cuda-array? x)
  (and (array? x) (cuda-storage-class? (array-storage-class x))))

(define (storage-elt storage)
  (if (eq? storage cuda-f64-storage-class) 8 4))

(define (array-ctype a)
  (elt->ctype (storage-elt (array-storage-class a))))

;; The CUDA storage for computing on args: double if any device array
;; is, otherwise single precision.
(define (cuda-result-storage args)
  (if (any (lambda (x) (and (cuda-array? x)
                            (eq? (array-storage-class x)
                                 cuda-f64-storage-class)))
           args)
      cuda-f64-storage-class
      cuda-f32-storage-class))

;; A new device array, its contents left uninitialized.
(define (make-cuda-array domain storage)
  (set! skip-fill? #t)
  (make-specialized-array domain storage))

;; The index into the body of the first element of specialized a.
(define (array-offset a)
  (let ((coeffs (array-coeffs a))
        (domain (array-domain a)))
    (let lp ((d 0) (off (vector-ref coeffs 0)))
      (if (= d (array-dimension a))
          off
          (lp (+ d 1)
              (+ off (* (vector-ref coeffs (+ d 1))
                        (interval-lower-bound domain d))))))))

;; True iff specialized a's elements are consecutive in its body in
;; row-major order (from its offset).
(define (array-packed/coeffs? a)
  (let ((coeffs (array-coeffs a))
        (domain (array-domain a)))
    (let lp ((d (- (array-dimension a) 1)) (expect 1))
      (or (negative? d)
          (let ((w (interval-width domain d)))
            (and (or (<= w 1) (= (vector-ref coeffs (+ d 1)) expect))
                 (lp (- d 1) (* expect w))))))))

;;> Returns \var{a} as an array on the device, copying it there if
;;> it isn't already.  \var{storage} defaults to
;;> \scheme{cuda-f64-storage-class} for f64 and CUDA f64 arrays, and
;;> \scheme{cuda-f32-storage-class} otherwise.  The domain is kept.
(define (array->cuda a . o)
  (let ((storage
         (cond ((pair? o) (car o))
               ((cuda-array? a) (array-storage-class a))
               ((and (specialized-array? a)
                     (eq? (array-storage-class a) f64-storage-class))
                cuda-f64-storage-class)
               (else cuda-f32-storage-class))))
    (assert (cuda-storage-class? storage))
    (cond
     ((cuda-array? a)
      (if (eq? storage (array-storage-class a))
          a
          (let ((res (make-cuda-array (array-domain a) storage)))
            (cuda-map! "x0" res a))))
     (else
      (let* ((f64? (eq? storage cuda-f64-storage-class))
             (host-storage (if f64? f64-storage-class f32-storage-class))
             (h (if (and (specialized-array? a)
                         (eq? host-storage (array-storage-class a))
                         (array-packed/coeffs? a))
                    a
                    (array-copy a host-storage)))
             (n (interval-volume (array-domain a)))
             (res (make-cuda-array (array-domain a) storage)))
        (if (positive? n)
            (check-status 'array->cuda
                          ((if f64? %cuda-upload-f64 %cuda-upload-f32)
                           (array-body res) 0 (array-body h)
                           (array-offset h) n)))
        res)))))

;;> Returns a copy of the device array \var{a} on the host, in
;;> \var{storage}, defaulting to \scheme{f32-storage-class} or
;;> \scheme{f64-storage-class} by the precision of \var{a}.  The
;;> domain is kept.
(define (cuda->array a . o)
  (assert (cuda-array? a))
  (let* ((storage (cond ((pair? o) (car o))
                        ((eq? (array-storage-class a) cuda-f64-storage-class)
                         f64-storage-class)
                        (else f32-storage-class)))
         (f32? (eq? storage f32-storage-class))
         (device-storage (if f32? cuda-f32-storage-class cuda-f64-storage-class))
         (domain (array-domain a))
         (n (interval-volume domain))
         (src (if (and (eq? device-storage (array-storage-class a))
                       (array-packed/coeffs? a))
                  a
                  (let ((tmp (make-cuda-array domain device-storage)))
                    (cuda-map! "x0" tmp a))))
         (res (make-specialized-array domain
                                      (if f32? f32-storage-class
                                          f64-storage-class))))
    (check-live 'cuda->array (array-body src))
    (if (positive? n)
        (check-status 'cuda->array
                      ((if f32? %cuda-download-f32 %cuda-download-f64)
                       (array-body src) (array-offset src)
                       (array-body res) 0 n)))
    (if (not (eq? src a))
        (cuda-free! src))
    (if (or f32? (eq? storage f64-storage-class))
        res
        (array-copy res storage))))

;;> Frees the device memory of \var{a}, a device array or buffer, for
;;> reuse, without waiting for it to be garbage collected.  Every
;;> array sharing that memory, e.g. a transpose of \var{a}, becomes
;;> invalid, and using it is an error.  Does nothing for other
;;> arrays, so can be called on any array no longer needed.
(define (cuda-free! a)
  (cond ((cuda-array? a) (%cuda-buffer-free! (array-body a)))
        ((cuda-buffer? a) (%cuda-buffer-free! a))))

;;> Waits for all device work to finish, raising any error from it.
;;> Reading results back from the device waits anyway, so this is
;;> only needed for timing.
(define (cuda-synchronize)
  (check-status 'cuda-synchronize (%cuda-synchronize)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Kernels

;; The kernels are generated from an elementwise C++ expression over
;; the arguments x0 ... x7, all of the computation type T (double if
;; any array involved is, otherwise float), compiled with NVRTC on
;; first use and cached.  Each kernel takes a Params struct laid out
;; as cuda_params in cuda.stub.

(define max-dims 4)
(define max-args 8)

(define kernel-prelude
  (string-append
   "struct Arg { const void *p; long long off; long long stride[4];"
   " double value; };\n"
   "struct Params { long long n; long long ndim; long long width[4];"
   " Arg out; Arg a[8]; long long len; long long rstride[8]; };\n"
   "#define INF __longlong_as_double(0x7ff0000000000000LL)\n"))

(define reductions
  ;; kind: init and combining of the accumulator acc with v
  '((sum "0.0" "acc + v")
    (max "-INF" "fmax(acc, v)")
    (min "INF" "fmin(acc, v)")))

(define (join strs) (apply string-append strs))
(define (num i) (number->string i))

;; Statements to compute the offset o of the output and oi of each
;; argument for element i of the iteration domain.
(define (offset-code arg-ctypes)
  (let ((is (iota (length arg-ctypes))))
    (join
     `("    long long rem = i, o = P.out.off"
       ,@(map (lambda (i) (string-append ", o" (num i) " = P.a[" (num i) "].off"))
              is)
       ";\n"
       "    for (int d = (int)P.ndim - 1; d >= 0; d--) {\n"
       "      long long w = P.width[d], j = rem % w; rem /= w;\n"
       "      o += j * P.out.stride[d];\n"
       ,@(map (lambda (i)
                (string-append "      o" (num i) " += j * P.a[" (num i)
                               "].stride[d];\n"))
              is)
       "    }\n"))))

;; Statements binding each xi, with element offsets plus extra.
(define (load-code arg-ctypes extra)
  (join
   (map (lambda (ctype i)
          (let ((x (string-append "    const T x" (num i) " = (T)")))
            (if ctype
                (string-append x "((const " ctype "*)P.a[" (num i) "].p)[o"
                               (num i) (extra i) "];\n")
                (string-append x "P.a[" (num i) "].value;\n"))))
        arg-ctypes
        (iota (length arg-ctypes)))))

(define (kernel-source kind expr reduction out-ctype arg-ctypes)
  (let* ((compute (if (or (equal? out-ctype "double")
                          (member "double" arg-ctypes))
                      "double"
                      "float"))
         (init (and reduction (cadr (assq reduction reductions))))
         (combine (and reduction (car (cddr (assq reduction reductions)))))
         (no-extra (lambda (i) "")))
    (join
     `(,kernel-prelude
       "typedef " ,compute " T;\n"
       "extern \"C\" __global__ void k(Params P) {\n"
       ,@(case kind
           ((map)
            `("  long long step = (long long)gridDim.x * blockDim.x;\n"
              "  for (long long i = (long long)blockIdx.x * blockDim.x"
              " + threadIdx.x; i < P.n; i += step) {\n"
              ,(offset-code arg-ctypes)
              ,(load-code arg-ctypes no-extra)
              "    ((" ,out-ctype "*)P.out.p)[o] = (" ,out-ctype ")(" ,expr ");\n"
              "  }\n"))
           ((reduce-axis)
            `("  long long step = (long long)gridDim.x * blockDim.x;\n"
              "  for (long long i = (long long)blockIdx.x * blockDim.x"
              " + threadIdx.x; i < P.n; i += step) {\n"
              ,(offset-code arg-ctypes)
              "    double acc = " ,init ";\n"
              "    for (long long r = 0; r < P.len; r++) {\n"
              ,(load-code arg-ctypes
                          (lambda (i)
                            (string-append " + r * P.rstride[" (num i) "]")))
              "      double v = (double)(" ,expr ");\n"
              "      acc = " ,combine ";\n"
              "    }\n"
              "    ((" ,out-ctype "*)P.out.p)[o] = (" ,out-ctype ")acc;\n"
              "  }\n"))
           ((reduce)
            `("  __shared__ double s[" ,(num reduce-threads) "];\n"
              "  double acc = " ,init ";\n"
              "  for (long long i = threadIdx.x; i < P.n; i += blockDim.x) {\n"
              ,(offset-code arg-ctypes)
              ,(load-code arg-ctypes no-extra)
              "    double v = (double)(" ,expr ");\n"
              "    acc = " ,combine ";\n"
              "  }\n"
              "  s[threadIdx.x] = acc;\n"
              "  __syncthreads();\n"
              "  for (int h = blockDim.x / 2; h > 0; h >>= 1) {\n"
              "    if (threadIdx.x < h) {\n"
              "      double acc = s[threadIdx.x], v = s[threadIdx.x + h];\n"
              "      s[threadIdx.x] = " ,combine ";\n"
              "    }\n"
              "    __syncthreads();\n"
              "  }\n"
              "  if (threadIdx.x == 0) ((double*)P.out.p)[P.out.off] = s[0];\n"))
           (else (error "unknown kernel kind" kind)))
       "}\n"))))

(define kernel-cache (make-hash-table equal?))

(define (get-kernel kind expr reduction out-ctype arg-ctypes)
  (let ((key (list kind expr reduction out-ctype arg-ctypes)))
    (or (hash-table-ref/default kernel-cache key #f)
        (let* ((src (kernel-source kind expr reduction out-ctype arg-ctypes))
               (k (%cuda-compile src "k")))
          (if (not k)
              (let ((status (%cuda-last-status)))
                (error "CUDA kernel compilation failed"
                       (%cuda-status-string status) expr (%cuda-log))))
          (hash-table-set! kernel-cache key k)
          k))))

;; Drops width-1 dimensions and merges adjacent dimensions which are
;; contiguous in every operand, returning the remaining widths and
;; the strides of each operand for them.
(define (collapse-dims widths strides-list)
  (let lp ((ws (reverse widths))
           (ss (map reverse strides-list))
           (res-w '())
           (res-s (map (lambda (s) '()) strides-list)))
    (cond
     ((null? ws)
      (values res-w res-s))
     ((= 1 (car ws))
      (lp (cdr ws) (map cdr ss) res-w res-s))
     ((and (pair? res-w)
           (every (lambda (s rs) (= (car s) (* (car rs) (car res-w))))
                  ss res-s))
      (lp (cdr ws) (map cdr ss) (cons (* (car ws) (car res-w)) (cdr res-w))
          res-s))
     (else
      (lp (cdr ws) (map cdr ss) (cons (car ws) res-w)
          (map (lambda (s rs) (cons (car s) rs)) ss res-s))))))

(define (pad-dims ls)
  (append ls (make-list (- max-dims (length ls)) 0)))

(define reduce-threads 512)

;; Operands are vectors of a buffer, its C type, offset, strides over
;; the iteration widths, and stride along the reduced axis, or
;; numbers for scalars.
(define (run-kernel kind expr reduction out args widths len)
  (if (> (length args) max-args)
      (error "too many arguments for a CUDA kernel" (length args)))
  (let* ((arrays (filter vector? args))
         (args (append args (make-list (- max-args (length args)) 0.))))
    (call-with-values
        (lambda ()
          (collapse-dims widths
                         (map (lambda (x) (vector-ref x 3)) (cons out arrays))))
      (lambda (ws strides-list)
        (if (> (length ws) max-dims)
            (error "too many dimensions for a CUDA kernel" widths))
        (let ((n (fold * 1 ws)))
          (when (or (positive? n) (eq? kind 'reduce))
            (let* ((ints (make-s64vector (+ 12 (* 6 max-args)) 0))
                   (scalars (make-f64vector max-args 0.))
                   (j 0)
                   (put! (lambda (x) (s64vector-set! ints j x) (set! j (+ j 1)))))
              (put! n)
              (put! (length ws))
              (for-each put! (pad-dims ws))
              (put! len)
              (put! (vector-ref out 2))
              (for-each put! (pad-dims (car strides-list)))
              (let lp ((ls args) (strides (cdr strides-list)) (i 0))
                (when (pair? ls)
                  (cond
                   ((vector? (car ls))
                    (put! (vector-ref (car ls) 2))
                    (for-each put! (pad-dims (car strides)))
                    (put! (vector-ref (car ls) 4))
                    (lp (cdr ls) (cdr strides) (+ i 1)))
                   (else
                    (let ((x (car ls)))
                      (if (not (real? x))
                          (error "CUDA arguments must be real" x))
                      (f64vector-set! scalars i (inexact x)))
                    (for-each put! (make-list 6 0))
                    (lp (cdr ls) strides (+ i 1))))))
              (let ((k (get-kernel kind expr reduction (vector-ref out 1)
                                   (map (lambda (x)
                                          (and (vector? x) (vector-ref x 1)))
                                        args)))
                    (bufs (map (lambda (x) (and (vector? x) (vector-ref x 0)))
                               args)))
                (check-status
                 'cuda-kernel
                 (apply %cuda-launch k
                        (if (eq? kind 'reduce)
                            1
                            (min 65535 (quotient (+ n 255) 256)))
                        (if (eq? kind 'reduce) reduce-threads 256)
                        (vector-ref out 0)
                        (append bufs (list ints scalars))))))))))))

;; The broadcast widths of the arrays among args, right aligned as
;; in numpy.
(define (broadcast-widths args)
  (fold (lambda (x res)
          (if (array? x)
              (let lp ((a (reverse (domain-widths (array-domain x))))
                       (b (reverse res))
                       (acc '()))
                (cond
                 ((and (null? a) (null? b)) acc)
                 ((null? a) (lp a (cdr b) (cons (car b) acc)))
                 ((null? b) (lp (cdr a) b (cons (car a) acc)))
                 ((or (= (car a) (car b)) (= (car b) 1))
                  (lp (cdr a) (cdr b) (cons (car a) acc)))
                 ((= (car a) 1)
                  (lp (cdr a) (cdr b) (cons (car b) acc)))
                 (else
                  (error "arrays can't be broadcast together" args))))
              res))
        '()
        args))

;; The strides of device array a broadcast to widths.
(define (broadcast-strides a widths)
  (let* ((domain (array-domain a))
         (dim (array-dimension a))
         (coeffs (array-coeffs a))
         (skip (- (length widths) dim)))
    (if (negative? skip)
        (error "array has more dimensions than the broadcast domain"
               (interval-widths domain) widths))
    (let lp ((k 0) (ws widths) (res '()))
      (if (null? ws)
          (reverse res)
          (let ((j (- k skip)))
            (lp (+ k 1)
                (cdr ws)
                (cons (cond
                       ((negative? j) 0)
                       ((= (interval-width domain j) (car ws))
                        (vector-ref coeffs (+ j 1)))
                       ((= (interval-width domain j) 1) 0)
                       (else
                        (error "can't broadcast array to widths"
                               (interval-widths domain) widths)))
                      res)))))))

;; Calls (proc operands) with args as kernel operands broadcast to
;; widths, uploading host arrays into storage temporarily.  For a
;; reduction over axis, that axis of the widths is iterated with the
;; operands' rstride instead.
(define (call-with-operands args widths storage axis proc)
  (let* ((temps '())
         (operands
          (map (lambda (x)
                 (cond
                  ((array? x)
                   (let ((a (if (cuda-array? x)
                                x
                                (let ((a (array->cuda x storage)))
                                  (set! temps (cons a temps))
                                  a))))
                     (check-live 'cuda-kernel (array-body a))
                     (let ((strides (broadcast-strides a widths)))
                       (vector (array-body a) (array-ctype a) (array-offset a)
                               (if axis
                                   (list-set strides axis 0)
                                   strides)
                               (if axis (list-ref strides axis) 0)))))
                  ((real? x) x)
                  (else (error "CUDA arguments must be real numbers or arrays"
                               x))))
               args)))
    (let ((res (proc operands)))
      (for-each cuda-free! temps)
      res)))

(define (list-set ls i x)
  (let lp ((ls ls) (i i))
    (if (zero? i)
        (cons x (cdr ls))
        (cons (car ls) (lp (cdr ls) (- i 1))))))

(define (array-operand a widths)
  (vector (array-body a) (array-ctype a) (array-offset a)
          (broadcast-strides a widths) 0))

;;> Stores into each element of the device array \var{out} the value
;;> of the CUDA C++ expression \var{expr} applied to the
;;> corresponding elements of \var{args}, which are referred to as
;;> \code{x0} to \code{x7} in \var{expr}, of type \code{T}.  The
;;> \var{args} are arrays, broadcast to \var{out}, or real numbers.
;;> Host arrays are copied to the device first.  For example,
;;> \scheme{(cuda-map! "x0 * x1 + 1" out a 2)} computes 2a + 1.
;;> Returns \var{out}.
(define (cuda-map! expr out . args)
  (assert (cuda-array? out))
  (check-live 'cuda-map! (array-body out))
  (let ((widths (domain-widths (array-domain out))))
    (call-with-operands
     args widths (array-storage-class out) #f
     (lambda (operands)
       (run-kernel 'map expr #f (array-operand out widths) operands widths 0)))
    out))

;;> As \scheme{cuda-map!}, but returns a new device array over the
;;> broadcast domain of \var{args}, in double precision if any of
;;> them are double precision device arrays, and otherwise single.
(define (cuda-map expr . args)
  (check-args-live 'cuda-map args)
  (let ((storage (cuda-result-storage args)))
    (apply cuda-map! expr
           (make-cuda-array (make-interval (list->vector (broadcast-widths args)))
                            storage)
           args)))

;;> Reduces the values of \var{expr} over the elements of the
;;> broadcast \var{args} as in \scheme{cuda-map}, where \var{kind} is
;;> one of \scheme{sum}, \scheme{max} or \scheme{min}, returning an
;;> inexact real.  The reduction is done in double precision.
(define (cuda-reduce kind expr . args)
  (assert (assq kind reductions))
  (check-args-live 'cuda-reduce args)
  (let ((widths (broadcast-widths args))
        (out (cuda-alloc 8)))
    (call-with-operands
     args widths (cuda-result-storage args) #f
     (lambda (operands)
       (run-kernel 'reduce expr kind (vector out "double" 0 (map (lambda (w) 0) widths) 0)
                   operands widths 0)))
    (let ((res (%cuda-buffer-ref out 8 0)))
      (%cuda-buffer-free! out)
      res)))

;;> As \scheme{cuda-reduce}, but reduces only along \var{axis},
;;> returning a device array over the broadcast domain with that axis
;;> of width 1.
(define (cuda-reduce-axis kind expr axis . args)
  (assert (assq kind reductions))
  (check-args-live 'cuda-reduce-axis args)
  (let* ((widths (broadcast-widths args))
         (len (list-ref widths axis))
         (out-widths (list-set widths axis 1))
         (storage (cuda-result-storage args))
         (out (make-cuda-array (make-interval (list->vector out-widths)) storage)))
    (call-with-operands
     args widths storage axis
     (lambda (operands)
       (run-kernel 'reduce-axis expr kind (array-operand out out-widths)
                   operands out-widths len)))
    out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Matrix multiplication

;; How cuBLAS can read the 2-dimensional device array a in place:
;; #f if its rows are contiguous, #t if its columns are (as for a
;; transpose), or copy if neither, and the leading dimension.
(define (device-gemm-layout a)
  (let* ((domain (array-domain a))
         (coeffs (array-coeffs a))
         (rows (interval-width domain 0))
         (cols (interval-width domain 1))
         (c1 (vector-ref coeffs 1))
         (c2 (vector-ref coeffs 2)))
    (cond
     ((and (or (= cols 1) (= c2 1)) (or (= rows 1) (>= c1 cols)))
      (values #f (max 1 (if (= rows 1) cols c1))))
     ((and (or (= rows 1) (= c1 1)) (or (= cols 1) (>= c2 rows)))
      (values #t (max 1 (if (= cols 1) rows c2))))
     (else
      (values 'copy 0)))))

;; Calls (proc a trans ld) with a as a device array in storage that
;; cuBLAS can read, copying it if needed, and freeing any copy after.
(define (call-with-gemm-operand a storage proc)
  (let* ((dev (if (and (cuda-array? a) (eq? storage (array-storage-class a)))
                  a
                  (array->cuda a storage)))
         (res (call-with-values (lambda () (device-gemm-layout dev))
                (lambda (trans ld)
                  (if (eq? trans 'copy)
                      (let ((packed (make-cuda-array (array-domain dev) storage)))
                        (cuda-map! "x0" packed dev)
                        (let ((res (call-with-gemm-operand packed storage proc)))
                          (cuda-free! packed)
                          res))
                      (proc dev trans ld))))))
    (if (not (eq? dev a))
        (cuda-free! dev))
    res))

;;> Sets the device array \var{c} to \var{alpha} \var{a} \var{b} +
;;> \var{beta} \var{c} with cuBLAS, where \var{a} and \var{b} are 2
;;> dimensional arrays, copied to the device if needed.
;;> \var{alpha} defaults to 1 and \var{beta} to 0.  Returns \var{c}.
(define (cuda-array-mul! c a b . o)
  (assert (cuda-array? c))
  (assert (= 2 (array-dimension a) (array-dimension b) (array-dimension c)))
  (let* ((alpha (if (pair? o) (car o) 1))
         (beta (if (and (pair? o) (pair? (cdr o))) (cadr o) 0))
         (storage (array-storage-class c))
         (M (interval-width (array-domain a) 0))
         (K (interval-width (array-domain a) 1))
         (N (interval-width (array-domain b) 1)))
    (if (not (and (= K (interval-width (array-domain b) 0))
                  (= M (interval-width (array-domain c) 0))
                  (= N (interval-width (array-domain c) 1))))
        (error "array-mul dimensions don't match"
               (interval-widths (array-domain a))
               (interval-widths (array-domain b))
               (interval-widths (array-domain c))))
    (call-with-values (lambda () (device-gemm-layout c))
      (lambda (trans ldc)
        (cond
         ((not (eq? trans #f))
          ;; compute into a packed copy
          (let ((tmp (make-cuda-array (array-domain c) storage)))
            (if (not (zero? beta)) (cuda-map! "x0" tmp c))
            (cuda-array-mul! tmp a b alpha beta)
            (cuda-map! "x0" c tmp)
            (cuda-free! tmp)))
         (else
          (check-live 'array-mul (array-body c))
          (call-with-gemm-operand
           a storage
           (lambda (a trans-a lda)
             (call-with-gemm-operand
              b storage
              (lambda (b trans-b ldb)
                (check-status
                 'array-mul
                 ((if (eq? storage cuda-f64-storage-class)
                      %cuda-device-dgemm
                      %cuda-device-sgemm)
                  (if trans-a 1 0) (if trans-b 1 0) M N K
                  (inexact alpha) (array-body a) (array-offset a) lda
                  (array-body b) (array-offset b) ldb
                  (inexact beta) (array-body c) (array-offset c) ldc))))))))
        c))))

;;> Returns the matrix product of 2 dimensional \var{a} and \var{b}
;;> as a new device array.
(define (cuda-array-mul a b)
  (check-args-live 'array-mul (list a b))
  (cuda-array-mul! (make-cuda-array
                    (make-interval (vector (interval-width (array-domain a) 0)
                                           (interval-width (array-domain b) 1)))
                    (cuda-result-storage (list a b)))
                   a b))

(define (domain-widths domain)
  (vector->list (interval-widths domain)))
