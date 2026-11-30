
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
        (run-kernel 'map "x0" #f (vector buf (elt->ctype elt) 0 '(1))
                    (list init) (list n) #f)))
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
;; the arguments x0 ... x15, all of the computation type T (double if
;; any array involved is, otherwise float), compiled with NVRTC on
;; first use and cached.  Each kernel takes a Params struct laid out
;; as cuda_params in cuda.stub.

(define max-dims 4)
(define max-args 16)

(define kernel-prelude
  (string-append
   "struct Arg { const void *p; long long off; long long stride[4];"
   " double value; };\n"
   "struct Params { long long n; long long ndim; long long width[4];"
   " Arg out; Arg a[16]; long long len; long long rstride[16]; };\n"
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
        (let* ((src (if (eq? kind 'segments)
                        (segment-kernel-source expr out-ctype arg-ctypes)
                        (kernel-source kind expr reduction out-ctype arg-ctypes)))
               (k (%cuda-compile src "k")))
          (if (not k)
              (let ((status (%cuda-last-status)))
                (error "CUDA kernel compilation failed"
                       (%cuda-status-string status) expr (%cuda-log))))
          (hash-table-set! kernel-cache key k)
          k))))

;; The kernel parameters are packed into an s64vector as cuda_launch
;; in cuda.stub expects: the reduction threads, the number of
;; dimensions, raw-dims widths and len, then the output's address,
;; offset and
;; strides, then for each argument its address (0 for scalars),
;; offset, strides and rstride.
;; cuda_launch drops width-1 dimensions and merges contiguous ones to
;; leave at most max-dims.
(define raw-dims 8)
(define out-base (+ 3 raw-dims))
(define arg-base (+ out-base 2 raw-dims))
(define arg-ints (+ 3 raw-dims))
(define reduce-threads 512)

;; Stores the address and offset of x into ints at base, and its
;; strides broadcast to widths after them, returning the stride along
;; axis instead of storing it.  x is a device array, or a vector of a
;; buffer, its C type, offset and list of strides.
(define (put-operand! ints base x widths axis)
  (s64vector-set! ints base
                  (%cuda-buffer-address
                   (if (vector? x) (vector-ref x 0) (array-body x))))
  (put-strides! ints (+ base 1) x widths axis))

(define (put-strides! ints base x widths axis)
  (cond
   ((vector? x)
    (s64vector-set! ints base (vector-ref x 2))
    (let lp ((ls (vector-ref x 3)) (k (+ base 1)))
      (when (pair? ls)
        (s64vector-set! ints k (car ls))
        (lp (cdr ls) (+ k 1))))
    0)
   (else
    (let* ((domain (array-domain x))
           (coeffs (array-coeffs x))
           (skip (- (length widths) (array-dimension x))))
      (if (negative? skip)
          (error "array has more dimensions than the broadcast domain"
                 (interval-widths domain) widths))
      (s64vector-set! ints base (array-offset x))
      (let lp ((k 0) (ws widths) (rstride 0))
        (if (null? ws)
            rstride
            (let* ((j (- k skip))
                   (w (if (negative? j) 1 (interval-width domain j)))
                   (stride
                    (cond
                     ((= w (car ws))
                      (if (negative? j) 0 (vector-ref coeffs (+ j 1))))
                     ((= w 1) 0)
                     (else
                      (error "can't broadcast array to widths"
                             (interval-widths domain) widths)))))
              (cond
               ((eqv? k axis)
                (lp (+ k 1) (cdr ws) stride))
               (else
                (s64vector-set! ints (+ base 1 k) stride)
                (lp (+ k 1) (cdr ws) rstride))))))))))

;; Runs the kernel for expr over the args, device arrays and real
;; numbers broadcast to widths, storing into out, a device array or
;; vector as for put-operand!.  For a reduce-axis kernel the axis of
;; widths is iterated within each thread, and out has width 1 there.
(define (run-kernel kind expr reduction out args widths axis)
  (if (> (length args) max-args)
      (error "too many arguments for a CUDA kernel" (length args)))
  (if (> (length widths) raw-dims)
      (error "too many dimensions for a CUDA kernel" widths))
  (let ((ints (make-s64vector (+ arg-base (* arg-ints max-args)) 0))
        (scalars (make-f64vector max-args 0.)))
    (s64vector-set! ints 0 (if (eq? kind 'reduce) reduce-threads 0))
    (s64vector-set! ints 1 (length widths))
    (let lp ((ws widths) (k 0))
      (when (pair? ws)
        (s64vector-set! ints (+ 2 k) (if (eqv? k axis) 1 (car ws)))
        (lp (cdr ws) (+ k 1))))
    (if axis
        (s64vector-set! ints (+ 2 raw-dims) (list-ref widths axis)))
    (put-operand! ints out-base out widths axis)
    (let lp ((ls args) (i 0) (ctypes '()))
      (cond
       ((pair? ls)
        (let ((x (car ls))
              (base (+ arg-base (* i arg-ints))))
          (cond
           ((array? x)
            (s64vector-set! ints (+ base 2 raw-dims)
                            (put-operand! ints base x widths axis))
            (lp (cdr ls) (+ i 1) (cons (array-ctype x) ctypes)))
           ((real? x)
            (f64vector-set! scalars i (inexact x))
            (lp (cdr ls) (+ i 1) (cons #f ctypes)))
           (else
            (error "CUDA arguments must be real" x)))))
       ((< i max-args)
        (lp ls (+ i 1) (cons #f ctypes)))
       (else
        (let ((k (get-kernel kind expr reduction
                             (if (vector? out) (vector-ref out 1) (array-ctype out))
                             (reverse ctypes))))
          (check-status 'cuda-kernel (%cuda-launch k ints scalars))))))))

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

;; Calls (proc operands) with args as kernel operands, uploading host
;; arrays into storage temporarily.
(define (call-with-operands args storage proc)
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
                     a))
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

;;> Stores into each element of the device array \var{out} the value
;;> of the CUDA C++ expression \var{expr} applied to the
;;> corresponding elements of \var{args}, which are referred to as
;;> \code{x0} to \code{x15} in \var{expr}, of type \code{T}.  The
;;> \var{args} are arrays, broadcast to \var{out}, or real numbers.
;;> Host arrays are copied to the device first.  For example,
;;> \scheme{(cuda-map! "x0 * x1 + 1" out a 2)} computes 2a + 1.
;;> Returns \var{out}.
(define (cuda-map! expr out . args)
  (assert (cuda-array? out))
  (check-live 'cuda-map! (array-body out))
  (let ((widths (domain-widths (array-domain out))))
    (call-with-operands
     args (array-storage-class out)
     (lambda (operands)
       (run-kernel 'map expr #f out operands widths #f)))
    out))

;;> As \scheme{cuda-map!}, but returns a new device array over the
;;> broadcast domain of \var{args}, in double precision if any of
;;> them are double precision device arrays, and otherwise single.
(define (cuda-map expr . args)
  (check-args-live 'cuda-map args)
  (let ((storage (cuda-result-storage args)))
    (apply cuda-map! expr
           (make-cuda-array (widths->domain (broadcast-widths args) args)
                            storage)
           args)))

;; A zero-based domain with the given widths, reusing the domain of
;; the first array among args if it is one, since making intervals is
;; relatively slow.
(define (widths->domain widths args)
  (let ((a (find array? args)))
    (if (and a
             (equal? widths (domain-widths (array-domain a)))
             (every zero? (interval-lower-bounds->list (array-domain a))))
        (array-domain a)
        (make-interval (list->vector widths)))))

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
     args (cuda-result-storage args)
     (lambda (operands)
       (run-kernel 'reduce expr kind (vector out "double" 0 '())
                   operands widths #f)))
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
         (out-widths (list-set widths axis 1))
         (storage (cuda-result-storage args))
         (out (make-cuda-array (make-interval (list->vector out-widths)) storage)))
    (call-with-operands
     args storage
     (lambda (operands)
       (run-kernel 'reduce-axis expr kind out operands widths axis)))
    out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Segmented kernels

;; A segmented kernel computes several outputs y0 ... from the same
;; expressions over each of several segments of arrays of the same
;; shape, with the segments along the y axis of the grid.  Its
;; parameters are laid out as cuda_segment_params in cuda.stub: the
;; scalar values shared by all segments, then for each segment its
;; numbers of rows and columns, the address and row and column
;; strides of each array argument, and the addresses of the outputs,
;; which are packed.  The arrays are viewed as matrices of their last
;; dimension by the rest, which covers e.g. transposed matrices.

(define segment-param-ints 488)
(define max-segment-outputs 8)

(define (segment-ints arg-ctypes n-outs)
  (+ 2 (* 3 (count values arg-ctypes)) n-outs))

(define (segment-kernel-source exprs out-ctypes arg-ctypes)
  (let* ((compute (if (or (member "double" out-ctypes)
                          (member "double" arg-ctypes))
                      "double"
                      "float"))
         (size (segment-ints arg-ctypes (length out-ctypes))))
    (join
     `("struct Params { double value[" ,(num max-args) "];"
       " long long t[" ,(num segment-param-ints) "]; };\n"
       "#define INF __longlong_as_double(0x7ff0000000000000LL)\n"
       "typedef " ,compute " T;\n"
       "extern \"C\" __global__ void k(Params P) {\n"
       "  const long long *s = P.t + (long long)blockIdx.y * " ,(num size) ";\n"
       "  const long long cols = s[1], n = s[0] * cols;\n"
       "  const long long step = (long long)gridDim.x * blockDim.x;\n"
       "  for (long long i = (long long)blockIdx.x * blockDim.x"
       " + threadIdx.x; i < n; i += step) {\n"
       "    const long long r = i / cols, c = i - r * cols;\n"
       ,@(let lp ((ls arg-ctypes) (i 0) (j 2) (res '()))
           (cond
            ((null? ls) (reverse res))
            ((car ls)
             (lp (cdr ls) (+ i 1) (+ j 3)
                 (cons (string-append
                        "    const T x" (num i) " = (T)((const " (car ls)
                        "*)s[" (num j) "])[r * s[" (num (+ j 1))
                        "] + c * s[" (num (+ j 2)) "]];\n")
                       res)))
            (else
             (lp (cdr ls) (+ i 1) j
                 (cons (string-append "    const T x" (num i)
                                      " = (T)P.value[" (num i) "];\n")
                       res)))))
       ,@(map (lambda (expr i)
                (string-append "    const T y" (num i) " = (T)(" expr ");\n"))
              exprs
              (iota (length exprs)))
       ,@(let ((base (- size (length out-ctypes))))
           (map (lambda (ctype i)
                  (string-append "    ((" ctype "*)s[" (num (+ base i))
                                 "])[i] = (" ctype ")y" (num i) ";\n"))
                out-ctypes
                (iota (length out-ctypes))))
       "  }\n"
       "}\n"))))

;; The numbers of rows and columns and the row and column strides of
;; the device array a viewed as a matrix of its last dimension (of
;; width more than 1) by the rest, or #f if its other dimensions
;; can't be merged.
(define (array-matrix-view a)
  (let ((coeffs (array-coeffs a))
        (widths (interval-widths (array-domain a))))
    (case (vector-length widths)
      ((1)
       (if (> (vector-ref widths 0) 1)
           (list 1 (vector-ref widths 0) 0 (vector-ref coeffs 1))
           (list 1 1 0 0)))
      ((2)
       (let ((w0 (vector-ref widths 0)) (w1 (vector-ref widths 1)))
         (cond
          ((> w1 1)
           (list w0 w1 (if (> w0 1) (vector-ref coeffs 1) 0)
                 (vector-ref coeffs 2)))
          ((> w0 1) (list 1 w0 0 (vector-ref coeffs 1)))
          (else (list 1 1 0 0)))))
      (else (array-matrix-view/general a)))))

(define (array-matrix-view/general a)
  (let* ((domain (array-domain a))
         (coeffs (array-coeffs a))
         (dims (filter (lambda (d) (> (interval-width domain d) 1))
                       (iota (array-dimension a)))))
    (if (null? dims)
        (list 1 1 0 0)
        (let* ((rdims (reverse dims))
               (last (car rdims))
               (rows (cdr rdims)))
          (let lp ((ds rows) (rows-n 1) (inner #f))
            (cond
             ((null? ds)
              (list rows-n (interval-width domain last)
                    (if inner (vector-ref coeffs (+ inner 1)) 0)
                    (vector-ref coeffs (+ last 1))))
             ((or (not inner)
                  (= (vector-ref coeffs (+ (car ds) 1))
                     (* (vector-ref coeffs (+ inner 1))
                        (interval-width domain inner))))
              (lp (cdr ds) (* rows-n (interval-width domain (car ds)))
                  (or inner (car ds))))
             (else #f)))))))

;;> Returns true iff \var{a} is a device array which can be an
;;> argument to \scheme{cuda-map-segments}, i.e. its dimensions other
;;> than the last can be viewed as one, as for packed arrays and
;;> transposed matrices.
(define (cuda-segment-array? a)
  (and (cuda-array? a)
       (or (<= (array-dimension a) 2) (array-matrix-view a))
       #t))

;;> Computes the CUDA C++ expressions \var{exprs} elementwise over
;;> each of the \var{segments}, in as few kernels as possible, and
;;> returns a list for each segment of new device arrays of the
;;> results, in the corresponding \var{storages}.  Each segment is a
;;> list of a domain and the arguments, referred to as \code{x0} ...
;;> in the expressions, which are device arrays with the widths of
;;> the domain (see \scheme{cuda-segment-array?}), or real numbers,
;;> which must be the same for every segment.  The expressions can
;;> also refer to the results of earlier expressions, as \code{y0}
;;> ....  For example, with exprs \scheme{("x0 * x1" "y0 + x0")} each
;;> segment \scheme{(domain a 2)} computes 2a and 3a.
(define (cuda-map-segments exprs storages segments)
  (assert (= (length exprs) (length storages)))
  (if (> (length exprs) max-segment-outputs)
      (error "too many outputs for a CUDA kernel" (length exprs)))
  (if (null? segments)
      '()
      (let* ((args0 (cdar segments))
             (arg-ctypes
              (map (lambda (x) (and (array? x) (array-ctype x))) args0))
             (per-launch (quotient segment-param-ints
                                   (segment-ints arg-ctypes (length exprs)))))
        (if (> (length args0) max-args)
            (error "too many arguments for a CUDA kernel" (length args0)))
        (let lp ((segs segments) (res '()))
          (if (null? segs)
              (reverse res)
              (let* ((n (min per-launch (length segs)))
                     (outs (run-segments exprs storages arg-ctypes
                                         (take segs n))))
                (lp (drop segs n) (append-reverse outs res))))))))

(define (run-segments exprs storages arg-ctypes segs)
  (let* ((args0 (cdar segs))
         (size (segment-ints arg-ctypes (length exprs)))
         (ints (make-s64vector segment-param-ints 0))
         (scalars (make-f64vector max-args 0.))
         (out-ctypes (map (lambda (st) (elt->ctype (storage-elt st))) storages)))
    (let lp ((ls args0) (i 0))
      (when (pair? ls)
        (if (real? (car ls)) (f64vector-set! scalars i (inexact (car ls))))
        (lp (cdr ls) (+ i 1))))
    (let lp ((ls segs) (base 0) (max-n 0) (res '()))
      (cond
       ((pair? ls)
        (let* ((domain (caar ls))
               (widths (interval-widths domain))
               (n (interval-volume domain))
               (outs (map (lambda (st) (make-cuda-array domain st)) storages)))
          (if (not (= (length (cdar ls)) (length args0)))
              (error "CUDA segments must have the same number of arguments"
                     (cdar ls) args0))
          (let arg-lp ((args (cdar ls)) (args0 args0) (ctypes arg-ctypes)
                       (j (+ base 2)) (dims #f))
            (cond
             ((pair? args)
              (let ((x (car args)))
                (cond
                 ((array? x)
                  (let ((view (and (or (eq? domain (array-domain x))
                                       (equal? widths (interval-widths (array-domain x))))
                                   (equal? (car ctypes) (array-ctype x))
                                   (array-matrix-view x))))
                    (if (not view)
                        (error "CUDA segment arguments must be device arrays of the segment's shape and the same type"
                               x domain))
                    (check-live 'cuda-map-segments (array-body x))
                    (s64vector-set! ints j (array-address x))
                    (s64vector-set! ints (+ j 1) (list-ref view 2))
                    (s64vector-set! ints (+ j 2) (list-ref view 3))
                    (arg-lp (cdr args) (cdr args0) (cdr ctypes) (+ j 3) view)))
                 ((not (eqv? x (car args0)))
                  (error "CUDA segment scalars must be the same in each segment"
                         x (car args0)))
                 (else
                  (arg-lp (cdr args) (cdr args0) (cdr ctypes) j dims)))))
             (else
              ;; rows and columns as viewed by the arrays, which agree
              ;; since they have the same widths
              (let ((view (or dims
                              (let ((w (vector->list widths)))
                                (list (if (null? w) 1 (fold * 1 (drop-right w 1)))
                                      (if (null? w) 1 (last w)))))))
                (s64vector-set! ints base (car view))
                (s64vector-set! ints (+ base 1) (cadr view)))
              (let out-lp ((outs outs) (j j))
                (when (pair? outs)
                  (s64vector-set! ints j (array-address (car outs)))
                  (out-lp (cdr outs) (+ j 1)))))))
          (lp (cdr ls) (+ base size) (max n max-n) (cons outs res))))
       (else
        (let ((k (get-kernel 'segments exprs #f out-ctypes arg-ctypes)))
          (check-status
           'cuda-kernel
           (%cuda-launch-segments k (length segs)
                                  (min 65535 (quotient (+ max-n 255) 256))
                                  ints scalars))
          (reverse res)))))))

;; The device address of the first element of device array a.
(define (array-address a)
  (+ (%cuda-buffer-address (array-body a))
     (* (array-offset a) (storage-elt (array-storage-class a)))))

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
