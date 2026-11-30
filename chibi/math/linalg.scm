;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; general array manipulation

(define (dimensions-compatible? a-domain b-domain axis)
  (and (= (interval-dimension a-domain) (interval-dimension b-domain))
       (let lp ((d (- (interval-dimension a-domain) 1)))
         (or (negative? d)
             (and (or (= d axis)
                      (= (- (interval-upper-bound a-domain d)
                            (interval-lower-bound a-domain d))
                         (- (interval-upper-bound b-domain d)
                            (interval-lower-bound b-domain d))))
                  (lp (- d 1)))))))

;;> Translates \var{array} so that it's lower bounds are all zero.
(define (array-to-origin array)
  (array-translate
   array
   (vector-map - (interval-lower-bounds->vector (array-domain array)))))

;;> Shorthand for array-permute, swapping two dimensions.
(define (array-transpose a . opt)
  (let-optionals opt ((dim1 0) (dim2 1))
    (let ((perm (list->vector (iota (array-dimension a)))))
      (vector-set! perm dim1 dim2)
      (vector-set! perm dim2 dim1)
      (if (lazy-array? a)
          (lazy-rebuild a (lambda (leaf) (array-permute leaf perm)))
          (array-permute a perm)))))

;;> Returns true iff all arrays have the same domain, and all elements
;;> in the same indexes are \code{=}.
(define (array= a . arrays)
  (assert (and (array? a) (every array? arrays)))
  (and (every (lambda (b) (interval= (array-domain a) (array-domain b)))
              arrays)
       (apply array-every = a arrays)))

;;> Returns the first element of a. Throws an exception if a is empty.
(define (array-first a)
  (apply array-ref a (interval-lower-bounds->list (array-domain a))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; linear algebra

(define (array-of init a . o)
  (let* ((domain (if (array? a) (array-domain a) a))
         (storage
          (cond ((pair? o) (car o))
                ((and (array? a) (array-storage a)))
                (else generic-storage-class)))
         (val (+ init (or (storage-class-default storage) 0))))
    (make-specialized-array domain storage val)))

;;> Returns an all-zero array with the same domain as \var{a}, either
;;> an array or an interval.  \var{storage} defaults to the storage
;;> class of \var{a} if it's a specialized array, otherwise
;;> generic-storage-class.
(define (zeros a . o)
  (apply array-of 0 a o))

;;> Similar to zeros but fills the array with one, useful as the
;;> multiplicative identify.
(define (ones a . o)
  (apply array-of 1 a o))

;;> Returns the 2-d identity matrix of size \var{n}.
(define (identity-array n . o)
  (let* ((res (apply zeros (make-interval (vector n n)) o))
         (one (+ 1 (array-ref res 0 0))))
    (do ((i 0 (+ i 1)))
        ((= i n) res)
      (array-set! res one i i))))

;; ultra-slow leibniz formula
;; (define (determinant a)
;;   (let* ((start (interval-lower-bounds->list (array-domain a)))
;;          (end (interval-lower-bounds->list (array-domain a)))
;;          (i-off (car start))
;;          (j-off (cadr start))
;;          (n (- (car end) i-off))
;;          (nums (iota n))
;;          (det 0)
;;          (sign +))
;;     (permutations-for-each
;;      (lambda (sigma)
;;        (set! det (sign det
;;                        (apply * (map (lambda (i j)
;;                                        (array-ref a (+ i i-off) (+ j j-off)))
;;                                      nums sigma))))
;;        (set! sign (if (eq? sign +) - +)))
;;      nums)
;;     det))

;;> Performs Gaussian elimination and returns the factor to apply to
;;> the determinant.
(define (array-row-echelon! a)
  (assert (and (array? a) (= (array-dimension a) 2)))
  (let* ((domain (array-domain a))
         (n (- (interval-upper-bound domain 0)
               (interval-lower-bound domain 0)))
         (m (- (interval-upper-bound domain 1)
               (interval-lower-bound domain 1))))
    (define (row-swap! i j)
      (do ((k 0 (+ k 1)))
          ((= k m))
        (let ((temp (array-ref a i k)))
          (array-set! a (array-ref a j k) i k)
          (array-set! a temp j k))))
    (define (row-sub! i j factor)
      (do ((k 0 (+ k 1)))
          ((= k m))
        (array-set! a (- (array-ref a i k) (* factor (array-ref a j k))) i k)))
    (let lp ((i 0) (factor 1))
      (cond
        ((= i n) factor)
        ((zero? (array-ref a i i))
         ;; pivot non-zero row to top
         (let lp2 ((j (+ i 1)))
           (cond ((= j n) 0)
                 ((zero? (array-ref a j i))
                  (lp2 (+ j 1)))
                 (else
                  (row-swap! j i)
                  (lp i (* factor -1))))))
        (else
         ;; eliminate other non-zero rows
         (let lp2 ((j (+ i 1)))
           (cond ((= j n) (lp (+ i 1) factor))
                 ((zero? (array-ref a j i))
                  (lp2 (+ j 1)))
                 (else
                  (let ((factor (/ (array-ref a j i)
                                   (array-ref a i i))))
                    (row-sub! j i factor)
                    (lp2 (+ j 1)))))))))))

(define (array-solve-left-identity! a)
  (assert (and (array? a) (= (array-dimension a) 2)))
  (array-row-echelon! a)
  (let* ((n (- (interval-upper-bound (array-domain a) 0)
               (interval-lower-bound (array-domain a) 0)))
         (m (* n 2)))
    ;; zero-out
    (do ((i (- n 1) (- i 1)))
        ((< i 0))
      (let ((divisor (array-ref a i i)))
        (unless (zero? divisor)
          (do ((j (- i 1) (- j 1)))
              ((< j 0))
            (let ((x (/ (array-ref a j i) divisor)))
              (array-set! a 0 i j)
              (do ((k j (+ k 1)))
                  ((= k m))
                (array-set! a (- (array-ref a j k)
                                 (* x (array-ref a i k)))
                            j k)))))))
    ;; reduce
    (do ((i 0 (+ i 1)))
        ((= i n))
      (let ((divisor (array-ref a i i)))
        (unless (zero? divisor)
          (array-set! a 1 i i)
          (do ((j n (+ j 1)))
              ((= j m))
            (array-set! a (/ (array-ref a i j) divisor) i j)))))))

;;> Returns the inverse of 2-d array \var{a}, or \code{#f} if \var{a}
;;> is not invertible.
(define (array-inverse a)
  (assert (and (array? a) (= (array-dimension a) 2)))
  (let* ((domain (array-domain a))
         (n (- (interval-upper-bound domain 0)
               (interval-lower-bound domain 0)))
         (m (- (interval-upper-bound domain 1)
               (interval-lower-bound domain 1))))
    ;; can only compute inverses of square matrices
    (assert (= n m))
    (let* ((id (identity-array n (array-storage-class a)))
           (tmp (array-append 1 (list a id))))
      (array-solve-left-identity! tmp)
      (and (= 1 (array-ref tmp
                           (- (interval-upper-bound domain 0) 1)
                           (- (interval-upper-bound domain 1) 1)))
           (array-translate
            (array-extract
             tmp
             (make-interval (vector (interval-lower-bound domain 0)
                                    m)
                            (vector (interval-upper-bound domain 0)
                                    (* m 2))))
            (vector 0 (- m)))))))

;;> Computes the determinant of 2-d array \var{a}, mutating \var{a} in
;;> the process.
(define (determinant! a)
   ;; TODO: add determinant for the 2x2x2 case
  (assert (and (array? a)
               (= (array-dimension a) 2)))
  (let* ((domain (array-domain a))
         (hi0 (interval-upper-bound domain 0))
         (lo0 (interval-lower-bound domain 0))
         (hi1 (interval-upper-bound domain 1))
         (lo1 (interval-lower-bound domain 1)))
    (assert (= (- hi0 lo0) (- hi1 lo1)))
    (let ((factor (array-row-echelon! a)))
      (fold (lambda (i acc) (* (array-ref a (+ lo0 i) (+ lo1 i)) acc))
            factor
            (iota (- hi0 lo0))))))

;;> Computes the determinant of 2-d array \var{a}.
(define (determinant a)
  (determinant! (array-copy a)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; matrix arithmetic

;; Computes \var{alpha} * \var{a}\var{b} + \var{beta} * \var{c},
;; storing the result in \var{c}, for scalars \var{alpha}, \var{beta}
;; and arrays \var{a}, \var{b}, \var{c}.  If \var{beta} is 0 and
;; \var{alpha} 1, then this is equivalent to storing the result of
;; \scheme{(array-mul a b)} into \var{c}.
(define (general-array-mul! alpha a b beta c)
  (assert (and (array? a) (array? b) (array? c)))
  (assert (= 2 (array-dimension a) (array-dimension b) (array-dimension c)))
  (let* ((a-lo (interval-lower-bounds->vector (array-domain a)))
         (a-hi (interval-upper-bounds->vector (array-domain a)))
         (b-lo (interval-lower-bounds->vector (array-domain b)))
         (b-hi (interval-upper-bounds->vector (array-domain b)))
         ;; a's columns j are b's rows j + off
         (off (- (vector-ref b-lo 0) (vector-ref a-lo 1)))
         (a-getter (array-getter a))
         (b-getter (array-getter b))
         (getter (array-getter c))
         (setter (array-setter c)))
    (assert (= (interval-width (array-domain a) 1)
               (interval-width (array-domain b) 0))
            "incompatible domains for matrix multiplication"
            (interval-widths (array-domain a))
            (interval-widths (array-domain b)))
    (assert (and (zero? (interval-lower-bound (array-domain c) 0))
                 (zero? (interval-lower-bound (array-domain c) 1))))
    (assert (and (= (interval-width (array-domain a) 0)
                    (interval-width (array-domain c) 0))
                 (= (interval-width (array-domain b) 1)
                    (interval-width (array-domain c) 1))))
    (do ((i (vector-ref a-lo 0) (+ i 1)))
        ((= i (vector-ref a-hi 0)) c)
      (do ((k (vector-ref b-lo 1) (+ k 1)))
          ((= k (vector-ref b-hi 1)))
        (do ((j (vector-ref a-lo 1) (+ j 1))
             (tmp 0 (+ tmp (* (a-getter i j)
                              (b-getter (+ j off) k)))))
            ((= j (vector-ref a-hi 1))
             (let ((ci (- i (vector-ref a-lo 0)))
                   (ck (- k (vector-ref b-lo 1))))
               (setter (+ (* beta (getter ci ck)) (* alpha tmp)) ci ck))))))))

;; Returns a new array representing the matrix multiplication of 2-d
;; arrays \var{a} and \var{b}, with a zero-based domain.
(define (general-array-mul2 a b) ; NxM * MxP => NxP
  (let ((storage (if (specialized-array? a)
                     (array-storage-class a)
                     generic-storage-class)))
    (general-array-mul!
     1 a b 0
     (make-specialized-array
      (make-interval (vector (interval-width (array-domain a) 0)
                             (interval-width (array-domain b) 1)))
      storage
      (or (storage-class-default storage) 0)))))

(define (array-height array)
  (- (interval-upper-bound (array-domain array) 0)
     (interval-lower-bound (array-domain array) 0)))
(define (array-width array)
  (- (interval-upper-bound (array-domain array) 1)
     (interval-lower-bound (array-domain array) 1)))

;; convert a matrix multiplication chain to the flattened vector of
;; dimensions for convenient cost lookup
(define (array-mul-chain-dims array-vec)
  (let ((res (make-vector (+ (vector-length array-vec) 1))))
    (vector-set! res 0 (array-height (vector-ref array-vec 0)))
    (do ((i 1 (+ i 1)))
        ((= i (vector-length res)) res)
      (let ((array (vector-ref array-vec (- i 1))))
        (assert (= (vector-ref res (- i 1)) (array-height array)))
        (vector-set! res i (array-width array))))))

;; returns the 2D array of lowest cost splits
(define (array-mul-associate array-vec)
  (let* ((num-arrays (vector-length array-vec))
         (dims (array-mul-chain-dims array-vec))
         (costs (make-specialized-array
                 (make-interval (vector num-arrays num-arrays))))
         (get-cost (array-getter costs))
         (set-cost! (array-setter costs))
         (splits (make-specialized-array
                  (make-interval (vector num-arrays num-arrays))))
         (set-split! (array-setter splits)))
    (do ((i 0 (+ i 1)))
        ((= i num-arrays))
      (set-cost! 0 i i))
    (do ((len 2 (+ len 1)))
        ((> len num-arrays)
         splits)
      (do ((i 0 (+ i 1)))
          ((> i (- num-arrays len)))
        (let ((j (+ i len -1)))
          (set-cost! +inf.0 i j)
          (do ((k i (+ k 1)))
              ((= k j))
            (let ((cost (+ (get-cost i k)
                           (get-cost (+ k 1) j)
                           (* (vector-ref dims i)
                              (vector-ref dims (+ k 1))
                              (vector-ref dims (+ j 1))))))
              (when (< cost (get-cost i j))
                (set-cost! cost i j)
                (set-split! k i j)))))))))

;;> Chained matrix multiplication.  For a single array, returns that
;;> array.  For two arrays, performs normal matrix multiplication.
;;> For more arrays, determines the optimal associativity and performs
;;> the corresponding set of multiplications.
(define (array-mul a . o)
  (cond
   ((null? o)
    a)
   ((null? (cdr o))
    (array-mul2/device a (car o)))
   (else
    (let* ((vec (list->vector (cons a o)))
           (splits (array-mul-associate vec))
           (get-split (array-getter splits)))
      (let mul ((i 0) (j (- (vector-length vec) 1)))
        (if (= i j)
            (vector-ref vec i)
            (let ((split (get-split i j)))
              (array-mul2/device (mul i split) (mul (+ split 1) j)))))))))

(define (array-mul2/device a b)
  (let ((a (array-force a))
        (b (array-force b)))
    (if (or (cuda-array? a) (cuda-array? b))
        (cuda-array-mul a b)
        (array-mul2 a b))))

;;> Sets \var{c} to \var{alpha} \var{a} \var{b} + \var{beta} \var{c},
;;> where \var{alpha} defaults to 1 and \var{beta} to 0, and returns
;;> \var{c}.
(define (array-mul! c a b . o)
  (let ((a (array-force a))
        (b (array-force b)))
    (if (cuda-array? c)
        (apply cuda-array-mul! c a b o)
        (apply host-array-mul! c
               (if (cuda-array? a) (cuda->array a) a)
               (if (cuda-array? b) (cuda->array b) b)
               o))))

;;> Returns \var{a} multiplied by itself \var{pow} times.
(define (array-mul-expt a pow)
  (let loop ((a a) (n pow))
    (case n
      ((0) (identity-array (array-dimension a)))
      ((1) a)
      ((2) (array-mul a a))
      ((3) (array-mul (array-mul a a) a))
      (else
       (let* ((res1 (loop a (arithmetic-shift n -1)))
              (res (array-mul res1 res1)))
         (if (odd? n)
             (array-mul res a)
             res))))))

(define (array-div-left a b)
  (array-mul (array-inverse b) a))

(define (array-div-right a b)
  (array-mul a (array-inverse b)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; element-wise operations

(define (list-set ls i v)
  (let ((res (list-copy ls)))
    (list-set! res i v)
    res))

;;> "Broadcasts" the array to the new-domain, repeating single-width
;;> dimensions as needed.  Follows the numpy conventions -
;;> conceptually the domains are right aligned, with the array domain
;;> being wrapped in sufficient single-width outer dimensions to match
;;> the new-domain dimensions.  Then every dimension width is
;;> compared: if they are the same width they are aligned accordingly,
;;> otherwise if the array dimension width is 1, it's values are
;;> repeated for every value of the new-domain width.  Throws an error
;;> if neither of these cases apply.
(define (array-broadcast array new-domain)
  (cond
   ((not (array? array))
    (array-broadcast (list*->array 0 array) new-domain))
   ((equal? (array-domain array) new-domain)
    array)
   ((lazy-array? array)
    (lazy-rebuild array (lambda (leaf) (array-broadcast leaf new-domain))))
   (else
    (let* ((domain (array-domain array))
           (array-dim (interval-dimension domain))
           (new-dim (interval-dimension new-domain))
           (drop-dims (- new-dim array-dim)))
      (assert (not (negative? drop-dims)))
      (let lp ((d 1)
               (update (lambda ls ls)))
        (cond
         ((> d array-dim)
          (specialized-array-share
           (if (specialized-array? array) array (array-copy array))
           new-domain
           (lambda multi-index
             (apply values (apply update (drop multi-index drop-dims))))))
         (else
          (let* ((a-dim (- array-dim d))
                 (n-dim (- new-dim d))
                 (lb (interval-lower-bound domain a-dim)))
            (cond
             ((= (interval-width domain a-dim)
                 (interval-width new-domain n-dim))
              (if (= (interval-lower-bound domain a-dim)
                     (interval-lower-bound new-domain n-dim))
                  (lp (+ d 1) update)
                  ;; translate
                  (let ((offset (- (interval-lower-bound new-domain n-dim) lb)))
                    (lp (+ d 1)
                        (lambda multi-index
                          (let ((res (apply update multi-index)))
                            (list-set res a-dim (+ (list-ref res a-dim) offset))
                            ))))))
             ((= 1 (interval-width domain a-dim))
              ;; broadcast
              (lp (+ d 1)
                  (lambda multi-index
                    (list-set (apply update multi-index) a-dim lb))))
             (else
              (error "can't broadcast array to domain at dimension"
                     array new-domain a-dim)))))))))))

(define (array-squeeze a . o)
  ;; TODO: Just reshape where applicable.
  (let ((a (array-force a))
        (pred (if (pair? o)
                  (cond
                   ((procedure? (car o)) (car o))
                   ((integer? (car o)) (lambda (i) (= i (car o))))
                   (else (lambda (i) (memv i (car o)))))
                  (lambda (i) #t))))
    (call-with-values
        (lambda ()
          (let ((interval (array-domain a)))
            (partition (lambda (k)
                         (and (pred k) (eqv? (interval-width interval k) 1)))
                       (iota (array-dimension a)))))
      (lambda (ones rest)
        (array-first
         (array-curry
          (array-permute a (list->vector (append ones rest)))
          (length rest)))))))

;; Defines an elementwise array operation of two arguments,
;; arrays a and b, which applies op to all of the corresponding
;; elements, (op a_i a_j), and stores the result in a, broadcasting
;; where needed.  fast-path is attempted first, and the result of
;; that is used instead if not #f.  If a is on the device, device-expr
;; builds the C++ expression combining the expressions for a and b.
;; A lazy b is computed as it's stored, unless it reads a's elements
;; through another view, which could be overwritten first.
;; Note because the result is stored in a, a must already be of the
;; appropriate size, i.e. we only broadcast b dimensions into a, not
;; vice versa.
(define-syntax define-array-elementwise-binary-op
  (syntax-rules ()
    ((define-array-elementwise-binary-op name op fast-path device-expr)
     (define name
       (let ()
         (define (host a b)
           (host-elementwise-binary-op op fast-path a b))
         (lambda (a b)
           (assert (mutable-array? a))
           (let ((b (if (lazy-aliases? b a) (lazy-force-copy b) b)))
             (cond
              ((cuda-array? a)
               (call-with-values (lambda () (lazy-render (list a b)))
                 (lambda (exprs args)
                   (apply cuda-map! (device-expr (car exprs) (cadr exprs))
                          a args))))
              ((device-array? b)
               (host a (cuda->array (array-force b))))
              (else
               (host a b))))))))))

(define-syntax host-elementwise-binary-op
  (syntax-rules ()
    ((host-elementwise-binary-op op fast-path a b)
       (let ((b (array-broadcast b (array-domain a))))
         (or (fast-path a b)
             (let ((a-getter (array-getter a))
                   (a-setter (array-setter a))
                   (b-getter (array-getter b)))
               (case (interval-dimension (array-domain a))
                 ((0)
                  (array-set! a (op (array-ref a) (array-ref b)))
                  a)
                 ((1)
                  (interval-for-each
                   (lambda (i)
                     (a-setter (op (a-getter i) (b-getter i)) i))
                   (array-domain a))
                  a)
                 ((2)
                  (interval-for-each
                   (lambda (i j)
                     (a-setter (op (a-getter i j) (b-getter i j)) i j))
                   (array-domain a))
                  a)
                 ((3)
                  (interval-for-each
                   (lambda (i j k)
                     (a-setter (op (a-getter i j k) (b-getter i j k)) i j k))
                   (array-domain a))
                  a)
                 (else
                  (interval-for-each
                   (lambda multi-index
                     (apply a-setter
                            (op (apply a-getter multi-index)
                                (apply b-getter multi-index))
                            multi-index))
                   (array-domain a))
                  a))))))))

(define (device-infix-expr op)
  (lambda (a b) (string-append a " " op " " b)))
(define (device-call-expr fn)
  (lambda (a b) (string-append fn "(" a ", " b ")")))

(define-array-elementwise-binary-op array+! + fast-array+!
  (device-infix-expr "+"))
(define-array-elementwise-binary-op array-! - fast-array-!
  (device-infix-expr "-"))
(define-array-elementwise-binary-op array*! * fast-array*!
  (device-infix-expr "*"))
(define-array-elementwise-binary-op array/! / fast-array/!
  (device-infix-expr "/"))
(define-array-elementwise-binary-op array-min! min (lambda (a b) #f)
  (device-call-expr "fmin"))
(define-array-elementwise-binary-op array-max! max (lambda (a b) #f)
  (device-call-expr "fmax"))

;;> Elementwise in-place array operations.  Applies the operator to
;;> each corresponding element of both arrays, and stores the result
;;> in the first array.  Broadcasts the second array (which can be a
;;> scalar) as needed.
;;/

;; Functional arithmetic operations.  Need utilities to generate the
;; destination array.

(define (fit-broadcast-domain a b)
  (let ((a-len (vector-length a))
        (b-len (vector-length b)))
    (let lp ((i 0) (res (vector-copy a)))
      (define (fit m n)
        (cond ((= m n) m)
              ((= m 1) n)
              ((= n 1) m)
              (else (error "domains can't be broadcast" a b i))))
      (cond
       ((>= i a-len)
        (if (>= i b-len)
            res
            (vector-append (vector-copy b 0 (- b-len i)) res)))
       ((>= i b-len)
        res)
       (else
        (vector-set! res
                     (- a-len i 1)
                     (fit (vector-ref res (- a-len i 1))
                          (vector-ref b (- b-len i 1))))
        (lp (+ i 1) res))))))

(define (list-of-arrays->broadcast-domain arrays)
  (let lp ((ls arrays)
           (shape (vector)))
    (cond
     ((null? ls)
      (make-interval shape))
     ((not (array? (car ls)))
      (lp (cdr ls) shape))
     (else
      (lp (cdr ls)
          (fit-broadcast-domain shape
                                (interval-widths (array-domain (car ls)))))))))

(define storage-class-widths
  `((,u1-storage-class . 1)
    (,u8-storage-class . 8)
    (,u16-storage-class . 16)
    (,u32-storage-class . 32)
    (,u64-storage-class . 64)
    (,s8-storage-class . 108)
    (,s16-storage-class . 116)
    (,s32-storage-class . 132)
    (,s64-storage-class . 164)
    (,f8-storage-class . 208)
    (,f16-storage-class . 216)
    (,f32-storage-class . 232)
    (,f64-storage-class . 264)
    (,c64-storage-class . 332)
    (,c128-storage-class . 364)
    ))

(define (scalar-storage-class z)
  (cond ((exact-integer? z) s64-storage-class)
        ((real? z) f32-storage-class)
        ((complex? z) c64-storage-class)
        (else generic-storage-class)))

;; Chooses the smallest storage class capable of holding the elements
;; of both storage classes s1 and s2.
(define (storage-class-fit s1 s2)
  (if (eq? s1 s2)
      s1
      (let ((s1c (assq s1 storage-class-widths))
            (s2c (assq s2 storage-class-widths)))
        (if (and s1c s2c)
            (let-values
                (((s1 s2 s1w s2w)
                  (if (> (cdr s2c) (cdr s1c))
                      (values s2 s1 (cdr s2c) (cdr s1c))
                      (values s1 s2 (cdr s1c) (cdr s2c)))))
              (cond
               ((> s1w 300)
                (if (eq? s2 f64-storage-class)
                    c128-storage-class
                    s1))
               ((> s1w 200)
                (if (or (eq? s2 u64-storage-class) (eq? s2 s64-storage-class))
                    f64-storage-class
                    s1))
               ((> s1w 100)
                (if (>= s2w (- s1w 100))
                    (if (eq? s1 s64-storage-class)
                        generic-storage-class
                        s64-storage-class)
                    s1))
               (else s1)))
            generic-storage-class))))

;; Chooses a storage class capable of holding the elements of all of
;; the arrays (and numbers).  Computing with any device array is done
;; on the device, in double precision only if a device array is.
(define (widest-storage-class arrays)
  (let ((storages (map element-storage arrays)))
    (cond
     ((null? storages)
      generic-storage-class)
     ((any device-storage? storages)
      (if (memq cuda-f64-storage-class storages)
          cuda-f64-storage-class
          cuda-f32-storage-class))
     (else
      (let lp ((ls (cdr storages)) (storage (car storages)))
        (if (or (null? ls) (eq? storage generic-storage-class))
            storage
            (lp (cdr ls) (storage-class-fit storage (car ls)))))))))

(define (list-of-arrays->broadcast-dest arrays)
  (let ((domain (list-of-arrays->broadcast-domain arrays))
        (storage (widest-storage-class arrays)))
    (zeros domain storage)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; lazy arrays

;; A lazy array is a generalized array whose getter is tagged (with
;; SRFI 229) with a Lazy-Array-Info record of how it's computed.  To
;; code that doesn't know about the tag it's an ordinary array whose
;; getter computes each element on demand, but array-force and the
;; operations here can inspect the expression and compute it in a
;; single pass on the host, or a single kernel on the device.

(define-record-type Lazy-Array-Info
  (make-lazy-array-info op args domain storage slots ops result)
  lazy-array-info?
  (op lazy-array-info-op)
  (args lazy-array-info-args)
  (domain lazy-array-info-domain)
  ;; the storage class to compute into
  (storage lazy-array-info-storage)
  ;; the number of kernel operands and operations, counting repeats
  (slots lazy-array-info-slots)
  (ops lazy-array-info-ops)
  ;; the computed array, once forced
  (result lazy-array-info-result lazy-array-info-result-set!))

;; Larger expressions have their lazy arguments computed first, which
;; bounds the operands of a kernel, and the work repeated when a lazy
;; array is used more than once.
(define max-lazy-slots 16)
(define max-lazy-ops 32)

;; The Lazy-Array-Info of a, or #f if it's not a lazy array.
(define (lazy-array-info a)
  (and (array? a)
       (not (specialized-array? a))
       (let ((getter (array-getter a)))
         (and (procedure/tag? getter)
              (let ((tag (procedure-tag getter)))
                (and (lazy-array-info? tag) tag))))))

;;> Returns true iff \var{a} is a lazy array, from \scheme{array-lazy}
;;> or arithmetic on lazy arrays, which hasn't been computed yet.
(define (lazy-array? a)
  (and (lazy-array-info a) #t))

;; The storage class of the array x, or #f for a generalized array.
(define (array-storage x)
  (cond ((specialized-array? x) (array-storage-class x))
        ((lazy-array-info x) => lazy-array-info-storage)
        (else #f)))

;; The storage class for the elements of the array or number x.
(define (element-storage x)
  (if (array? x)
      (or (array-storage x) generic-storage-class)
      (scalar-storage-class x)))

(define (device-storage? storage)
  (and storage
       (or (eq? storage cuda-f32-storage-class)
           (eq? storage cuda-f64-storage-class))))

(define (lazy-arg-slots x)
  (cond ((lazy-array-info x) => lazy-array-info-slots) (else 1)))
(define (lazy-arg-ops x)
  (cond ((lazy-array-info x) => lazy-array-info-ops) (else 0)))

;; Returns a lazy array applying op to args, at least one of which is
;; an array, computed into storage, by default the widest of args.
;; This is done for every operation on lazy arrays, so counts the
;; slots and ops and checks the domains in a single pass.
(define (make-lazy-array op args . o)
  (let lp ((ls args) (slots 0) (ops 1) (domain #f) (same? #t))
    (if (pair? ls)
        (let ((x (car ls)))
          (cond
           ((not (array? x))
            (lp (cdr ls) (+ slots 1) ops domain same?))
           (else
            (let ((d (array-domain x)))
              (lp (cdr ls)
                  (+ slots (lazy-arg-slots x))
                  (+ ops (lazy-arg-ops x))
                  (or domain d)
                  (and same? (or (not domain) (eq? d domain)
                                 (equal? d domain))))))))
        (cond
         ((or (> slots max-lazy-slots) (> ops max-lazy-ops))
          (apply make-lazy-array op (map array-force args) o))
         ((or (eq? op values)
              (and same?
                   (every zero? (interval-lower-bounds->list domain))))
          (%make-lazy-array op args domain slots ops o))
         (else
          (let* ((domain (list-of-arrays->broadcast-domain
                          (filter array? args)))
                 (args (map (lambda (x)
                              (if (and (array? x)
                                       (not (equal? (array-domain x) domain)))
                                  (array-broadcast x domain)
                                  x))
                            args)))
            (%make-lazy-array op args domain
                              (fold + 0 (map lazy-arg-slots args))
                              (fold + 1 (map lazy-arg-ops args))
                              o)))))))

(define (%make-lazy-array op args domain slots ops o)
  (let ((info (make-lazy-array-info
               op args domain
               (if (and (pair? o) (car o))
                   (car o)
                   (widest-storage-class
                    (if (eq? op expt) (list (car args)) args)))
               slots ops #f)))
    (make-array domain (lazy-getter info))))

;; Combines args with the binary op from the left, or applies the
;; unary op (if any) to a single argument.
(define (lazy-fold op args)
  (cond
   ((pair? (cdr args))
    (fold (lambda (x acc) (make-lazy-array op (list acc x)))
          (car args)
          (cdr args)))
   ((or (eq? op -) (eq? op /))
    (make-lazy-array op args))
   (else
    (car args))))

;;> Returns a lazy view of \var{a}, so that arithmetic with it
;;> (\scheme{array+}, \scheme{array-exp} and the like) builds lazy
;;> arrays to be computed together by \scheme{array-force}, rather
;;> than computing each operation separately.  If \var{storage} is
;;> given the view is computed into it, otherwise into the storage
;;> class of \var{a}.  Returns \var{a} if it's a number, or already
;;> lazy and computed into \var{storage}.
(define (array-lazy a . o)
  (let ((storage (and (pair? o) (car o))))
    (cond
     ((not (array? a)) a)
     ((and (lazy-array? a)
           (or (not storage) (eq? storage (array-storage a))))
      a)
     (else
      (make-lazy-array values (list a) storage)))))

;; 1 for positive x, otherwise 0, the derivative of rectification.
(define (step x)
  (if (<= x 0.) 0. 1.))

;; The getter of a lazy array with the given info.  Numbers are
;; folded into the procedure, leaving one or two arrays to read.
(define (lazy-getter info)
  (let* ((args (lazy-array-info-args info))
         (f (lazy-array-info-op info))
         (dim (interval-dimension (lazy-array-info-domain info))))
    (define (unary f g)
      (case dim
        ((1) (lambda/tag info (i) (f (g i))))
        ((2) (lambda/tag info (i j) (f (g i j))))
        ((3) (lambda/tag info (i j k) (f (g i j k))))
        (else (lambda/tag info multi-index (f (apply g multi-index))))))
    (cond
     ((null? (cdr args))
      (unary f (array-getter (car args))))
     ((not (array? (car args)))
      (let ((x (car args)))
        (unary (lambda (y) (f x y)) (array-getter (cadr args)))))
     ((not (array? (cadr args)))
      (let ((y (cadr args)))
        (unary (if (and (eq? f expt) (eqv? y 2))
                   (lambda (x) (* x x))
                   (lambda (x) (f x y)))
               (array-getter (car args)))))
     (else
      (let ((g (array-getter (car args)))
            (h (array-getter (cadr args))))
        (case dim
          ((1) (lambda/tag info (i) (f (g i) (h i))))
          ((2) (lambda/tag info (i j) (f (g i j) (h i j))))
          ((3) (lambda/tag info (i j k) (f (g i j k) (h i j k))))
          (else
           (lambda/tag info multi-index
             (f (apply g multi-index) (apply h multi-index))))))))))

;; Rebuilds the lazy array a with leaf-proc applied to each array
;; it's computed from, e.g. to transpose or broadcast it, or applies
;; leaf-proc to a if it's not lazy.
(define (lazy-rebuild a leaf-proc)
  (let ((info (lazy-array-info a)))
    (cond
     ((not info) (if (array? a) (leaf-proc a) a))
     ((lazy-array-info-result info) => leaf-proc)
     (else
      (make-lazy-array (lazy-array-info-op info)
                       (map (lambda (x) (lazy-rebuild x leaf-proc))
                            (lazy-array-info-args info))
                       (lazy-array-info-storage info))))))

;; The arrays the lazy array a is computed from.
(define (lazy-leaves a)
  (let ((info (lazy-array-info a)))
    (cond
     ((not info) (if (array? a) (list a) '()))
     ((lazy-array-info-result info) => list)
     (else (append-map lazy-leaves (lazy-array-info-args info))))))

;; True iff the lazy array b reads the memory of the specialized
;; array a through some other view, so can't be computed while
;; storing into a.
(define (lazy-aliases? b a)
  (and (lazy-array? b)
       (specialized-array? a)
       (let ((body (array-body a)))
         (any (lambda (leaf)
                (and (not (eq? leaf a))
                     (specialized-array? leaf)
                     (eq? body (array-body leaf))))
              (lazy-leaves b)))))

;; Computes the lazy array b into new storage, even if it's just a
;; view of another array.
(define (lazy-force-copy b)
  (let ((info (lazy-array-info b)))
    (if (eq? values (lazy-array-info-op info))
        (let ((x (car (lazy-array-info-args info))))
          (if (device-storage? (lazy-array-info-storage info))
              (cuda-map "x0" (array-force x))
              (array-copy x (lazy-array-info-storage info))))
        (array-force b))))

;;> Returns the expression \var{a} is computed from if it's a lazy
;;> array, as a list of the procedure applied (e.g. \scheme{+}, or
;;> \scheme{values} for a lazy view) and its arguments, which are
;;> arrays, numbers or further expressions, otherwise returns \var{a}.
(define (lazy-array-expression a)
  (let ((info (lazy-array-info a)))
    (cond
     ((not info) a)
     ((lazy-array-info-result info))
     (else (cons (lazy-array-info-op info)
                 (map lazy-array-expression (lazy-array-info-args info)))))))

;; The C++ expression for op applied to the expressions xs for args.
(define (lazy-device-expr op xs args)
  (define (x) (car xs))
  (define (y) (cadr xs))
  (define (infix o) (string-append "(" (x) " " o " " (y) ")"))
  (define (call fn . ls)
    (string-append fn "(" (x) (if (pair? ls) (string-append ", " (y)) "") ")"))
  (cond
   ((eq? op values) (x))
   ((eq? op +) (infix "+"))
   ((eq? op -) (if (null? (cdr xs)) (string-append "(-" (x) ")") (infix "-")))
   ((eq? op *) (infix "*"))
   ((eq? op /)
    (if (null? (cdr xs)) (string-append "((T)1 / " (x) ")") (infix "/")))
   ((eq? op min) (call "fmin" #t))
   ((eq? op max) (call "fmax" #t))
   ((eq? op exp) (call "exp"))
   ((eq? op log) (call "log"))
   ((eq? op step) (string-append "(" (x) " > 0 ? (T)1 : (T)0)"))
   ((eq? op expt)
    (case (cadr args)
      ((1) (x))
      ((2) (string-append "(" (x) " * " (x) ")"))
      ((-1) (string-append "((T)1 / " (x) ")"))
      ((.5) (call "sqrt"))
      (else (call "pow" #t))))
   (else (error "unknown lazy op" op))))

;; The ops of lazy arrays, identified in shapes by their index here.
(define lazy-ops (vector values + - * / min max exp log step expt))

(define (lazy-op-code op)
  (let lp ((i 0))
    (cond ((= i (vector-length lazy-ops)) (error "unknown lazy op" op))
          ((eq? op (vector-ref lazy-ops i)) i)
          (else (lp (+ i 1))))))

(define expt-code (lazy-op-code expt))

;; The C++ expression for the shape of a lazy array from lazy-render:
;; the index i of operand xi, or a list of the code of an op and the
;; shapes of its arguments, with for expt the exponent itself (or #f
;; if not a number) between them, since it's specialized on.
(define (lazy-shape->expr shape)
  (cond
   ((and (not (pair? shape)) (negative? shape))
    (string-append "y" (number->string (- -1 shape))))
   ((not (pair? shape))
    (string-append "x" (number->string shape)))
   ((eqv? expt-code (car shape))
    (lazy-device-expr expt
                      (list (lazy-shape->expr (cadr shape))
                            (lazy-shape->expr (cadr (cddr shape))))
                      (list #f (car (cddr shape)))))
   (else
    (lazy-device-expr (vector-ref lazy-ops (car shape))
                      (map lazy-shape->expr (cdr shape))
                      (cdr shape)))))

;; The expressions are only built once for each shape, which is
;; the same on every pass through e.g. a training loop.
(define lazy-expr-cache (make-hash-table equal?))

(define (lazy-shape-expr shape)
  (or (hash-table-ref/default lazy-expr-cache shape #f)
      (let ((expr (lazy-shape->expr shape)))
        (hash-table-set! lazy-expr-cache shape expr)
        expr)))

;; Renders the arrays and numbers xs, lazy or not, as C++ expressions
;; over kernel operands x0 ..., returning the list of expressions and
;; the list of operands, which are the specialized arrays they read
;; (each once) and numbers.  Lazy arrays already computed use their
;; result, and other generalized arrays are copied to the host first.
(define (lazy-render xs)
  (call-with-values (lambda () (lazy-render-shapes xs '()))
    (lambda (shapes operands)
      (if (and (> (length operands) max-kernel-operands) (any lazy-array? xs))
          (lazy-render (map array-force xs))
          (values (map lazy-shape-expr shapes) operands)))))

;; Returns the shapes of xs and their operands as for lazy-render,
;; where the lazy arrays in outputs other than the one being rendered
;; are shapes -1, -2 ... by their position in outputs, referring to
;; the outputs y0, y1 ... of the same kernel.
(define (lazy-render-shapes xs outputs)
  (let ((slots '())
        (n 0))
    (define (slot! x)
      (cond
       ((and (array? x) (assq x slots)) => cdr)
       (else
        (let ((i n))
          (set! slots (cons (cons x i) slots))
          (set! n (+ n 1))
          i))))
    (define (output-index x)
      (let lp ((ls outputs) (i 0))
        (cond ((null? ls) #f)
              ((eq? x (car ls)) i)
              (else (lp (cdr ls) (+ i 1))))))
    (define (render x top)
      (let ((info (lazy-array-info x)))
        (cond
         ((and info (lazy-array-info-result info)) => slot!)
         ((and info (not (eq? x top)) (pair? outputs) (output-index x))
          => (lambda (i) (- -1 i)))
         (info
          (let ((op (lazy-array-info-op info))
                (args (lazy-array-info-args info)))
            (if (eq? op expt)
                (let ((base (render (car args) top)))
                  (list expt-code base
                        (and (number? (cadr args)) (cadr args))
                        (render (cadr args) top)))
                (cons (lazy-op-code op)
                      (map (lambda (y) (render y top)) args)))))
         ((and (array? x) (not (specialized-array? x)))
          (slot! (array-copy x (if (eq? (widest-storage-class xs)
                                        cuda-f64-storage-class)
                                   f64-storage-class
                                   f32-storage-class))))
         (else
          (slot! x)))))
    (let ((shapes (map (lambda (x) (render x x)) xs)))
      (values shapes (reverse (map car slots))))))

;; The output references in shape.
(define (shape-refs shape)
  (cond ((not (pair? shape))
         (if (negative? shape) (list (- -1 shape)) '()))
        ((eqv? expt-code (car shape))
         (append (shape-refs (cadr shape)) (shape-refs (cadr (cddr shape)))))
        (else
         (append-map shape-refs (cdr shape)))))

;; Shape with each output reference -1-i replaced by -1-(pos i).
(define (shape-renumber shape pos)
  (cond ((not (pair? shape))
         (if (negative? shape) (- -1 (vector-ref pos (- -1 shape))) shape))
        ((eqv? expt-code (car shape))
         (list expt-code
               (shape-renumber (cadr shape) pos)
               (car (cddr shape))
               (shape-renumber (cadr (cddr shape)) pos)))
        (else
         (cons (car shape)
               (map (lambda (x) (shape-renumber x pos)) (cdr shape))))))

;; The most outputs of a kernel computing a group of lazy arrays.
(define max-group-outputs 8)

;; A group of lazy device arrays rendered for a segmented kernel: the
;; arrays in the order computed, their domain and storage classes,
;; their expressions, which can refer to earlier outputs, and the
;; operands.  Groups with equal keys share a kernel.
(define-record-type Lazy-Group
  (make-lazy-group key arrays domain storages exprs operands)
  lazy-group?
  (key lazy-group-key)
  (arrays lazy-group-arrays)
  (domain lazy-group-domain)
  (storages lazy-group-storages)
  (exprs lazy-group-exprs)
  (operands lazy-group-operands))

;; Renders the lazy device arrays xs to be computed by a segmented
;; kernel, or returns #f if they can't be.
(define (lazy-render-group xs)
  (let* ((domain (array-domain (car xs)))
         (widths (interval-widths domain)))
    (and (<= (length xs) max-group-outputs)
         (every (lambda (x)
                  (and (device-storage? (array-storage x))
                       (equal? widths (interval-widths (array-domain x)))))
                xs)
         (call-with-values (lambda () (lazy-render-shapes xs xs))
           (lambda (shapes operands)
             (and (<= (length operands) max-kernel-operands)
                  (every (lambda (x)
                           (or (number? x)
                               (and (cuda-segment-array? x)
                                    (equal? widths
                                            (interval-widths (array-domain x))))))
                         operands)
                  (let* ((plan (lazy-group-plan shapes))
                         (order (car plan))
                         (exprs (cdr plan)))
                    (let ((arrays (map (lambda (i) (list-ref xs i)) order)))
                      (make-lazy-group
                       (list exprs
                             (map (lambda (x) (storage-tag (array-storage x)))
                                  arrays)
                             (map (lambda (x)
                                    (if (number? x)
                                        x
                                        (storage-tag (array-storage-class x))))
                                  operands))
                       arrays
                       domain
                       (map array-storage arrays)
                       exprs
                       operands)))))))))

(define (storage-tag storage)
  (if (eq? storage cuda-f64-storage-class) 'f64 'f32))

;; The order to compute the shapes of a group in, and their
;; expressions in that order, which are the same for every pass
;; through e.g. a training loop, so are cached.
(define lazy-group-plans (make-hash-table equal?))

(define (lazy-group-plan shapes)
  (or (hash-table-ref/default lazy-group-plans shapes #f)
      (let* ((order (shapes-order shapes))
             (pos (make-vector (length shapes) 0)))
        (for-each (lambda (i k) (vector-set! pos i k))
                  order (iota (length order)))
        (let ((plan (cons order
                          (map (lambda (i)
                                 (lazy-shape->expr
                                  (shape-renumber (list-ref shapes i) pos)))
                               order))))
          (hash-table-set! lazy-group-plans shapes plan)
          plan))))

;; The indices of shapes ordered so that each comes after those it
;; refers to.
(define (shapes-order shapes)
  (let ((refs (list->vector (map shape-refs shapes)))
        (done (make-vector (length shapes) #f)))
    (let visit ((ls (iota (length shapes))) (res '()))
      (cond
       ((null? ls) (reverse res))
       ((vector-ref done (car ls)) (visit (cdr ls) res))
       (else
        (let ((i (car ls)))
          (vector-set! done i #t)
          (visit (cdr ls)
                 (cons i (visit-refs (vector-ref refs i) refs done res)))))))))

(define (visit-refs ls refs done res)
  (cond
   ((null? ls) res)
   ((vector-ref done (car ls)) (visit-refs (cdr ls) refs done res))
   (else
    (let ((i (car ls)))
      (vector-set! done i #t)
      (visit-refs (cdr ls) refs done
                  (cons i (visit-refs (vector-ref refs i) refs done res)))))))

;;> Forces the arrays in each of the lists \var{groups} as by
;;> \scheme{array-force}, returning lists of the results.  The arrays
;;> in a group are computed together, so a lazy array in a group
;;> which others in it are computed from is only computed once.  On
;;> the device each group is computed by a single kernel, shared by
;;> all the groups computing the same expressions over arrays of the
;;> same shapes, such as the updates of each weight of a model.
(define (array-force-groups groups)
  (let lp ((ls groups) (batches '()))
    (if (pair? ls)
        (let ((pending (delete-duplicates
                        (filter lazy-array? (car ls))
                        eq?)))
          (cond
           ((null? pending)
            (lp (cdr ls) batches))
           ((and (device-storage? (array-storage (car pending)))
                 (lazy-render-group pending))
            => (lambda (g)
                 (lp (cdr ls)
                     (cond
                      ((assoc (lazy-group-key g) batches)
                       => (lambda (b) (set-cdr! b (cons g (cdr b))) batches))
                      (else (cons (list (lazy-group-key g) g) batches))))))
           (else
            (lazy-force-in-order pending)
            (lp (cdr ls) batches))))
        (begin
          (for-each
           (lambda (b)
             (let* ((gs (reverse (cdr b)))
                    (g (car gs)))
               (for-each
                (lambda (g outs)
                  (for-each (lambda (x res)
                              (lazy-array-info-result-set! (lazy-array-info x) res))
                            (lazy-group-arrays g)
                            outs))
                gs
                (cuda-map-segments (lazy-group-exprs g)
                                   (lazy-group-storages g)
                                   (map (lambda (g)
                                          (cons (lazy-group-domain g)
                                                (lazy-group-operands g)))
                                        gs)))))
           batches)
          (map (lambda (g) (map array-force g)) groups)))))

;; Forces the lazy arrays xs one at a time, those with fewer
;; operations first, using the results of those already forced.
(define (lazy-force-in-order xs)
  (if (null? (cdr xs))
      (array-force (car xs))
      (let lp ((xs xs))
        (when (pair? xs)
          (let ((x (fold (lambda (x best)
                           (if (< (lazy-arg-ops x) (lazy-arg-ops best)) x best))
                         (car xs)
                         (cdr xs))))
            (lazy-array-info-result-set!
             (lazy-array-info x)
             (array-force (lazy-rebuild x (lambda (a) a))))
            (lp (remove (lambda (y) (eq? x y)) xs)))))))

;; The most operands a kernel takes.
(define max-kernel-operands 16)

;;> Returns \var{a} computed into a specialized array if it's lazy,
;;> in the widest storage class of the arrays it's computed from (on
;;> the device if any of them are), otherwise returns \var{a}.  The
;;> result is remembered, so forcing it again doesn't recompute it.
(define (array-force a)
  (let ((info (lazy-array-info a)))
    (cond
     ((not info) a)
     ((lazy-array-info-result info))
     (else
      (let ((res (lazy-compute a info)))
        (lazy-array-info-result-set! info res)
        res)))))

(define (lazy-compute a info)
  (cond
   ((let ((x (car (lazy-array-info-args info))))
      (and (eq? values (lazy-array-info-op info))
           (specialized-array? x)
           (eq? (array-storage-class x) (lazy-array-info-storage info))
           x)))
   ((device-storage? (lazy-array-info-storage info))
    (call-with-values (lambda () (lazy-render (list a)))
      (lambda (exprs args)
        (let ((res (apply cuda-map (car exprs) args))
              (storage (lazy-array-info-storage info)))
          (if (eq? storage (array-storage-class res))
              res
              (cuda-map! "x0" (make-specialized-array (array-domain res) storage)
                         res))))))
   (else
    (array-copy a (lazy-array-info-storage info)))))

;; Reduces the device (or lazy device) arrays and numbers xs with the
;; C++ expression (make-expr x ...) of their expressions.
(define (device-reduce kind make-expr . xs)
  (call-with-values (lambda () (lazy-render xs))
    (lambda (exprs args)
      (apply cuda-reduce kind (apply make-expr exprs) args))))

(define (device-reduce-axis kind axis a)
  (call-with-values (lambda () (lazy-render (list a)))
    (lambda (exprs args)
      (apply cuda-reduce-axis kind (car exprs) axis args))))

;; On the device, apply a C++ expression of x0 ... combining the
;; arguments with the infix op, n-ary (unary for a single argument),
;; at most 8 at a time.
(define (device-infix op unary args)
  (define (expr n)
    (let lp ((i 1) (res "x0"))
      (if (= i n)
          res
          (lp (+ i 1)
              (string-append res " " op " x" (number->string i))))))
  (cond
   ((null? (cdr args)) (cuda-map unary (car args)))
   ((<= (length args) 8) (apply cuda-map (expr (length args)) args))
   (else (device-infix op unary
                       (cons (apply cuda-map (expr 8) (take args 8))
                             (drop args 8))))))

;; As device-infix for a binary function such as fmax.
(define (device-fold fn args)
  (let lp ((x (car args)) (ls (cdr args)))
    (if (null? ls)
        (if (eq? x (car args)) (cuda-map "x0" x) x)
        (lp (cuda-map (string-append fn "(x0, x1)") x (car ls)) (cdr ls)))))

;; First generate a zero array capable of holding the result, add in
;; the first array then apply the op on the remaining arrays.  With
;; only scalars there's no array to take a storage class from, so use
;; plain Scheme arithmetic: building the result in an array with
;; scalar-storage-class would round inexact reals to f32 and overflow
;; on large exact integers.

(define (array+ . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold + arrays))
   ((any cuda-array? arrays) (device-infix "+" "x0" arrays))
   ((any array? arrays)
      (let ((dest (list-of-arrays->broadcast-dest arrays)))
        (for-each (lambda (array) (array+! dest array)) arrays)
        dest))
   (else (apply + arrays))))
(define (array- . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold - arrays))
   ((any cuda-array? arrays) (device-infix "-" "-x0" arrays))
   ((any array? arrays)
      (let ((dest (list-of-arrays->broadcast-dest arrays)))
        (cond
         ((and (pair? arrays) (null? (cdr arrays)))
          (array-! dest (car arrays)))
         (else
          (array+! dest (car arrays))
          (for-each (lambda (array) (array-! dest array)) (cdr arrays))))
        dest))
   (else (apply - arrays))))
(define (array* . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold * arrays))
   ((any cuda-array? arrays) (device-infix "*" "x0" arrays))
   ((any array? arrays)
      (let ((dest (list-of-arrays->broadcast-dest arrays)))
        (array+! dest (car arrays))
        (for-each (lambda (array) (array*! dest array)) (cdr arrays))
        dest))
   (else (apply * arrays))))
(define (array/ . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold / arrays))
   ((any cuda-array? arrays) (device-infix "/" "(T)1 / x0" arrays))
   ((any array? arrays)
      (let ((dest (list-of-arrays->broadcast-dest arrays)))
        (cond
         ((and (pair? arrays) (null? (cdr arrays)))
          (array+! dest 1.0)
          (array/! dest (car arrays)))
         (else
          (array+! dest (car arrays))
          (for-each (lambda (array) (array/! dest array)) (cdr arrays))))
        dest))
   ;; the reciprocal is inexact, as for arrays
   ((and (pair? arrays) (null? (cdr arrays)))
    (/ 1.0 (car arrays)))
   (else (apply / arrays))))

(define (array-min . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold min arrays))
   ((any cuda-array? arrays) (device-fold "fmin" arrays))
   ((any array? arrays)
    (let ((dest (list-of-arrays->broadcast-dest arrays)))
      (array+! dest (car arrays))
      (for-each (lambda (array) (array-min! dest array)) (cdr arrays))
      dest))
   (else (apply min arrays))))
(define (array-max . arrays)
  (cond
   ((any lazy-array? arrays) (lazy-fold max arrays))
   ((any cuda-array? arrays) (device-fold "fmax" arrays))
   ((any array? arrays)
    (let ((dest (list-of-arrays->broadcast-dest arrays)))
      (array+! dest (car arrays))
      (for-each (lambda (array) (array-max! dest array)) (cdr arrays))
      dest))
   (else (apply max arrays))))

(define (array-rectify array)
  (array-max 0 array))

;;> Returns 1 for each positive element of \var{array} and 0 for the
;;> rest, the derivative of \scheme{array-rectify}.
(define (array-step array)
  (cond
   ((lazy-array? array) (make-lazy-array step (list array)))
   ((cuda-array? array) (cuda-map "x0 > 0 ? (T)1 : (T)0" array))
   ((array? array) (array-map step array))
   (else (step array))))

;; General mapping.

(define (general-array-dot a b)
  (assert (and (array? a) (array? b)))
  (assert (= (array-dimension a) (array-dimension b)))
  (let ((sum 0))
    (array-for-each (lambda (x y) (set! sum (+ sum (* x y)))) a b)
    sum))

(define (array-map-elements! proc a)
  (if (array? a)
      (let ((a-getter (array-getter a))
            (a-setter (array-setter a)))
        (interval-for-each
         (case (array-dimension a)
           ((1)
            (lambda (i) (a-setter (proc (a-getter i)) i)))
           ((2)
            (lambda (i j) (a-setter (proc (a-getter i j)) i j)))
           (else
            (lambda multi-index
              (apply a-setter
                     (proc (apply a-getter multi-index))
                     multi-index))))
         (array-domain a))
        a)
      (proc a)))

(define (array-map-elements proc a)
  (if (array? a) (array-map proc a) (proc a)))

(define (array-exp a)
  (cond ((lazy-array? a) (make-lazy-array exp (list a)))
        ((cuda-array? a) (cuda-map "exp(x0)" a))
        (else (array-map-elements exp a))))
(define (array-exp! a)
  (if (cuda-array? a) (cuda-map! "exp(x0)" a a) (array-map-elements! exp a)))
(define (array-log a)
  (cond ((lazy-array? a) (make-lazy-array log (list a)))
        ((cuda-array? a) (cuda-map "log(x0)" a))
        (else (array-map-elements log a))))
(define (array-log! a)
  (if (cuda-array? a) (cuda-map! "log(x0)" a a) (array-map-elements! log a)))

;; The device expression for raising x0 to the power x1.
(define (device-expt-expr x)
  (cond ((eqv? x 1) "x0")
        ((eqv? x 2) "x0 * x0")
        ((eqv? x -1) "(T)1 / x0")
        ((eqv? x .5) "sqrt(x0)")
        (else "pow(x0, x1)")))

(define (array-expt a x)
  (cond ((lazy-array? a) (make-lazy-array expt (list a x)))
        ((cuda-array? a) (cuda-map (device-expt-expr x) a x))
        (else (array-map-elements (lambda (y) (expt y x)) a))))
(define (array-expt! a x)
  (if (cuda-array? a)
      (cuda-map! (device-expt-expr x) a a x)
      (array-map-elements! (lambda (y) (expt y x)) a)))
(define (array-square a)
  (array-expt a 2))
(define (array-square! a)
  (array-expt! a 2))
(define (array-sqrt a)
  (array-expt a .5))
(define (array-sqrt! a)
  (array-expt! a .5))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; norms

;;> Returns the sum of all elements in array \var{a}.  Not a norm
;;> because it can yield negative results.
(define (array-sum a)
  (cond ((device-array? a) (device-reduce 'sum (lambda (x) x) a))
        ((array? a) (array-fold-left + 0 a))
        (else a)))

;;> Returns the sum of the absolute values of all elements in array
;;> \var{a}.  Aka the L1-norm, taxicab norm, or Manhattan norm.
(define (array-1norm a)
  (cond ((device-array? a)
         (device-reduce 'sum (lambda (x) (string-append "fabs(" x ")")) a))
        ((array? a) (array-fold-left (lambda (acc x) (+ (abs x) acc)) 0 a))
        (else a)))

;;> Returns the sum of the square of all elements in array \var{a}.
;;> Aka the L2-norm, Euclidean norm, Frobenius norm or square norm.
(define (array-2norm a)
  (sqrt (if (array? a) (array-dot a a) (square a))))

;;> Returns the sum of the absolute value of all elements in array
;;> \var{a} raised to the \var{p} power.  Aka the p-norm, this is the
;;> generalized form of the above.
(define (array-norm a p)
  (expt (cond
         ((device-array? a)
          (device-reduce 'sum
                         (lambda (x p) (string-append "pow(fabs(" x "), " p ")"))
                         a p))
         ((array? a)
          (array-fold-left (lambda (acc x) (+ (expt (abs x) p) acc)) 0 a))
         (else (expt (abs a) p)))
        (/ p)))

;;> Returns the maximum absolute value of all elements in array
;;> \var{a}.  Aka the max norm or infinity norm.
(define (array-inf-norm a)
  (cond ((device-array? a)
         (device-reduce 'max (lambda (x) (string-append "fabs(" x ")")) a))
        ((array? a) (array-fold-left (lambda (acc x) (max (abs x) acc)) 0 a))
        (else a)))

(define (array-dot a b)
  (if (or (device-array? a) (device-array? b))
      (device-reduce 'sum (lambda (x y) (string-append x " * " y)) a b)
      (host-array-dot a b)))

(define array-max-norm array-inf-norm)

;;> Returns the average (Euclidean mean) of all elements in the array.
(define (array-mean a)
  (if (array? a) (/ (array-sum a) (interval-volume (array-domain a))) a))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities

;;> Returns an array of the rows of a as 1-dimensional arrays.
(define (array-rows a)
  (array-curry a (- (array-dimension a) 1)))

;;> Returns an array of the columns of a as 1-dimensional arrays.
(define (array-columns a)
  (array-rows (array-transpose a)))

;;> Selects a subset of the \var{axis} of \var{a} by index, which
;;> should be a vector of integers in the range 0 to
;;> \scheme{(interval-width (array-domain \var{a}) \var{axis})},
;;> exclusive.  The \var{axis} is resized to the length of
;;> \var{indexes}, and its indexes map to the elements of
;;> \var{indexes} in order (which may repeat).
(define (array-select a axis indexes)
  (let* ((a-getter (array-getter a))
         (lbs (interval-lower-bounds->vector (array-domain a)))
         (ubs (interval-upper-bounds->vector (array-domain a)))
         (domain (make-interval
                  (vector-append (vector 0) (vector-copy lbs 1))
                  (vector-append (vector (vector-length indexes))
                                 (vector-copy ubs 1)))))
    (make-array
     domain
     (case (array-dimension a)
       ((1)
        (lambda (i) (a-getter (vector-ref indexes i))))
       ((2)
        (if (= axis 0)
            (lambda (i j) (a-getter (vector-ref indexes i) j))
            (lambda (i j) (a-getter i (vector-ref indexes j)))))
       ((3)
        (case axis
          ((0) (lambda (i j k) (a-getter (vector-ref indexes i) j k)))
          ((1) (lambda (i j k) (a-getter i (vector-ref indexes j) k)))
          ((2) (lambda (i j k) (a-getter i j (vector-ref indexes k))))
          (else (error "axis out of range" domain axis))))
       (else
        (lambda multi-index
          (let ((selected-index
                 (vector-ref indexes (list-ref multi-index axis))))
            (apply a-getter (list-set multi-index axis selected-index)))))))))

;;> Convenience variant of array-select to immediately copy the result
;;> into a specialized array with the same storage class as \var{a}.
(define (array-select/copy a axis indexes . o)
  (let ((storage (if (pair? o)
                     (car o)
                     (or (and (specialized-array? a) (array-storage-class a))
                         generic-storage-class))))
    (array-copy (array-select a axis indexes) storage)))

;;> Returns an array of just the selected column indexes of \var{a} per row.
;;> Equivalent to pytorch: a[torch.arange(num), indexes]
(define (array-select-columns a indexes . o)
  (let ((storage (if (pair? o)
                     (car o)
                     (or (and (specialized-array? a) (array-storage-class a))
                         generic-storage-class))))
    (list*->array
     1
     (map (lambda (i j) (array-ref a i j))
          (iota (length indexes))
          indexes)
     storage)))

;;> The inverse of array-select-columns.  Selects only the given
;;> columns indexes per row, setting all other columns to 0.
(define (array-unselect-columns a indexes . o)
  (let* ((n (interval-width (array-domain a) 0))
         (storage (if (pair? o)
                      (car o)
                      (or (and (specialized-array? a) (array-storage-class a))
                          generic-storage-class)))
         (res (zeros (make-interval (vector n n)) storage)))
    (for-each
     (lambda (i j)
       (array-set! res (array-ref a j) j i))
     (iota n)
     indexes)
    res))

;;> Returns a 1-dimensional array of the diagonal elements of a.
(define (array-diag a)
  (let ((get-a (array-getter a)))
    (make-array (make-interval (vector (interval-width (array-domain a) 0)))
                (lambda (i) (get-a i i)))))

;;> Returns an array of the sum of each element of an axis of a,
;;> defaulting to the last.
(define (array-sum-axis a . o)
  (let* ((axis (if (pair? o) (car o) (- (array-dimension a) 1)))
         (width (interval-width (array-domain a) axis))
         (storage (element-storage a)))
    (cond
     ((< (array-dimension a) 2)
      (array-sum a))
     ((device-array? a)
      (device-reduce-axis 'sum axis a))
     ((> (array-dimension a) 2)
      (error "array-sum-axis not yet supported on higher dimensions" a))
     ((= axis 1)
      ;; (m, n) x (n, 1) => (m, 1)
      (array-mul a (ones (make-interval (vector width 1)) storage)))
     (else
      ;; (1, m) x (m, n) => (1, n)
      (array-mul (ones (make-interval (vector 1 width)) storage) a)))))

;;> Returns an array of the maximum of each element of an axis of
;;> \var{a}, defaulting to the last, with that axis of width 1.
(define (array-max-axis a . o)
  (let* ((axis (if (pair? o) (car o) (- (array-dimension a) 1)))
         (domain (array-domain a))
         (lo (interval-lower-bound domain axis))
         (width (interval-width domain axis))
         (getter (array-getter a))
         (widths (interval-widths domain))
         (res-domain
          (make-interval
           (vector-map (lambda (w i) (if (= i axis) 1 w))
                       widths
                       (list->vector (iota (vector-length widths))))))
         (los (interval-lower-bounds->list domain))
         (storage (element-storage a)))
    (assert (positive? width))
    (cond
     ((device-array? a)
      (device-reduce-axis 'max axis a))
     ((and (= 2 (array-dimension a)) (= axis 1))
      (let ((lo0 (interval-lower-bound domain 0)))
        (array-copy
         (make-array res-domain
                     (lambda (i j)
                       (let lp ((k 1) (res (getter (+ lo0 i) lo)))
                         (if (>= k width)
                             res
                             (lp (+ k 1) (max res (getter (+ lo0 i) (+ lo k))))))))
         storage)))
     (else
      (array-copy
       (make-array res-domain
                   (lambda multi-index
                     (let ((index (map + multi-index los)))
                       (let lp ((k 0) (res #f))
                         (if (>= k width)
                             res
                             (let ((x (apply getter
                                             (list-set index axis (+ lo k)))))
                               (lp (+ k 1) (if res (max res x) x))))))))
       storage)))))

;;> Sums the axis and squeezes out the resulting sum axis.
(define (array-sum-axis/squeeze a . o)
  (let ((axis (if (pair? o) (car o) (- (array-dimension a) 1))))
    (array-squeeze (array-sum-axis a axis) axis)))

;;> Returns an array of the sum of each row of a.
(define array-sum-rows array-sum-axis)

;;> Divide elements of each row by their sum.
;;> Equivalent to the pytorch: a / a.sum(dim=1, keepdim=True)
(define (array-normalize-rows a)
  (let ((rows (array-rows a)))
    (array-stack
     0
     (array->list
      (array-map (lambda (row) (array/ row (array-sum row)))
                 rows)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; convolutions

;;> Returns the convolution of array \var{a} using the given
;;> \var{kernel}.
(define (array-convolve a kernel)
  (assert (and (array? a) (array? kernel)))
  (let* ((kernel (array-to-origin kernel))
         (kernel-domain (array-domain kernel))
         (kernel-widths (interval-upper-bounds->vector kernel-domain))
         (domain (array-domain a))
         (res-domain
          (make-interval (interval-lower-bounds->vector domain)
                         (vector-map -
                                     (interval-upper-bounds->vector domain)
                                     kernel-widths
                                     (make-vector (vector-length kernel-widths)
                                                  -1))))
         (res (make-specialized-array res-domain
                                      (or (array-storage-class a)
                                          generic-storage-class)))
         (setter (array-setter res)))
    ;; TODO: flatten this into a single array-mul:
    ;; 1. pre-expand the windows of a into columns
    ;; 2. multiply the kernel (flattened to 1d) * the columns
    ;; 3. reshape the result
    (interval-for-each
     (case (array-dimension a)
       ((1)
        ;; by convention the kernels in 1D convolutions are reversed
        (let ((kernel (array-reverse kernel))
              (kernel-elts (array-height kernel)))
          (lambda (i)
            (let ((end-elt (+ i kernel-elts)))
              (let ((window
                     (array-to-origin
                      (array-extract a (make-interval
                                        (vector i)
                                        (vector end-elt))))))
                (setter (array-dot kernel window) i))))))
       ((2)
        (let ((kernel-rows (array-height kernel))
              (kernel-cols (array-width kernel)))
          (lambda (i j)
            (let ((end-row (+ i kernel-rows))
                  (end-col (+ j kernel-cols)))
              (let ((window
                     (array-to-origin
                      (array-extract a (make-interval
                                        (vector i j)
                                        (vector end-row end-col))))))
                (setter (array-dot kernel window) i j))))))
       (else
        (let ((kernel-offs
               (interval-upper-bounds->vector (array-domain kernel))))
          (lambda multi-index
            (let* ((lower (list->vector multi-index))
                   (upper (vector-map + lower kernel-offs)))
              (let ((window
                     (array-to-origin
                      (array-extract a (make-interval lower upper)))))
                (apply setter (array-dot kernel window) multi-index)))))))
     res-domain)
    res))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; utilities

(define array-type-tag
  (let ((storage-tags
         `((,u1-storage-class . "u1")
           (,u8-storage-class . "u8")
           (,u16-storage-class . "u16")
           (,u32-storage-class . "u32")
           (,u64-storage-class . "u64")
           (,s8-storage-class . "s8")
           (,s16-storage-class . "s16")
           (,s32-storage-class . "s32")
           (,s64-storage-class . "s64")
           (,f32-storage-class . "f32")
           (,f64-storage-class . "f64")
           (,c64-storage-class . "c64")
           (,c128-storage-class . "c128"))))
    (lambda (a)
      (cond ((and (specialized-array? a)
                  (assq (array-storage-class a) storage-tags))
             => cdr)
            (else "a")))))

;;> SRFI 163 syntax.
(define (write-array x . o)
  (let* ((dst (if (pair? o) (car o) (current-output-port)))
         (out (if dst
                  (if (eq? dst #t) (current-output-port) dst)
                  (open-output-string))))
    (let lp ((x x))
      (cond
       ((lazy-array? x)
        (lp (array-force x)))
       ((cuda-array? x)
        (lp (cuda->array x)))
       ((array? x)
        (write-string "#" out)
        (write (array-dimension x) out)
        (write-string (array-type-tag x) out)
        ;; TODO: Print bounds if non-zero lowers.
        (if (zero? (array-dimension x))
            (write-string " " out))
        (lp (array->list* x)))
       ((list? x)
        (write-string "(" out)
        (pair-for-each
         (lambda (xp)
           (unless (eq? xp x)
             (write-string " " out))
           (lp (car xp)))
         x)
        (write-string ")" out))
       ((vector? x)
        (write-string "#(" out)
        (vector-for-each (lambda (xi) (lp xi) (write-string " " out)) x)
        (write-string ")" out))
       (else (write x out))))
    (if (not dst) (get-output-string out))))

;;> Nicely formatted printing for arrays of any rank.  Ranks
;;> higher than 2 are represented as successive 2D drawings.
;;>
;;> Can generate box drawings with left:, right:, etc. keywords
;;> specifying the strings to use.  For example, Jacal-style
;;> matrix output can be done with:
;;>
;;>  (pretty-print-array a #t 'left: "[" 'right: "]")
;;>
;;> and a tic-tac-toe board can be printed with
;;>
;;>  (pretty-print-array a #t 'line-char: "|"
;;>     'top: "-" 'middle-col: "|" 'center-row: "-")

(define (pretty-print-array a . opt)
  (assert (and (array? a) (>= (array-dimension a) 2)))
  (let* ((p1 (if (pair? opt) (car opt) (current-output-port)))
         (p (cond ((port? p1) p1)
                  (p1 (current-output-port))
                  (else (open-output-string))))
         (rank (array-dimension a))
         (domain (array-domain a))
         (ncols (- (interval-upper-bound domain (- rank 1))
                   (interval-lower-bound domain (- rank 1)))))
    (let-keywords* (if (pair? opt) (cdr opt) '())
        ((fill? #t)
         (line-char #f)
         (left line-char)
         (right left)
         (middle-col #\space)
         (top line-char)
         (bottom top)
         (center-row #f)
         (pad-char #\space))
      (define (replicate x width)
        (if (char? x)
            (make-string width x)
            (let ((len (string-length x)))
              (if (eq? len 1)
                  (make-string width (string-ref x 0))
                  (let ((quot (quotient width len))
                        (rem (remainder width len)))
                    (string-append
                     (apply string-append (map (lambda (n) x) (iota quot)))
                     (substring x 0 rem)))))))
      (define (x->string x)
        (cond
         ((string? x) x)
         ((char? x) (string x))
         (else
          (let ((out (open-output-string)))
            (write x out)
            (get-output-string out)))))
      (define (pad x width)
        (let* ((res (x->string x))
               (len (string-length res)))
          (if (< len width)
              (string-append (make-string (- width len) pad-char) res )
              res)))
      (define (print-width x)
        (cond ((char? x) 1)
              ((string? x) (string-length x))
              (else (string-length (x->string x)))))
      (let ((fixed-width (+ (if left (print-width left) 0)
                            (if right (print-width right) 0)
                            (if middle-col
                                (* (- ncols 1) (print-width middle-col))
                                0))))
        (define (column-widths a)
          (let* ((domain (array-domain a))
                 (res (make-vector (- (interval-upper-bound domain 1)
                                      (interval-lower-bound domain 1))
                                   0)))
            (interval-for-each
             (lambda (row col)
               (vector-set! res col
                            (max (vector-ref res col)
                                 (print-width (array-ref a row col)))))
             domain)
            (vector->list res)))
        (define (print2d a)
          (let* ((domain (array-domain a))
                 (row-start (interval-lower-bound domain 0))
                 (row-end (interval-upper-bound domain 0))
                 (col-start (interval-lower-bound domain 1))
                 (col-end (interval-upper-bound domain 1))
                 (widths (if fill? (column-widths a) '()))
                 (total-width (apply + fixed-width widths)))
            (when top
              (display (if fill? (replicate top total-width) top) p)
              (newline p))
            (let loop1 ((row row-start))
              (when (< row row-end)
                (when left (display left p))
                (let loop2 ((col col-start)
                            (w widths))
                  (when (< col col-end)
                    (display (if (pair? w)
                                 (pad (array-ref a row col) (car w))
                                 (array-ref a row col))
                             p)
                    (when (and middle-col (< (+ col 1) col-end))
                      (display middle-col p))
                    (loop2 (+ col 1) (if (pair? w) (cdr w) w))))
                (when right (display right p))
                (newline p)
                (when (and center-row (< (+ row 1) row-end))
                  (display (if fill? (replicate bottom total-width) bottom))
                  (newline p))
                (loop1 (+ row 1))))
            (when bottom
              (display (if fill? (replicate bottom total-width) bottom) p)
              (newline p))))
        (case rank
          ((0)
           (error "empty array"))
          ((1)
           (if left (display left p))
           (interval-for-each
            (lambda (col)
              (display (x->string (array-ref a col)) p)
              (when (and middle-col
                         (< (+ col 1) (interval-upper-bound domain 0)))
                (display middle-col p)))
            domain))
          ((2)
           (print2d a))
          (else
           (array-for-each
            (lambda (sub) (print2d sub) (newline p))
            (array-curry a (- rank 1)))))
        (if (not p1) (get-output-string p))))))
