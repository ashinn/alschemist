
(define-library (chibi ai examples reverse)
  (import (scheme base)
          (scheme list)
          (scheme write)
          (srfi 27)
          (srfi 231)
          (chibi ai nn)
          (chibi math autodiff)
          (chibi math cuda)
          (chibi math debug)
          (chibi math linalg))
  (export reverse-network reverse-train-xs reverse-train-ys
          reverse-test-xs reverse-test-ys reverse-init-weights
          sequences->xs sequences->ys)
  (include "reverse.scm"))
