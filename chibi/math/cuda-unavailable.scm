;; Stand-ins for the cuda.stub bindings when cuda.so hasn't been
;; built, e.g. without the CUDA toolkit, so that there are no devices.

(define (%cuda-device-count) 0)
(define (%cuda-device-name device) #f)
(define (%cuda-status-string status) "CUDA support not built")
(define (cuda-release!) #f)
(define (%cuda-sgemm . args)
  (error "CUDA support not built: cuda.so is missing"))
(define (%cuda-dgemm . args)
  (error "CUDA support not built: cuda.so is missing"))
