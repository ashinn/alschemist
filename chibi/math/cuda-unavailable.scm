;; Stand-ins for the cuda.stub bindings when cuda.so hasn't been
;; built, e.g. without the CUDA toolkit, so that there are no devices.

(define (%cuda-device-count) 0)
(define (%cuda-device-name device) #f)
(define (%cuda-status-string status) "CUDA support not built")
(define (cuda-release!) #f)
(define (cuda-buffer? x) #f)
(define (cuda-kernel? x) #f)
(define (cuda-memory-used) 0)
(define (cuda-memory-cached) 0)
(define (%cuda-last-status) 0)
(define (%cuda-log) "")

(define-syntax define-unavailable
  (syntax-rules ()
    ((define-unavailable name ...)
     (begin
       (define (name . args)
         (error "CUDA support not built: cuda.so is missing" 'name))
       ...))))

(define-unavailable
  %cuda-sgemm %cuda-dgemm %cuda-buffer-alloc %cuda-buffer-free!
  cuda-buffer-freed? cuda-buffer-bytes %cuda-buffer-ref %cuda-buffer-set!
  %cuda-buffer-zero! %cuda-upload-f32 %cuda-download-f32
  %cuda-upload-f64 %cuda-download-f64 %cuda-buffer-copy!
  %cuda-synchronize %cuda-compile %cuda-launch %cuda-launch-segments
  %cuda-buffer-address
  %cuda-device-sgemm %cuda-device-dgemm)
