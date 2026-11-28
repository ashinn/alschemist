
(define-library (chibi ai nn)
  (import (scheme base) (scheme inexact) (scheme write) (chibi ast)
          (scheme list)
          (srfi 27)
          (srfi 231)
          (chibi math autodiff)
          (chibi math linalg)
          (chibi math stats)
          (chibi math debug))
  (export linear relu block block? block-fn block-ls block-name grid-search
          accuracy class= array-index-of-max init-weights
          block-compose stack-blocks dense-block dense-block/linear model linear relu
          gradient-descent rms-gradient-descent adam-gradient-descent
          naked-gradient-descent velocity-gradient-descent
          l2-loss sampling-loss smooth
          learning-rate max-learning-iterations learning-batch-size
          loss-epsilon velocity-retained gradient-decay-rate
          array-normalize-columns
          softmax attention-mask self-attention feed-forward
          self-attention-block feed-forward-block transformer-block
          )
  (include "nn.scm"))
