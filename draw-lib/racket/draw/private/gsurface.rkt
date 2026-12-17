#lang racket/base

;;;
;;; GPU Surfaces
;;;

;; A `gsurface` is a bitmap's storage when its pixels live on the GPU, as a Skia surface in a
;; GPU context. It is created and drawn by the Skia backend (see "skia/gpu.rkt"), but it is
;; defined here so that racket/draw can recognize one without loading the backend. Like an
;; `rsurface` (see "rsurface.rkt"), a `gsurface` is reference-counted, so that a drawing
;; context can keep its target alive.
;;
;; Reading pixels requires copying them from the GPU, which waits for pending GPU work. A
;; `gsurface` caches a Cairo image surface for that purpose (see `gsurface->cairo` in
;; "skia/gpu.rkt"), which is refreshed on each request.

(provide (struct-out gsurface)
         gsurface-reference!
         gsurface-destroy!)

(struct gsurface ([sk #:mutable]      ; Skia surface, or #f after release
                  context             ; GPU context, as created by "skia/gpu.rkt"
                  width height        ; in pixels
                  alpha?              ; #f means opaque
                  [refs #:mutable]    ; references, counting the creator's
                  [cairo #:mutable]   ; Cairo image surface for reading pixels, or #f
                  release)            ; procedure to release the Skia surface and Cairo surface
  #:authentic)

(define (gsurface-reference! s)
  (set-gsurface-refs! s (add1 (gsurface-refs s)))
  s)

(define (gsurface-destroy! s)
  (define n (sub1 (gsurface-refs s)))
  (set-gsurface-refs! s n)
  (when (zero? n)
    ((gsurface-release s) s)))
