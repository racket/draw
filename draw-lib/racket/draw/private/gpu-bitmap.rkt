#lang racket/base

;;;
;;; GPU Bitmaps
;;;

;; A `gpu-bitmap%` keeps its pixels in a GPU surface (see "gsurface.rkt"), so that drawing to it
;; and from it to a target in the same GPU context runs on the GPU. A platform layer creates a
;; GPU context for its native GPU API, uses GPU bitmaps for a canvas's backing store and for
;; bitmaps made to be drawn to the canvas, and presents the backing store by drawing it into a
;; native render target. Each supported GPU API has a context constructor and a present
;; procedure here:
;;
;;  * Metal: `make-metal-gpu-context` and `gpu-bitmap-present-to-metal-texture`
;;
;;  * OpenGL: `make-gl-gpu-context` and `gpu-bitmap-present-to-gl-framebuffer`
;;
;; A GPU bitmap is an "alternate" bitmap, like a platform-specific bitmap: drawing to it works
;; as usual, and reading its pixels is supported by drawing it to an ordinary bitmap, which
;; copies the pixels from the GPU. GPU bitmaps are available only when the Skia backend is in
;; use.

(require racket/class
         ffi/unsafe/atomic
         "bitmap.rkt"
         "cairo-dispatch.rkt"
         "gsurface.rkt"
         "local.rkt")

(provide (protect-out make-metal-gpu-context
                      make-gl-gpu-context
                      gpu-bitmap%
                      gpu-bitmap-present-to-metal-texture
                      gpu-bitmap-present-to-gl-framebuffer
                      gpu-context-flush))

;; Returns a GPU context for a Metal device and command queue, or #f if the Skia backend is
;; not in use or the context cannot be created. The caller must keep the device and queue
;; alive.
(define (make-metal-gpu-context device queue)
  (define make (skia-backend-procedure 'gpu-make-metal-context))
  (and make
       (call-as-atomic (lambda () (make device queue)))))

;; Returns a GPU context for an OpenGL context, or #f if the Skia backend is not in use or the
;; context cannot be created. The `activate` procedure is called in atomic mode, and it must
;; make the GL context current (with any drawable, or none) and return either a procedure
;; that restores the previously current GL context or #f if the GL context was already
;; current. GL functions are found with `get-proc-address`, which takes a function name as a
;; string and returns a function pointer or #f, or by Skia's default for the platform if
;; `get-proc-address` is #f. The caller must keep the GL context alive.
(define (make-gl-gpu-context activate #:get-proc-address [get-proc-address #f])
  (define make (skia-backend-procedure 'gpu-make-gl-context))
  (and make
       (call-as-atomic (lambda () (make activate get-proc-address)))))

;; Sends pending drawing for the context to the GPU
(define (gpu-context-flush ctx)
  (call-as-atomic (lambda () ((skia-backend-procedure 'gpu-flush) ctx))))

(define (*i x y) (inexact->exact (ceiling (* x y))))

(define gpu-bitmap%
  (class bitmap%
    (init w h alpha? backing-scale context)

    (define has-alpha? alpha?)
    (define s
      (call-as-atomic
       (lambda ()
         ((skia-backend-procedure 'gpu-make-surface) context
                                                     (max 1 (*i backing-scale w))
                                                     (max 1 (*i backing-scale h))
                                                     (and alpha? #t)))))

    (super-make-object (make-alternate-bitmap-kind w h backing-scale))

    (define/public (get-gsurface) s)

    (define/override (ok?) (and s #t))
    (define/override (is-color?) #t)
    (define/override (has-alpha-channel?) has-alpha?)

    ;; Drawing uses the GPU surface directly
    (define/override (get-draw-surface) (or s (super get-draw-surface)))
    (define/override (get-draw-target-surface) (or s (super get-draw-target-surface)))
    (define/override (get-draw-alpha-surface) (or s (super get-draw-alpha-surface)))
    ;; A GPU bitmap cannot be used as a mask, which `draw-bitmap` checks. A color bitmap without
    ;; an alpha channel masks by its inverted gray level, which would require reading back a GPU
    ;; bitmap's pixels; to keep the rule simple, GPU bitmaps with an alpha channel are disallowed
    ;; as masks, too.
    (define/override (is-gpu-bitmap?) #t)
    (define/override (surface-flush) (void))

    ;; A platform layer gets a Cairo surface with a copy of the pixels
    (define/override (get-cairo-surface)
      (if s
          (call-as-atomic (lambda () (surface->cairo s)))
          (super get-cairo-surface)))
    (define/override (get-cairo-alpha-surface) (get-cairo-surface))
    (define/override (get-handle) (and s (get-cairo-surface)))

    (define/override (release-bitmap-storage)
      (call-as-atomic
       (lambda ()
         (when s
           (define s2 s)
           (set! s #f)
           (gsurface-destroy! s2)))))))

;; Draws the bitmap's content into a native render target with the given pixel size, replacing
;; the target's content, and submits the drawing to the GPU. The bitmap's context must be for
;; the target's GPU API. Returns #f if the bitmap has no storage or the target cannot be used.

;; For Metal, the target is an `MTLTexture`
(define (gpu-bitmap-present-to-metal-texture bm texture w h)
  (present bm 'gpu-present-to-metal-texture texture w h))

;; For OpenGL, the target is a framebuffer object, where 0 is the current drawable; the caller
;; must make the bitmap's GL context current with the intended drawable
(define (gpu-bitmap-present-to-gl-framebuffer bm fbo w h)
  (present bm 'gpu-present-to-gl-framebuffer fbo w h))

(define (present bm key target w h)
  (define s (send bm get-gsurface))
  (and s
       (call-as-atomic
        (lambda ()
          ((skia-backend-procedure key) s target w h)))))
