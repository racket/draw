#lang racket/base

;;;
;;; Backend-Neutral Patterns
;;;

;; A drawing context's source can be a pattern: a gradient or a (possibly repeated) surface.
;; Patterns are represented here as Racket values, instead of Cairo pattern objects, so that
;; a drawing backend that does not use Cairo can consume them. A Cairo context converts a
;; pattern to a Cairo pattern when the pattern is installed as a source or used as a mask.
;;
;; The operations mirror the subset of Cairo's pattern API that racket/draw uses, so that
;; drawing code can use the same calls with either kind of context. A pattern is managed by
;; the garbage collector, so referencing and destroying a pattern does nothing. A surface
;; pattern holds a reference to its surface, which is a Cairo surface or a Racket-allocated
;; surface (see "rsurface.rkt").

(require ffi/unsafe
         "../unsafe/cairo.rkt"
         "../unsafe/cairo-lib.rkt"
         "rsurface.rkt")

(provide (struct-out rpattern)
         make-linear-pattern
         make-radial-pattern
         make-surface-pattern
         make-solid-pattern
         rpattern-add-color-stop!
         rpattern->cairo)

(define cairo_surface_reference
  (get-ffi-obj 'cairo_surface_reference cairo-lib (_fun _pointer -> _pointer)))
(define cairo_pattern_create_rgba
  (get-ffi-obj 'cairo_pattern_create_rgba cairo-lib
               (_fun _double* _double* _double* _double* -> _cairo_pattern_t)))

(struct rpattern (kind               ; 'solid, 'linear, 'radial, or 'surface
                  geometry           ; vector; see constructors
                  [stops #:mutable]  ; list of (vector offset r g b a), last-added first
                  [extend #:mutable] ; CAIRO_EXTEND_...
                  [filter #:mutable] ; CAIRO_FILTER_...
                  [matrix #:mutable]); cairo_matrix_t mapping user space to pattern space, or #f
  #:authentic)

;; (vector r g b a)
(define (make-solid-pattern r g b a)
  (rpattern 'solid (vector r g b a) '() CAIRO_EXTEND_PAD CAIRO_FILTER_GOOD #f))

;; (vector x0 y0 x1 y1)
(define (make-linear-pattern x0 y0 x1 y1)
  (rpattern 'linear (vector (real->double-flonum x0) (real->double-flonum y0)
                            (real->double-flonum x1) (real->double-flonum y1))
            '() CAIRO_EXTEND_PAD CAIRO_FILTER_GOOD #f))

;; (vector cx0 cy0 r0 cx1 cy1 r1)
(define (make-radial-pattern cx0 cy0 r0 cx1 cy1 r1)
  (rpattern 'radial (for/vector #:length 6 ([v (in-list (list cx0 cy0 r0 cx1 cy1 r1))])
                      (real->double-flonum v))
            '() CAIRO_EXTEND_PAD CAIRO_FILTER_GOOD #f))

;; (vector surface), where the surface is a Cairo surface or a value that a drawing
;; backend recognizes
(define (make-surface-pattern s)
  (define p (rpattern 'surface (vector s) '() CAIRO_EXTEND_NONE CAIRO_FILTER_GOOD #f))
  (cond
    [(rsurface? s)
     (rsurface-reference! s)
     (register-finalizer p (lambda (p) (rsurface-destroy! s)))]
    [(cpointer? s)
     (cairo_surface_reference s)
     (register-finalizer p (lambda (p) (cairo_surface_destroy s)))])
  p)

(define (rpattern-add-color-stop! p offset r g b a)
  (set-rpattern-stops! p (cons (vector (real->double-flonum offset)
                                       (real->double-flonum r) (real->double-flonum g)
                                       (real->double-flonum b) (real->double-flonum a))
                               (rpattern-stops p))))

;; Creates a Cairo pattern, which the caller must destroy
(define (rpattern->cairo p)
  (define g (rpattern-geometry p))
  (define cp
    (case (rpattern-kind p)
      [(solid) (cairo_pattern_create_rgba (vector-ref g 0) (vector-ref g 1)
                                          (vector-ref g 2) (vector-ref g 3))]
      [(linear) (cairo_pattern_create_linear (vector-ref g 0) (vector-ref g 1)
                                             (vector-ref g 2) (vector-ref g 3))]
      [(radial) (cairo_pattern_create_radial (vector-ref g 0) (vector-ref g 1) (vector-ref g 2)
                                             (vector-ref g 3) (vector-ref g 4) (vector-ref g 5))]
      [(surface) (let ([s (vector-ref g 0)])
                   (cairo_pattern_create_for_surface (if (rsurface? s) (rsurface->cairo s) s)))]))
  (for ([st (in-list (reverse (rpattern-stops p)))])
    (cairo_pattern_add_color_stop_rgba cp (vector-ref st 0) (vector-ref st 1) (vector-ref st 2)
                                       (vector-ref st 3) (vector-ref st 4)))
  (unless (eq? (rpattern-kind p) 'solid)
    (cairo_pattern_set_extend cp (rpattern-extend p))
    (cairo_pattern_set_filter cp (rpattern-filter p)))
  (when (rpattern-matrix p)
    (cairo_pattern_set_matrix cp (rpattern-matrix p)))
  cp)
