#lang racket/base

;;;
;;; Backend-Neutral Image Surfaces
;;;

;; When drawing uses Skia (see "cairo-dispatch.rkt"), a bitmap's pixels live in memory that
;; is allocated here instead of in a Cairo image surface. The layout matches a Cairo image
;; surface: 32-bit native-endian ARGB with premultiplied alpha (or ignored alpha for RGB24),
;; with each row `stride` bytes apart. Skia draws to and reads from the memory directly.
;;
;; A Cairo context (for PostScript, PDF, SVG, or a platform target) that needs the pixels
;; gets a Cairo image surface that shares the memory, created on demand. Since Cairo might
;; retain that surface beyond any Racket reference (e.g., a PDF surface retains images until
;; the page is complete), the Cairo surface owns the memory once it exists: the memory is
;; freed when the last Cairo reference is gone.
;;
;; A surface is reference-counted, like a Cairo surface, so that existing code that destroys
;; surfaces works the same way; a finalizer releases the memory if references are dropped
;; without destroying them.

(require ffi/unsafe
         "../unsafe/cairo.rkt"
         "../unsafe/cairo-lib.rkt")

(provide rsurface?
         make-rsurface
         make-invalid-rsurface
         rsurface-status
         rsurface-size-ok?
         rsurface-data
         rsurface-width
         rsurface-height
         rsurface-stride
         rsurface-format
         rsurface-reference!
         rsurface-destroy!
         rsurface-flush!
         rsurface-mark-dirty!
         rsurface->cairo)

;; Bound directly, instead of using "../unsafe/cairo.rkt", so that Cairo does not register
;; its own finalizer for the shared-memory surface
;; The result is tagged like other Cairo surfaces, so it works with Cairo bindings
(define cairo_image_surface_create_for_data
  (get-ffi-obj 'cairo_image_surface_create_for_data cairo-lib
               (_fun _pointer _int _int _int _int -> _cairo_surface_t)))
(define c:image_surface_create
  (get-ffi-obj 'cairo_image_surface_create cairo-lib (_fun _int _int _int -> _cairo_surface_t)))
(define c:surface_destroy
  (get-ffi-obj 'cairo_surface_destroy cairo-lib (_fun _pointer -> _void)))
(define c:surface_reference
  (get-ffi-obj 'cairo_surface_reference cairo-lib (_fun _pointer -> _pointer)))
(define c:surface_status
  (get-ffi-obj 'cairo_surface_status cairo-lib (_fun _pointer -> _int)))
(define c:surface_flush
  (get-ffi-obj 'cairo_surface_flush cairo-lib (_fun _pointer -> _void)))
(define c:surface_mark_dirty
  (get-ffi-obj 'cairo_surface_mark_dirty cairo-lib (_fun _pointer -> _void)))
(define c:surface_set_user_data
  (get-ffi-obj 'cairo_surface_set_user_data cairo-lib
               (_fun _pointer _pointer _pointer _fpointer -> _int)))

;; Memory is allocated with the C library's `calloc`, which can provide zeroed pages
;; lazily, and it is released with `free`, which Cairo calls when its shared-memory surface
;; is destroyed
(define calloc (get-ffi-obj 'calloc #f (_fun _size _size -> _pointer)))
(define c-free (get-ffi-obj 'free #f _fpointer))
(define data-key (malloc 1 'raw))

(struct rsurface ([data #:mutable]   ; pointer to pixels, or #f after release
                  width height stride format
                  [refs #:mutable]   ; references, counting the creator's
                  [cairo #:mutable]  ; shared-memory Cairo surface, or #f
                  status)            ; a Cairo status code, nonzero for an invalid surface
  #:authentic)

(define CAIRO_STATUS_SUCCESS 0)
(define CAIRO_STATUS_NO_MEMORY 1)
(define CAIRO_STATUS_INVALID_SIZE 32)

;; Like Cairo, an image is limited to 32767 pixels in each dimension
(define (rsurface-size-ok? w h)
  (and (<= 0 w 32767) (<= 0 h 32767)))

;; Returns #f if memory cannot be allocated; the caller should check `rsurface-size-ok?`
;; first, so that sizes Cairo would reject are handled the same way
(define (make-rsurface format w h)
  (define stride (* 4 (max w 1)))
  (define data (calloc (max h 1) stride))
  (and data
       (let ([s (rsurface data w h stride format 1 #f CAIRO_STATUS_SUCCESS)])
         (register-finalizer s release!)
         s)))

;; Like a Cairo error surface: reports a nonzero status, has no pixels, and has zero size;
;; `why` is 'size or 'memory
(define (make-invalid-rsurface format why)
  (rsurface #f 0 0 0 format 1 #f (if (eq? why 'size)
                                      CAIRO_STATUS_INVALID_SIZE
                                      CAIRO_STATUS_NO_MEMORY)))

(define (rsurface-reference! s)
  (set-rsurface-refs! s (add1 (rsurface-refs s)))
  s)

(define (rsurface-destroy! s)
  (define n (sub1 (rsurface-refs s)))
  (set-rsurface-refs! s n)
  (when (zero? n)
    (release! s)))

(define (release! s)
  (define data (rsurface-data s))
  (when data
    (set-rsurface-data! s #f)
    (define cs (rsurface-cairo s))
    (cond
      [cs
       (set-rsurface-cairo! s #f)
       ;; Cairo frees the memory when its last reference goes away
       (c:surface_destroy cs)]
      [else (free data)])))

;; Call before reading pixels that Cairo might have drawn
(define (rsurface-flush! s)
  (define cs (rsurface-cairo s))
  (when cs (c:surface_flush cs)))

;; Call after changing pixels other than through Cairo
(define (rsurface-mark-dirty! s)
  (define cs (rsurface-cairo s))
  (when cs (c:surface_mark_dirty cs)))

;; Returns a Cairo surface that shares memory with `s`; the result is valid as long as `s`
;; is, and a caller that keeps it longer must take a Cairo reference
(define (rsurface->cairo s)
  (or (rsurface-cairo s)
      (and (not (eqv? (rsurface-status s) CAIRO_STATUS_SUCCESS))
           ;; Cairo's corresponding error surface, which needs no destroy
           (c:image_surface_create (rsurface-format s) -1 -1))
      (let ([data (rsurface-data s)])
        (unless data
          (error 'rsurface->cairo "surface has been destroyed"))
        (define cs (cairo_image_surface_create_for_data data (rsurface-format s)
                                                        (rsurface-width s)
                                                        (rsurface-height s)
                                                        (rsurface-stride s)))
        (unless (and (zero? (c:surface_status cs))
                     (zero? (c:surface_set_user_data cs data-key data c-free)))
          (error 'rsurface->cairo "could not create a Cairo surface"))
        (set-rsurface-cairo! s cs)
        cs)))
