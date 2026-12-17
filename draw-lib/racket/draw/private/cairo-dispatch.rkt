#lang racket/base
(require ffi/unsafe
         racket/runtime-path
         (for-syntax racket/base racket/syntax)
         "../unsafe/cairo.rkt"
         (prefix-in c: (only-in "../unsafe/cairo.rkt"
                                cairo_create cairo_destroy
                                cairo_save cairo_restore
                                cairo_identity_matrix cairo_translate cairo_scale cairo_rotate
                                cairo_transform cairo_get_matrix cairo_set_matrix
                                cairo_new_path cairo_move_to cairo_line_to cairo_curve_to
                                cairo_close_path cairo_rectangle cairo_arc_negative
                                cairo_fill cairo_fill_preserve cairo_stroke
                                cairo_paint cairo_paint_with_alpha cairo_mask
                                cairo_clip cairo_reset_clip cairo_clip_extents
                                cairo_fill_extents cairo_stroke_extents cairo_path_extents
                                cairo_in_fill
                                cairo_set_source_rgba cairo_set_source cairo_get_source
                                cairo_set_source_surface
                                cairo_set_operator cairo_set_antialias cairo_set_fill_rule
                                cairo_set_line_width cairo_set_line_cap cairo_set_line_join
                                cairo_set_dash
                                cairo_get_target cairo_show_page
                                cairo_surface_destroy cairo_pattern_create_for_surface
                                cairo_recording_surface_create
                                cairo_recording_surface_ink_extents
                                cairo_pattern_add_color_stop_rgba
                                cairo_pattern_set_extend cairo_pattern_set_filter
                                cairo_pattern_set_matrix
                                cairo_pattern_reference cairo_pattern_destroy
                                cairo_image_surface_create
                                cairo_image_surface_get_data*
                                cairo_image_surface_get_width cairo_image_surface_get_height
                                cairo_image_surface_get_stride cairo_image_surface_get_format
                                cairo_surface_flush cairo_surface_mark_dirty
                                cairo_surface_status))
         "pattern.rkt"
         "rsurface.rkt"
         "gsurface.rkt")

;; Drawing contexts can be implemented either by Cairo or by Skia. When the
;; `PLT_DRAW_BACKEND` environment variable is set to "skia" and the
;; "skia-core-lib" package is installed, a bitmap DC that draws to an ordinary
;; bitmap uses a Skia-implemented context (see "skia/backend.rkt"), while other
;; targets (PostScript, PDF, SVG, platform-specific bitmaps) continue to use
;; Cairo. Alpha groups are Skia pictures, and text is drawn with Skia, too.
;;
;; A Skia context is not a C pointer, so each Cairo function that accepts a
;; context dispatches on `cpointer?`; Cairo contexts take the same path as
;; before, apart from that test. Skia surfaces (used for alpha groups) are
;; distinguished in the same way.
;;
;; When Skia is used, an image surface created with `cairo_image_surface_create` holds its
;; pixels in Racket-allocated memory (see "rsurface.rkt"), so a bitmap does not need Cairo;
;; a Cairo context that draws such a surface gets a Cairo surface that shares its memory.

(provide (all-from-out "../unsafe/cairo.rkt")
         cairo_create cairo_destroy
         cairo_save cairo_restore
         cairo_identity_matrix cairo_translate cairo_scale cairo_rotate
         cairo_transform cairo_get_matrix cairo_set_matrix
         cairo_new_path cairo_move_to cairo_line_to cairo_curve_to
         cairo_close_path cairo_rectangle cairo_arc_negative
         cairo_fill cairo_fill_preserve cairo_stroke
         cairo_paint cairo_paint_with_alpha cairo_mask
         cairo_clip cairo_reset_clip cairo_clip_extents
         cairo_fill_extents cairo_stroke_extents cairo_path_extents
         cairo_in_fill
         cairo_set_source_rgba cairo_set_source cairo_get_source
         cairo_set_source_surface
         cairo_set_operator cairo_set_antialias cairo_set_fill_rule
         cairo_set_line_width cairo_set_line_cap cairo_set_line_join
         cairo_set_dash
         cairo_get_target cairo_show_page
         cairo_surface_destroy
         cairo_pattern_create_for_surface cairo_pattern_create_linear
         cairo_pattern_create_radial cairo_pattern_add_color_stop_rgba
         cairo_pattern_set_extend cairo_pattern_set_filter cairo_pattern_set_matrix
         cairo_pattern_reference cairo_pattern_destroy
         cairo_recording_surface_ink_extents
         cairo_image_surface_create
         cairo_image_surface_get_data*
         cairo_image_surface_get_width cairo_image_surface_get_height
         cairo_image_surface_get_stride cairo_image_surface_get_format
         cairo_surface_flush cairo_surface_mark_dirty
         cairo_surface_status
         surface->cairo

         skia-requested?
         skia-in-use?
         skia-cr?
         create-bitmap-cr
         cr-drawing-done
         cr-drawing-enter
         cr-drawing-leave
         create-alpha-group-surface
         create-document-cr
         finish-document-cr
         skia-text-procs
         maybe-skia-text-procs
         skia-backend-procedure)

;; ----------------------------------------
;; Backend selection

(define skia-requested?
  (let ([v (getenv "PLT_DRAW_BACKEND")])
    (and v (string-ci=? v "skia"))))

;; Makes `raco exe` include the backend, which is loaded with `dynamic-require`
(define-runtime-module-path-index skia-backend-module 'racket/draw/private/skia/backend)

;; The Skia backend's procedures, or #f if Skia is not requested or not available. When Skia
;; is requested, the backend is loaded when this module is instantiated (see `skia-backend`
;; at the end of the module), rather than on first use, so that it is never loaded in the
;; atomic mode of a drawing operation.

(define (skia-cr? cr) (not (cpointer? cr)))

;; Creates a drawing context for a bitmap's Cairo target surface
(define (create-bitmap-cr s)
  (or (and (rsurface? s)
           (not (eqv? (rsurface-status s) CAIRO_STATUS_SUCCESS))
           ;; Like a Cairo context for an error surface, discard all drawing
           (let* ([scratch (make-rsurface (rsurface-format s) 1 1)]
                  [cr (create-bitmap-cr scratch)])
             ;; The context holds its own reference to `scratch`
             (rsurface-destroy! scratch)
             cr))
      (and skia-backend
           ((hash-ref skia-backend 'supported?) s)
           ((hash-ref skia-backend 'create-for-image-surface) s))
      (c:cairo_create s)))

;; Called after a sequence of drawing operations, before the target's pixels
;; are used by anything else
(define (cr-drawing-done cr)
  (unless (cpointer? cr) (sk:drawing-done cr)))

;; Bracket each drawing operation, in atomic mode, so that a GPU target's context is
;; ready for drawing
(define (cr-drawing-enter cr)
  (unless (cpointer? cr) (sk:drawing-enter cr)))
(define (cr-drawing-leave cr)
  (unless (cpointer? cr) (sk:drawing-leave cr)))

;; Creates a surface for drawing an alpha group that will be composited to `cr`
(define (create-alpha-group-surface cr)
  (if (cpointer? cr)
      (c:cairo_recording_surface_create CAIRO_CONTENT_COLOR_ALPHA #f)
      (sk:create-group-surface cr)))

;; Creates a Skia context for PDF or SVG output when Skia is selected and available, or
;; returns #f to indicate that Cairo should be used
(define (create-document-cr kind w h)
  (and skia-backend
       ((hash-ref skia-backend 'create-document) kind w h)))

;; Finishes a document created by `create-document-cr`, returning its bytes
(define (finish-document-cr cr)
  ((hash-ref skia-backend 'finish-document) cr))

;; Text operations for Skia contexts
(define (skia-text-procs) (hash-ref skia-backend 'text))

;; Returns the backend's procedure for `key`, or #f if Skia is not in use
(define (skia-backend-procedure key)
  (and skia-backend
       (hash-ref skia-backend key #f)))

;; Returns the Skia text procedures when Skia is selected and available, #f otherwise; used
;; for font operations that are not tied to a drawing context
(define (maybe-skia-text-procs)
  (and skia-backend
       (hash-ref skia-backend 'text)))

;; ----------------------------------------
;; Dispatching functions

(define (not-loaded . args) (error 'racket/draw "Skia backend not loaded"))

(define-syntax (define-dispatch stx)
  (syntax-case stx ()
    [(_ install-dispatch! [name (arg0 arg ...)] ...)
     (with-syntax ([(c-name ...) (for/list ([n (in-list (syntax->list #'(name ...)))])
                                   (format-id n "c:~a" n))]
                   [(sk-name ...) (for/list ([n (in-list (syntax->list #'(name ...)))])
                                    (format-id n "sk:~a" n))])
       #'(begin
           (begin
             (define sk-name not-loaded)
             (define (name arg0 arg ...)
               (if (cpointer? arg0)
                   (c-name arg0 arg ...)
                   (sk-name arg0 arg ...))))
           ...
           (define (install-dispatch! h)
             (set! sk-name (hash-ref h 'name))
             ...)))]))

(define-dispatch
  install-dispatch!
  [cairo_destroy (cr)]
  [cairo_save (cr)]
  [cairo_restore (cr)]
  [cairo_identity_matrix (cr)]
  [cairo_translate (cr x y)]
  [cairo_scale (cr x y)]
  [cairo_rotate (cr a)]
  [cairo_transform (cr m)]
  [cairo_get_matrix (cr m)]
  [cairo_set_matrix (cr m)]
  [cairo_new_path (cr)]
  [cairo_move_to (cr x y)]
  [cairo_line_to (cr x y)]
  [cairo_curve_to (cr x1 y1 x2 y2 x3 y3)]
  [cairo_close_path (cr)]
  [cairo_rectangle (cr x y w h)]
  [cairo_arc_negative (cr xc yc r a1 a2)]
  [cairo_fill (cr)]
  [cairo_fill_preserve (cr)]
  [cairo_stroke (cr)]
  [cairo_paint (cr)]
  [cairo_paint_with_alpha (cr a)]
  [cairo_clip (cr)]
  [cairo_reset_clip (cr)]
  [cairo_clip_extents (cr)]
  [cairo_fill_extents (cr)]
  [cairo_stroke_extents (cr)]
  [cairo_path_extents (cr)]
  [cairo_in_fill (cr x y)]
  [cairo_set_source_rgba (cr r g b a)]
  [cairo_get_source (cr)]
  [cairo_set_operator (cr op)]
  [cairo_set_antialias (cr aa)]
  [cairo_set_fill_rule (cr r)]
  [cairo_set_line_width (cr w)]
  [cairo_set_line_cap (cr c)]
  [cairo_set_line_join (cr j)]
  [cairo_set_dash (cr v offset)]
  [cairo_get_target (cr)]
  [cairo_show_page (cr)]
  [cairo_recording_surface_ink_extents (s)])

;; Patterns are Racket values (see "pattern.rkt"); a Cairo context gets a Cairo pattern
;; when a pattern is installed or used as a mask

(define sk:cairo_set_source not-loaded)
(define sk:cairo_mask not-loaded)

(define (cairo_set_source cr p)
  (cond
    [(cpointer? cr)
     (if (rpattern? p)
         (let ([cp (rpattern->cairo p)])
           (c:cairo_set_source cr cp)
           (c:cairo_pattern_destroy cp))
         (c:cairo_set_source cr p))]
    [else (sk:cairo_set_source cr p)]))

(define (cairo_mask cr p)
  (cond
    [(cpointer? cr)
     (if (rpattern? p)
         (let ([cp (rpattern->cairo p)])
           (c:cairo_mask cr cp)
           (c:cairo_pattern_destroy cp))
         (c:cairo_mask cr p))]
    [else (sk:cairo_mask cr p)]))

(define (cairo_pattern_create_for_surface s) (make-surface-pattern s))

;; ----------------------------------------
;; Image surfaces

(define sk:cairo_create not-loaded)
(define sk:cairo_set_source_surface not-loaded)
(define sk:cairo_surface_destroy not-loaded)

;; Formats that a Skia context can draw to
(define (skia-image-format? format)
  (or (eqv? format CAIRO_FORMAT_ARGB32)
      (eqv? format CAIRO_FORMAT_RGB24)))

;; A size that Cairo rejects, or a failed allocation, produces a Cairo surface with an error
;; status
(define (cairo_image_surface_create format w h)
  (cond
    [(and skia-backend
          (skia-image-format? format)
          (not (system-big-endian?)))
     (cond
       [(not (rsurface-size-ok? w h)) (make-invalid-rsurface format 'size)]
       [else (or (make-rsurface format w h)
                 (make-invalid-rsurface format 'memory))])]
    [else (c:cairo_image_surface_create format w h)]))

;; Converts a surface for use with Cairo functions. For a GPU surface, the result is a copy of
;; its pixels that is valid only until the next conversion.
(define (surface->cairo s)
  (cond
    [(rsurface? s) (rsurface->cairo s)]
    [(gsurface? s) ((hash-ref skia-backend 'gsurface->cairo) s)]
    [else s]))

(define (cairo_create s)
  (cond
    [(or (rsurface? s) (gsurface? s)) (create-bitmap-cr s)]
    [(cpointer? s) (c:cairo_create s)]
    [else (sk:cairo_create s)]))

(define (cairo_set_source_surface cr s x y)
  (if (cpointer? cr)
      (c:cairo_set_source_surface cr (surface->cairo s) x y)
      (sk:cairo_set_source_surface cr s x y)))

(define (cairo_surface_destroy s)
  (cond
    [(rsurface? s) (rsurface-destroy! s)]
    [(gsurface? s) (gsurface-destroy! s)]
    [(cpointer? s) (c:cairo_surface_destroy s)]
    [else (sk:cairo_surface_destroy s)]))

(define (cairo_surface_flush s)
  (cond
    [(rsurface? s) (rsurface-flush! s)]
    [(gsurface? s) (void)]
    [else (c:cairo_surface_flush s)]))

(define (cairo_surface_mark_dirty s)
  (cond
    [(rsurface? s) (rsurface-mark-dirty! s)]
    [(gsurface? s) (void)]
    [else (c:cairo_surface_mark_dirty s)]))

(define (cairo_surface_status s)
  (cond
    [(rsurface? s) (rsurface-status s)]
    [(gsurface? s) (if (gsurface-sk s) CAIRO_STATUS_SUCCESS 1)] ; 1 = CAIRO_STATUS_NO_MEMORY
    [else (c:cairo_surface_status s)]))

(define (cairo_image_surface_get_data* s)
  (if (rsurface? s) (rsurface-data s) (c:cairo_image_surface_get_data* s)))

(define (cairo_image_surface_get_width s)
  (if (rsurface? s) (rsurface-width s) (c:cairo_image_surface_get_width s)))

(define (cairo_image_surface_get_height s)
  (if (rsurface? s) (rsurface-height s) (c:cairo_image_surface_get_height s)))

(define (cairo_image_surface_get_stride s)
  (if (rsurface? s) (rsurface-stride s) (c:cairo_image_surface_get_stride s)))

(define (cairo_image_surface_get_format s)
  (if (rsurface? s) (rsurface-format s) (c:cairo_image_surface_get_format s)))
(define (cairo_pattern_create_linear x0 y0 x1 y1) (make-linear-pattern x0 y0 x1 y1))
(define (cairo_pattern_create_radial cx0 cy0 r0 cx1 cy1 r1)
  (make-radial-pattern cx0 cy0 r0 cx1 cy1 r1))

(define (cairo_pattern_add_color_stop_rgba p offset r g b a)
  (if (rpattern? p)
      (rpattern-add-color-stop! p offset r g b a)
      (c:cairo_pattern_add_color_stop_rgba p offset r g b a)))

(define (cairo_pattern_set_extend p e)
  (if (rpattern? p) (set-rpattern-extend! p e) (c:cairo_pattern_set_extend p e)))

(define (cairo_pattern_set_filter p f)
  (if (rpattern? p) (set-rpattern-filter! p f) (c:cairo_pattern_set_filter p f)))

(define (cairo_pattern_set_matrix p m)
  (if (rpattern? p)
      (set-rpattern-matrix! p (make-cairo_matrix_t (cairo_matrix_t-xx m) (cairo_matrix_t-yx m)
                                                   (cairo_matrix_t-xy m) (cairo_matrix_t-yy m)
                                                   (cairo_matrix_t-x0 m) (cairo_matrix_t-y0 m)))
      (c:cairo_pattern_set_matrix p m)))

(define (cairo_pattern_reference p)
  (if (rpattern? p) p (c:cairo_pattern_reference p)))

(define (cairo_pattern_destroy p)
  (unless (rpattern? p) (c:cairo_pattern_destroy p)))

(define sk:drawing-done not-loaded)
(define sk:drawing-enter not-loaded)
(define sk:drawing-leave not-loaded)
(define sk:create-group-surface not-loaded)

(define (install-skia-procs! h)
  (install-dispatch! h)
  (set! sk:cairo_create (hash-ref h 'cairo_create))
  (set! sk:cairo_set_source_surface (hash-ref h 'cairo_set_source_surface))
  (set! sk:cairo_surface_destroy (hash-ref h 'cairo_surface_destroy))
  (set! sk:cairo_set_source (hash-ref h 'cairo_set_source))
  (set! sk:cairo_mask (hash-ref h 'cairo_mask))
  (set! sk:drawing-done (hash-ref h 'drawing-done))
  (set! sk:drawing-enter (hash-ref h 'drawing-enter))
  (set! sk:drawing-leave (hash-ref h 'drawing-leave))
  (set! sk:create-group-surface (hash-ref h 'create-group-surface)))

;; ----------------------------------------
;; Loading the Skia backend

;; Loaded here, after the definitions that `install-skia-procs!` uses. The backend's modules
;; must not depend on this module (or on anything that does, such as "dc.rkt"), since this
;; module is still being instantiated when the backend is loaded; see also
;; "skia/backend.rkt".
(define skia-backend
  (and skia-requested?
       (with-handlers ([exn:fail? (lambda (exn)
                                    (log-error "racket/draw: Skia backend unavailable: ~a"
                                               (exn-message exn))
                                    #f)])
         (define get (dynamic-require 'racket/draw/private/skia/backend 'racket-draw-backend))
         (define h (get))
         (install-skia-procs! h)
         h)))

;; Whether drawing uses Skia: Skia is requested, and its backend is available. Code outside
;; racket/draw that depends on the backend should test this, not `skia-requested?`, so that it
;; behaves as with Cairo when the backend cannot be loaded.
(define skia-in-use? (and skia-backend #t))
