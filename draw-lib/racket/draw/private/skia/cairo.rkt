#lang racket/base

;;;
;;; Cairo-Compatible Drawing Contexts on Skia
;;;

;; Implements the subset of the Cairo context API that racket/draw's drawing-context
;; implementation uses, but renders with Skia. A Skia context (`skcr`) usually targets the
;; pixel memory of a Cairo image surface, so bitmaps keep their Cairo representation for
;; loading, saving, and pixel access while Skia renders into the same memory.
;;
;; Cairo semantics that matter here:
;;  - The current path is recorded in device space as it is built, so later CTM changes do
;;    not affect it; strokes use the CTM in effect at stroke time.
;;  - A source pattern is locked to the user space in effect when it is installed.
;;  - Save/restore covers the CTM, source, line style, operator, and clip.
;;
;; Patterns stay ordinary Cairo pattern objects, and they are converted to Skia shaders at
;; drawing time, because racket/draw creates, adjusts, and queries them through Cairo.

(require ffi/unsafe
         ffi/unsafe/alloc
         racket/flonum
         racket/math
         (only-in "../../unsafe/cairo.rkt"
                  make-cairo_matrix_t _cairo_pattern_t
                  cairo_matrix_t-xx cairo_matrix_t-yx cairo_matrix_t-xy
                  cairo_matrix_t-yy cairo_matrix_t-x0 cairo_matrix_t-y0
                  set-cairo_matrix_t-xx! set-cairo_matrix_t-yx! set-cairo_matrix_t-xy!
                  set-cairo_matrix_t-yy! set-cairo_matrix_t-x0! set-cairo_matrix_t-y0!
                  CAIRO_OPERATOR_CLEAR CAIRO_OPERATOR_SOURCE CAIRO_OPERATOR_OVER
                  CAIRO_OPERATOR_IN CAIRO_OPERATOR_OUT CAIRO_OPERATOR_ATOP
                  CAIRO_OPERATOR_DEST CAIRO_OPERATOR_DEST_OVER CAIRO_OPERATOR_DEST_IN
                  CAIRO_OPERATOR_DEST_OUT CAIRO_OPERATOR_DEST_ATOP CAIRO_OPERATOR_XOR
                  CAIRO_OPERATOR_ADD CAIRO_OPERATOR_SATURATE CAIRO_OPERATOR_MULTIPLY
                  CAIRO_OPERATOR_SCREEN CAIRO_OPERATOR_OVERLAY CAIRO_OPERATOR_DARKEN
                  CAIRO_OPERATOR_LIGHTEN CAIRO_OPERATOR_COLOR_DODGE CAIRO_OPERATOR_COLOR_BURN
                  CAIRO_OPERATOR_HARD_LIGHT CAIRO_OPERATOR_SOFT_LIGHT CAIRO_OPERATOR_DIFFERENCE
                  CAIRO_OPERATOR_EXCLUSION CAIRO_OPERATOR_HSL_HUE CAIRO_OPERATOR_HSL_SATURATION
                  CAIRO_OPERATOR_HSL_COLOR CAIRO_OPERATOR_HSL_LUMINOSITY
                  CAIRO_ANTIALIAS_NONE
                  CAIRO_FILL_RULE_EVEN_ODD CAIRO_FILL_RULE_WINDING
                  CAIRO_LINE_CAP_BUTT CAIRO_LINE_CAP_ROUND CAIRO_LINE_CAP_SQUARE
                  CAIRO_LINE_JOIN_MITER CAIRO_LINE_JOIN_ROUND CAIRO_LINE_JOIN_BEVEL
                  CAIRO_EXTEND_NONE CAIRO_EXTEND_REPEAT CAIRO_EXTEND_REFLECT CAIRO_EXTEND_PAD
                  CAIRO_FILTER_FAST CAIRO_FILTER_NEAREST CAIRO_FILTER_GOOD
                  CAIRO_PATTERN_TYPE_SOLID CAIRO_PATTERN_TYPE_SURFACE
                  CAIRO_PATTERN_TYPE_LINEAR CAIRO_PATTERN_TYPE_RADIAL
                  CAIRO_FORMAT_ARGB32 CAIRO_FORMAT_RGB24 CAIRO_FORMAT_A8)
         "../../unsafe/cairo-lib.rkt"
         "native.rkt"
         "../pattern.rkt"
         "../rsurface.rkt"
         "../gsurface.rkt"
         "gpu.rkt")

(provide skcr?
         skia-cr-enter!
         skia-cr-leave!
         sksurface?
         skia-create-document
         skia-finish-document
         skia-image-surface-supported?
         skia-create-for-image-surface
         skia-create-group-surface
         skia-cr-release!
         ;; Helpers for text rendering:
         skcr-draw-with-source
         skcr-append-path!
         ;; The Cairo-compatible API:
         cairo_create cairo_destroy
         cairo_save cairo_restore
         cairo_identity_matrix cairo_translate cairo_scale cairo_rotate cairo_transform
         cairo_get_matrix cairo_set_matrix
         cairo_new_path cairo_move_to cairo_line_to cairo_curve_to cairo_close_path
         cairo_rectangle cairo_arc cairo_arc_negative
         cairo_fill cairo_fill_preserve cairo_stroke cairo_stroke_preserve
         cairo_paint cairo_paint_with_alpha cairo_mask
         cairo_clip cairo_clip_preserve cairo_reset_clip cairo_clip_extents
         cairo_fill_extents cairo_stroke_extents cairo_path_extents cairo_in_fill
         cairo_set_source_rgba cairo_set_source_rgb cairo_set_source cairo_get_source
         cairo_set_source_surface
         cairo_set_operator cairo_set_antialias cairo_set_fill_rule
         cairo_set_line_width cairo_set_line_cap cairo_set_line_join cairo_set_dash
         cairo_set_miter_limit
         cairo_get_target cairo_show_page
         cairo_surface_destroy cairo_surface_create_similar
         cairo_recording_surface_ink_extents)

;;;
;;; Raw Cairo access (no allocation tracking)
;;;

;; The racket/draw Cairo bindings wrap reference-counting functions as allocators and
;; deallocators; this backend keeps its own references and releases them itself, so it uses
;; raw bindings to keep the native reference counts balanced.

(define-syntax-rule (define-cairo* name c-name type)
  (define name (get-ffi-obj c-name cairo-lib type (lambda () #f))))

(define-cairo* c:surface_reference "cairo_surface_reference" (_fun _pointer -> _pointer))
(define-cairo* c:surface_destroy "cairo_surface_destroy" (_fun _pointer -> _void))
(define-cairo* c:surface_get_type "cairo_surface_get_type" (_fun _pointer -> _int))
(define-cairo* c:surface_flush "cairo_surface_flush" (_fun _pointer -> _void))
(define-cairo* c:surface_mark_dirty "cairo_surface_mark_dirty" (_fun _pointer -> _void))
(define-cairo* c:surface_map_to_image "cairo_surface_map_to_image" (_fun _pointer _pointer -> _pointer))
(define-cairo* c:surface_unmap_image "cairo_surface_unmap_image" (_fun _pointer _pointer -> _void))
(define-cairo* c:image_surface_create "cairo_image_surface_create" (_fun _int _int _int -> _pointer))
(define-cairo* c:image_surface_get_data "cairo_image_surface_get_data" (_fun _pointer -> _pointer))
(define-cairo* c:image_surface_get_width "cairo_image_surface_get_width" (_fun _pointer -> _int))
(define-cairo* c:image_surface_get_height "cairo_image_surface_get_height" (_fun _pointer -> _int))
(define-cairo* c:image_surface_get_stride "cairo_image_surface_get_stride" (_fun _pointer -> _int))
(define-cairo* c:image_surface_get_format "cairo_image_surface_get_format" (_fun _pointer -> _int))

(define CAIRO_SURFACE_TYPE_IMAGE 0)

;;;
;;; Scratch memory
;;;

;; All calls run in atomic mode within a place, so one set of scratch buffers suffices.

(define scratch-info (malloc IMAGE-INFO-SIZE 'raw))
(define scratch-matrix (malloc MATRIX-SIZE 'raw))
(define scratch-m44 (malloc M44-SIZE 'raw))
(define scratch-rect (malloc RECT-SIZE 'raw))
(define scratch-irect (malloc IRECT-SIZE 'raw))
(define scratch-sampling (malloc SAMPLING-SIZE 'raw))
(define scratch-points (malloc (* 4 4) 'raw))
(define scratch-cmatrix (make-cairo_matrix_t 1.0 0.0 0.0 1.0 0.0 0.0))

(define (set-image-info! info w h color-type alpha-type)
  (ptr-set! info _pointer 0 #f)
  (ptr-set! info _int32 'abs 8 w)
  (ptr-set! info _int32 'abs 12 h)
  (ptr-set! info _int 'abs 16 color-type)
  (ptr-set! info _int 'abs 20 alpha-type))

(define (set-sampling! nearest?)
  (memset scratch-sampling 0 SAMPLING-SIZE)
  (ptr-set! scratch-sampling _int 'abs 16 (if nearest? 0 1)))

;;;
;;; Affine matrices
;;;

;; A matrix is an flvector #(xx yx xy yy x0 y0), using Cairo's component names:
;;   x' = xx*x + xy*y + x0,  y' = yx*x + yy*y + y0

(define (identity-m) (flvector 1.0 0.0 0.0 1.0 0.0 0.0))

(define-syntax-rule (m-xx m) (flvector-ref m 0))
(define-syntax-rule (m-yx m) (flvector-ref m 1))
(define-syntax-rule (m-xy m) (flvector-ref m 2))
(define-syntax-rule (m-yy m) (flvector-ref m 3))
(define-syntax-rule (m-x0 m) (flvector-ref m 4))
(define-syntax-rule (m-y0 m) (flvector-ref m 5))

;; (compose a b) applies b first, then a
(define (m-compose a b)
  (flvector (fl+ (fl* (m-xx a) (m-xx b)) (fl* (m-xy a) (m-yx b)))
            (fl+ (fl* (m-yx a) (m-xx b)) (fl* (m-yy a) (m-yx b)))
            (fl+ (fl* (m-xx a) (m-xy b)) (fl* (m-xy a) (m-yy b)))
            (fl+ (fl* (m-yx a) (m-xy b)) (fl* (m-yy a) (m-yy b)))
            (fl+ (fl+ (fl* (m-xx a) (m-x0 b)) (fl* (m-xy a) (m-y0 b))) (m-x0 a))
            (fl+ (fl+ (fl* (m-yx a) (m-x0 b)) (fl* (m-yy a) (m-y0 b))) (m-y0 a))))

(define (m-invert m)
  (define det (fl- (fl* (m-xx m) (m-yy m)) (fl* (m-xy m) (m-yx m))))
  (and (not (fl= det 0.0))
       (let* ([ixx (fl/ (m-yy m) det)]
              [ixy (fl/ (fl- 0.0 (m-xy m)) det)]
              [iyx (fl/ (fl- 0.0 (m-yx m)) det)]
              [iyy (fl/ (m-xx m) det)])
         (flvector ixx iyx ixy iyy
                   (fl- 0.0 (fl+ (fl* ixx (m-x0 m)) (fl* ixy (m-y0 m))))
                   (fl- 0.0 (fl+ (fl* iyx (m-x0 m)) (fl* iyy (m-y0 m))))))))

(define (m-identity? m)
  (and (fl= (m-xx m) 1.0) (fl= (m-yx m) 0.0) (fl= (m-xy m) 0.0) (fl= (m-yy m) 1.0)
       (fl= (m-x0 m) 0.0) (fl= (m-y0 m) 0.0)))

(define (m-translate tx ty) (flvector 1.0 0.0 0.0 1.0 tx ty))

(define (cairo-matrix->m cm)
  (flvector (real->double-flonum (cairo_matrix_t-xx cm))
            (real->double-flonum (cairo_matrix_t-yx cm))
            (real->double-flonum (cairo_matrix_t-xy cm))
            (real->double-flonum (cairo_matrix_t-yy cm))
            (real->double-flonum (cairo_matrix_t-x0 cm))
            (real->double-flonum (cairo_matrix_t-y0 cm))))

;; Writes a 3x3 row-major SkMatrix
(define (write-sk-matrix! p m)
  (ptr-set! p _float 0 (m-xx m))
  (ptr-set! p _float 1 (m-xy m))
  (ptr-set! p _float 2 (m-x0 m))
  (ptr-set! p _float 3 (m-yx m))
  (ptr-set! p _float 4 (m-yy m))
  (ptr-set! p _float 5 (m-y0 m))
  (ptr-set! p _float 6 0.0)
  (ptr-set! p _float 7 0.0)
  (ptr-set! p _float 8 1.0)
  p)

;; Writes a column-major 4x4 SkM44
(define (write-sk-m44! p m)
  (memset p 0 M44-SIZE)
  (ptr-set! p _float 0 (m-xx m))
  (ptr-set! p _float 1 (m-yx m))
  (ptr-set! p _float 4 (m-xy m))
  (ptr-set! p _float 5 (m-yy m))
  (ptr-set! p _float 10 1.0)
  (ptr-set! p _float 12 (m-x0 m))
  (ptr-set! p _float 13 (m-y0 m))
  (ptr-set! p _float 15 1.0)
  p)

;;;
;;; Surfaces
;;;

;; An `sksurface` records drawing for an alpha group, like a Cairo recording surface: drawing
;; is recorded as a Skia picture, which is composited when the group ends. Compared to an
;; offscreen raster surface, that avoids allocating, clearing, and compositing a full-size
;; buffer when the group's content covers only part of the target.
(struct sksurface ([recorder #:mutable]  ; picture recorder, while recording
                   canvas                ; recording canvas
                   [picture #:mutable]   ; recorded picture, after recording
                   width height
                   gpu))                 ; GPU context of the target that the group is for, or #f

;; Ends recording, if needed, and returns the picture
(define (sksurface-finish! s)
  (or (sksurface-picture s)
      (let ([pic (sk_picture_recorder_end_recording (sksurface-recorder s))])
        (set-sksurface-picture! s pic)
        pic)))

;; Renders a group into a new image, for uses other than compositing it; the image is a texture
;; image if the group is for a GPU target
(define (sksurface-image s)
  (define pic (sksurface-finish! s))
  (if (sksurface-gpu s)
      (gpu-picture-image (sksurface-gpu s) pic (sksurface-width s) (sksurface-height s))
      (raster-picture-image pic s)))

(define (raster-picture-image pic s)
  (set-image-info! scratch-info (sksurface-width s) (sksurface-height s)
                   SK-COLOR-TYPE-BGRA-8888 SK-ALPHA-TYPE-PREMUL)
  (define surf (sk_surface_new_raster scratch-info 0 #f))
  (sk_canvas_draw_picture (sk_surface_get_canvas surf) pic #f #f)
  (begin0
    (sk_surface_new_image_snapshot surf)
    (sk_surface_unref surf)))

(define (skia-image-surface-supported? s)
  (or (rsurface? s)
      (gsurface? s)
      (cairo-image-surface-supported? s)))

(define (cairo-image-surface-supported? s)
  (and (= (c:surface_get_type s) CAIRO_SURFACE_TYPE_IMAGE)
       (let ([fmt (c:image_surface_get_format s)])
         (or (= fmt CAIRO_FORMAT_ARGB32)
             (= fmt CAIRO_FORMAT_RGB24)))
       (c:image_surface_get_data s)
       (not (system-big-endian?))
       #t))

;; Wraps a supported image surface's memory as a Skia surface
(define (make-sk-surface-for-image-surface s)
  (define-values (data w h stride format) (image-surface-layout s))
  (set-image-info! scratch-info w h
                   SK-COLOR-TYPE-BGRA-8888
                   (if (= format CAIRO_FORMAT_ARGB32)
                       SK-ALPHA-TYPE-PREMUL
                       SK-ALPHA-TYPE-OPAQUE))
  (sk_surface_new_raster_direct scratch-info data stride #f #f #f))

;; Flushes and returns the memory layout of a Racket-allocated surface or a Cairo image
;; surface
(define (image-surface-layout s)
  (cond
    [(rsurface? s)
     (rsurface-flush! s)
     (values (rsurface-data s) (rsurface-width s) (rsurface-height s)
             (rsurface-stride s) (rsurface-format s))]
    [else
     (c:surface_flush s)
     (values (c:image_surface_get_data s)
             (c:image_surface_get_width s) (c:image_surface_get_height s)
             (c:image_surface_get_stride s) (c:image_surface_get_format s))]))

(define (surface-reference! s)
  (if (rsurface? s) (rsurface-reference! s) (c:surface_reference s)))

(define (surface-destroy! s)
  (if (rsurface? s) (rsurface-destroy! s) (c:surface_destroy s)))

;; Contexts and group surfaces are registered for finalization, like Cairo
;; objects in racket/draw, so that dropping one without destroying it does not
;; leak native resources
(define cairo_surface_destroy
  ((deallocator)
   (lambda (s)
     (when (sksurface? s)
       (define pic (sksurface-finish! s))
       (define rec (sksurface-recorder s))
       (when rec
         (set-sksurface-recorder! s #f)
         (sk_picture_unref pic)
         (sk_picture_recorder_delete rec))))))

(define (cairo_surface_create_similar s content w h)
  ;; Used for small pattern tiles; a Cairo image surface works as a source for either backend
  (c:image_surface_create CAIRO_FORMAT_ARGB32 w h))

(define (cairo_recording_surface_ink_extents s)
  (values #f #f #f #f))

;;;
;;; Graphics state
;;;

(struct gstate (m              ; CTM
                src            ; 'color or 'pattern
                r g b a        ; color source
                pattern        ; pattern source (see "../pattern.rkt"), or #f
                pattern-m      ; CTM when pattern was installed
                op aa fill-rule
                line-width cap join miter dash dash-offset
                clips)         ; list of (vector sk-path aa?) applied at this level
  #:mutable)

(define (fresh-gstate)
  (gstate (identity-m) 'color 0.0 0.0 0.0 1.0 #f #f
          CAIRO_OPERATOR_OVER 0 CAIRO_FILL_RULE_WINDING
          2.0 CAIRO_LINE_CAP_BUTT CAIRO_LINE_JOIN_MITER 10.0 #f 0.0
          '()))

(define (copy-gstate g)
  (gstate (flvector-copy (gstate-m g))
          (gstate-src g) (gstate-r g) (gstate-g g) (gstate-b g) (gstate-a g)
          (gstate-pattern g) (gstate-pattern-m g)
          (gstate-op g) (gstate-aa g) (gstate-fill-rule g)
          (gstate-line-width g) (gstate-cap g) (gstate-join g) (gstate-miter g)
          (gstate-dash g) (gstate-dash-offset g)
          '()))

(define (release-gstate! g)
  (set-gstate-pattern! g #f)
  (for ([c (in-list (gstate-clips g))])
    (sk_path_delete (vector-ref c 0)))
  (set-gstate-clips! g '()))

;;;
;;; Contexts
;;;

(struct skcr ([canvas #:mutable]  ; changes at each page of a document
              sk-surface         ; owned Skia surface
              target             ; Cairo surface (referenced) or sksurface
              [base-count #:mutable] ; canvas save count before our base save
              paint              ; scratch paint
              path               ; current path in device space
              scratch-path
              [state #:mutable]
              [stack #:mutable]  ; saved gstates, innermost first
              [has-point? #:mutable]
              [cx #:mutable] [cy #:mutable]   ; current point, device space
              [sx #:mutable] [sy #:mutable]   ; subpath start, device space
              [dirty? #:mutable]
              [closed? #:mutable]
              ;; Whether the current subpath has segments and is not closed, and whether
              ;; an earlier subpath was left open; Skia's hairline renderer can apply caps
              ;; to closed contours, so caps are dropped when no subpath is open
              [cur-open? #:mutable]
              [any-open? #:mutable]))

(define (make-skcr sk-surface target [canvas (sk_surface_get_canvas sk-surface)])
  (define base (sk_canvas_get_save_count canvas))
  (sk_canvas_save canvas)
  (define paint (sk_paint_new))
  (skcr canvas sk-surface target base paint (sk_path_new) (sk_path_new)
        (fresh-gstate) '() #f 0.0 0.0 0.0 0.0 #f #f #f #f))

(define skia-create-for-image-surface
  ((allocator (lambda (cr) (destroy-skcr! cr)))
   (lambda (s)
     (cond
       [(gsurface? s)
        ;; The context uses the gsurface's Skia surface, which the reference keeps alive
        (gsurface-reference! s)
        (make-skcr (gsurface-sk s) s)]
       [else
        (surface-reference! s)
        (make-skcr (make-sk-surface-for-image-surface s) s)]))))

;; An offscreen surface with the same pixel size as `cr`'s target, for an alpha group
(define skia-create-group-surface
  ((allocator cairo_surface_destroy)
   (lambda (cr)
     (define-values (w h) (skcr-target-size cr))
     (define rec (sk_picture_recorder_new))
     (ptr-set! scratch-rect _float 0 0.0)
     (ptr-set! scratch-rect _float 1 0.0)
     (ptr-set! scratch-rect _float 2 (->fl w))
     (ptr-set! scratch-rect _float 3 (->fl h))
     (define canvas (sk_picture_recorder_begin_recording rec scratch-rect))
     (sksurface rec canvas #f w h (skcr-gpu cr)))))

;; Returns the GPU context of the target that `cr` draws to, possibly through groups, or #f
(define (skcr-gpu cr)
  (define t (skcr-target cr))
  (cond
    [(gsurface? t) (gsurface-context t)]
    [(sksurface? t) (sksurface-gpu t)]
    [else #f]))

;; Bracket a sequence of drawing operations with `cr`, so that a GPU context that needs to be
;; current for drawing is current (see "gpu.rkt")
(define (skia-cr-enter! cr)
  (define gpu (skcr-gpu cr))
  (when gpu (gpu-enter! gpu)))

(define (skia-cr-leave! cr)
  (define gpu (skcr-gpu cr))
  (when gpu (gpu-leave! gpu)))

(define (skcr-target-size cr)
  (define t (skcr-target cr))
  (cond
    [(sksurface? t) (values (sksurface-width t) (sksurface-height t))]
    [(gsurface? t) (values (gsurface-width t) (gsurface-height t))]
    [(skdoc? t) (values (inexact->exact (ceiling (skdoc-width t)))
                        (inexact->exact (ceiling (skdoc-height t))))]
    [(rsurface? t) (values (rsurface-width t) (rsurface-height t))]
    [else (values (c:image_surface_get_width t) (c:image_surface_get_height t))]))

;; Only for sksurfaces; Cairo surfaces are handled by Cairo. The context borrows the
;; sksurface's Skia surface, which `cairo_surface_destroy` releases, so the context
;; keeps the sksurface reachable.
(define cairo_create
  ((allocator (lambda (cr) (destroy-skcr! cr)))
   (lambda (s)
     (make-skcr #f s (sksurface-canvas s)))))

(define cairo_destroy
  ((deallocator)
   (lambda (cr)
     (destroy-skcr! cr))))

(define (destroy-skcr! cr)
  (unless (skcr-closed? cr)
    (set-skcr-closed?! cr #t)
    (skia-cr-release! cr)
    (define t (skcr-target cr))
    ;; A recording canvas is no longer usable after its recording ends
    (unless (or (and (sksurface? t) (sksurface-picture t))
                (and (skdoc? t) (not (skdoc-recorder t))))
      (sk_canvas_restore_to_count (skcr-canvas cr) (skcr-base-count cr)))
    (release-gstate! (skcr-state cr))
    (for ([g (in-list (skcr-stack cr))]) (release-gstate! g))
    (set-skcr-stack! cr '())
    (sk_paint_delete (skcr-paint cr))
    (sk_path_delete (skcr-path cr))
    (sk_path_delete (skcr-scratch-path cr))
    (cond
      [(sksurface? t) (void)]
      [(skdoc? t) (skdoc-discard! t)]
      [(gsurface? t) (gsurface-destroy! t)]
      [else
       (sk_surface_unref (skcr-sk-surface cr))
       (surface-destroy! t)])))

;; Called when a drawing context releases the context after drawing: tell Cairo that the
;; target's pixels changed outside of Cairo.
(define (skia-cr-release! cr)
  (when (skcr-dirty? cr)
    (set-skcr-dirty?! cr #f)
    (define t (skcr-target cr))
    (cond
      [(sksurface? t) (void)]
      [(gsurface? t) (void)]
      [(skdoc? t) (set-skdoc-page-dirty?! t #t)]
      [(rsurface? t) (rsurface-mark-dirty! t)]
      [else (c:surface_mark_dirty t)])))

(define (skcr-dirty! cr) (set-skcr-dirty?! cr #t))

(define (cairo_get_target cr) (skcr-target cr))

(define (cairo_show_page cr)
  (define t (skcr-target cr))
  (when (skdoc? t)
    ;; Attribute pending drawing to the page that is ending
    (skia-cr-release! cr)
    (skdoc-end-page! t)
    (skcr-switch-canvas! cr (skdoc-start-page! t))))

;;;
;;; Documents
;;;

;; A document target accumulates pages for PDF or SVG output. Each page is recorded as a
;; picture, and the output is generated when the document is finished. Like Cairo, an
;; explicitly shown page is always included, while a final page is included only if
;; something was drawn on it (or if it would be the only page).
(struct skdoc (kind                    ; 'pdf or 'svg
               width height            ; page size in points
               [recorder #:mutable]    ; current page's recorder, or #f when finished
               [page-dirty? #:mutable] ; whether anything has been drawn on the current page
               [pages #:mutable]))     ; recorded pictures, most recent first

(define (skdoc-start-page! d)
  (define rec (sk_picture_recorder_new))
  (ptr-set! scratch-rect _float 0 0.0)
  (ptr-set! scratch-rect _float 1 0.0)
  (ptr-set! scratch-rect _float 2 (skdoc-width d))
  (ptr-set! scratch-rect _float 3 (skdoc-height d))
  (set-skdoc-recorder! d rec)
  (set-skdoc-page-dirty?! d #f)
  (sk_picture_recorder_begin_recording rec scratch-rect))

(define (skdoc-end-page! d)
  (define rec (skdoc-recorder d))
  (set-skdoc-pages! d (cons (sk_picture_recorder_end_recording rec) (skdoc-pages d)))
  (sk_picture_recorder_delete rec)
  (set-skdoc-recorder! d #f))

(define (skdoc-discard! d)
  (define rec (skdoc-recorder d))
  (when rec
    (sk_picture_unref (sk_picture_recorder_end_recording rec))
    (sk_picture_recorder_delete rec)
    (set-skdoc-recorder! d #f))
  (for-each sk_picture_unref (skdoc-pages d))
  (set-skdoc-pages! d '()))

;; Moves a context to a new canvas, re-establishing the saved states and clipping regions;
;; transformations are kept in the context, not the canvas
(define (skcr-switch-canvas! cr canvas)
  (set-skcr-canvas! cr canvas)
  (set-skcr-base-count! cr (sk_canvas_get_save_count canvas))
  (for ([g (in-list (append (reverse (skcr-stack cr)) (list (skcr-state cr))))])
    (sk_canvas_save canvas)
    (for ([c (in-list (reverse (gstate-clips g)))])
      (sk_canvas_clip_path_with_operation canvas (vector-ref c 0) SK-CLIP-INTERSECT (vector-ref c 1)))))

;; Creates a context for a document with pages of the given size in points
(define skia-create-document
  ((allocator (lambda (cr) (destroy-skcr! cr)))
   (lambda (kind w h)
     (define d (skdoc kind (real->double-flonum w) (real->double-flonum h) #f #f '()))
     (make-skcr #f d (skdoc-start-page! d)))))

;; Ends the document and returns its content as a byte string; the context must not be used
;; to draw afterward
(define (skia-finish-document cr)
  (define d (skcr-target cr))
  (skia-cr-release! cr)
  (sk_canvas_restore_to_count (skcr-canvas cr) (skcr-base-count cr))
  (define keep-last? (or (skdoc-page-dirty? d) (null? (skdoc-pages d))))
  (skdoc-end-page! d)
  (unless keep-last?
    (sk_picture_unref (car (skdoc-pages d)))
    (set-skdoc-pages! d (cdr (skdoc-pages d))))
  (define pages (reverse (skdoc-pages d)))
  (begin0
    (case (skdoc-kind d)
      [(pdf) (pdf-bytes d pages)]
      [else (svg-bytes d pages)])
    (skdoc-discard! d)))

(define (call-with-memory-stream proc)
  (define stream (sk_dynamicmemorywstream_new))
  (proc stream)
  (define data (sk_dynamicmemorywstream_detach_as_data stream))
  (sk_dynamicmemorywstream_destroy stream)
  (define n (sk_data_get_size data))
  (define bstr (make-bytes n))
  (memcpy bstr (sk_data_get_data data) n)
  (sk_data_unref data)
  bstr)

(define (pdf-bytes d pages)
  (call-with-memory-stream
   (lambda (stream)
     ;; 72 DPI matches Cairo's fallback resolution, and quality 101 means lossless images
     (define md (make-sk-pdf-metadata #f #f #f #f #f #f #f #f 72.0 #f 101))
     (define doc (sk_document_create_pdf_from_stream_with_metadata stream md))
     (for ([pic (in-list pages)])
       (define canvas (sk_document_begin_page doc (skdoc-width d) (skdoc-height d) #f))
       (sk_canvas_draw_picture canvas pic #f #f)
       (sk_document_end_page doc))
     (sk_document_close doc)
     (sk_document_unref doc))))

;; Like Cairo, multiple pages are written as an SVG 1.2 page set
(define (svg-bytes d pages)
  (define (page-svg pic)
    (call-with-memory-stream
     (lambda (stream)
       (ptr-set! scratch-rect _float 0 0.0)
       (ptr-set! scratch-rect _float 1 0.0)
       (ptr-set! scratch-rect _float 2 (skdoc-width d))
       (ptr-set! scratch-rect _float 3 (skdoc-height d))
       (define canvas (sk_svgcanvas_create_with_stream scratch-rect stream))
       (sk_canvas_draw_picture canvas pic #f #f)
       ;; Destroying the canvas completes the SVG output
       (sk_canvas_destroy canvas))))
  (cond
    [(= 1 (length pages)) (page-svg (car pages))]
    [else
     (define-values (head bodies)
       (for/fold ([head #f] [bodies '()]) ([pic (in-list pages)]
                                           [i (in-naturals 1)])
         ;; Skia numbers resources such as gradients separately for each page
         (define bstr (prefix-svg-ids (page-svg pic)
                                      (string->bytes/utf-8 (format "page~a-" i))))
         ;; Split "<?xml ...?><svg ...>" from the content and "</svg>"
         (define m (regexp-match-positions #rx#"<svg[^>]*>" bstr))
         (define end (caar (or (regexp-match-positions #rx#"</svg>[ \r\n]*$" bstr)
                               (list (cons (bytes-length bstr) #f)))))
         (values (or head (subbytes bstr 0 (cdar m)))
                 (cons (subbytes bstr (cdar m) end) bodies))))
     (apply bytes-append
            head
            #"<pageSet>"
            (append (for/list ([b (in-list (reverse bodies))])
                      (bytes-append #"<page>" b #"</page>"))
                    (list #"</pageSet></svg>\n")))]))

;; Adds `prefix` to every resource identifier defined in `bstr`, which is SVG generated by Skia,
;; and to the references to those identifiers. Skia escapes quotes in text, so only attributes
;; match the attribute pattern.
(define (prefix-svg-ids bstr prefix)
  (define ids (for/hash ([id (in-list (regexp-match* #rx#" id=\"([^\"]+)\"" bstr
                                                     #:match-select cadr))])
                (values id #t)))
  (define (rename id) (if (hash-ref ids id #f) (bytes-append prefix id) id))
  (regexp-replace*
   #rx#"([A-Za-z_][A-Za-z0-9_.:-]*)=\"([^\"]*)\"" bstr
   (lambda (whole name value)
     (define new-value
       (cond
         [(bytes=? name #"id") (rename value)]
         [(or (bytes=? name #"href") (bytes=? name #"xlink:href"))
          (if (and (positive? (bytes-length value)) (eqv? (bytes-ref value 0) (char->integer #\#)))
              (bytes-append #"#" (rename (subbytes value 1)))
              value)]
         [else
          (regexp-replace* #rx#"url\\(#([^)]*)\\)" value
                           (lambda (all id) (bytes-append #"url(#" (rename id) #")")))]))
     (bytes-append name #"=\"" new-value #"\""))))

;;;
;;; Save, restore, and transformations
;;;

(define (cairo_save cr)
  (sk_canvas_save (skcr-canvas cr))
  (set-skcr-stack! cr (cons (skcr-state cr) (skcr-stack cr)))
  (set-skcr-state! cr (copy-gstate (skcr-state cr))))

(define (cairo_restore cr)
  (define stack (skcr-stack cr))
  (unless (null? stack)
    (sk_canvas_restore (skcr-canvas cr))
    (release-gstate! (skcr-state cr))
    (set-skcr-state! cr (car stack))
    (set-skcr-stack! cr (cdr stack))))

(define (skcr-ctm cr) (gstate-m (skcr-state cr)))

(define (set-ctm! cr m) (set-gstate-m! (skcr-state cr) m))

(define (cairo_identity_matrix cr) (set-ctm! cr (identity-m)))

(define (cairo_translate cr tx ty)
  (define m (skcr-ctm cr))
  (define x (real->double-flonum tx))
  (define y (real->double-flonum ty))
  (set-ctm! cr (flvector (m-xx m) (m-yx m) (m-xy m) (m-yy m)
                         (fl+ (fl+ (fl* (m-xx m) x) (fl* (m-xy m) y)) (m-x0 m))
                         (fl+ (fl+ (fl* (m-yx m) x) (fl* (m-yy m) y)) (m-y0 m)))))

(define (cairo_scale cr sx sy)
  (define m (skcr-ctm cr))
  (define x (real->double-flonum sx))
  (define y (real->double-flonum sy))
  (set-ctm! cr (flvector (fl* (m-xx m) x) (fl* (m-yx m) x)
                         (fl* (m-xy m) y) (fl* (m-yy m) y)
                         (m-x0 m) (m-y0 m))))

(define (cairo_rotate cr angle)
  (define a (real->double-flonum angle))
  (define c (flcos a))
  (define s (flsin a))
  (set-ctm! cr (m-compose (skcr-ctm cr) (flvector c s (fl- 0.0 s) c 0.0 0.0))))

(define (cairo_transform cr cm)
  (set-ctm! cr (m-compose (skcr-ctm cr) (cairo-matrix->m cm))))

(define (cairo_set_matrix cr cm)
  (set-ctm! cr (cairo-matrix->m cm)))

(define (cairo_get_matrix cr cm)
  (define m (skcr-ctm cr))
  (set-cairo_matrix_t-xx! cm (m-xx m))
  (set-cairo_matrix_t-yx! cm (m-yx m))
  (set-cairo_matrix_t-xy! cm (m-xy m))
  (set-cairo_matrix_t-yy! cm (m-yy m))
  (set-cairo_matrix_t-x0! cm (m-x0 m))
  (set-cairo_matrix_t-y0! cm (m-y0 m)))

(define (skcr-user->device cr x y)
  (define m (skcr-ctm cr))
  (values (fl+ (fl+ (fl* (m-xx m) x) (fl* (m-xy m) y)) (m-x0 m))
          (fl+ (fl+ (fl* (m-yx m) x) (fl* (m-yy m) y)) (m-y0 m))))

;;;
;;; Paths
;;;

(define (cairo_new_path cr)
  (sk_path_rewind (skcr-path cr))
  (set-skcr-has-point?! cr #f)
  (set-skcr-cur-open?! cr #f)
  (set-skcr-any-open?! cr #f))

(define (device-move-to! cr dx dy)
  (sk_path_move_to (skcr-path cr) dx dy)
  (when (skcr-cur-open? cr)
    (set-skcr-any-open?! cr #t)
    (set-skcr-cur-open?! cr #f))
  (set-skcr-has-point?! cr #t)
  (set-skcr-cx! cr dx) (set-skcr-cy! cr dy)
  (set-skcr-sx! cr dx) (set-skcr-sy! cr dy))

(define (device-line-to! cr dx dy)
  (sk_path_line_to (skcr-path cr) dx dy)
  (set-skcr-cur-open?! cr #t)
  (set-skcr-cx! cr dx) (set-skcr-cy! cr dy))

(define (cairo_move_to cr x y)
  (define-values (dx dy) (skcr-user->device cr (real->double-flonum x) (real->double-flonum y)))
  (device-move-to! cr dx dy))

(define (cairo_line_to cr x y)
  (define-values (dx dy) (skcr-user->device cr (real->double-flonum x) (real->double-flonum y)))
  (if (skcr-has-point? cr)
      (device-line-to! cr dx dy)
      (device-move-to! cr dx dy)))

(define (cairo_curve_to cr x1 y1 x2 y2 x3 y3)
  (define-values (dx1 dy1) (skcr-user->device cr (real->double-flonum x1) (real->double-flonum y1)))
  (define-values (dx2 dy2) (skcr-user->device cr (real->double-flonum x2) (real->double-flonum y2)))
  (define-values (dx3 dy3) (skcr-user->device cr (real->double-flonum x3) (real->double-flonum y3)))
  (unless (skcr-has-point? cr)
    (device-move-to! cr dx1 dy1))
  (sk_path_cubic_to (skcr-path cr) dx1 dy1 dx2 dy2 dx3 dy3)
  (set-skcr-cur-open?! cr #t)
  (set-skcr-cx! cr dx3) (set-skcr-cy! cr dy3))

(define (cairo_close_path cr)
  (when (skcr-has-point? cr)
    (sk_path_close (skcr-path cr))
    (set-skcr-cur-open?! cr #f)
    (set-skcr-cx! cr (skcr-sx cr))
    (set-skcr-cy! cr (skcr-sy cr))))

(define (cairo_rectangle cr x y w h)
  (define fx (real->double-flonum x))
  (define fy (real->double-flonum y))
  (define fw (real->double-flonum w))
  (define fh (real->double-flonum h))
  (cairo_move_to cr fx fy)
  (cairo_line_to cr (fl+ fx fw) fy)
  (cairo_line_to cr (fl+ fx fw) (fl+ fy fh))
  (cairo_line_to cr fx (fl+ fy fh))
  (cairo_close_path cr))

;; Adds an arc as cubic Bezier segments of at most 90 degrees, built in user space
(define (add-arc! cr xc yc r a1 a2)
  (define total (fl- a2 a1))
  (define n (max 1 (exact-ceiling (fl/ (flabs total) (fl/ pi 2.0)))))
  (define step (fl/ total (->fl n)))
  (define h (fl* (fl/ 4.0 3.0) (fltan (fl/ step 4.0))))
  (define (pt t) (values (fl+ xc (fl* r (flcos t))) (fl+ yc (fl* r (flsin t)))))
  (let-values ([(x0 y0) (pt a1)])
    (if (skcr-has-point? cr)
        (cairo_line_to cr x0 y0)
        (cairo_move_to cr x0 y0)))
  (for ([i (in-range n)])
    (define t0 (fl+ a1 (fl* step (->fl i))))
    (define t1 (fl+ t0 step))
    (define c0 (flcos t0)) (define s0 (flsin t0))
    (define c1 (flcos t1)) (define s1 (flsin t1))
    (cairo_curve_to cr
                    (fl+ xc (fl* r (fl- c0 (fl* h s0))))
                    (fl+ yc (fl* r (fl+ s0 (fl* h c0))))
                    (fl+ xc (fl* r (fl+ c1 (fl* h s1))))
                    (fl+ yc (fl* r (fl- s1 (fl* h c1))))
                    (fl+ xc (fl* r c1))
                    (fl+ yc (fl* r s1)))))

(define (cairo_arc cr xc yc radius angle1 angle2)
  (define a1 (real->double-flonum angle1))
  (define a2 (let loop ([a2 (real->double-flonum angle2)])
               (if (a2 . fl< . a1) (loop (fl+ a2 (fl* 2.0 pi))) a2)))
  (add-arc! cr (real->double-flonum xc) (real->double-flonum yc) (real->double-flonum radius) a1 a2))

(define (cairo_arc_negative cr xc yc radius angle1 angle2)
  (define a1 (real->double-flonum angle1))
  (define a2 (let loop ([a2 (real->double-flonum angle2)])
               (if (a2 . fl> . a1) (loop (fl- a2 (fl* 2.0 pi))) a2)))
  (add-arc! cr (real->double-flonum xc) (real->double-flonum yc) (real->double-flonum radius) a1 a2))

;;;
;;; Sources and paints
;;;

(define (cairo_set_source_rgba cr r g b a)
  (define st (skcr-state cr))
  (drop-pattern! st)
  (set-gstate-src! st 'color)
  (set-gstate-r! st (real->double-flonum r))
  (set-gstate-g! st (real->double-flonum g))
  (set-gstate-b! st (real->double-flonum b))
  (set-gstate-a! st (real->double-flonum a)))

(define (cairo_set_source_rgb cr r g b)
  (cairo_set_source_rgba cr r g b 1.0))

;; Source patterns are Racket values that are not reference-counted
(define (drop-pattern! st)
  (set-gstate-pattern! st #f))

(define (cairo_set_source cr p)
  (cond
    [(eq? (rpattern-kind p) 'solid)
     (define g (rpattern-geometry p))
     (cairo_set_source_rgba cr (vector-ref g 0) (vector-ref g 1) (vector-ref g 2) (vector-ref g 3))]
    [else
     (define st (skcr-state cr))
     (set-gstate-src! st 'pattern)
     (set-gstate-pattern! st p)
     (set-gstate-pattern-m! st (flvector-copy (gstate-m st)))]))

;; The surface is a Cairo surface or an `sksurface`. Unlike a pattern from
;; `cairo_pattern_create_for_surface`, the pattern does not reference a Cairo surface, which
;; avoids finalization overhead for each bitmap drawn; racket/draw installs a new source before
;; drawing, so the surface is not used after the bitmap that owns it is gone.
(define (cairo_set_source_surface cr s x y)
  (cairo_set_source cr (rpattern 'surface (vector s) '() CAIRO_EXTEND_NONE CAIRO_FILTER_GOOD
                                 (make-cairo_matrix_t 1.0 0.0 0.0 1.0
                                                      (- (real->double-flonum x))
                                                      (- (real->double-flonum y))))))

(define (cairo_get_source cr)
  (define st (skcr-state cr))
  (case (gstate-src st)
    [(color) (make-solid-pattern (gstate-r st) (gstate-g st) (gstate-b st) (gstate-a st))]
    [else (gstate-pattern st)]))

(define (cairo_set_operator cr op) (set-gstate-op! (skcr-state cr) op))
(define (cairo_set_antialias cr aa) (set-gstate-aa! (skcr-state cr) aa))
(define (cairo_set_fill_rule cr r) (set-gstate-fill-rule! (skcr-state cr) r))
(define (cairo_set_line_width cr w) (set-gstate-line-width! (skcr-state cr) (real->double-flonum w)))
(define (cairo_set_line_cap cr c) (set-gstate-cap! (skcr-state cr) c))
(define (cairo_set_line_join cr j) (set-gstate-join! (skcr-state cr) j))
(define (cairo_set_miter_limit cr m) (set-gstate-miter! (skcr-state cr) (real->double-flonum m)))
(define (cairo_set_dash cr dashes offset)
  (define st (skcr-state cr))
  (define n (vector-length dashes))
  (cond
    [(or (zero? n) (for/and ([d (in-vector dashes)]) (zero? d)))
     (set-gstate-dash! st #f)]
    [else
     (set-gstate-dash! st (for/vector #:length n ([d (in-vector dashes)]) (real->double-flonum d)))
     (set-gstate-dash-offset! st (real->double-flonum offset))]))

(define op-table
  (let ([v (make-vector 64 SK-BLEND-SRC-OVER)])
    (for ([pr (in-list
               (list (cons CAIRO_OPERATOR_CLEAR SK-BLEND-CLEAR)
                     (cons CAIRO_OPERATOR_SOURCE SK-BLEND-SRC)
                     (cons CAIRO_OPERATOR_OVER SK-BLEND-SRC-OVER)
                     (cons CAIRO_OPERATOR_IN SK-BLEND-SRC-IN)
                     (cons CAIRO_OPERATOR_OUT SK-BLEND-SRC-OUT)
                     (cons CAIRO_OPERATOR_ATOP SK-BLEND-SRC-ATOP)
                     (cons CAIRO_OPERATOR_DEST SK-BLEND-DST)
                     (cons CAIRO_OPERATOR_DEST_OVER SK-BLEND-DST-OVER)
                     (cons CAIRO_OPERATOR_DEST_IN SK-BLEND-DST-IN)
                     (cons CAIRO_OPERATOR_DEST_OUT SK-BLEND-DST-OUT)
                     (cons CAIRO_OPERATOR_DEST_ATOP SK-BLEND-DST-ATOP)
                     (cons CAIRO_OPERATOR_XOR SK-BLEND-XOR)
                     (cons CAIRO_OPERATOR_ADD SK-BLEND-PLUS)
                     (cons CAIRO_OPERATOR_SATURATE SK-BLEND-PLUS)
                     (cons CAIRO_OPERATOR_MULTIPLY SK-BLEND-MULTIPLY)
                     (cons CAIRO_OPERATOR_SCREEN SK-BLEND-SCREEN)
                     (cons CAIRO_OPERATOR_OVERLAY SK-BLEND-OVERLAY)
                     (cons CAIRO_OPERATOR_DARKEN SK-BLEND-DARKEN)
                     (cons CAIRO_OPERATOR_LIGHTEN SK-BLEND-LIGHTEN)
                     (cons CAIRO_OPERATOR_COLOR_DODGE SK-BLEND-COLOR-DODGE)
                     (cons CAIRO_OPERATOR_COLOR_BURN SK-BLEND-COLOR-BURN)
                     (cons CAIRO_OPERATOR_HARD_LIGHT SK-BLEND-HARD-LIGHT)
                     (cons CAIRO_OPERATOR_SOFT_LIGHT SK-BLEND-SOFT-LIGHT)
                     (cons CAIRO_OPERATOR_DIFFERENCE SK-BLEND-DIFFERENCE)
                     (cons CAIRO_OPERATOR_EXCLUSION SK-BLEND-EXCLUSION)
                     (cons CAIRO_OPERATOR_HSL_HUE SK-BLEND-HUE)
                     (cons CAIRO_OPERATOR_HSL_SATURATION SK-BLEND-SATURATION)
                     (cons CAIRO_OPERATOR_HSL_COLOR SK-BLEND-COLOR)
                     (cons CAIRO_OPERATOR_HSL_LUMINOSITY SK-BLEND-LUMINOSITY)))])
      (vector-set! v (car pr) (cdr pr)))
    v))

(define (byte v) (max 0 (min 255 (exact-round (fl* 255.0 v)))))
(define (argb a r g b)
  (bitwise-ior (arithmetic-shift (byte a) 24)
               (arithmetic-shift (byte r) 16)
               (arithmetic-shift (byte g) 8)
               (byte b)))

;; Configures the context's paint for drawing with the current source, operator, and
;; antialiasing. `canvas-m` is the matrix that will be installed on the canvas for the
;; draw (#f for identity), which a pattern's local matrix must account for. Returns a shader
;; to unref after drawing, or #f.
(define (skcr-install-paint! cr style alpha canvas-m)
  (define st (skcr-state cr))
  (define paint (skcr-paint cr))
  (sk_paint_set_style paint style)
  (sk_paint_set_antialias paint (not (eqv? (gstate-aa st) CAIRO_ANTIALIAS_NONE)))
  (sk_paint_set_blendmode paint (vector-ref op-table (gstate-op st)))
  (case (gstate-src st)
    [(color)
     (sk_paint_set_shader paint #f)
     (sk_paint_set_color paint (argb (fl* alpha (gstate-a st)) (gstate-r st) (gstate-g st) (gstate-b st)))
     #f]
    [else
     (define shader (source->shader cr st canvas-m))
     (sk_paint_set_shader paint shader)
     (sk_paint_set_color paint (argb alpha 0.0 0.0 0.0))
     shader]))

(define (done-paint! cr shader)
  (when shader
    (sk_paint_set_shader (skcr-paint cr) #f)
    (sk_shader_unref shader)))

;; The local matrix for a pattern shader maps pattern space to the canvas's coordinate space
(define (pattern-local-matrix pattern-ctm pattern-inverse canvas-m)
  (define to-device (m-compose pattern-ctm pattern-inverse))
  (if canvas-m
      (let ([inv (m-invert canvas-m)])
        (if inv (m-compose inv to-device) to-device))
      to-device))

(define (extend->tile e)
  (cond
    [(eqv? e CAIRO_EXTEND_NONE) SK-TILE-DECAL]
    [(eqv? e CAIRO_EXTEND_REPEAT) SK-TILE-REPEAT]
    [(eqv? e CAIRO_EXTEND_REFLECT) SK-TILE-MIRROR]
    [else SK-TILE-CLAMP]))

(define (source->shader cr st canvas-m)
  (define p (gstate-pattern st))
  (define t (skcr-target cr))
  (if (and (skdoc? t) (eq? (skdoc-kind t) 'svg))
      (svg-shader p (gstate-pattern-m st) canvas-m t)
      (pattern->shader p (gstate-pattern-m st) canvas-m (recording? cr) (skcr-gpu cr))))

;; Skia's SVG output supports image and linear-gradient shaders only with an identity local
;; matrix. A linear gradient whose matrix is a similarity transform (rotation, uniform scale,
;; and translation) can be converted to one with an identity matrix; other shaders are
;; rendered as an image that covers the page, at the page's resolution.
(define (svg-shader p pattern-ctm canvas-m d)
  (define local (pattern-local-matrix pattern-ctm (pattern-inverse p) canvas-m))
  (cond
    [(and (m-identity? local)
          (memq (rpattern-kind p) '(linear surface)))
     (pattern->shader p pattern-ctm canvas-m #t)]
    [(and (eq? (rpattern-kind p) 'linear)
          (similarity? local))
     (define g (rpattern-geometry p))
     (define (tx x y) (fl+ (fl+ (fl* (m-xx local) x) (fl* (m-xy local) y)) (m-x0 local)))
     (define (ty x y) (fl+ (fl+ (fl* (m-yx local) x) (fl* (m-yy local) y)) (m-y0 local)))
     (define x0 (vector-ref g 0)) (define y0 (vector-ref g 1))
     (define x1 (vector-ref g 2)) (define y1 (vector-ref g 3))
     (define p2 (rpattern 'linear (vector (tx x0 y0) (ty x0 y0) (tx x1 y1) (ty x1 y1))
                          (rpattern-stops p) (rpattern-extend p) (rpattern-filter p) #f))
     ;; With no pattern matrix and an identity pattern CTM, the local matrix is the inverse
     ;; of `canvas-m`, which is the identity when drawing in device space
     (pattern->shader p2 (identity-m) canvas-m #t)]
    [else (svg-flattened-shader p pattern-ctm canvas-m d)]))

;; A shader that is drawn to a recording canvas is retained by the recorded picture, so it
;; must not refer to memory that the picture does not own
(define (recording? cr)
  (define t (skcr-target cr))
  (or (sksurface? t) (skdoc? t)))

;; Returns the inverse of a pattern's matrix, which maps pattern space to user space
(define (pattern-inverse p)
  (define cm (rpattern-matrix p))
  (or (and cm (m-invert (cairo-matrix->m cm)))
      (identity-m)))

(define (similarity? m)
  (define (close? a b) (< (abs (- a b)) 1e-9))
  (or (and (close? (m-xx m) (m-yy m)) (close? (m-xy m) (- (m-yx m))))
      (and (close? (m-xx m) (- (m-yy m))) (close? (m-xy m) (m-yx m)))))

(define (svg-flattened-shader p pattern-ctm canvas-m d)
  (define device-shader (pattern->shader p pattern-ctm #f #f))
  (define w (inexact->exact (ceiling (skdoc-width d))))
  (define h (inexact->exact (ceiling (skdoc-height d))))
  (set-image-info! scratch-info w h SK-COLOR-TYPE-BGRA-8888 SK-ALPHA-TYPE-PREMUL)
  (define surf (sk_surface_new_raster scratch-info 0 #f))
  (define paint (sk_paint_new))
  (sk_paint_set_shader paint device-shader)
  (sk_canvas_draw_paint (sk_surface_get_canvas surf) paint)
  (sk_paint_delete paint)
  (when device-shader (sk_shader_unref device-shader))
  (define img (sk_surface_new_image_snapshot surf))
  (sk_surface_unref surf)
  ;; The image is in device space; when drawing in user space, the local matrix maps
  ;; device space back to user space, although Skia's SVG output ignores it
  (define local (if canvas-m
                    (or (m-invert canvas-m) (identity-m))
                    (identity-m)))
  (set-sampling! #f)
  (begin0
    (sk_image_make_shader img SK-TILE-DECAL SK-TILE-DECAL scratch-sampling
                          (write-sk-matrix! scratch-matrix local))
    (sk_image_unref img)))

;; `gpu` is the GPU context of the target, if any, which determines how a GPU surface is used
(define (pattern->shader p pattern-ctm canvas-m copy? [gpu #f])
  (define local (pattern-local-matrix pattern-ctm (pattern-inverse p) canvas-m))
  (define g (rpattern-geometry p))
  (define tile (extend->tile (rpattern-extend p)))
  (case (rpattern-kind p)
    [(surface)
     (define s (vector-ref g 0))
     (define filter (rpattern-filter p))
     (define (make-shader img)
       (set-sampling! (or (eqv? filter CAIRO_FILTER_NEAREST) (eqv? filter CAIRO_FILTER_FAST)))
       (sk_image_make_shader img tile tile scratch-sampling
                             (write-sk-matrix! scratch-matrix local)))
     (cond
       [(sksurface? s)
        (define img (sksurface-image s))
        (begin0
          (make-shader img)
          (sk_image_unref img))]
       [(gsurface? s)
        (define img (gsurface-image s gpu))
        (begin0
          (make-shader img)
          (sk_image_unref img))]
       [else (call-with-surface-image s make-shader copy?)])]
    [(linear radial)
     ;; Concentric circles with padding are drawn as a simple radial gradient, which vector
     ;; output (especially SVG) supports better than a general two-point conical gradient.
     ;; Cairo places offset 0 on the inner circle, while a simple radial gradient places it at
     ;; the center, so offsets are remapped.
     (define simple-radial? (and (eq? (rpattern-kind p) 'radial)
                                 (= (vector-ref g 0) (vector-ref g 3))
                                 (= (vector-ref g 1) (vector-ref g 4))
                                 (< 0.0 (vector-ref g 5))
                                 (<= 0.0 (vector-ref g 2) (vector-ref g 5))
                                 (eqv? (rpattern-extend p) CAIRO_EXTEND_PAD)))
     (define inner (if simple-radial? (/ (vector-ref g 2) (vector-ref g 5)) 0.0))
     (define stops (for/list ([st (in-list (reverse (rpattern-stops p)))])
                     (if simple-radial?
                         (let ([v (vector-copy* st)])
                           (vector-set! v 0 (+ inner (* (vector-ref st 0) (- 1.0 inner))))
                           v)
                         st)))
     (define n (length stops))
     (define colors (malloc (* 4 (max n 1)) 'raw))
     (define positions (malloc (* 4 (max n 1)) 'raw))
     (for ([st (in-list stops)] [i (in-naturals)])
       (ptr-set! colors _uint32 i (argb (vector-ref st 4) (vector-ref st 1)
                                        (vector-ref st 2) (vector-ref st 3)))
       (ptr-set! positions _float i (vector-ref st 0)))
     (write-sk-matrix! scratch-matrix local)
     ;; scratch-points holds two points: the line's ends or the circles' centers
     (define radial? (eq? (rpattern-kind p) 'radial))
     (ptr-set! scratch-points _float 0 (vector-ref g 0))
     (ptr-set! scratch-points _float 1 (vector-ref g 1))
     (ptr-set! scratch-points _float 2 (vector-ref g (if radial? 3 2)))
     (ptr-set! scratch-points _float 3 (vector-ref g (if radial? 4 3)))
     (begin0
       (cond
         [(eq? (rpattern-kind p) 'linear)
          (sk_shader_new_linear_gradient scratch-points colors positions n tile scratch-matrix)]
         [simple-radial?
          (sk_shader_new_radial_gradient scratch-points (vector-ref g 5)
                                         colors positions n tile scratch-matrix)]
         [else
          (define r0 (vector-ref g 2))
          (define r1 (vector-ref g 5))
          (sk_shader_new_two_point_conical_gradient scratch-points r0
                                                    (ptr-add scratch-points 8) r1
                                                    colors positions n tile scratch-matrix)])
       (free colors)
       (free positions))]
    [else #f]))

;; Returns an image for a GPU surface: a texture image if it is to be drawn in the surface's own
;; GPU context, a raster copy of its pixels otherwise
(define (gsurface-image s gpu)
  (if (eq? gpu (gsurface-context s))
      (gsurface-snapshot s)
      (gsurface-raster-image s)))

;; Calls `proc` with a Skia image for the pixels of a Racket-allocated surface or a Cairo
;; surface. Unless `copy?` is true, the image shares the pixels when possible, and it is valid
;; only during the call; with `copy?`, the image has its own pixels.
(define (call-with-surface-image s proc [copy? #f])
  (cond
    [(or (rsurface? s)
         (and (= (c:surface_get_type s) CAIRO_SURFACE_TYPE_IMAGE)
              (c:image_surface_get_data s)))
     (define-values (data w h stride fmt) (image-surface-layout s))
     (define-values (ct at)
       (cond
         [(= fmt CAIRO_FORMAT_ARGB32) (values SK-COLOR-TYPE-BGRA-8888 SK-ALPHA-TYPE-PREMUL)]
         [(= fmt CAIRO_FORMAT_RGB24) (values SK-COLOR-TYPE-BGRA-8888 SK-ALPHA-TYPE-OPAQUE)]
         [(= fmt CAIRO_FORMAT_A8) (values SK-COLOR-TYPE-ALPHA-8 SK-ALPHA-TYPE-PREMUL)]
         [else (values #f #f)]))
     (cond
       [ct
        (set-image-info! scratch-info w h ct at)
        (define img
          (if copy?
              (sk_image_new_raster_copy scratch-info data stride)
              (let ([pm (sk_pixmap_new_with_params scratch-info data stride)])
                (begin0
                  (sk_image_new_raster pm #f #f)
                  (sk_pixmap_destructor pm)))))
        (begin0
          (proc img)
          (sk_image_unref img))]
       [else (proc-with-mapped-image s proc)])]
    [else (proc-with-mapped-image s proc)]))

(define (proc-with-mapped-image s proc)
  (define img-s (c:surface_map_to_image s #f))
  (cond
    [(and img-s (= (c:surface_get_type img-s) CAIRO_SURFACE_TYPE_IMAGE)
          (c:image_surface_get_data img-s)
          (memv (c:image_surface_get_format img-s) (list CAIRO_FORMAT_ARGB32 CAIRO_FORMAT_RGB24
                                                         CAIRO_FORMAT_A8)))
     (begin0
       (call-with-surface-image img-s proc)
       (c:surface_unmap_image s img-s))]
    [else
     (when img-s (c:surface_unmap_image s img-s))
     #f]))

;;;
;;; Drawing
;;;

(define (fill-type cr)
  (if (eqv? (gstate-fill-rule (skcr-state cr)) CAIRO_FILL_RULE_EVEN_ODD)
      SK-FILL-EVEN-ODD
      SK-FILL-WINDING))

(define (do-fill cr preserve?)
  (define path (skcr-path cr))
  (sk_path_set_filltype path (fill-type cr))
  (define shader (skcr-install-paint! cr SK-STYLE-FILL 1.0 #f))
  (sk_canvas_draw_path (skcr-canvas cr) path (skcr-paint cr))
  (done-paint! cr shader)
  (set-skcr-dirty?! cr #t)
  (unless preserve? (cairo_new_path cr)))

(define (cairo_fill cr) (do-fill cr #f))
(define (cairo_fill_preserve cr) (do-fill cr #t))

;; Sets up stroke parameters on the context's paint; returns a path effect to unref, or #f
(define (install-stroke! cr)
  (define st (skcr-state cr))
  (define paint (skcr-paint cr))
  (sk_paint_set_stroke_width paint (gstate-line-width st))
  (sk_paint_set_stroke_miter paint (gstate-miter st))
  (sk_paint_set_stroke_cap paint (let ([c (gstate-cap st)])
                                   (cond
                                     [(not (or (skcr-cur-open? cr) (skcr-any-open? cr))) SK-CAP-BUTT]
                                     [(eqv? c CAIRO_LINE_CAP_ROUND) SK-CAP-ROUND]
                                     [(eqv? c CAIRO_LINE_CAP_SQUARE) SK-CAP-SQUARE]
                                     [else SK-CAP-BUTT])))
  (sk_paint_set_stroke_join paint (let ([j (gstate-join st)])
                                    (cond
                                      [(eqv? j CAIRO_LINE_JOIN_ROUND) SK-JOIN-ROUND]
                                      [(eqv? j CAIRO_LINE_JOIN_BEVEL) SK-JOIN-BEVEL]
                                      [else SK-JOIN-MITER])))
  (define dash (gstate-dash st))
  (cond
    [dash
     (define n (vector-length dash))
     (define len (if (odd? n) (* 2 n) n))
     (define p (malloc (* 4 len) 'raw))
     (for ([i (in-range len)])
       (ptr-set! p _float i (vector-ref dash (modulo i n))))
     (define eff (sk_path_effect_create_dash p len (gstate-dash-offset st)))
     (free p)
     (sk_paint_set_path_effect paint eff)
     eff]
    [else #f]))

(define (done-stroke! cr eff)
  (when eff
    (sk_paint_set_path_effect (skcr-paint cr) #f)
    (sk_path_effect_unref eff)))

;; Calls `proc` with the current path in user space and with the canvas matrix set to the
;; CTM, or returns #f if the CTM is not invertible
(define (with-user-canvas-matrix cr proc)
  (define m (skcr-ctm cr))
  (cond
    [(m-identity? m) (proc (skcr-path cr) #f)]
    [else
     (define inv (m-invert m))
     (and inv
          (let ([user-path (skcr-scratch-path cr)])
            (sk_path_rewind user-path)
            (sk_path_transform_to_dest (skcr-path cr) (write-sk-matrix! scratch-matrix inv) user-path)
            (sk_canvas_set_matrix (skcr-canvas cr) (write-sk-m44! scratch-m44 m))
            (begin0
              (proc user-path m)
              (sk_canvas_reset_matrix (skcr-canvas cr)))))]))

(define (do-stroke cr preserve?)
  (unless (fl= (gstate-line-width (skcr-state cr)) 0.0)
    (with-user-canvas-matrix
     cr
     (lambda (path canvas-m)
       (define shader (skcr-install-paint! cr SK-STYLE-STROKE 1.0 canvas-m))
       (define eff (install-stroke! cr))
       (sk_canvas_draw_path (skcr-canvas cr) path (skcr-paint cr))
       (done-stroke! cr eff)
       (done-paint! cr shader)))
    (set-skcr-dirty?! cr #t))
  (unless preserve? (cairo_new_path cr)))

(define (cairo_stroke cr) (do-stroke cr #f))
(define (cairo_stroke_preserve cr) (do-stroke cr #t))

(define (cairo_paint_with_alpha cr alpha)
  (define shader (skcr-install-paint! cr SK-STYLE-FILL (real->double-flonum alpha) #f))
  (define bounds (and (eqv? (gstate-op (skcr-state cr)) CAIRO_OPERATOR_OVER)
                      (source-device-bounds cr)))
  (cond
    [(and (eq? (gstate-src (skcr-state cr)) 'pattern)
          (eq? (rpattern-kind (gstate-pattern (skcr-state cr))) 'surface)
          (sksurface? (vector-ref (rpattern-geometry (gstate-pattern (skcr-state cr))) 0))
          (eqv? (gstate-op (skcr-state cr)) CAIRO_OPERATOR_OVER))
     ;; Composite a recorded group; Skia applies the paint's alpha to the
     ;; picture as a whole, using a layer bounded by the picture's content
     (define st (skcr-state cr))
     (define p (gstate-pattern st))
     (define pic (sksurface-finish! (vector-ref (rpattern-geometry p) 0)))
     (define m (m-compose (gstate-pattern-m st) (pattern-inverse p)))
     (define paint (sk_paint_new))
     (sk_paint_set_color paint (argb (real->double-flonum alpha) 0.0 0.0 0.0))
     (sk_canvas_draw_picture (skcr-canvas cr) pic (write-sk-matrix! scratch-matrix m) paint)
     (sk_paint_delete paint)]
    [(and bounds (recording? cr))
     ;; When drawing is recorded (for a document or an alpha group), draw a non-repeating
     ;; surface as an image, which vector output represents directly
     (draw-source-image cr alpha)]
    [bounds
     ;; Like Cairo, limit painting to the extent of a non-repeating surface
     ;; source, which matters when drawing a bitmap
     (sk_paint_set_antialias (skcr-paint cr) #f)
     (sk_canvas_draw_rect (skcr-canvas cr) bounds (skcr-paint cr))]
    [else
     (sk_canvas_draw_paint (skcr-canvas cr) (skcr-paint cr))])
  (done-paint! cr shader)
  (set-skcr-dirty?! cr #t))

(define (vector-copy* v) (for/vector #:length (vector-length v) ([e (in-vector v)]) e))

;; Draws the current source, a non-repeating surface pattern, as an image
(define (draw-source-image cr alpha)
  (define st (skcr-state cr))
  (define p (gstate-pattern st))
  (define s (vector-ref (rpattern-geometry p) 0))
  (define m (m-compose (gstate-pattern-m st) (pattern-inverse p)))
  (define filter (rpattern-filter p))
  (define canvas (skcr-canvas cr))
  (define paint (sk_paint_new))
  (sk_paint_set_color paint (argb (real->double-flonum alpha) 0.0 0.0 0.0))
  (define (draw img)
    (set-sampling! (or (eqv? filter CAIRO_FILTER_NEAREST) (eqv? filter CAIRO_FILTER_FAST)))
    (sk_canvas_set_matrix canvas (write-sk-m44! scratch-m44 m))
    (sk_canvas_draw_image canvas img 0.0 0.0 scratch-sampling paint)
    (sk_canvas_reset_matrix canvas))
  (cond
    [(sksurface? s)
     (define img (sksurface-image s))
     (draw img)
     (sk_image_unref img)]
    [(gsurface? s)
     (define img (gsurface-image s (skcr-gpu cr)))
     (draw img)
     (sk_image_unref img)]
    [else (call-with-surface-image s draw #t)])
  (sk_paint_delete paint))

;; Returns a rectangle (in `scratch-rect`) that covers the device-space extent of the source
;; if it is a non-repeating surface, #f otherwise
(define (source-device-bounds cr)
  (define st (skcr-state cr))
  (define p (and (eq? (gstate-src st) 'pattern) (gstate-pattern st)))
  (define-values (w h to-device)
    (cond
      [(and p
            (eq? (rpattern-kind p) 'surface)
            (eqv? (rpattern-extend p) CAIRO_EXTEND_NONE))
       (define s (vector-ref (rpattern-geometry p) 0))
       (define-values (w h)
         (cond
           [(sksurface? s) (values (sksurface-width s) (sksurface-height s))]
           [(gsurface? s) (values (gsurface-width s) (gsurface-height s))]
           [(rsurface? s) (values (rsurface-width s) (rsurface-height s))]
           [(= (c:surface_get_type s) CAIRO_SURFACE_TYPE_IMAGE)
            (values (c:image_surface_get_width s) (c:image_surface_get_height s))]
           [else (values #f #f)]))
       (define cm (rpattern-matrix p))
       (define pinv (if cm (m-invert (cairo-matrix->m cm)) (identity-m)))
       (if (and w pinv)
           (values w h (m-compose (gstate-pattern-m st) pinv))
           (values #f #f #f))]
      [else (values #f #f #f)]))
  (and w
       (let ()
         (define fw (->fl w))
         (define fh (->fl h))
         (define (tx x y) (fl+ (fl+ (fl* (m-xx to-device) x) (fl* (m-xy to-device) y)) (m-x0 to-device)))
         (define (ty x y) (fl+ (fl+ (fl* (m-yx to-device) x) (fl* (m-yy to-device) y)) (m-y0 to-device)))
         (define xs (list (tx 0.0 0.0) (tx fw 0.0) (tx 0.0 fh) (tx fw fh)))
         (define ys (list (ty 0.0 0.0) (ty fw 0.0) (ty 0.0 fh) (ty fw fh)))
         ;; Round outward, with a pixel of slack for filtering at the edges
         (ptr-set! scratch-rect _float 0 (fl- (flfloor (apply min xs)) 1.0))
         (ptr-set! scratch-rect _float 1 (fl- (flfloor (apply min ys)) 1.0))
         (ptr-set! scratch-rect _float 2 (fl+ (flceiling (apply max xs)) 1.0))
         (ptr-set! scratch-rect _float 3 (fl+ (flceiling (apply max ys)) 1.0))
         scratch-rect)))

(define (cairo_paint cr) (cairo_paint_with_alpha cr 1.0))

;; Draws the source through the alpha channel of `mask-p`
;; Like Cairo, a mask acts as coverage: where the mask is transparent, the destination is
;; unchanged, whatever the operator. For OVER, that's the same as compositing the source
;; masked by the mask; SOURCE and CLEAR first remove the masked part of the destination, and
;; then SOURCE adds the masked source. (Other operators are not used with a mask by
;; racket/draw, and they are treated like OVER.)
(define (cairo_mask cr mask-p)
  (define canvas (skcr-canvas cr))
  (define st (skcr-state cr))
  (define op (gstate-op st))
  (define (draw-mask! blend)
    (define mask-paint (sk_paint_new))
    (define mask-shader (pattern->shader mask-p (gstate-m st) #f (recording? cr) (skcr-gpu cr)))
    (sk_paint_set_shader mask-paint mask-shader)
    (sk_paint_set_blendmode mask-paint blend)
    (sk_canvas_draw_paint canvas mask-paint)
    (sk_paint_delete mask-paint)
    (when mask-shader (sk_shader_unref mask-shader)))
  (when (or (eqv? op CAIRO_OPERATOR_SOURCE) (eqv? op CAIRO_OPERATOR_CLEAR))
    (draw-mask! SK-BLEND-DST-OUT))
  (unless (eqv? op CAIRO_OPERATOR_CLEAR)
    (define layer-paint (sk_paint_new))
    (sk_paint_set_blendmode layer-paint (if (eqv? op CAIRO_OPERATOR_SOURCE)
                                            SK-BLEND-PLUS
                                            SK-BLEND-SRC-OVER))
    (sk_canvas_save_layer canvas #f layer-paint)
    (sk_paint_delete layer-paint)
    (set-gstate-op! st CAIRO_OPERATOR_OVER)
    (define shader (skcr-install-paint! cr SK-STYLE-FILL 1.0 #f))
    (sk_canvas_draw_paint canvas (skcr-paint cr))
    (done-paint! cr shader)
    (set-gstate-op! st op)
    (draw-mask! SK-BLEND-DST-IN)
    (sk_canvas_restore canvas))
  (set-skcr-dirty?! cr #t))

;;;
;;; Clipping
;;;

(define (do-clip cr preserve?)
  (define path (sk_path_clone (skcr-path cr)))
  (sk_path_set_filltype path (fill-type cr))
  (define aa? (not (eqv? (gstate-aa (skcr-state cr)) CAIRO_ANTIALIAS_NONE)))
  (sk_canvas_clip_path_with_operation (skcr-canvas cr) path SK-CLIP-INTERSECT aa?)
  (define st (skcr-state cr))
  (set-gstate-clips! st (cons (vector path aa?) (gstate-clips st)))
  (unless preserve? (cairo_new_path cr)))

(define (cairo_clip cr) (do-clip cr #f))
(define (cairo_clip_preserve cr) (do-clip cr #t))

;; Removes the current level's clip, keeping clips of enclosing saved states for when they
;; are restored. Skia can only drop clips by restoring, so rebuild the save stack.
(define (cairo_reset_clip cr)
  (define canvas (skcr-canvas cr))
  (sk_canvas_restore_to_count canvas (skcr-base-count cr))
  (for ([g (in-list (reverse (skcr-stack cr)))])
    (sk_canvas_save canvas)
    (for ([c (in-list (reverse (gstate-clips g)))])
      (sk_canvas_clip_path_with_operation canvas (vector-ref c 0) SK-CLIP-INTERSECT (vector-ref c 1))))
  (sk_canvas_save canvas)
  (define st (skcr-state cr))
  (for ([c (in-list (gstate-clips st))])
    (sk_path_delete (vector-ref c 0)))
  (set-gstate-clips! st '()))

;; Converts a device-space rectangle to a user-space bounding box
(define (device-box->user cr l t r b)
  (define inv (m-invert (skcr-ctm cr)))
  (cond
    [(not inv) (values 0.0 0.0 0.0 0.0)]
    [else
     (define (tx x y) (fl+ (fl+ (fl* (m-xx inv) x) (fl* (m-xy inv) y)) (m-x0 inv)))
     (define (ty x y) (fl+ (fl+ (fl* (m-yx inv) x) (fl* (m-yy inv) y)) (m-y0 inv)))
     (define xs (list (tx l t) (tx r t) (tx l b) (tx r b)))
     (define ys (list (ty l t) (ty r t) (ty l b) (ty r b)))
     (values (apply min xs) (apply min ys) (apply max xs) (apply max ys))]))

(define (cairo_clip_extents cr)
  (cond
    [(sk_canvas_get_device_clip_bounds (skcr-canvas cr) scratch-irect)
     (device-box->user cr
                       (->fl (ptr-ref scratch-irect _int32 0))
                       (->fl (ptr-ref scratch-irect _int32 1))
                       (->fl (ptr-ref scratch-irect _int32 2))
                       (->fl (ptr-ref scratch-irect _int32 3)))]
    [else (values 0.0 0.0 0.0 0.0)]))

;;;
;;; Extents
;;;

(define (rect-values)
  (values (ptr-ref scratch-rect _float 0)
          (ptr-ref scratch-rect _float 1)
          (ptr-ref scratch-rect _float 2)
          (ptr-ref scratch-rect _float 3)))

;; Returns the current path in user space as a fresh Skia path
(define (user-path cr)
  (define inv (m-invert (skcr-ctm cr)))
  (define p (sk_path_new))
  (when inv
    (sk_path_transform_to_dest (skcr-path cr) (write-sk-matrix! scratch-matrix inv) p))
  p)

(define (path-bounds p)
  (cond
    [(zero? (sk_path_count_points p)) (values 0.0 0.0 0.0 0.0)]
    [else
     (sk_path_compute_tight_bounds p scratch-rect)
     (rect-values)]))

(define (cairo_path_extents cr)
  (define p (user-path cr))
  (begin0 (path-bounds p) (sk_path_delete p)))

(define (cairo_fill_extents cr)
  (cairo_path_extents cr))

(define (cairo_stroke_extents cr)
  (define p (user-path cr))
  (define stroked (sk_path_new))
  (define paint (skcr-paint cr))
  (sk_paint_set_style paint SK-STYLE-STROKE)
  (define eff (install-stroke! cr))
  ;; The last argument is a (non-null) matrix that determines the precision of the result
  (sk_paint_get_fill_path paint p stroked #f (write-sk-matrix! scratch-matrix (identity-m)))
  (done-stroke! cr eff)
  (begin0
    (path-bounds stroked)
    (sk_path_delete p)
    (sk_path_delete stroked)))

(define (cairo_in_fill cr x y)
  (define-values (dx dy) (skcr-user->device cr (real->double-flonum x) (real->double-flonum y)))
  (define path (skcr-path cr))
  (sk_path_set_filltype path (fill-type cr))
  (sk_path_contains path dx dy))
;;;
;;; Helpers for text
;;;

;; Calls `(proc canvas paint)` with the canvas matrix set to the CTM and the paint set up
;; for filling with the current source, so `proc` can draw in user space
(define (skcr-draw-with-source cr proc)
  (define canvas (skcr-canvas cr))
  (define m (skcr-ctm cr))
  (define ident? (m-identity? m))
  (unless ident?
    (sk_canvas_set_matrix canvas (write-sk-m44! scratch-m44 m)))
  (define shader (skcr-install-paint! cr SK-STYLE-FILL 1.0 (if ident? #f m)))
  (proc canvas (skcr-paint cr))
  (done-paint! cr shader)
  (unless ident?
    (sk_canvas_reset_matrix canvas))
  (set-skcr-dirty?! cr #t))

;; Appends `path`, translated by (`dx`, `dy`) in user space, to the current path
(define (skcr-append-path! cr path dx dy)
  (define m (m-compose (skcr-ctm cr) (m-translate dx dy)))
  (define tmp (skcr-scratch-path cr))
  (sk_path_rewind tmp)
  (sk_path_transform_to_dest path (write-sk-matrix! scratch-matrix m) tmp)
  (sk_path_add_path (skcr-path cr) tmp 0)
  (set-skcr-cur-open?! cr #f)
  (set-skcr-any-open?! cr #t)
  (set-skcr-has-point?! cr #f))
