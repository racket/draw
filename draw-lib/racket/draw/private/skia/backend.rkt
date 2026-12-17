#lang racket/base

;;;
;;; racket/draw Backend Entry Point
;;;

;; When the `PLT_DRAW_BACKEND` environment variable selects Skia, racket/draw loads this module
;; (with `dynamic-require`) while "../cairo-dispatch.rkt" is being instantiated. The backend is
;; described by a hash table of procedures, so the rest of racket/draw needs to know only the
;; table's keys. Since "../cairo-dispatch.rkt" is not yet fully instantiated at that point, the
;; modules of the backend must not depend on it, or on any module that depends on it (such as
;; "../dc.rkt" and racket/draw itself).
;;
;; The modules in this directory call Skia's C API directly, instead of using the Racket
;; binding in the "skia-core-lib" package, because the binding's checking and lifetime layers
;; cost much more than a direct foreign call. From "skia-core-lib", the backend uses the
;; `skia/unsafe/native`, `skia/unsafe/gpu`, `skia/unsafe/harfbuzz`, and `skia/bidi` modules, and
;; only when the backend is instantiated, so "draw-lib" does not depend on "skia-core-lib".
;; Instantiating this module fails if "skia-core-lib" is not installed, and racket/draw then
;; uses Cairo.

(require racket/runtime-path
         (for-syntax racket/base)
         "cairo.rkt"
         "text.rkt"
         "gpu.rkt")

;; Makes `raco exe` include the modules that the backend loads with `dynamic-require`. The
;; "skia-core-lib" modules are included only if that package is installed when the executable
;; is created; they, in turn, make `raco exe` include the native libraries.
(define-runtime-path-list dynamically-required-modules
  #:runtime?-id runtime?
  (if runtime?
      '()
      (append
       (list `(module racket/draw/private/skia/harfbuzz ,(#%variable-reference)))
       (if (collection-file-path "native.rkt" "skia" "unsafe" #:fail (lambda (msg) #f))
           (list `(module skia/unsafe/native ,(#%variable-reference))
                 `(module skia/unsafe/gpu ,(#%variable-reference))
                 `(module skia/unsafe/harfbuzz ,(#%variable-reference))
                 `(module skia/bidi ,(#%variable-reference)))
           '()))))

(provide racket-draw-backend)

(define (racket-draw-backend)
  (hasheq 'supported? skia-image-surface-supported?
          'create-for-image-surface skia-create-for-image-surface
          'drawing-done skia-cr-release!
          'drawing-enter skia-cr-enter!
          'drawing-leave skia-cr-leave!
          'create-group-surface skia-create-group-surface
          'create-document skia-create-document
          'finish-document skia-finish-document
          'text skia-text-procs

          'gpu-make-metal-context skia-gpu-make-metal-context
          'gpu-make-gl-context skia-gpu-make-gl-context
          'gpu-make-surface skia-gpu-make-surface
          'gpu-present-to-metal-texture skia-gpu-present-to-metal-texture
          'gpu-present-to-gl-framebuffer skia-gpu-present-to-gl-framebuffer
          'gpu-flush skia-gpu-flush!
          'gsurface->cairo gsurface->cairo

          'cairo_create cairo_create
          'cairo_destroy cairo_destroy
          'cairo_save cairo_save
          'cairo_restore cairo_restore
          'cairo_identity_matrix cairo_identity_matrix
          'cairo_translate cairo_translate
          'cairo_scale cairo_scale
          'cairo_rotate cairo_rotate
          'cairo_transform cairo_transform
          'cairo_get_matrix cairo_get_matrix
          'cairo_set_matrix cairo_set_matrix
          'cairo_new_path cairo_new_path
          'cairo_move_to cairo_move_to
          'cairo_line_to cairo_line_to
          'cairo_curve_to cairo_curve_to
          'cairo_close_path cairo_close_path
          'cairo_rectangle cairo_rectangle
          'cairo_arc_negative cairo_arc_negative
          'cairo_fill cairo_fill
          'cairo_fill_preserve cairo_fill_preserve
          'cairo_stroke cairo_stroke
          'cairo_paint cairo_paint
          'cairo_paint_with_alpha cairo_paint_with_alpha
          'cairo_mask cairo_mask
          'cairo_clip cairo_clip
          'cairo_reset_clip cairo_reset_clip
          'cairo_clip_extents cairo_clip_extents
          'cairo_fill_extents cairo_fill_extents
          'cairo_stroke_extents cairo_stroke_extents
          'cairo_path_extents cairo_path_extents
          'cairo_in_fill cairo_in_fill
          'cairo_set_source_rgba cairo_set_source_rgba
          'cairo_set_source cairo_set_source
          'cairo_get_source cairo_get_source
          'cairo_set_source_surface cairo_set_source_surface
          'cairo_set_operator cairo_set_operator
          'cairo_set_antialias cairo_set_antialias
          'cairo_set_fill_rule cairo_set_fill_rule
          'cairo_set_line_width cairo_set_line_width
          'cairo_set_line_cap cairo_set_line_cap
          'cairo_set_line_join cairo_set_line_join
          'cairo_set_dash cairo_set_dash
          'cairo_get_target cairo_get_target
          'cairo_show_page cairo_show_page
          'cairo_surface_destroy cairo_surface_destroy

          'cairo_recording_surface_ink_extents cairo_recording_surface_ink_extents))
