#lang racket/base

;;;
;;; Native Skia Entry Points for the racket/draw Backend
;;;

;; Imports the Skia C entry points, record layouts, and enumeration values that the backend uses
;; from the `skia/unsafe/native` module of the "skia-core-lib" package. That module's procedures
;; are direct foreign procedures without the checked binding's audit and lifetime layers; the
;; backend is a trusted client that manages every native object's lifetime itself, and it makes
;; many small calls per frame.
;;
;; The module is accessed dynamically, so that "draw-lib" does not depend on "skia-core-lib"; if
;; the package is not installed, or if its native library cannot be loaded, instantiating this
;; module fails.

(require ffi/unsafe)

(provide (all-defined-out))

(define skia-native-procedure
  (dynamic-require 'skia/unsafe/native 'skia-native-procedure))

(define-syntax-rule (define-skia-procedures name ...)
  (begin (define name (skia-native-procedure 'name)) ...))

(define-syntax-rule (define-skia-values name ...)
  (begin (define name (dynamic-require 'skia/unsafe/native 'name)) ...))

(define-skia-procedures
  sk_string_get_c_str sk_surface_new_raster_direct sk_surface_new_raster sk_surface_get_canvas
  sk_surface_unref sk_canvas_save sk_canvas_save_layer sk_canvas_restore
  sk_canvas_restore_to_count sk_canvas_get_save_count sk_canvas_set_matrix
  sk_canvas_reset_matrix sk_canvas_clip_path_with_operation sk_canvas_get_device_clip_bounds
  sk_canvas_draw_path sk_canvas_draw_paint sk_canvas_draw_rect sk_canvas_draw_text_blob
  sk_canvas_draw_image sk_canvas_draw_picture sk_picture_recorder_new
  sk_picture_recorder_delete sk_picture_recorder_begin_recording
  sk_picture_recorder_end_recording sk_picture_unref
  sk_document_create_pdf_from_stream_with_metadata sk_document_begin_page sk_document_end_page
  sk_document_close sk_document_unref sk_svgcanvas_create_with_stream sk_canvas_destroy
  sk_dynamicmemorywstream_new sk_dynamicmemorywstream_destroy
  sk_dynamicmemorywstream_detach_as_data sk_data_get_size sk_data_get_data sk_data_unref
  sk_paint_new sk_paint_delete sk_paint_set_color sk_paint_set_antialias sk_paint_set_style
  sk_paint_set_stroke_width sk_paint_set_stroke_miter sk_paint_set_stroke_cap
  sk_paint_set_stroke_join sk_paint_set_blendmode sk_paint_set_shader sk_paint_set_path_effect
  sk_paint_get_fill_path sk_path_new sk_path_delete sk_path_clone sk_path_rewind
  sk_path_move_to sk_path_line_to sk_path_cubic_to sk_path_close sk_path_add_path
  sk_path_transform_to_dest sk_path_set_filltype sk_path_compute_tight_bounds
  sk_path_count_points sk_path_contains sk_path_effect_create_dash sk_path_effect_unref
  sk_shader_unref sk_shader_new_linear_gradient sk_shader_new_radial_gradient
  sk_shader_new_two_point_conical_gradient sk_image_make_shader sk_pixmap_new_with_params
  sk_pixmap_destructor sk_image_new_raster sk_image_new_raster_copy sk_image_unref
  sk_surface_new_image_snapshot sk_fontmgr_ref_default sk_fontmgr_match_family_style
  sk_fontmgr_match_family_style_character sk_fontmgr_count_families sk_fontstyle_new
  sk_fontstyle_delete sk_fontstyle_get_weight sk_fontstyle_get_width sk_fontstyle_get_slant
  sk_fontmgr_get_family_name sk_fontmgr_create_styleset sk_fontstyleset_get_count
  sk_fontstyleset_get_style sk_fontstyleset_create_typeface sk_fontstyleset_unref
  sk_typeface_is_fixed_pitch sk_string_new_empty sk_typeface_unref sk_typeface_get_family_name
  sk_typeface_create_from_file sk_typeface_get_font_weight sk_typeface_get_font_slant
  sk_typeface_open_stream sk_font_get_typeface sk_stream_get_length sk_stream_read
  sk_stream_asset_destroy sk_string_destructor sk_font_new_with_values sk_font_delete sk_font_set_edging
  sk_font_set_hinting sk_font_set_subpixel sk_font_set_linear_metrics sk_font_set_baseline_snap
  sk_font_get_metrics sk_font_unichar_to_glyph sk_font_get_widths_bounds sk_font_get_path
  sk_textblob_builder_new sk_textblob_builder_delete sk_textblob_builder_alloc_run_pos
  sk_textblob_builder_make sk_textblob_unref
  sk_canvas_clear sk_surface_read_pixels)

;; GPU entry points, which `skia/unsafe/native` does not export; they are bound directly in the
;; loaded library, with types that follow the SkiaSharp C API. Each GPU API's functions are
;; looked up only when they are first used, so that a library without that API can be used
;; for others.
(define skia-native-library
  (dynamic-require 'skia/unsafe/native 'skia-native-library))

(define-syntax-rule (define-skia-gpu-procedures [name type] ...)
  (begin (define name
           (let ([proc #f])
             (lambda args
               (unless proc (set! proc (get-ffi-obj 'name (skia-native-library) type)))
               (apply proc args))))
         ...))

;; A callback that looks up a GL function by name, given the context pointer that was passed
;; to `gr_glinterface_assemble_gl_interface`
(define _gr-gl-get-proc (_fun _pointer _string/utf-8 -> _pointer))

(define-skia-gpu-procedures
  ;; device, queue -> context
  [gr_direct_context_make_metal (_fun _pointer _pointer -> _pointer)]
  ;; GL interface -> context; the interface's GL context must be current
  [gr_direct_context_make_gl (_fun _pointer -> _pointer)]
  ;; -> interface for the current GL context, using the platform's usual loader
  [gr_glinterface_create_native_interface (_fun -> _pointer)]
  ;; loader context, loader -> interface for the current GL context
  [gr_glinterface_assemble_gl_interface (_fun _pointer _gr-gl-get-proc -> _pointer)]
  [gr_glinterface_unref (_fun _pointer -> _void)]
  [gr_direct_context_flush (_fun _pointer -> _void)]
  ;; context, sync-cpu? -> ok?
  [gr_direct_context_submit (_fun _pointer _stdbool -> _stdbool)]
  ;; context, budgeted?, image info, sample count, origin, surface props, mipmapped? -> surface
  [sk_surface_new_render_target (_fun _pointer _stdbool _pointer _int _int _pointer _stdbool
                                      -> _pointer)]
  ;; width, height, texture info (a pointer to an `MTLTexture`) -> target
  [gr_backendrendertarget_new_metal (_fun _int _int _pointer -> _pointer)]
  ;; width, height, sample count, stencil bits, framebuffer info -> target
  [gr_backendrendertarget_new_gl (_fun _int _int _int _int _gr-gl-framebuffer-info-pointer
                                       -> _pointer)]
  [gr_backendrendertarget_delete (_fun _pointer -> _void)]
  ;; context, target, origin, color type, color space, surface props -> surface
  [sk_surface_new_backend_render_target (_fun _pointer _pointer _int _int _pointer _pointer
                                              -> _pointer)])

;; GrSurfaceOrigin
(define GR-SURFACE-ORIGIN-TOP-LEFT 0)
(define GR-SURFACE-ORIGIN-BOTTOM-LEFT 1)

;; gr_gl_framebufferinfo_t: a framebuffer object's name and its color format, such as
;; GL-RGBA8
(define-cstruct _gr-gl-framebuffer-info ([fboid _uint32] [format _uint32] [protected? _stdbool]))
(define GL-RGBA8 #x8058)

;; Record layouts and enumeration values
(define-skia-values
  _sk-image-info _sk-matrix _sk-m44 _sk-rect _sk-irect _sk-sampling
  _sk-font-metrics sk-font-metrics-flags sk-font-metrics-ascent sk-font-metrics-descent
  sk-font-metrics-avg-char-width sk-font-metrics-underline-position
  sk-font-metrics-underline-thickness
  make-sk-pdf-metadata
  SK-BLEND-CLEAR SK-BLEND-SRC SK-BLEND-DST SK-BLEND-SRC-OVER SK-BLEND-DST-OVER SK-BLEND-SRC-IN
  SK-BLEND-DST-IN SK-BLEND-SRC-OUT SK-BLEND-DST-OUT SK-BLEND-SRC-ATOP SK-BLEND-DST-ATOP
  SK-BLEND-XOR SK-BLEND-PLUS SK-BLEND-SCREEN SK-BLEND-OVERLAY SK-BLEND-DARKEN SK-BLEND-LIGHTEN
  SK-BLEND-COLOR-DODGE SK-BLEND-COLOR-BURN SK-BLEND-HARD-LIGHT SK-BLEND-SOFT-LIGHT
  SK-BLEND-DIFFERENCE SK-BLEND-EXCLUSION SK-BLEND-MULTIPLY SK-BLEND-HUE SK-BLEND-SATURATION
  SK-BLEND-COLOR SK-BLEND-LUMINOSITY SK-STYLE-FILL SK-STYLE-STROKE SK-CAP-BUTT SK-CAP-ROUND
  SK-CAP-SQUARE SK-JOIN-MITER SK-JOIN-ROUND SK-JOIN-BEVEL SK-FILL-WINDING SK-FILL-EVEN-ODD
  SK-CLIP-INTERSECT SK-TILE-CLAMP SK-TILE-REPEAT SK-TILE-MIRROR SK-TILE-DECAL
  SK-COLOR-TYPE-ALPHA-8 SK-COLOR-TYPE-BGRA-8888 SK-COLOR-TYPE-RGBA-8888 SK-ALPHA-TYPE-OPAQUE
  SK-ALPHA-TYPE-PREMUL
  SK-EDGING-ALIAS SK-EDGING-ANTIALIAS SK-HINTING-NONE SK-HINTING-SLIGHT SK-FONT-SLANT-UPRIGHT
  SK-FONT-SLANT-ITALIC SK-FONT-SLANT-OBLIQUE)

;; Struct sizes, for scratch memory
(define IMAGE-INFO-SIZE (ctype-sizeof _sk-image-info))
(define MATRIX-SIZE (ctype-sizeof _sk-matrix))   ; 3x3 float, row-major
(define M44-SIZE (ctype-sizeof _sk-m44))         ; 4x4 float, column-major
(define RECT-SIZE (ctype-sizeof _sk-rect))
(define IRECT-SIZE (ctype-sizeof _sk-irect))
(define SAMPLING-SIZE (ctype-sizeof _sk-sampling))
(define FONT-METRICS-SIZE (ctype-sizeof _sk-font-metrics))

;; Returns the content of an `sk_string_t`
(define (sk-string-text s)
  (cast (sk_string_get_c_str s) _pointer _string/utf-8))
