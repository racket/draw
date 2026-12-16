#lang racket/base

;;;
;;; Direct Native Bindings for the racket/draw Backend
;;;

;; Binds the SkiaSharp C entry points that the racket/draw backend uses. Unlike "native.rkt",
;; these bindings do not pass through the audit and lifetime layers: the backend is a trusted
;; client that manages every native object's lifetime itself, and it makes many small calls
;; per frame. The library handle is the same one selected by the "skia-core-lib" package's
;; loader, which finds the platform's native package and checks its ABI version. The loader is
;; accessed dynamically, so that "draw-lib" does not depend on "skia-core-lib"; if the package
;; is not installed, instantiating this module fails.

(require ffi/unsafe
         racket/promise)

(provide (all-defined-out))

(define skia-lib
  (car (force (dynamic-require 'skia/private/native-loader 'native-library))))

(define-syntax-rule (define-sk name type)
  (define name (get-ffi-obj 'name skia-lib type)))

;; Many structs are passed by pointer; the backend allocates scratch memory itself
;; and passes raw pointers, so most arguments are just `_pointer`.

;; Surfaces and canvases
(define-sk sk_surface_new_raster_direct
  (_fun _pointer _pointer _size _pointer _pointer _pointer -> _pointer))
(define-sk sk_surface_new_raster (_fun _pointer _size _pointer -> _pointer))
(define-sk sk_surface_get_canvas (_fun _pointer -> _pointer))
(define-sk sk_surface_unref (_fun _pointer -> _void))
(define-sk sk_surface_peek_pixels (_fun _pointer _pointer -> _stdbool))
(define-sk sk_canvas_save (_fun _pointer -> _int))
(define-sk sk_canvas_save_layer (_fun _pointer _pointer _pointer -> _int))
(define-sk sk_canvas_restore (_fun _pointer -> _void))
(define-sk sk_canvas_restore_to_count (_fun _pointer _int -> _void))
(define-sk sk_canvas_get_save_count (_fun _pointer -> _int))
(define-sk sk_canvas_set_matrix (_fun _pointer _pointer -> _void))
(define-sk sk_canvas_reset_matrix (_fun _pointer -> _void))
(define-sk sk_canvas_clip_path_with_operation (_fun _pointer _pointer _int _stdbool -> _void))
(define-sk sk_canvas_clip_rect_with_operation (_fun _pointer _pointer _int _stdbool -> _void))
(define-sk sk_canvas_get_device_clip_bounds (_fun _pointer _pointer -> _stdbool))
(define-sk sk_canvas_draw_path (_fun _pointer _pointer _pointer -> _void))
(define-sk sk_canvas_draw_paint (_fun _pointer _pointer -> _void))
(define-sk sk_canvas_draw_rect (_fun _pointer _pointer _pointer -> _void))
(define-sk sk_canvas_draw_text_blob (_fun _pointer _pointer _float _float _pointer -> _void))
(define-sk sk_canvas_draw_image (_fun _pointer _pointer _float _float _pointer _pointer -> _void))
(define-sk sk_canvas_draw_picture (_fun _pointer _pointer _pointer _pointer -> _void))

;; Pictures (recorded drawing)
(define-sk sk_picture_recorder_new (_fun -> _pointer))
(define-sk sk_picture_recorder_delete (_fun _pointer -> _void))
(define-sk sk_picture_recorder_begin_recording (_fun _pointer _pointer -> _pointer))
(define-sk sk_picture_recorder_end_recording (_fun _pointer -> _pointer))
(define-sk sk_picture_unref (_fun _pointer -> _void))

;; Documents (PDF and SVG output) and memory streams
;; sk_document_pdf_metadata_t: string and date pointers, then raster DPI, PDF/A flag, and
;; image encoding quality
(define-cstruct _sk_pdf_metadata
  ([title _pointer] [author _pointer] [subject _pointer] [keywords _pointer]
   [creator _pointer] [producer _pointer] [creation _pointer] [modified _pointer]
   [raster-dpi _float] [pdfa? _stdbool] [encoding-quality _int]))
(define-sk sk_document_create_pdf_from_stream_with_metadata
  (_fun _pointer _sk_pdf_metadata-pointer -> _pointer))
(define-sk sk_document_begin_page (_fun _pointer _float _float _pointer -> _pointer))
(define-sk sk_document_end_page (_fun _pointer -> _void))
(define-sk sk_document_close (_fun _pointer -> _void))
(define-sk sk_document_unref (_fun _pointer -> _void))
(define-sk sk_svgcanvas_create_with_stream (_fun _pointer _pointer -> _pointer))
(define-sk sk_canvas_destroy (_fun _pointer -> _void))
(define-sk sk_dynamicmemorywstream_new (_fun -> _pointer))
(define-sk sk_dynamicmemorywstream_destroy (_fun _pointer -> _void))
(define-sk sk_dynamicmemorywstream_detach_as_data (_fun _pointer -> _pointer))
(define-sk sk_data_get_size (_fun _pointer -> _size))
(define-sk sk_data_get_data (_fun _pointer -> _pointer))
(define-sk sk_data_unref (_fun _pointer -> _void))

;; Paints
(define-sk sk_paint_new (_fun -> _pointer))
(define-sk sk_paint_delete (_fun _pointer -> _void))
(define-sk sk_paint_reset (_fun _pointer -> _void))
(define-sk sk_paint_set_color (_fun _pointer _uint32 -> _void))
(define-sk sk_paint_set_antialias (_fun _pointer _stdbool -> _void))
(define-sk sk_paint_set_style (_fun _pointer _int -> _void))
(define-sk sk_paint_set_stroke_width (_fun _pointer _float -> _void))
(define-sk sk_paint_set_stroke_miter (_fun _pointer _float -> _void))
(define-sk sk_paint_set_stroke_cap (_fun _pointer _int -> _void))
(define-sk sk_paint_set_stroke_join (_fun _pointer _int -> _void))
(define-sk sk_paint_set_blendmode (_fun _pointer _int -> _void))
(define-sk sk_paint_set_shader (_fun _pointer _pointer -> _void))
(define-sk sk_paint_set_path_effect (_fun _pointer _pointer -> _void))
(define-sk sk_paint_get_fill_path (_fun _pointer _pointer _pointer _pointer _pointer -> _stdbool))

;; Paths
(define-sk sk_path_new (_fun -> _pointer))
(define-sk sk_path_delete (_fun _pointer -> _void))
(define-sk sk_path_clone (_fun _pointer -> _pointer))
(define-sk sk_path_rewind (_fun _pointer -> _void))
(define-sk sk_path_move_to (_fun _pointer _float _float -> _void))
(define-sk sk_path_line_to (_fun _pointer _float _float -> _void))
(define-sk sk_path_cubic_to (_fun _pointer _float _float _float _float _float _float -> _void))
(define-sk sk_path_close (_fun _pointer -> _void))
(define-sk sk_path_add_path (_fun _pointer _pointer _int -> _void))
(define-sk sk_path_transform_to_dest (_fun _pointer _pointer _pointer -> _void))
(define-sk sk_path_set_filltype (_fun _pointer _int -> _void))
(define-sk sk_path_compute_tight_bounds (_fun _pointer _pointer -> _void))
(define-sk sk_path_count_points (_fun _pointer -> _int))
(define-sk sk_path_contains (_fun _pointer _float _float -> _stdbool))

;; Path effects
(define-sk sk_path_effect_create_dash (_fun _pointer _int _float -> _pointer))
(define-sk sk_path_effect_unref (_fun _pointer -> _void))

;; Shaders
(define-sk sk_shader_unref (_fun _pointer -> _void))
(define-sk sk_shader_new_linear_gradient
  (_fun _pointer _pointer _pointer _int _int _pointer -> _pointer))
(define-sk sk_shader_new_radial_gradient
  (_fun _pointer _float _pointer _pointer _int _int _pointer -> _pointer))
(define-sk sk_shader_new_two_point_conical_gradient
  (_fun _pointer _float _pointer _float _pointer _pointer _int _int _pointer -> _pointer))
(define-sk sk_image_make_shader (_fun _pointer _int _int _pointer _pointer -> _pointer))

;; Images and pixmaps
(define-sk sk_pixmap_new_with_params (_fun _pointer _pointer _size -> _pointer))
(define-sk sk_pixmap_destructor (_fun _pointer -> _void))
(define-sk sk_image_new_raster (_fun _pointer _pointer _pointer -> _pointer))
(define-sk sk_image_new_raster_copy (_fun _pointer _pointer _size -> _pointer))
(define-sk sk_image_unref (_fun _pointer -> _void))
(define-sk sk_surface_new_image_snapshot (_fun _pointer -> _pointer))

;; Fonts and text
(define-sk sk_fontmgr_ref_default (_fun -> _pointer))
(define-sk sk_fontmgr_match_family_style (_fun _pointer _pointer _pointer -> _pointer))
(define-sk sk_fontmgr_match_family_style_character
  (_fun _pointer _pointer _pointer _pointer _int _int32 -> _pointer))
(define-sk sk_fontmgr_count_families (_fun _pointer -> _int))
(define-sk sk_fontstyle_new (_fun _int _int _int -> _pointer))
(define-sk sk_fontstyle_delete (_fun _pointer -> _void))
(define-sk sk_fontstyle_get_weight (_fun _pointer -> _int))
(define-sk sk_fontstyle_get_width (_fun _pointer -> _int))
(define-sk sk_fontstyle_get_slant (_fun _pointer -> _int))
(define-sk sk_fontmgr_get_family_name (_fun _pointer _int _pointer -> _void))
(define-sk sk_fontmgr_create_styleset (_fun _pointer _int -> _pointer))
(define-sk sk_fontstyleset_get_count (_fun _pointer -> _int))
(define-sk sk_fontstyleset_get_style (_fun _pointer _int _pointer _pointer -> _void))
(define-sk sk_fontstyleset_create_typeface (_fun _pointer _int -> _pointer))
(define-sk sk_fontstyleset_unref (_fun _pointer -> _void))
(define-sk sk_typeface_is_fixed_pitch (_fun _pointer -> _bool))
(define-sk sk_string_new_empty (_fun -> _pointer))
(define-sk sk_typeface_create_default (_fun -> _pointer))
(define-sk sk_typeface_unref (_fun _pointer -> _void))
(define-sk sk_typeface_get_family_name (_fun _pointer -> _pointer))
(define-sk sk_typeface_create_from_file (_fun _bytes _int -> _pointer))
(define-sk sk_typeface_get_font_weight (_fun _pointer -> _int))
(define-sk sk_typeface_get_font_slant (_fun _pointer -> _int))
(define-sk sk_typeface_open_stream (_fun _pointer _pointer -> _pointer))
(define-sk sk_font_get_typeface (_fun _pointer -> _pointer))
(define-sk sk_stream_get_length (_fun _pointer -> _size))
(define-sk sk_stream_read (_fun _pointer _pointer _size -> _size))
(define-sk sk_stream_asset_destroy (_fun _pointer -> _void))
(define-sk sk_string_get_c_str (_fun _pointer -> _string/utf-8))
(define-sk sk_string_destructor (_fun _pointer -> _void))
(define-sk sk_font_new_with_values (_fun _pointer _float _float _float -> _pointer))
(define-sk sk_font_delete (_fun _pointer -> _void))
(define-sk sk_font_set_edging (_fun _pointer _int -> _void))
(define-sk sk_font_set_hinting (_fun _pointer _int -> _void))
(define-sk sk_font_set_subpixel (_fun _pointer _stdbool -> _void))
(define-sk sk_font_set_linear_metrics (_fun _pointer _stdbool -> _void))
(define-sk sk_font_set_baseline_snap (_fun _pointer _stdbool -> _void))
(define-sk sk_font_get_metrics (_fun _pointer _pointer -> _float))
(define-sk sk_font_unichar_to_glyph (_fun _pointer _int32 -> _uint16))
(define-sk sk_font_text_to_glyphs (_fun _pointer _pointer _size _int _pointer _int -> _int))
(define-sk sk_font_get_widths_bounds (_fun _pointer _pointer _int _pointer _pointer _pointer -> _void))
(define-sk sk_font_get_path (_fun _pointer _uint16 _pointer -> _stdbool))
(define-sk sk_textblob_builder_new (_fun -> _pointer))
(define-sk sk_textblob_builder_delete (_fun _pointer -> _void))
(define-sk sk_textblob_builder_alloc_run_pos (_fun _pointer _pointer _int _pointer _pointer -> _void))
(define-sk sk_textblob_builder_make (_fun _pointer -> _pointer))
(define-sk sk_textblob_unref (_fun _pointer -> _void))

;; Enumerations (SkiaSharp C API order)
(define BLEND-CLEAR 0)
(define BLEND-SRC 1)
(define BLEND-DST 2)
(define BLEND-SRC-OVER 3)
(define BLEND-DST-OVER 4)
(define BLEND-SRC-IN 5)
(define BLEND-DST-IN 6)
(define BLEND-SRC-OUT 7)
(define BLEND-DST-OUT 8)
(define BLEND-SRC-ATOP 9)
(define BLEND-DST-ATOP 10)
(define BLEND-XOR 11)
(define BLEND-PLUS 12)
(define BLEND-MODULATE 13)
(define BLEND-SCREEN 14)
(define BLEND-OVERLAY 15)
(define BLEND-DARKEN 16)
(define BLEND-LIGHTEN 17)
(define BLEND-COLOR-DODGE 18)
(define BLEND-COLOR-BURN 19)
(define BLEND-HARD-LIGHT 20)
(define BLEND-SOFT-LIGHT 21)
(define BLEND-DIFFERENCE 22)
(define BLEND-EXCLUSION 23)
(define BLEND-MULTIPLY 24)
(define BLEND-HUE 25)
(define BLEND-SATURATION 26)
(define BLEND-COLOR 27)
(define BLEND-LUMINOSITY 28)

(define STYLE-FILL 0)
(define STYLE-STROKE 1)

(define CAP-BUTT 0)
(define CAP-ROUND 1)
(define CAP-SQUARE 2)

(define JOIN-MITER 0)
(define JOIN-ROUND 1)
(define JOIN-BEVEL 2)

(define FILL-WINDING 0)
(define FILL-EVEN-ODD 1)

(define CLIP-DIFFERENCE 0)
(define CLIP-INTERSECT 1)

(define TILE-CLAMP 0)
(define TILE-REPEAT 1)
(define TILE-MIRROR 2)
(define TILE-DECAL 3)

(define COLOR-TYPE-ALPHA-8 1)
(define COLOR-TYPE-RGBA-8888 4)
(define COLOR-TYPE-BGRA-8888 6)
(define ALPHA-TYPE-OPAQUE 1)
(define ALPHA-TYPE-PREMUL 2)

(define TEXT-ENCODING-UTF8 0)
(define TEXT-ENCODING-UTF32 2)
(define TEXT-ENCODING-GLYPH-ID 3)

(define EDGING-ALIAS 0)
(define EDGING-ANTIALIAS 1)
(define EDGING-SUBPIXEL 2)

(define HINTING-NONE 0)
(define HINTING-SLIGHT 1)
(define HINTING-NORMAL 2)
(define HINTING-FULL 3)

(define FONT-SLANT-UPRIGHT 0)
(define FONT-SLANT-ITALIC 1)
(define FONT-SLANT-OBLIQUE 2)

;; Struct sizes and offsets, for scratch memory
(define IMAGE-INFO-SIZE 24)     ; {colorspace*, int32 w, int32 h, int ct, int at}
(define MATRIX-SIZE (* 9 4))    ; 3x3 float, row-major
(define M44-SIZE (* 16 4))      ; 4x4 float, column-major
(define RECT-SIZE (* 4 4))      ; left, top, right, bottom floats
(define IRECT-SIZE (* 4 4))
(define SAMPLING-SIZE 24)       ; {int max-aniso, bool use-cubic, float B, float C, int filter, int mipmap}
(define FONT-METRICS-SIZE (* 16 4))

;; Font metrics offsets (floats after a uint32 flags field)
(define FM-TOP 4)
(define FM-ASCENT 8)
(define FM-DESCENT 12)
(define FM-BOTTOM 16)
(define FM-LEADING 20)
(define FM-AVG-CHAR-WIDTH 24)
(define FM-MAX-CHAR-WIDTH 28)
(define FM-X-MIN 32)
(define FM-X-MAX 36)
(define FM-X-HEIGHT 40)
(define FM-CAP-HEIGHT 44)
(define FM-UNDERLINE-THICKNESS 48)
(define FM-UNDERLINE-POSITION 52)
