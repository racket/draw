#lang racket/base

;;;
;;; Text Shaping with HarfBuzz
;;;

;; Shapes runs of text for "text.rkt" in combine mode. A HarfBuzz font is created for each
;; Skia typeface from the typeface's font data, and shaping results are in font units scaled
;; to a requested size.
;;
;; HarfBuzz reads the font data itself, so for a variable font, it sees the font's default
;; instance, while Skia draws glyphs from the instance that the platform's font manager selected.
;; On macOS, for example, the system UI font has an optical-size axis whose default is a
;; narrower design than the one that Skia draws at text sizes. So that glyphs are positioned
;; for the glyphs that are actually drawn, a HarfBuzz font gets its glyph advances from the
;; Skia font being shaped, while everything else, such as kerning and mark positioning, comes
;; from HarfBuzz's own reading of the font.
;;
;; The HarfBuzz entry points come from the `skia/unsafe/harfbuzz` module of the "skia-core-lib"
;; package, accessed dynamically like `skia/unsafe/native` (see "native.rkt"). This module is
;; itself loaded dynamically by "text.rkt", so that if HarfBuzz is unavailable, text is handled
;; character by character instead of disabling the backend.

(require ffi/unsafe
         racket/flonum
         "native.rkt")

(provide shape-run
         char-script)

(define-syntax-rule (define-hb name ...)
  (begin (define name (dynamic-require 'skia/unsafe/harfbuzz 'name)) ...))

(define-hb
  hb_blob_create hb_blob_destroy hb_face_create hb_face_destroy hb_face_get_upem
  hb_font_create hb_font_set_scale hb_ot_font_set_funcs
  hb_buffer_create hb_buffer_reset hb_buffer_add_utf32 hb_buffer_set_direction
  hb_buffer_set_script hb_unicode_funcs_get_default hb_unicode_script
  hb_buffer_guess_segment_properties hb_buffer_get_length hb_buffer_get_glyph_infos
  hb_buffer_get_glyph_positions hb_feature_from_string hb_shape
  _hb-glyph-info _hb-glyph-position _hb-feature
  hb-memory-mode-duplicate hb-direction-ltr hb-direction-rtl)

(define GLYPH-INFO-SIZE (ctype-sizeof _hb-glyph-info))
(define GLYPH-POSITION-SIZE (ctype-sizeof _hb-glyph-position))
(define FEATURE-SIZE (ctype-sizeof _hb-feature))

;; One buffer is enough, since shaping is atomic with respect to Racket threads
(define buffer (hb_buffer_create))
(define scratch-len (malloc 4 'raw))

;;;
;;; Advances from Skia
;;;

;; Font callbacks are not among the entry points that `skia/unsafe/harfbuzz` exports, so they
;; are bound in its library; with an older "skia-core-lib" that does not provide the library,
;; HarfBuzz's own advances are used
(define harfbuzz-native-library
  (dynamic-require 'skia/unsafe/harfbuzz 'harfbuzz-native-library (lambda () #f)))

;; Arguments: font, font data, count, first glyph, glyph stride, first advance, advance stride,
;; user data
(define _hb-get-glyph-advances
  (_fun #:atomic? #t _pointer _pointer _uint _pointer _uint _pointer _uint _pointer -> _void))

;; The Skia font being shaped and its size, set by `shape-run` around a call to `hb_shape`;
;; shaping is atomic, so a single setting is enough
(define current-skfont #f)
(define current-units-per-pixel 1.0)

(define scratch-glyphs #f)
(define scratch-widths #f)
(define scratch-capacity 0)

(define (ensure-scratch! n)
  (unless (n . <= . scratch-capacity)
    (when scratch-glyphs (free scratch-glyphs) (free scratch-widths))
    (define cap (max n (* 2 scratch-capacity) 64))
    (set! scratch-glyphs (malloc (* 2 cap) 'raw))
    (set! scratch-widths (malloc (* 4 cap) 'raw))
    (set! scratch-capacity cap)))

;; Reports the Skia font's advances for a batch of glyphs, in the HarfBuzz font's units
(define (get-glyph-advances hb-font data count first-glyph glyph-stride first-advance
                            advance-stride user-data)
  (ensure-scratch! count)
  (for ([i (in-range count)])
    (ptr-set! scratch-glyphs _uint16 i
              (bitwise-and (ptr-ref first-glyph _uint32 'abs (* i glyph-stride)) #xFFFF)))
  (sk_font_get_widths_bounds current-skfont scratch-glyphs count scratch-widths #f #f)
  (for ([i (in-range count)])
    (ptr-set! first-advance _int32 'abs (* i advance-stride)
              (fl->exact-integer
               (flround (fl* current-units-per-pixel
                             (real->double-flonum (ptr-ref scratch-widths _float i))))))))

;; Font functions that supply advances, or #f if they are unavailable
(define skia-advance-funcs
  (and harfbuzz-native-library
       (let ()
         (define lib (harfbuzz-native-library))
         (define (hb name type) (get-ffi-obj name lib type))
         (define funcs ((hb "hb_font_funcs_create" (_fun -> _pointer))))
         ((hb "hb_font_funcs_set_glyph_h_advances_func"
              (_fun _pointer _hb-get-glyph-advances _pointer _pointer -> _void))
          funcs get-glyph-advances #f #f)
         ((hb "hb_font_funcs_make_immutable" (_fun _pointer -> _void)) funcs)
         (vector funcs
                 (hb "hb_font_create_sub_font" (_fun _pointer -> _pointer))
                 (hb "hb_font_set_funcs" (_fun _pointer _pointer _pointer _pointer -> _void))))))

;; Returns a font that inherits everything from `font` except glyph advances, which come from
;; the Skia font being shaped
(define (make-skia-advance-font font)
  (cond
    [skia-advance-funcs
     (define sub ((vector-ref skia-advance-funcs 1) font))
     ((vector-ref skia-advance-funcs 2) sub (vector-ref skia-advance-funcs 0) #f #f)
     sub]
    [else font]))

;;;
;;; Fonts
;;;

;; A HarfBuzz font for a typeface, with its units per em. Fonts are cached by family and style,
;; since Skia does not expose a typeface identity; they are never freed, which is the same as
;; for Pango font maps.
(struct hbfont (font upem))

(define hbfonts (make-hash))

(define (typeface-key tf)
  (define name-s (sk_typeface_get_family_name tf))
  (begin0
    (list (sk-string-text name-s)
          (sk_typeface_get_font_weight tf)
          (sk_typeface_get_font_slant tf))
    (sk_string_destructor name-s)))

;; Returns an `hbfont` for a Skia font's typeface, or #f if the typeface does not provide its
;; font data
(define (font->hbfont font)
  (define tf (sk_font_get_typeface font))
  (define key (typeface-key tf))
  (begin0
    (hash-ref! hbfonts key (lambda () (make-hbfont tf)))
    (sk_typeface_unref tf)))

(define (make-hbfont tf)
  (define index (malloc _int 'atomic-interior))
  (ptr-set! index _int 0)
  (define stream (sk_typeface_open_stream tf index))
  (cond
    [(not stream) #f]
    [else
     (define n (sk_stream_get_length stream))
     (define data (malloc (max 1 n) 'raw))
     (define got (sk_stream_read stream data n))
     (sk_stream_asset_destroy stream)
     (cond
       [(or (zero? n) (not (= got n))) (free data) #f]
       [else
        ;; HarfBuzz copies the data
        (define blob (hb_blob_create data n hb-memory-mode-duplicate #f #f))
        (free data)
        (define face (hb_face_create blob (ptr-ref index _int)))
        (hb_blob_destroy blob)
        (define upem (hb_face_get_upem face))
        (define font (hb_font_create face))
        (hb_face_destroy face)
        (hb_font_set_scale font upem upem)
        (hb_ot_font_set_funcs font)
        ;; The sub-font holds a reference to `font`, which lives as long as the sub-font
        (hbfont (make-skia-advance-font font) upem)])]))

;;;
;;; Features
;;;

;; Converts a font% feature-settings hash to a HarfBuzz feature array, cached by hash. An array
;; is non-moving memory managed by the garbage collector, so it is released along with its cache
;; entry.
(define features-cache (make-weak-hasheq))

(define (features->array features)
  (if (hash-empty? features)
      (values #f 0)
      (let ([v (hash-ref! features-cache features
                          (lambda ()
                            (define n (hash-count features))
                            (define a (malloc (* n FEATURE-SIZE) 'atomic-interior))
                            (define count
                              (for/fold ([i 0]) ([(tag val) (in-hash features)])
                                (define s (string->bytes/utf-8 (format "~a=~a" tag val)))
                                (if (hb_feature_from_string s (bytes-length s)
                                                            (ptr-add a (* i FEATURE-SIZE)))
                                    (add1 i)
                                    i)))
                            (cons a count)))])
        (values (car v) (cdr v)))))

;;;
;;; Scripts
;;;

(define unicode-funcs (hb_unicode_funcs_get_default))

(define (script-tag str)
  (for/fold ([t 0]) ([ch (in-string str)]) (+ (* t 256) (char->integer ch))))

;; Scripts that take on the script of surrounding text
(define common-scripts (list (script-tag "Zyyy")    ; common
                             (script-tag "Zinh")    ; inherited
                             (script-tag "Zzzz")))  ; unknown

;; Returns the HarfBuzz script of `ch`, or #f if it has a common, inherited, or unknown script
(define (char-script ch)
  (define script (hb_unicode_script unicode-funcs (char->integer ch)))
  (and (not (memv script common-scripts)) script))

;;;
;;; Shaping
;;;

;; Shapes `s` from `start` to `end` in `font` with the given direction ('guess to guess) and
;; script (#f to guess), and
;; returns a vector of glyph IDs, a vector of x positions (flonums, from 0), a vector of y
;; offsets, a vector of cluster indices (relative to `start`), and the total advance; returns
;; #f if the font cannot be shaped. When `round?`, each advance is rounded, as for hinted
;; text.
(define (shape-run font size s start end rtl? script features round?)
  (define hf (font->hbfont font))
  (and
   hf
   (let ()
     (define n (- end start))
     (define cps (malloc (* 4 (max 1 n)) 'atomic-interior))
     (for ([i (in-range n)])
       (ptr-set! cps _uint32 i (char->integer (string-ref s (+ start i)))))
     (hb_buffer_reset buffer)
     (hb_buffer_add_utf32 buffer cps n 0 n)
     (when script (hb_buffer_set_script buffer script))
     (hb_buffer_guess_segment_properties buffer)
     (unless (eq? rtl? 'guess)
       (hb_buffer_set_direction buffer (if rtl? hb-direction-rtl hb-direction-ltr)))
     (define-values (feature-array feature-count) (features->array features))
     (set! current-skfont font)
     (set! current-units-per-pixel (fl/ (->fl (hbfont-upem hf)) (real->double-flonum size)))
     (hb_shape (hbfont-font hf) buffer feature-array feature-count)
     (set! current-skfont #f)
     (define count (hb_buffer_get_length buffer))
     (define infos (hb_buffer_get_glyph_infos buffer scratch-len))
     (define positions (hb_buffer_get_glyph_positions buffer scratch-len))
     (define scale (fl/ (real->double-flonum size) (->fl (hbfont-upem hf))))
     (define (pos-ref i field) (fl* scale (->fl (ptr-ref positions _int32 'abs
                                                         (+ (* i GLYPH-POSITION-SIZE)
                                                            (* field 4))))))
     (define glyphs (make-vector count 0))
     (define xs (make-flvector count))
     (define ys (make-flvector count))
     (define clusters (make-vector count 0))
     (define width
       (for/fold ([x 0.0]) ([i (in-range count)])
         (vector-set! glyphs i (ptr-ref infos _uint32 'abs (* i GLYPH-INFO-SIZE)))
         (vector-set! clusters i (ptr-ref infos _uint32 'abs (+ (* i GLYPH-INFO-SIZE) 8)))
         (flvector-set! xs i (fl+ x (pos-ref i 2)))
         (flvector-set! ys i (fl- 0.0 (pos-ref i 3)))
         (define adv (pos-ref i 0))
         (fl+ x (if round? (flround adv) adv))))
     (vector glyphs xs ys clusters width))))
