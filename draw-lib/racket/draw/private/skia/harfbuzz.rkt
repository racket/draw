#lang racket/base

;;;
;;; Text Shaping with HarfBuzz
;;;

;; Shapes runs of text for "text.rkt" in combine mode. A HarfBuzz font is created for each
;; Skia typeface from the typeface's font data, and shaping results are in font units scaled
;; to a requested size.
;;
;; The HarfBuzz entry points come from the `skia/unsafe/harfbuzz` module of the "skia-core-lib"
;; package, accessed dynamically like `skia/unsafe/native` (see "native.rkt"). This module is
;; itself loaded on demand by "text.rkt", so character-by-character text works without HarfBuzz.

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
        (hbfont font upem)])]))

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
     (hb_shape (hbfont-font hf) buffer feature-array feature-count)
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
