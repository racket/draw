#lang racket/base

;;;
;;; Text for the racket/draw Backend
;;;

;; Implements text measurement and drawing for Skia-implemented drawing contexts in racket/draw.
;; Fonts are selected from a font%'s backend-neutral description (see "../font-desc.rkt"), which
;; describes the same family, style, weight, and pixel size as the Pango description that
;; racket/draw uses with Cairo. This module does not use Pango.
;;
;; Without a combine mode, text is handled character by character, matching racket/draw's
;; default mode: each character's width is its glyph advance, and a character without a glyph
;; in the selected font is drawn with a fallback typeface that has one. Glyphs are cached per
;; font and character.
;;
;; A tab advances to the next tab stop, where stops are every 8 space widths, like Pango's
;; default tab stops. Each character drawn by itself starts at a stop, so it has the full tab
;; width; in combined text, the text between tabs is shaped separately (as in Pango, where a tab
;; ends a run), and stops are measured from the start of the text.
;;
;; In combine mode, text is shaped with HarfBuzz (see "harfbuzz.rkt"), which implements
;; kerning, ligatures, and complex scripts, and which applies a font's OpenType feature
;; settings. The text is first split into runs by bidirectional level and by font, where a
;; font is chosen for each grapheme cluster; runs are then shaped separately and drawn in
;; visual order. In 'grapheme mode, each grapheme cluster is shaped by itself, so that text
;; drawn in pieces looks the same as text drawn all at once.

(require ffi/unsafe
         (only-in racket/list remove-duplicates)
         (only-in racket/string string-split)
         (only-in racket/vector vector-copy)
         racket/flonum
         "../font-desc.rkt"
         (only-in "../font-file.rkt"
                  font-file-generation
                  get-added-font-files)
         "native.rkt"
         "cairo.rkt")

(provide skia-text-procs)

;;;
;;; Families
;;;

;; Generic family names that Pango resolves on platforms without fontconfig, mapped to the
;; families that Pango picks
(define family-aliases
  (case (system-type)
    [(macosx) #hash(("sans" . "Helvetica") ("sans-serif" . "Helvetica")
                    ("serif" . "Times") ("monospace" . "Menlo")
                    ("system-ui" . ".AppleSystemUIFont") ("fantasy" . "Papyrus")
                    ("cursive" . "Helvetica"))]
    [(windows) #hash(("sans" . "Arial") ("sans-serif" . "Arial")
                     ("serif" . "Times New Roman") ("monospace" . "Courier New"))]
    [else #hash()]))

(define (family-candidates desc)
  (for/list ([f (in-list (font-desc-families desc))])
    (hash-ref family-aliases (string-downcase f) f)))

;;;
;;; Fonts
;;;

(define fontmgr (sk_fontmgr_ref_default))

;;;
;;; Added font files
;;;

;; Typefaces from files added with `add-font-file!`, as a list of
;; (vector downcased-family typeface weight slant), most recent first; they live
;; as long as the place
(define added-typefaces '())
(define added-paths '())
(define seen-generation #f)

(define (typeface-family-name tf)
  (define name-s (sk_typeface_get_family_name tf))
  (begin0
    (sk-string-text name-s)
    (sk_string_destructor name-s)))

;; Called before using a font: when a font file has been added, discards cached fonts and
;; loads the new files
(define (check-font-files!)
  (define gen (font-file-generation))
  (unless (eqv? gen seen-generation)
    (set! seen-generation gen)
    (hash-clear! fonts)
    (for ([path (in-list (get-added-font-files))]
          #:unless (member path added-paths))
      (set! added-paths (cons path added-paths))
      ;; A file can contain a collection of faces
      (let loop ([i 0])
        (define tf (and (i . < . 256)
                        (sk_typeface_create_from_file (bytes-append (path->bytes path) #"\0") i)))
        (when tf
          (set! added-typefaces
                (cons (vector (string-downcase (typeface-family-name tf))
                              tf
                              (sk_typeface_get_font_weight tf)
                              (sk_typeface_get_font_slant tf))
                      added-typefaces))
          (loop (add1 i)))))))

;; Finds the closest style match among added typefaces for `family`, or returns #f
(define (match-added-typeface family weight slant)
  (define fam (string-downcase family))
  (for/fold ([best #f] [best-d #f] #:result best) ([a (in-list added-typefaces)]
                                                   #:when (string=? fam (vector-ref a 0)))
    (define d (+ (abs (- weight (vector-ref a 2)))
                 (if (= slant (vector-ref a 3)) 0 1000)))
    (if (or (not best-d) (d . < . best-d))
        (values (vector-ref a 1) d)
        (values best best-d))))

(struct skfont (font            ; main sk_font
                features        ; feature-settings hash, applied by shaping
                family          ; NUL-terminated bytes for fallback matching, or #f
                style           ; sk_fontstyle
                size
                ascent descent  ; positive distances from the baseline
                height          ; logical height, rounded up as for Pango in character mode
                avg-char-width
                underline-position underline-thickness
                aligned?
                edging
                glyphs          ; char -> glyph-info
                fallbacks       ; family name or 'emoji -> sk_font
                metrics))       ; sk_font -> (vector ascent descent height)

;; A glyph-info is (vector sk_font glyph-id advance ascent descent height), where the vertical
;; metrics are those of the font that supplies the glyph. Advances are rounded to whole units
;; only for aligned text, and the vertical metrics are rounded as for Pango with hinted metrics, because racket/draw's
;; Pango-based text measurement reports those values.

(define scratch-metrics (malloc FONT-METRICS-SIZE 'raw))
(define scratch-glyph (malloc 4 'raw))
(define scratch-width (malloc 4 'raw))
(define scratch-runbuffer (malloc (* 4 (ctype-sizeof _pointer)) 'raw))

(define (str->bytes0 s) (bytes-append (string->bytes/utf-8 s) #"\0"))

(define (configure-font! f edging aligned?)
  (sk_font_set_edging f edging)
  (sk_font_set_subpixel f (not aligned?))
  (sk_font_set_linear_metrics f (not aligned?))
  (sk_font_set_baseline_snap f aligned?)
  (sk_font_set_hinting f (if aligned? SK-HINTING-SLIGHT SK-HINTING-NONE)))

(define (make-skfont desc edging aligned? features)
  (define weight (font-desc-weight desc))
  (define slant (case (font-desc-style desc)
                  [(italic) SK-FONT-SLANT-ITALIC]
                  [(oblique) SK-FONT-SLANT-OBLIQUE]
                  [else SK-FONT-SLANT-UPRIGHT]))
  (define style (sk_fontstyle_new weight (font-desc-stretch desc) slant))
  ;; `owned?` indicates whether we own a reference to `tf`
  (define-values (tf family owned?)
    (let loop ([fams (family-candidates desc)])
      (cond
        [(null? fams) (values (sk_fontmgr_match_family_style fontmgr #f style) #f #t)]
        [(match-added-typeface (car fams) weight slant)
         => (lambda (tf) (values tf (str->bytes0 (car fams)) #f))]
        [else
         (define fam (str->bytes0 (car fams)))
         (define tf (sk_fontmgr_match_family_style fontmgr fam style))
         (if tf
             (values tf fam #t)
             (loop (cdr fams)))])))
  (define size (or (font-desc-size desc) 12.0))
  (define font (sk_font_new_with_values tf size 1.0 0.0))
  (when owned? (sk_typeface_unref tf))
  (configure-font! font edging aligned?)
  (sk_font_get_metrics font scratch-metrics)
  (define metrics (ptr-ref scratch-metrics _sk-font-metrics))
  (define flags (sk-font-metrics-flags metrics))
  (define avg-char-width (sk-font-metrics-avg-char-width metrics))
  (define underline-position (sk-font-metrics-underline-position metrics))
  (define underline-thickness (sk-font-metrics-underline-thickness metrics))
  (define-values (ascent descent height) (font-vertical-metrics font aligned?))
  (define f
    (skfont font features family style size
            ascent descent height
            avg-char-width
            (if (bitwise-bit-set? flags 1) underline-position (fl/ descent 2.0))
            (if (bitwise-bit-set? flags 0) underline-thickness (flmax 1.0 (fl/ size 14.0)))
            aligned?
            edging
            (make-hasheqv)
            (make-hash)
            (make-hasheq)))
  (register-finalizer f release-skfont)
  f)

;; Releases the native objects of an `skfont` that is no longer reachable. Uses of an `skfont`'s
;; native objects are within a `with-skfont` form, which keeps the `skfont` reachable.
(define (release-skfont f)
  (sk_font_delete (skfont-font f))
  (sk_fontstyle_delete (skfont-style f))
  ;; A fallback font can be in the table under both a family name and 'emoji
  (for ([font (in-list (remove-duplicates (hash-values (skfont-fallbacks f)) eq?))])
    (sk_font_delete font)))

;; Gets an `skfont` and keeps it reachable until `body` returns, so that its native objects
;; remain valid
(define-syntax-rule (with-skfont [f (desc smoothing hinting arg ...)] body ...)
  (let ([f (get-skfont desc smoothing hinting arg ...)])
    (begin0
      (let () body ...)
      (void/reference-sink f))))

;; desc -> (hasheqv key -> skfont); the key combines edging and alignment
(define fonts (make-weak-hasheq))

;; Returns ascent, descent, and logical height
(define (font-vertical-metrics font aligned?)
  (sk_font_get_metrics font scratch-metrics)
  (define metrics (ptr-ref scratch-metrics _sk-font-metrics))
  (define raw-ascent (fl- 0.0 (sk-font-metrics-ascent metrics)))
  (define raw-descent (sk-font-metrics-descent metrics))
  (define ascent (if aligned? (flceiling raw-ascent) raw-ascent))
  (define descent (if aligned? (flceiling raw-descent) raw-descent))
  (values ascent descent (flceiling (fl+ ascent descent))))

(define (get-skfont desc smoothing hinting [given-features #hash()])
  (check-font-files!)
  ;; A small-caps variant is implemented by OpenType features, as in Pango
  (define features (case (font-desc-variant desc)
                     [(small-caps) (hash-set given-features "smcp" 1)]
                     [(all-small-caps) (hash-set* given-features "smcp" 1 "c2sc" 1)]
                     [(petite-caps) (hash-set given-features "pcap" 1)]
                     [(all-petite-caps) (hash-set* given-features "pcap" 1 "c2pc" 1)]
                     [(unicase) (hash-set given-features "unic" 1)]
                     [(title-caps) (hash-set given-features "titl" 1)]
                     [else given-features]))
  (define edging (if (eq? smoothing 'unsmoothed) SK-EDGING-ALIAS SK-EDGING-ANTIALIAS))
  (define aligned? (eq? hinting 'aligned))
  (define key (let ([k (+ edging (if aligned? 8 0))])
                (if (hash-empty? features) k (cons k features))))
  (define per-desc (or (hash-ref fonts desc #f)
                       (let ([h (make-hash)])
                         (hash-set! fonts desc h)
                         h)))
  (or (hash-ref per-desc key #f)
      (let ([f (make-skfont desc edging aligned? features)])
        (hash-set! per-desc key f)
        f)))

(define (glyph-advance font glyph)
  (ptr-set! scratch-glyph _uint16 glyph)
  (sk_font_get_widths_bounds font scratch-glyph 1 scratch-width #f #f)
  (ptr-ref scratch-width _float))

(define (fallback-font f tf)
  (define name-s (sk_typeface_get_family_name tf))
  (define name (sk-string-text name-s))
  (sk_string_destructor name-s)
  (define fallbacks (skfont-fallbacks f))
  (cond
    [(hash-ref fallbacks name #f)
     => (lambda (font)
          (sk_typeface_unref tf)
          font)]
    [else
     (define font (sk_font_new_with_values tf (skfont-size f) 1.0 0.0))
     (sk_typeface_unref tf)
     (configure-font! font (skfont-edging f) (skfont-aligned? f))
     (hash-set! fallbacks name font)
     font]))

;; Discards a fallback typeface that only has placeholder glyphs, such as macOS's
;; ".LastResort", which shows a code point's block instead of the character
(define (real-fallback tf)
  (cond
    [(and tf (regexp-match? #rx"^[.]?LastResort$" (typeface-family-name tf)))
     (sk_typeface_unref tf)
     #f]
    [else tf]))

(define (char-info f ch)
  (define glyphs (skfont-glyphs f))
  (or (hash-ref glyphs ch #f)
      (and (eqv? ch #\tab)
           ;; Drawn as a space with the width of a tab stop
           (let* ([sp (char-info f #\space)]
                  [info (vector-copy sp)])
             (vector-set! info 2 (fl* 8.0 (vector-ref sp 2)))
             (hash-set! glyphs ch info)
             info))
      (let* ([cp (char->integer ch)]
             [main (skfont-font f)]
             [g (sk_font_unichar_to_glyph main cp)])
        (define-values (font glyph)
          (cond
            [(or (not (zero? g)) (cp . < . 32)) (values main g)]
            [else
             (define tf (real-fallback
                         (sk_fontmgr_match_family_style_character
                          fontmgr (skfont-family f) (skfont-style f) #f 0 cp)))
             (cond
               [tf
                (define fb (fallback-font f tf))
                (values fb (sk_font_unichar_to_glyph fb cp))]
               [else (values main 0)])]))
        ;; With feature settings, a character's glyph can be different, so shape it
        (define shaped (and (not (hash-empty? (skfont-features f)))
                            (not (zero? glyph))
                            shaper
                            (shaper font (skfont-size f) (string ch) 0 1 'guess #f
                                    (skfont-features f) #f)))
        (define-values (use-glyph raw-adv)
          (if (and shaped (= 1 (vector-length (vector-ref shaped 0))))
              (values (vector-ref (vector-ref shaped 0) 0) (vector-ref shaped 4))
              (values glyph (glyph-advance font glyph))))
        (define adv (if (skfont-aligned? f) (flround raw-adv) raw-adv))
        (define info
          (let ([m (font-metrics f font)])
            (vector font use-glyph adv (vector-ref m 0) (vector-ref m 1) (vector-ref m 2))))
        (hash-set! glyphs ch info)
        info)))

;; Returns (vector ascent descent height) for `font`, which is the main font of `f` or one of
;; its fallbacks
(define (font-metrics f font)
  (define metrics (skfont-metrics f))
  (or (hash-ref metrics font #f)
      (let ([m (if (eq? font (skfont-font f))
                   (vector (skfont-ascent f) (skfont-descent f) (skfont-height f))
                   (let-values ([(a d h) (font-vertical-metrics font (skfont-aligned? f))])
                     (vector a d h)))])
        (hash-set! metrics font m)
        m)))

;; A list of BCP 47 language tags that asks for an emoji font
(define emoji-bcp47
  (let ([p (malloc (ctype-sizeof _pointer) 'raw)]
        [tag (malloc 9 'raw)])
    (memcpy tag #"und-Zsye\0" 9)
    (ptr-set! p _pointer tag)
    p))

;; Returns a font for an emoji sequence that starts with `cp`
(define (emoji-font f cp)
  (define fallbacks (skfont-fallbacks f))
  (or (hash-ref fallbacks 'emoji #f)
      (let ([tf (real-fallback
                 (sk_fontmgr_match_family_style_character
                  fontmgr (skfont-family f) (skfont-style f) emoji-bcp47 1 cp))])
        (and tf
             (let ([font (fallback-font f tf)])
               (hash-set! fallbacks 'emoji font)
               font)))))

;;;
;;; Shaping
;;;

;; HarfBuzz and the bidirectional algorithm are loaded when this module is instantiated,
;; instead of on first use, so that they are never loaded in the atomic mode of a drawing
;; operation; they cost little compared to the rest of the backend. If HarfBuzz cannot be
;; loaded, combined text is handled character by character; if the bidirectional algorithm
;; cannot be loaded, all text is left-to-right.

;; Shapes a run of text (see "harfbuzz.rkt"), or #f if HarfBuzz is unavailable
(define shaper
  (with-handlers ([exn:fail? (lambda (exn)
                               (log-error "racket/draw: text shaping unavailable: ~a"
                                          (exn-message exn))
                               #f)])
    (dynamic-require 'racket/draw/private/skia/harfbuzz 'shape-run)))

;; Finds a character's script for shaping, or #f if HarfBuzz is unavailable
(define script-finder
  (and shaper
       (dynamic-require 'racket/draw/private/skia/harfbuzz 'char-script)))

;; The Unicode bidirectional algorithm, from the "skia-core-lib" package: a pair of procedures
;; to resolve levels and to reorder items, or #f if the algorithm is unavailable
(define bidi
  (with-handlers ([exn:fail? (lambda (exn)
                               (log-error "racket/draw: bidirectional text unavailable: ~a"
                                          (exn-message exn))
                               #f)])
    (cons (dynamic-require 'skia/bidi 'bidi-resolve-levels)
          (dynamic-require 'skia/bidi 'bidi-reorder-items))))

;; Characters at or above U+0590 might have right-to-left or explicit bidirectional
;; classes; text without them is all left-to-right
(define (maybe-bidi? s)
  (for/or ([ch (in-string s)]) (char>=? ch #\u0590)))

;; Characters in a grapheme cluster that ask for emoji presentation or that form an emoji
;; sequence
(define (emoji-sequence-char? ch)
  (define cp (char->integer ch))
  (or (= cp #xFE0F)                     ; emoji variation selector
      (= cp #x200D)                     ; zero-width joiner
      (= cp #x20E3)                     ; combining enclosing keycap
      (<= #x1F3FB cp #x1F3FF)           ; skin-tone modifiers
      (<= #x1F1E6 cp #x1F1FF)           ; regional indicators
      (<= #xE0020 cp #xE007F)))         ; tags

;; Chooses a font for the grapheme cluster that starts at `pos` and has length `len`
(define (grapheme-font f s pos len)
  (or (and (for/or ([i (in-range pos (+ pos len))])
             (emoji-sequence-char? (string-ref s i)))
           (emoji-font f (char->integer (string-ref s pos))))
      (vector-ref (char-info f (string-ref s pos)) 0)))

;; A shaped run is (vector font glyphs xs ys width); glyphs is a vector of glyph IDs, and xs
;; and ys are flvectors of glyph offsets from the run's origin
;; Shapes text that may contain tabs: the text between tabs is shaped separately, and a run
;; with no glyphs fills the space to a tab stop
(define (shape-text f s per-grapheme?)
  (cond
    [(for/or ([ch (in-string s)]) (eqv? ch #\tab))
     (define tab-w (vector-ref (char-info f #\tab) 2))
     (define (gap w) (vector (skfont-font f) (vector) (make-flvector 0) (make-flvector 0) w))
     (let loop ([pieces (string-split s "\t" #:trim? #f)] [x 0.0] [acc '()])
       (define runs (if (equal? (car pieces) "")
                        '()
                        (shape-text-without-tabs f (car pieces) per-grapheme?)))
       (define end (for/fold ([x x]) ([r (in-list runs)]) (fl+ x (vector-ref r 4))))
       (cond
         [(null? (cdr pieces)) (apply append (reverse (cons runs acc)))]
         [else
          ;; Each grapheme cluster is drawn by itself in 'grapheme mode, so a tab there has
          ;; the full width, as when drawing by characters
          (define stop (if (or per-grapheme? (not (tab-w . fl> . 0.0)))
                           (fl+ end tab-w)
                           (fl* tab-w (fl+ 1.0 (flfloor (fl/ end tab-w))))))
          (loop (cdr pieces) stop (list* (list (gap (fl- stop end))) runs acc))]))]
    [else (shape-text-without-tabs f s per-grapheme?)]))

(define (shape-text-without-tabs f s per-grapheme?)
  (define shape-run shaper)
  (define len (string-length s))
  (define levels (and (not per-grapheme?)
                      (maybe-bidi? s)
                      bidi
                      (let-values ([(levels dir) ((car bidi) s 'auto)])
                        levels)))
  (define (level-at i) (if levels (vector-ref levels i) 0))
  ;; A grapheme cluster's script, or #f if its characters all take on the script of surrounding
  ;; text; scripts matter only for runs that combine grapheme clusters
  (define char-script (and (not per-grapheme?) script-finder))
  (define (grapheme-script pos glen)
    (and char-script
         (for/or ([i (in-range pos (+ pos glen))])
           (char-script (string-ref s i)))))
  ;; Split into runs of (vector font start end level script), in logical order, where `script`
  ;; is #f if the run so far has only characters that take on the script of surrounding text;
  ;; such characters join the preceding run, as with Pango, or the following one at the start
  (define runs
    (let loop ([pos 0] [run #f] [acc '()])
      (cond
        [(= pos len) (reverse (if run (cons run acc) acc))]
        [else
         (define glen (string-grapheme-span s pos))
         (define font (grapheme-font f s pos glen))
         (define level (level-at pos))
         (define script (grapheme-script pos glen))
         (if (and run
                  (not per-grapheme?)
                  (eq? font (vector-ref run 0))
                  (eqv? level (vector-ref run 3))
                  (or (not script)
                      (not (vector-ref run 4))
                      (eqv? script (vector-ref run 4))))
             (loop (+ pos glen)
                   (vector font (vector-ref run 1) (+ pos glen) level (or (vector-ref run 4) script))
                   acc)
             (loop (+ pos glen)
                   (vector font pos (+ pos glen) level script)
                   (if run (cons run acc) acc)))])))
  ;; Put runs in visual order
  (define visual-runs (if levels
                          ((cdr bidi) runs (lambda (r) (vector-ref r 3)))
                          runs))
  ;; Advances are rounded only for aligned text; 'unaligned is documented to disable rounding,
  ;; even though Pango (used in Cairo mode) rounds glyph positions in either mode
  (define round? (skfont-aligned? f))
  (for/list ([r (in-list visual-runs)])
    (define font (vector-ref r 0))
    (define start (vector-ref r 1))
    (define end (vector-ref r 2))
    (define level (vector-ref r 3))
    (define shaped
      (and shape-run
           (shape-run font (skfont-size f) s start end
                      (if levels (odd? level) 'guess)
                      (vector-ref r 4)
                      (skfont-features f)
                      round?)))
    (if shaped
        (vector font (vector-ref shaped 0) (vector-ref shaped 1) (vector-ref shaped 2)
                (vector-ref shaped 4))
        ;; Fallback: character by character
        (let* ([n (- end start)]
               [glyphs (make-vector n 0)]
               [xs (make-flvector n)])
          (define w
            (for/fold ([x 0.0]) ([i (in-range n)])
              (define info (char-info f (string-ref s (+ start i))))
              (vector-set! glyphs i (vector-ref info 1))
              (flvector-set! xs i x)
              (fl+ x (vector-ref info 2))))
          (vector font glyphs xs (make-flvector n) w)))))

;;;
;;; Measuring and drawing
;;;

(define (text-width f s)
  (for/fold ([w 0.0]) ([ch (in-string s)])
    (fl+ w (vector-ref (char-info f ch) 2))))

;; Draws or adds to the path (depending on `mode`) and/or measures text; `x` and `y` are the
;; top-left corner in user space
(define (text cr mode s x y desc smoothing hinting underlined? blank?
              [combine-mode #f] [features #hash()])
  (with-skfont [f (desc smoothing hinting features)]
    (if (and combine-mode shaper)
        (shaped-text cr mode (if (eq? combine-mode 'grapheme) s (string-before-nul s)) x y f
                     underlined? blank? (eq? combine-mode 'grapheme))
        (char-text cr mode s x y f underlined? blank?))))

;; Combined text ends at the first NUL character, as with Pango (which receives the text as a
;; C string); text drawn by characters or by grapheme clusters, as with Pango, does not
(define (string-before-nul s)
  (define i (for/first ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\nul)) i))
  (if i (substring s 0 i) s))

(define (char-text cr mode s x y f underlined? blank?)
  (define-values (w ascent descent height)
    (let loop ([i 0] [w 0.0] [a (skfont-ascent f)] [d (skfont-descent f)] [h (skfont-height f)])
      (cond
        [(= i (string-length s)) (values (if blank? 0.0 w) a d h)]
        [else
         (define info (char-info f (string-ref s i)))
         (loop (add1 i)
               (fl+ w (vector-ref info 2))
               (flmax a (vector-ref info 3))
               (flmax d (vector-ref info 4))
               (flmax h (vector-ref info 5)))])))
  (define baseline (fl+ (real->double-flonum y) ascent))
  (case mode
    [(draw)
     (unless blank?
       (define blob (make-blob f s (real->double-flonum x) baseline))
       (skcr-draw-with-source
        cr
        (lambda (canvas paint)
          (sk_canvas_draw_text_blob canvas blob 0.0 0.0 paint)
          (when underlined?
            (draw-underline canvas paint f (real->double-flonum x) baseline w))))
       (sk_textblob_unref blob))]
    [(path)
     (define p (sk_path_new))
     (for/fold ([px (real->double-flonum x)]) ([ch (in-string s)])
       (define info (char-info f ch))
       (sk_path_rewind p)
       (when (sk_font_get_path (vector-ref info 0) (vector-ref info 1) p)
         (skcr-append-path! cr p px baseline))
       (fl+ px (vector-ref info 2)))
     (sk_path_delete p)]
    [else (void)])
  (values w height descent 0.0))

;; Measures, draws, or adds to the path for shaped text
(define (shaped-text cr mode s x y f underlined? blank? per-grapheme?)
  (define runs (shape-text f s per-grapheme?))
  (define-values (w ascent descent height)
    (for/fold ([w 0.0] [a (skfont-ascent f)] [d (skfont-descent f)] [h (skfont-height f)])
              ([r (in-list runs)])
      (define m (font-metrics f (vector-ref r 0)))
      (values (fl+ w (vector-ref r 4))
              (flmax a (vector-ref m 0))
              (flmax d (vector-ref m 1))
              (flmax h (vector-ref m 2)))))
  (define x0 (real->double-flonum x))
  (define baseline (fl+ (real->double-flonum y) ascent))
  (case mode
    [(draw)
     (unless blank?
       (define builder (sk_textblob_builder_new))
       (for/fold ([rx x0]) ([r (in-list runs)])
         (define glyphs (vector-ref r 1))
         (define n (vector-length glyphs))
         (unless (zero? n)
           (define xs (vector-ref r 2))
           (define ys (vector-ref r 3))
           (sk_textblob_builder_alloc_run_pos builder (vector-ref r 0) n #f scratch-runbuffer)
           (define gp (ptr-ref scratch-runbuffer _pointer 0))
           (define pp (ptr-ref scratch-runbuffer _pointer 1))
           (for ([k (in-range n)])
             (ptr-set! gp _uint16 k (bitwise-and (vector-ref glyphs k) #xFFFF))
             (ptr-set! pp _float (* 2 k) (fl+ rx (flvector-ref xs k)))
             (ptr-set! pp _float (add1 (* 2 k)) (fl+ baseline (flvector-ref ys k)))))
         (fl+ rx (vector-ref r 4)))
       (define blob (sk_textblob_builder_make builder))
       (sk_textblob_builder_delete builder)
       (when blob
         (skcr-draw-with-source
          cr
          (lambda (canvas paint)
            (sk_canvas_draw_text_blob canvas blob 0.0 0.0 paint)
            (when underlined?
              (draw-underline canvas paint f x0 baseline w))))
         (sk_textblob_unref blob)))]
    [(path)
     (define p (sk_path_new))
     (for/fold ([rx x0]) ([r (in-list runs)])
       (define glyphs (vector-ref r 1))
       (for ([g (in-vector glyphs)]
             [gx (in-flvector (vector-ref r 2))]
             [gy (in-flvector (vector-ref r 3))])
         (sk_path_rewind p)
         (when (sk_font_get_path (vector-ref r 0) g p)
           (skcr-append-path! cr p (fl+ rx gx) (fl+ baseline gy))))
       (fl+ rx (vector-ref r 4)))
     (sk_path_delete p)]
    [else (void)])
  (values (if blank? 0.0 (if (skfont-aligned? f) (flround w) w))
          height descent 0.0))

(define (draw-underline canvas paint f x baseline w)
  (define r (malloc RECT-SIZE 'raw))
  (define top (fl+ baseline (fl- (skfont-underline-position f)
                                 (fl/ (skfont-underline-thickness f) 2.0))))
  (ptr-set! r _float 0 x)
  (ptr-set! r _float 1 top)
  (ptr-set! r _float 2 (fl+ x w))
  (ptr-set! r _float 3 (fl+ top (skfont-underline-thickness f)))
  (sk_canvas_draw_rect canvas r paint)
  (free r))

;; Builds a text blob with one run per consecutive sequence of characters that use the same
;; font
(define (make-blob f s x baseline)
  (define builder (sk_textblob_builder_new))
  (define len (string-length s))
  (let loop ([i 0] [px x])
    (when (i . < . len)
      (define font (vector-ref (char-info f (string-ref s i)) 0))
      (define end (let run-end ([j (add1 i)])
                    (if (and (j . < . len)
                             (eq? font (vector-ref (char-info f (string-ref s j)) 0)))
                        (run-end (add1 j))
                        j)))
      (define n (- end i))
      (sk_textblob_builder_alloc_run_pos builder font n #f scratch-runbuffer)
      (define glyphs (ptr-ref scratch-runbuffer _pointer 0))
      (define pos (ptr-ref scratch-runbuffer _pointer 1))
      (define next-px
        (for/fold ([px px]) ([k (in-range n)])
          (define info (char-info f (string-ref s (+ i k))))
          (ptr-set! glyphs _uint16 k (vector-ref info 1))
          (ptr-set! pos _float (* 2 k) px)
          (ptr-set! pos _float (add1 (* 2 k)) baseline)
          (fl+ px (vector-ref info 2))))
      (loop end next-px)))
  (begin0
    (sk_textblob_builder_make builder)
    (sk_textblob_builder_delete builder)))

(define (glyph-exists? desc smoothing hinting ch)
  (with-skfont [f (desc smoothing hinting)]
    (not (zero? (vector-ref (char-info f ch) 1)))))

(define sample-text "The quick brown fox jumps over the lazy dog.")

;; Like Pango's approximate character width: the average advance over sample text
(define (char-width desc smoothing hinting)
  (with-skfont [f (desc smoothing hinting)]
    (define font (skfont-font f))
    (fl/ (for/fold ([w 0.0]) ([ch (in-string sample-text)])
           (fl+ w (glyph-advance font (sk_font_unichar_to_glyph font (char->integer ch)))))
         (->fl (string-length sample-text)))))

(define (char-height desc smoothing hinting)
  (with-skfont [f (desc smoothing hinting)]
    (sk_font_get_metrics (skfont-font f) scratch-metrics)
    (define metrics (ptr-ref scratch-metrics _sk-font-metrics))
    (fl+ (fl- 0.0 (sk-font-metrics-ascent metrics))
         (sk-font-metrics-descent metrics))))

;;;
;;; Font lists
;;;

(define (sk-string->string s)
  (begin0
    (sk-string-text s)
    (sk_string_destructor s)))

;; Like `get-face-list` with Pango: family names, or (with `all-variants?`) a description
;; string for each face, such as "Helvetica, Bold"
(define (face-list mode all-variants?)
  (check-font-files!)
  (define style (sk_fontstyle_new 400 5 SK-FONT-SLANT-UPRIGHT))
  (define (styleset-faces set family)
    (for/list ([i (in-range (sk_fontstyleset_get_count set))])
      (define name-s (sk_string_new_empty))
      (sk_fontstyleset_get_style set i style name-s)
      (sk_string_destructor name-s)
      (define str (font-desc-style-string
                   (font-desc (list family)
                              (case (sk_fontstyle_get_slant style)
                                [(1) 'italic] [(2) 'oblique] [else 'normal])
                              (sk_fontstyle_get_weight style)
                              (sk_fontstyle_get_width style)
                              'normal #f #f)))
      (if (string=? str "")
          family
          (string-append family ", " str))))
  (define (mono? set)
    (and ((sk_fontstyleset_get_count set) . > . 0)
         (let ([tf (sk_fontstyleset_create_typeface set 0)])
           (and tf
                (begin0
                  (sk_typeface_is_fixed_pitch tf)
                  (sk_typeface_unref tf))))))
  (define system-faces
    (for*/list ([i (in-range (sk_fontmgr_count_families fontmgr))]
                [family (in-value (let ([s (sk_string_new_empty)])
                                    (sk_fontmgr_get_family_name fontmgr i s)
                                    (sk-string->string s)))]
                [set (in-value (sk_fontmgr_create_styleset fontmgr i))]
                #:when (or (eq? mode 'all)
                           (mono? set) (begin (sk_fontstyleset_unref set) #f))
                [face (in-list (begin0
                                 (if all-variants?
                                     (styleset-faces set family)
                                     (list family))
                                 (sk_fontstyleset_unref set)))])
      face))
  (define added-faces
    (for/list ([a (in-list added-typefaces)]
               #:when (or (eq? mode 'all) (sk_typeface_is_fixed_pitch (vector-ref a 1))))
      (define family (typeface-family-name (vector-ref a 1)))
      (define str (and all-variants?
                       (font-desc-style-string
                        (font-desc (list family)
                                   (case (vector-ref a 3) [(1) 'italic] [(2) 'oblique] [else 'normal])
                                   (vector-ref a 2) 5 'normal #f #f))))
      (if (and str (not (string=? str "")))
          (string-append family ", " str)
          family)))
  ;; Generic names, as listed by Pango
  (define generic-faces
    (case (system-type)
      [(macosx) (if (eq? mode 'mono)
                    '("Monospace")
                    '("Sans" "Serif" "Monospace" "system-ui" "fantasy" "cursive"
                      ".AppleSystemUIFont"))]
      [else '()]))
  (sk_fontstyle_delete style)
  (sort (remove-duplicates (append system-faces added-faces generic-faces)) string<?))

(define skia-text-procs
  (hasheq 'face-list face-list
          'text text
          'glyph-exists? glyph-exists?
          'char-width char-width
          'char-height char-height))
