#lang racket/base

;;;
;;; Backend-Neutral Font Descriptions
;;;

;; A `font-desc` describes the font that a font% object selects: a family list and the style,
;; weight, stretch, variant, and size. It has the information of a Pango font description, but
;; it does not depend on Pango, so it can be used by a drawing backend that does not use Pango.
;;
;; A font% face string that contains a comma is a font description string in Pango's syntax,
;; so `parse-font-description` implements the grammar of `pango_font_description_from_string`:
;;
;;   [FAMILY-LIST] [STYLE-OPTIONS] [SIZE] [VARIATIONS] [FEATURES]
;;
;; where FAMILY-LIST is a comma-separated list of families, STYLE-OPTIONS is a whitespace-
;; separated list of style, weight, variant, stretch, and gravity words, SIZE is a number
;; optionally followed by "px", VARIATIONS starts with "@", and FEATURES starts with "#".
;; Words are matched case-insensitively, and a hyphen in a word's standard spelling is
;; optional. Gravity words, variations, and features are recognized but ignored.

(require racket/string)

(provide (struct-out font-desc)
         parse-font-description
         make-font-desc
         font-desc-style-string)

(struct font-desc (families  ; list of strings, possibly empty
                   style     ; 'normal, 'italic, or 'oblique
                   weight    ; integer, where 400 is normal
                   stretch   ; 1 to 9, where 5 is normal
                   variant   ; 'normal, 'small-caps, etc.
                   size      ; size in pixels, or #f if unspecified
                   size-in-pixels?) ; whether a size from a string was in pixels
  #:authentic)

(define default-desc (font-desc '() 'normal 400 5 'normal #f #f))

(define weight-words
  '(("Thin" . 100) ("Ultra-Light" . 200) ("Extra-Light" . 200) ("Light" . 300)
    ("Semi-Light" . 350) ("Demi-Light" . 350) ("Book" . 380) ("Regular" . 400)
    ("Medium" . 500) ("Semi-Bold" . 600) ("Demi-Bold" . 600) ("Bold" . 700)
    ("Ultra-Bold" . 800) ("Extra-Bold" . 800) ("Heavy" . 900) ("Black" . 900)
    ("Ultra-Heavy" . 1000) ("Extra-Heavy" . 1000)))

(define style-words
  '(("Roman" . normal) ("Oblique" . oblique) ("Italic" . italic)))

(define variant-words
  '(("Small-Caps" . small-caps) ("All-Small-Caps" . all-small-caps)
    ("Petite-Caps" . petite-caps) ("All-Petite-Caps" . all-petite-caps)
    ("Unicase" . unicase) ("Title-Caps" . title-caps)))

(define stretch-words
  '(("Ultra-Condensed" . 1) ("Extra-Condensed" . 2) ("Condensed" . 3)
    ("Semi-Condensed" . 4) ("Semi-Expanded" . 6) ("Expanded" . 7)
    ("Extra-Expanded" . 8) ("Ultra-Expanded" . 9)))

(define gravity-words
  '("Not-Rotated" "South" "Upside-Down" "North" "Rotated-Left" "East" "Rotated-Right" "West"))

;; Like Pango's `field_matches`: case-insensitive, and a hyphen in `std` can be omitted
(define (word-matches? std word)
  (let loop ([i 0] [j 0])
    (cond
      [(= j (string-length word)) (= i (string-length std))]
      [(= i (string-length std)) #f]
      [(char=? (char-downcase (string-ref std i)) (char-downcase (string-ref word j)))
       (loop (add1 i) (add1 j))]
      [(char=? (string-ref std i) #\-) (loop (add1 i) j)]
      [else #f])))

(define (lookup words word)
  (for/first ([p (in-list words)]
              #:when (word-matches? (car p) word))
    (cdr p)))

;; Applies a style word to `d`, or returns #f if `word` is not a style word
(define (apply-style-word d word)
  (cond
    [(word-matches? "Normal" word) d]
    [(lookup weight-words word)
     => (lambda (w) (struct-copy font-desc d [weight w]))]
    [(regexp-match? #px"^[0-9]+$" word)
     (struct-copy font-desc d [weight (string->number word)])]
    [(lookup style-words word)
     => (lambda (s) (struct-copy font-desc d [style s]))]
    [(lookup variant-words word)
     => (lambda (v) (struct-copy font-desc d [variant v]))]
    [(lookup stretch-words word)
     => (lambda (s) (struct-copy font-desc d [stretch s]))]
    [(for/or ([g (in-list gravity-words)]) (word-matches? g word)) d]
    [else #f]))

(define (space? c) (memv c '(#\space #\tab #\newline #\return #\page #\vtab)))

;; Returns the start of the last word in `s` before `end`, where a word ends at whitespace or
;; (when `comma-stops?`) a comma, and the end of the word
(define (last-word s end comma-stops?)
  (define word-end (let loop ([i end])
                     (if (and (i . > . 0) (space? (string-ref s (sub1 i))))
                         (loop (sub1 i))
                         i)))
  (define word-start (let loop ([i word-end])
                       (if (and (i . > . 0)
                                (let ([c (string-ref s (sub1 i))])
                                  (not (or (space? c) (and comma-stops? (char=? c #\,))))))
                           (loop (sub1 i))
                           i)))
  (values word-start word-end))

(define (parse-size word)
  (define m (regexp-match #px"^([0-9]*[.]?[0-9]+|[0-9]+[.])(px)?$" word))
  (and m
       (cons (exact->inexact (string->number (if (regexp-match? #rx"[.]$" (cadr m))
                                                  (string-append (cadr m) "0")
                                                  (cadr m))))
             (and (caddr m) #t))))

(define (parse-font-description str)
  (define-values (d end)
    (let loop ([d default-desc] [end (string-length str)] [phase 'features])
      (define-values (ws we) (last-word str end #f))
      (define word (substring str ws we))
      (case phase
        [(features)
         (if (and (positive? (string-length word)) (char=? (string-ref word 0) #\#))
             (loop d ws 'variations)
             (loop d end 'variations))]
        [(variations)
         (if (and (positive? (string-length word)) (char=? (string-ref word 0) #\@))
             (loop d ws 'size)
             (loop d end 'size))]
        [(size)
         (define size (parse-size word))
         (if size
             (loop (struct-copy font-desc d [size (car size)] [size-in-pixels? (cdr size)])
                   ws 'style)
             (loop d end 'style))]
        [else
         (define-values (ws we) (last-word str end #t))
         (define new-d (and (we . > . ws)
                            (apply-style-word d (substring str ws we))))
         (if new-d
             (loop new-d ws 'style)
             (values d end))])))
  (define families
    (let* ([s (string-trim (substring str 0 end))]
           [s (if (and (positive? (string-length s))
                       (char=? #\, (string-ref s (sub1 (string-length s)))))
                  (substring s 0 (sub1 (string-length s)))
                  s)])
      (for/list ([f (in-list (string-split s "," #:trim? #f))]
                 #:unless (string=? (string-trim f) ""))
        (string-trim f))))
  (struct-copy font-desc d [families families]))

;; Like `pango_font_description_to_string` without the family and size: the non-default
;; weight, style, stretch, and variant, in that order and with Pango's spelling
(define (font-desc-style-string d)
  (define (name words v)
    (for/first ([p (in-list words)] #:when (equal? (cdr p) v)) (car p)))
  (string-join
   (append
    (let ([w (font-desc-weight d)])
      (if (= w 400) '() (list (or (name weight-words w) (format "weight=~a" w)))))
    (if (eq? (font-desc-style d) 'normal) '() (list (name style-words (font-desc-style d))))
    (if (= (font-desc-stretch d) 5) '() (list (name stretch-words (font-desc-stretch d))))
    (if (eq? (font-desc-variant d) 'normal) '() (list (name variant-words (font-desc-variant d)))))
   " "))

(define weight-symbol-values
  #hasheq((thin . 100) (ultralight . 200) (light . 300) (semilight . 350) (book . 380)
          (normal . 400) (medium . 500) (semibold . 600) (bold . 700) (ultrabold . 800)
          (heavy . 900) (ultraheavy . 1000)))

;; Creates a description the same way as font% creates a Pango description: `name` is a
;; family, or a description string if it contains a comma; a non-default style or weight
;; overrides any in the string; and `size-in-pixels` is the size
(define (make-font-desc name style weight size-in-pixels)
  (define d (if (regexp-match? #rx"," name)
                (parse-font-description name)
                (struct-copy font-desc default-desc [families (list name)])))
  (struct-copy font-desc d
               [style (case style
                        [(normal) (font-desc-style d)]
                        [(slant) 'oblique]
                        [else style])]
               [weight (if (or (eq? weight 'normal) (eqv? weight 300))
                           (font-desc-weight d)
                           (hash-ref weight-symbol-values weight weight))]
               [size (exact->inexact size-in-pixels)]
               [size-in-pixels? #t]))
