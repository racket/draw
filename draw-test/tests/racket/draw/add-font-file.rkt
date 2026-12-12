#lang racket/base
(require racket/class
         racket/draw
         racket/file
         racket/place
         racket/runtime-path
         rackunit
         syntax/location)

;; Checks `add-font-file!` with a font that is certainly not
;; installed: the one in the "add-font-file" directory, which was
;; generated for this test with fontTools. Its family is "Racket Draw
;; Test", and it has glyphs only for A-Z and 0-9, each of which is a
;; box with a hole and has a different width.

(define-runtime-path file "add-font-file/RacketDrawTest-Regular.ttf")
(define family "Racket Draw Test")

(define probe "EFFICIENT EXTRACTION 0123456789")
(define bogus "no such family zz81")

(define (width dc fam #:size [size 64])
  (define-values (w h d a)
    (send dc get-text-extent probe
          (make-font #:face fam #:size size #:size-in-pixels? #t)
          #t))
  w)

;; Draws `probe` with `font` and returns the pixels
(define (render font #:scale [scale 1.0] #:smoothing [smoothing 'smoothed])
  (define bm (make-bitmap 900 120))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-background "white")
  (send dc clear)
  (send dc set-smoothing smoothing)
  (send dc scale scale scale)
  (send dc set-font font)
  (send dc draw-text probe 5 5)
  (define bstr (make-bytes (* 4 900 120)))
  (send bm get-argb-pixels 0 0 900 120 bstr)
  bstr)

;; A place that started before a file was added sees its fonts, and a
;; place can add a file that another place has added already
(module in-place racket/base
  (require racket/class
           racket/draw
           racket/place)
  (provide go)
  (define (go ch)
    (define family (place-channel-get ch))
    (define bogus (place-channel-get ch))
    (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
    (define (width fam)
      (define-values (w h d a)
        (send dc get-text-extent "EFFICIENT EXTRACTION"
              (make-font #:face fam #:size 64 #:size-in-pixels? #t)
              #t))
      w)
    ;; measure before the file is added, so that this place has font
    ;; maps and caches to discard
    (place-channel-put ch (= (width family) (width bogus)))
    (define file (bytes->path (place-channel-get ch)))
    (place-channel-put ch (list (not (= (width family) (width bogus)))
                                (and (member family (get-face-list)) #t)
                                (void? (add-font-file! file))))))

;; ----------------------------------------
;; Errors, which need no font

(check-exn exn:fail:filesystem?
           (lambda ()
             (add-font-file! (build-path (find-system-path 'temp-dir) "no-such-font-zz81.ttf")))
           "missing file")

(check-exn exn:fail:contract?
           (lambda () (add-font-file! 'not-a-path))
           "not a path")

(let ([not-a-font (make-temporary-file "notafont~a.ttf")])
  (dynamic-wind
   void
   (lambda ()
     (call-with-output-file not-a-font #:exists 'truncate
       (lambda (o) (write-string "this is not a font\n" o)))
     (check-exn (lambda (exn) (and (exn:fail? exn)
                                   (not (exn:fail:filesystem? exn))))
                (lambda () (add-font-file! not-a-font))
                "file that is not a font"))
   (lambda () (delete-file not-a-font))))

;; ----------------------------------------
;; A font that is not installed

;; Windows needs Pango 1.56 or later
(with-handlers ([exn:fail:unsupported?
                 (lambda (exn) (printf "skipping: ~a\n" (exn-message exn)))])
  (let ()
    ;; A dc that measures text before the font is added, so that font
    ;; maps and per-dc caches exist when it is added
    (define dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
    (define early-font (make-font #:face family #:size 60 #:size-in-pixels? #t))
    (define bogus-font (make-font #:face bogus #:size 60 #:size-in-pixels? #t))

    ;; measured without `combine?`, which uses a per-dc cache of sizes
    (define (plain-width dc)
      (define-values (w h d a) (send dc get-text-extent probe early-font))
      w)
    (define plain-w-before (plain-width dc))
    (define w-before (width dc family))
    (define w-bogus (width dc bogus))
    (define px-before (render early-font))
    (define px-bogus (render bogus-font))

    (define pl (dynamic-place (quote-module-path in-place) 'go))
    (place-channel-put pl family)
    (place-channel-put pl bogus)
    (check-equal? (sync/timeout 120 pl) #t
                  "precondition, other place: font is not installed")

    (check-equal? w-before w-bogus
                  "precondition: font is not installed (measures like a missing family)")
    (check-false (member family (get-face-list))
                 "precondition: font is not listed")

    (check-pred void? (add-font-file! file))
    (check-pred void? (add-font-file! file)
                "adding the same file again is allowed")

    (define w-after (width dc family))
    (check-not-equal? w-after (width dc bogus)
                      "same dc: family now measures differently from a missing family")
    (check-not-equal? plain-w-before (plain-width dc)
                      "same dc: cached sizes for uncombined text are not reused")
    (check-not-equal? (width dc family #:size 37) (width dc bogus #:size 37)
                      "same dc: a size that was never measured resolves, too")
    (check-not-false (member family (get-face-list))
                     "family is listed by get-face-list")
    (check-equal? w-bogus (width dc bogus)
                  "a missing family still measures as before")

    (define new-dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
    (check-equal? w-after (width new-dc family)
                  "new dc: family measures the same as in the old dc")

    (place-channel-put pl (path->bytes file))
    (check-equal? (sync/timeout 120 pl) '(#t #t #t)
                  "other place: family resolves, is listed, and the file can be added again")
    (place-kill pl)

    (define th-result #f)
    (thread-wait (thread (lambda () (set! th-result (width new-dc family)))))
    (check-equal? w-after th-result
                  "other thread: family measures the same")

    ;; Drawing: a font object made before the add, one made after, and
    ;; variations that use different font maps
    (define (family-font #:face [face family]
                         #:size [size 60]
                         #:weight [weight 'normal]
                         #:smoothing [smoothing 'default])
      (make-font #:face face #:size size #:weight weight #:smoothing smoothing
                 #:size-in-pixels? #t))
    (define px-early (render early-font))
    (define px-late (render (family-font)))
    (define px-bogus2 (render bogus-font))
    (define px-bold (render (family-font #:weight 'bold)))
    (define px-bogus-bold (render (family-font #:face bogus #:weight 'bold)))
    (define px-scaled (render (family-font #:size 40) #:scale 1.5))
    (define px-scaled-bogus (render (family-font #:face bogus #:size 40) #:scale 1.5))
    (define px-unsmoothed
      (render (family-font #:smoothing 'unsmoothed) #:smoothing 'unsmoothed))
    (define px-unsmoothed-bogus
      (render (family-font #:face bogus #:smoothing 'unsmoothed) #:smoothing 'unsmoothed))

    (check-true (equal? px-before px-bogus)
                "drawing before the add looked like a missing family")
    (check-false (equal? px-early px-before)
                 "drawing with a font made before the add changed")
    (check-false (equal? px-early px-bogus2)
                 "drawing differs from a missing family")
    (check-true (equal? px-early px-late)
                "font made before and font made after draw the same")
    ;; whether bold is synthesized for a regular-only family depends on
    ;; the platform, so don't require it to differ from regular
    (check-false (equal? px-bold px-bogus-bold)
                 "bold draws with the added font")
    (check-false (equal? px-scaled px-scaled-bogus)
                 "scaled dc draws with the added font")
    (check-false (equal? px-unsmoothed px-unsmoothed-bogus)
                 "unsmoothed drawing uses the added font")

    ;; A recorded drawing is played back with the added font
    (define rec (new record-dc% [width 900] [height 120]))
    (send rec set-font early-font)
    (send rec draw-text probe 5 5)
    (define (play-back proc)
      (define bm (make-bitmap 900 120))
      (define dc (new bitmap-dc% [bitmap bm]))
      (send dc set-background "white")
      (send dc clear)
      (send dc set-smoothing 'smoothed)
      (proc dc)
      (define bstr (make-bytes (* 4 900 120)))
      (send bm get-argb-pixels 0 0 900 120 bstr)
      bstr)
    (check-true (equal? px-early (play-back (send rec get-recorded-procedure)))
                "record-dc% playback draws with the added font")

    ;; PDF, PostScript, and SVG output
    (define (check-output what make-dc)
      (define out-file (make-temporary-file "addfont~a"))
      (dynamic-wind
       void
       (lambda ()
         (define dc (make-dc out-file))
         (send dc start-doc "add-font-file")
         (send dc start-page)
         (send dc set-font (make-font #:face family #:size 30))
         (send dc draw-text probe 10 10)
         (send dc end-page)
         (send dc end-doc)
         (check-true (positive? (file-size out-file)) what))
       (lambda () (delete-file out-file))))
    (check-output "pdf-dc%"
                  (lambda (f)
                    (new pdf-dc% [interactive #f] [output f] [width 500] [height 120])))
    (check-output "post-script-dc%"
                  (lambda (f)
                    (new post-script-dc% [interactive #f] [output f] [width 500] [height 120])))
    (check-output "svg-dc%"
                  (lambda (f)
                    (new svg-dc% [output f] [exists 'truncate] [width 500] [height 120])))))
