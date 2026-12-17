#lang racket/base
;; Implements `add-font-file!`.
;;
;; A font file is registered with the platform for the current
;; process, and it is added to each Pango font map when the font map
;; is created. An existing font map is never updated, because the
;; CoreText font map cannot be, and the Fontconfig font map of Pango
;; 1.58 keeps stale lookups. Instead, adding a file starts a new
;; generation, and "dc.rkt" discards its font maps when the generation
;; changes.
;;
;; Registration is for the whole process, so the list of added files
;; is shared by all places.
(require ffi/unsafe
         ffi/unsafe/define
         ffi/unsafe/atomic
         ffi/unsafe/global
         ffi/winapi
         (only-in ffi/file security-guard-check-file)
         "../unsafe/pango.rkt"
         "../unsafe/cairo-lib.rkt"
         (only-in "../unsafe/cairo.rkt" cairo-lock-name))

(provide add-font-file!
         (protect-out font-file-generation
                      install-font-files!
                      get-added-font-files))

(define (fail who path why)
  (error who "could not load font file\n  path: ~a\n  reason: ~a" path why))

;; ----------------------------------------
;; Registering a file with the platform

;; `(register-font-file! who path)` raises an exception if the platform
;; does not accept the file, and `(unregister-font-file! path)` is for
;; when a font map then rejects it
(define-values (register-font-file! unregister-font-file!)
  (case (system-type)
    [(windows)
     ;; Pango finds fonts through DirectWrite, but Cairo draws them
     ;; with GDI, so GDI needs the file, too
     (define-ffi-definer define-gdi (ffi-lib "gdi32.dll"))
     (define FR_PRIVATE #x10)
     (define-gdi AddFontResourceExW
       (_fun #:abi winapi _string/utf-16 _uint32 (_pointer = #f) -> _int))
     (define-gdi RemoveFontResourceExW
       (_fun #:abi winapi _string/utf-16 _uint32 (_pointer = #f) -> _bool))
     (values
      (lambda (who path)
        (unless pango_font_map_add_font_file
          (raise (exn:fail:unsupported
                  (format "~a: not supported with the available version of Pango" who)
                  (current-continuation-marks))))
        (when (zero? (AddFontResourceExW (path->string path) FR_PRIVATE))
          (fail who path "not accepted as a font by the operating system")))
      (lambda (path)
        (void (RemoveFontResourceExW (path->string path) FR_PRIVATE))))]
    [(macosx)
     ;; The CoreText font map finds registered fonts when it is created
     (define cf-lib (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
     (define ct-lib (ffi-lib "/System/Library/Frameworks/CoreText.framework/CoreText"))
     (define-ffi-definer define-cf cf-lib)
     (define-ffi-definer define-ct ct-lib)
     (define _CFIndex _long)
     (define kCTFontManagerScopeProcess 1)
     (define-cf CFURLCreateFromFileSystemRepresentation
       (_fun (_pointer = #f) _bytes _CFIndex _stdbool -> _pointer))
     (define-cf CFRelease (_fun _pointer -> _void))
     (define-cf CFArrayGetCount (_fun _pointer -> _CFIndex))
     (define-ct CTFontManagerCreateFontDescriptorsFromURL (_fun _pointer -> _pointer))
     (define-ct CTFontManagerRegisterFontsForURL
       (_fun _pointer _int (_pointer = #f) -> _stdbool))
     (values
      (lambda (who path)
        (define bstr (path->bytes path))
        (define url (CFURLCreateFromFileSystemRepresentation bstr (bytes-length bstr) #f))
        (unless url (fail who path "could not be converted to a URL"))
        ;; Registration fails for a file that is already registered,
        ;; so check for font descriptors, instead
        (define descs (CTFontManagerCreateFontDescriptorsFromURL url))
        (define font? (and descs (positive? (CFArrayGetCount descs))))
        (when descs (CFRelease descs))
        (when font?
          (void (CTFontManagerRegisterFontsForURL url kCTFontManagerScopeProcess)))
        (CFRelease url)
        (unless font?
          (fail who path "not accepted as a font by the operating system")))
      void)]
    [else
     (define-ffi-definer define-fc fontconfig-lib)
     ;; Pango 1.56 and later needs no registration. For older versions,
     ;; a font map uses the Fontconfig configuration that is current
     ;; when it is created. The lock is the one for Pango calls, since
     ;; another place must not use the configuration during a change.
     (define-fc FcConfigAppFontAddFile
       (_fun #:lock-name (or cairo-lock-name "pango-lock") (_pointer = #f) _path -> _bool))
     (values
      (lambda (who path)
        (unless pango_font_map_add_font_file
          (unless (FcConfigAppFontAddFile path)
            (fail who path "not accepted as a font by Fontconfig"))))
      void)]))

;; For a font map that was just created; returns #f if the font map
;; rejects the file
(define (font-map-add-font-file! fm path)
  (or (eq? 'macosx (system-type))
      (not pango_font_map_add_font_file)
      (pango_font_map_add_font_file fm path)))

;; ----------------------------------------
;; Added files

;; The list of added files is a sequence of process globals: the Nth
;; file's path is registered under the Nth key. A file is added by
;; claiming the first unused key, which `register-process-global`
;; makes atomic across places.
(define (font-file-key n)
  (string->bytes/utf-8 (format "racket/draw:font-file:~a" n)))

;; The part of the list that this place has seen, most recent first
(define added-font-files '())
(define added-count 0)
(define next-key (font-file-key 0))

;; Incremented when this place sees more of the list
(define generation 0)

;; A count of the added files, so that checking for a file added by
;; another place is just a memory read
(define shared-count
  (let ([p (malloc _intptr 'raw)])
    (ptr-set! p _intptr 0)
    (let ([old-p (register-process-global #"racket/draw:font-file-count" p)])
      (when old-p (free p))
      (or old-p p))))

;; For a font map that was just created
(define (install-font-files! fm)
  (for ([path (in-list (reverse added-font-files))])
    (font-map-add-font-file! fm path)))

;; In atomic mode: sees the rest of the list and, if there is more,
;; starts a new generation
(define (sync-font-files!)
  (let loop ([more? #f])
    (define p (register-process-global next-key #f))
    (cond
      [p
       (define path (bytes->path (bytes-copy (cast p _pointer _bytes))))
       (set! added-font-files (cons path added-font-files))
       (set! added-count (add1 added-count))
       (set! next-key (font-file-key added-count))
       (loop #t)]
      [more?
       (set! generation (add1 generation))
       ;; the default font map is the one that `get-face-list` consults
       (define fm (pango_cairo_font_map_new))
       (install-font-files! fm)
       (pango_cairo_font_map_set_default fm)])))

;; Returns the paths of added font files, in the order that they were
;; added, as of the last call to `font-file-generation`
(define (get-added-font-files)
  (reverse added-font-files))

;; Returns a number that changes when a font file is added, including
;; by another place
(define (font-file-generation)
  (unless (eqv? added-count (ptr-ref shared-count _intptr))
    (call-as-atomic sync-font-files!))
  generation)

(define (add-font-file! path-in)
  (define who 'add-font-file!)
  (define path (simplify-path (path->complete-path path-in)))
  (security-guard-check-file who path '(read))
  (unless (file-exists? path)
    (raise (exn:fail:filesystem
            (format "~a: file not found\n  path: ~a" who path)
            (current-continuation-marks))))
  (call-as-atomic
   (lambda ()
     (sync-font-files!)
     (unless (member path added-font-files)
       (register-font-file! who path)
       ;; check that a font map accepts the file before other places see it
       (unless (font-map-add-font-file! (pango_cairo_font_map_new) path)
         (unregister-font-file! path)
         (fail who path "not accepted as a font by Pango"))
       ;; claim the first unused key
       (define bstr (bytes-append (path->bytes path) #"\0"))
       (define p (malloc (bytes-length bstr) 'raw))
       (memcpy p bstr (bytes-length bstr))
       (let loop ()
         (when (register-process-global next-key p)
           (sync-font-files!)
           (loop)))
       ;; Another place may be setting the count, too; checking for
       ;; more files afterward means that the last one to set it has
       ;; seen them all
       (let loop ()
         (sync-font-files!)
         (ptr-set! shared-count _intptr added-count)
         (when (register-process-global next-key #f)
           (loop)))))))
