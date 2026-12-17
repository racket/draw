#lang racket/base

;;;
;;; GPU Contexts and Surfaces
;;;

;; Supports bitmaps whose storage is a Skia surface on the GPU (see "../gsurface.rkt"). A
;; platform layer creates a GPU context for a native GPU API, creates surfaces in that context,
;; and presents a surface by drawing it into a native render target, such as a
;; `CAMetalLayer`'s drawable texture or a GL framebuffer. Everything else here is the same for
;; every GPU API, so supporting another API needs only a context constructor and a present
;; target.
;;
;; A GPU surface is drawn like any other target, and it is used as a source in one of two
;; ways: when the target is in the same GPU context, as a texture image that stays on the GPU;
;; otherwise, as a raster image whose pixels are read back from the GPU.
;;
;; All calls run in atomic mode, like the rest of the backend, since a GPU context must not be
;; used concurrently.
;;
;; Some GPU APIs, such as OpenGL, have a "current" native context per OS thread, and Skia's
;; calls for a context work only while that context is current. Racket threads share an OS
;; thread, and other code (such as a `gl-context<%>` in use by a thread that is swapped out)
;; can leave a different native context current. So, a context for such an API has an
;; `activate` procedure, and Skia work for the context is bracketed by `gpu-enter!` and
;; `gpu-leave!`: the first entry makes the native context current, and the matching leave
;; restores whatever was current before. Drawing to a GPU surface is bracketed by the drawing
;; context's operations (see `skia-cr-enter!`), and other operations here bracket themselves.

(require ffi/unsafe
         ffi/unsafe/atomic
         "../../unsafe/cairo-lib.rkt"
         "../gsurface.rkt"
         "native.rkt")

(provide gpu-context?
         gpu-enter!
         gpu-leave!
         skia-gpu-make-metal-context
         skia-gpu-make-gl-context
         skia-gpu-make-surface
         gsurface-snapshot
         gsurface-raster-image
         gsurface->cairo
         gpu-picture-image
         skia-gpu-present-to-metal-texture
         skia-gpu-present-to-gl-framebuffer
         skia-gpu-flush!)

(struct gpu-context (gr          ; a `gr_direct_context_t*`
                     color-type  ; color type of the context's surfaces
                     activate    ; #f or (-> (or/c #f (-> any))); see below
                     [depth #:mutable]
                     [restore #:mutable]))

;; A context's `activate` procedure makes its native context current, and it returns a
;; procedure that restores the previously current native context, or #f if the context was
;; already current. A context without an `activate` procedure is usable at any time.
(define (gpu-enter! ctx)
  (when (gpu-context-activate ctx)
    (define d (gpu-context-depth ctx))
    (when (eqv? d 0)
      (set-gpu-context-restore! ctx ((gpu-context-activate ctx))))
    (set-gpu-context-depth! ctx (add1 d))))

(define (gpu-leave! ctx)
  (when (gpu-context-activate ctx)
    (define d (sub1 (gpu-context-depth ctx)))
    (set-gpu-context-depth! ctx d)
    (when (eqv? d 0)
      (define restore (gpu-context-restore ctx))
      (when restore
        (set-gpu-context-restore! ctx #f)
        (restore)))))

(define-syntax-rule (with-gpu-context ctx body ...)
  (let ([c ctx])
    (dynamic-wind
     (lambda () (gpu-enter! c))
     (lambda () body ...)
     (lambda () (gpu-leave! c)))))

(define scratch-info (malloc IMAGE-INFO-SIZE 'raw))
(define scratch-sampling (let ([p (malloc SAMPLING-SIZE 'raw)])
                           ;; Nearest-neighbor sampling
                           (memset p 0 SAMPLING-SIZE)
                           p))
(define scratch-texture-info (malloc (ctype-sizeof _pointer) 'raw))

(define (set-image-info! w h alpha? [color-type SK-COLOR-TYPE-BGRA-8888])
  (ptr-set! scratch-info _pointer 0 #f)
  (ptr-set! scratch-info _int32 'abs 8 w)
  (ptr-set! scratch-info _int32 'abs 12 h)
  (ptr-set! scratch-info _int 'abs 16 color-type)
  (ptr-set! scratch-info _int 'abs 20 (if alpha? SK-ALPHA-TYPE-PREMUL SK-ALPHA-TYPE-OPAQUE))
  scratch-info)

;;;
;;; Contexts
;;;

;; Contexts are never released.

;; Creates a context for a Metal device and command queue, or returns #f. The caller must keep
;; the device and queue alive as long as the context is used.
(define (skia-gpu-make-metal-context device queue)
  (define gr (gr_direct_context_make_metal device queue))
  (and gr (gpu-context gr SK-COLOR-TYPE-BGRA-8888 #f 0 #f)))

;; Creates a context for an OpenGL context, or returns #f. The `activate` procedure makes the
;; GL context current, as described above. GL functions are found with `get-proc-address`, which
;; takes a function name and returns a function pointer or #f, or with the platform's usual
;; loader if `get-proc-address` is #f.
(define (skia-gpu-make-gl-context activate get-proc-address)
  (define restore (activate))
  (dynamic-wind
   void
   (lambda ()
     (define interface
       (if get-proc-address
           (gr_glinterface_assemble_gl_interface #f (lambda (ctx name) (get-proc-address name)))
           (gr_glinterface_create_native_interface)))
     (define gr (and interface (gr_direct_context_make_gl interface)))
     ;; The Skia context retains the interface
     (when interface (gr_glinterface_unref interface))
     ;; GL renders to RGBA textures on all platforms, while BGRA is not always supported
     (and gr (gpu-context gr SK-COLOR-TYPE-RGBA-8888 activate 0 #f)))
   (lambda () (when restore (restore)))))

;; Sends pending drawing to the GPU, without waiting for it to complete
(define (skia-gpu-flush! ctx)
  (with-gpu-context
   ctx
   (define gr (gpu-context-gr ctx))
   (gr_direct_context_flush gr)
   (void (gr_direct_context_submit gr #f))))

;;;
;;; Surfaces
;;;

;; Every GPU surface is made here, so that a canvas's backing store and bitmaps made for it
;; have the same configuration, and therefore draw the same way. The context must be active.
(define (make-render-target ctx w h alpha?)
  (sk_surface_new_render_target (gpu-context-gr ctx) #t
                                (set-image-info! w h alpha? (gpu-context-color-type ctx))
                                0 GR-SURFACE-ORIGIN-TOP-LEFT #f #f))

;; Returns a gsurface of the given pixel size, or #f if the surface cannot be created. Its
;; content is transparent if `alpha?`, white otherwise.
(define (skia-gpu-make-surface ctx w h alpha?)
  (define sk (with-gpu-context
              ctx
              (define sk (make-render-target ctx w h alpha?))
              (when sk
                (sk_canvas_clear (sk_surface_get_canvas sk) (if alpha? 0 #xFFFFFFFF)))
              sk))
  (and sk
       (let ()
         (define s (gsurface sk ctx w h alpha? 1 #f release-gsurface!))
         (register-finalizer s (lambda (s)
                                 (start-atomic)
                                 (release-gsurface! s)
                                 (end-atomic)))
         s)))

(define (release-gsurface! s)
  (define sk (gsurface-sk s))
  (when sk
    (set-gsurface-sk! s #f)
    (with-gpu-context (gsurface-context s) (sk_surface_unref sk))
    (define cs (gsurface-cairo s))
    (when cs
      (set-gsurface-cairo! s #f)
      (c:surface_destroy cs))))

;; Returns a texture image for drawing to a target in the surface's GPU context, which must be
;; active. Unreferencing the image promptly avoids a copy when the surface is next drawn.
(define (gsurface-snapshot s)
  (sk_surface_new_image_snapshot (gsurface-sk s)))

;; Returns a raster image with a copy of the surface's pixels, for drawing to any target
(define (gsurface-raster-image s)
  (define w (gsurface-width s))
  (define h (gsurface-height s))
  (define stride (* 4 w))
  (define data (malloc (* stride h) 'raw))
  (read-pixels! s data stride)
  (begin0
    (sk_image_new_raster_copy (set-image-info! w h (gsurface-alpha? s)) data stride)
    (free data)))

;; Reads pixels in BGRA order, whatever the surface's color type
(define (read-pixels! s data stride)
  (unless (with-gpu-context
           (gsurface-context s)
           (sk_surface_read_pixels (gsurface-sk s)
                                   (set-image-info! (gsurface-width s) (gsurface-height s)
                                                    (gsurface-alpha? s))
                                   data stride 0 0))
    (memset data 0 (* stride (gsurface-height s)))))

;; Returns a Cairo image surface with the surface's current pixels. The Cairo surface belongs to
;; the gsurface and is reused, so it is valid only until the next call.
(define (gsurface->cairo s)
  (define cs (or (gsurface-cairo s)
                 (let ([cs (c:image_surface_create (if (gsurface-alpha? s)
                                                       CAIRO_FORMAT_ARGB32
                                                       CAIRO_FORMAT_RGB24)
                                                   (gsurface-width s) (gsurface-height s))])
                   (set-gsurface-cairo! s cs)
                   cs)))
  (c:surface_flush cs)
  (read-pixels! s (c:image_surface_get_data cs) (c:image_surface_get_stride cs))
  (c:surface_mark_dirty cs)
  cs)

;; Renders a picture into a new texture image in the given context, for a group recorded for
;; a GPU target
(define (gpu-picture-image ctx pic w h)
  (with-gpu-context
   ctx
   (define sk (make-render-target ctx w h #t))
   (define canvas (sk_surface_get_canvas sk))
   (sk_canvas_clear canvas 0)
   (sk_canvas_draw_picture canvas pic #f #f)
   (begin0
     (sk_surface_new_image_snapshot sk)
     (sk_surface_unref sk))))

;;;
;;; Presentation
;;;

;; Draws a surface into a native render target, replacing the target's content, and submits
;; the drawing. Returns #f if Skia cannot use the target. Each GPU API has its own way to
;; describe a target, but presenting is otherwise the same.
(define (present-to-target s target origin color-type)
  (define ctx (gsurface-context s))
  (with-gpu-context
   ctx
   (define dst (and target
                    (sk_surface_new_backend_render_target (gpu-context-gr ctx) target origin
                                                          color-type #f #f)))
   (when dst
     (define canvas (sk_surface_get_canvas dst))
     (define img (gsurface-snapshot s))
     (define paint (sk_paint_new))
     (sk_paint_set_blendmode paint SK-BLEND-SRC)
     (sk_canvas_draw_image canvas img 0.0 0.0 scratch-sampling paint)
     (sk_paint_delete paint)
     (sk_image_unref img))
   (skia-gpu-flush! ctx)
   (when dst (sk_surface_unref dst))
   (when target (gr_backendrendertarget_delete target))
   (and dst #t)))

;; Presents into a Metal texture of the given pixel size. The caller presents the texture with
;; a command buffer from the context's queue, which orders the presentation after the drawing.
(define (skia-gpu-present-to-metal-texture s texture w h)
  (ptr-set! scratch-texture-info _pointer texture)
  (present-to-target s
                     (gr_backendrendertarget_new_metal w h scratch-texture-info)
                     GR-SURFACE-ORIGIN-TOP-LEFT
                     SK-COLOR-TYPE-BGRA-8888))

;; Presents into a GL framebuffer object of the given pixel size, where framebuffer 0 is the
;; current drawable of the context's GL context. Content is drawn right-side up for GL's
;; bottom-left origin, which is the orientation of a window's framebuffer. The caller makes the
;; drawable current (with the context's GL context) before presenting, and it swaps buffers or
;; otherwise uses the framebuffer afterward.
(define (skia-gpu-present-to-gl-framebuffer s fbo w h)
  (present-to-target s
                     (gr_backendrendertarget_new_gl w h 0 0
                                                    (make-gr-gl-framebuffer-info fbo GL-RGBA8 #f))
                     GR-SURFACE-ORIGIN-BOTTOM-LEFT
                     SK-COLOR-TYPE-RGBA-8888))

;;;
;;; Cairo access
;;;

(define-syntax-rule (define-cairo* name c-name type)
  (define name (get-ffi-obj c-name cairo-lib type)))

(define-cairo* c:surface_destroy "cairo_surface_destroy" (_fun _pointer -> _void))
(define-cairo* c:surface_flush "cairo_surface_flush" (_fun _pointer -> _void))
(define-cairo* c:surface_mark_dirty "cairo_surface_mark_dirty" (_fun _pointer -> _void))
(define-cairo* c:image_surface_create "cairo_image_surface_create" (_fun _int _int _int -> _pointer))
(define-cairo* c:image_surface_get_data "cairo_image_surface_get_data" (_fun _pointer -> _pointer))
(define-cairo* c:image_surface_get_stride "cairo_image_surface_get_stride" (_fun _pointer -> _int))

(define CAIRO_FORMAT_ARGB32 0)
(define CAIRO_FORMAT_RGB24 1)
