;;; Lepton EDA Schematic Capture
;;; Scheme API
;;; Copyright (C) 2022-2026 Lepton EDA Contributors
;;;
;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 2 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program; if not, write to the Free Software
;;; Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.


(define-module (schematic preview-widget)
  #:use-module (ice-9 format)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-11)
  #:use-module (system foreign)

  #:use-module (lepton bounds)
  #:use-module (lepton ffi)
  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi glib)
  #:use-module (lepton ffi gobject)
  #:use-module (lepton file)
  #:use-module (lepton gerror)
  #:use-module (lepton gettext)
  #:use-module (lepton log)
  #:use-module (lepton m4)
  #:use-module (lepton object foreign)
  #:use-module (lepton object)
  #:use-module (lepton page foreign)
  #:use-module (lepton toplevel foreign)

  #:use-module (schematic canvas foreign)
  #:use-module (schematic canvas)
  #:use-module (schematic ffi gtk)
  #:use-module (schematic ffi)
  #:use-module (schematic mouse-pointer)
  #:use-module (schematic window foreign)
  #:use-module (schematic window global)
  #:use-module (schematic zoom)

  #:export (init-preview-widget-signals))


(define %over-zoom-factor 0.1)


(define (update-preview *preview *user-data)
  "Update the preview widget *PREVIEW if it is 'active' and either a
filename or a buffer is associated with it.  The argument
*USER-DATA is currently unused.  In case of an error, when a
buffer should be displayed, the widget displays the error message."
  (define (report-error message *page)
    (log! 'warning (G_ "Preview error: ~A") message)
    (lepton_page_append *page
                        (object->pointer
                         (make-text '(100 . 100)
                                    'lower-center
                                    0
                                    message
                                    10
                                    #t
                                    'both
                                    2))))

  (define (report-gerror *error *page)
    (let ((*err (dereference-pointer *error)))
      (unless (null-pointer? *err)
        (let ((message (gerror-message *err)))
          (g_clear_error *error)
          (report-error message *page)))))

  (if (null-pointer? *preview)
      (log! 'warning "NULL preview widget")
      (let ((*page (schematic_canvas_get_page *preview)))
        (unless (null-pointer? *page)
          ;; Delete old preview.
          (lepton_page_delete_objects *page)
          (let ((toplevel (pointer->toplevel (lepton_page_get_toplevel *page)))
                (preview_active (schematic_preview_get_active *preview))
                (*preview_filename (schematic_preview_get_filename *preview))
                (*preview_buffer (schematic_preview_get_buffer *preview)))
            (when (true? preview_active)
              (unless (or (null-pointer? *preview_filename)
                          (null-pointer? *preview_buffer))
                (error "Either preview filename or buffer has to be NULL!")))
            (when (true? preview_active)
              (unless (null-pointer? *preview_filename)
                ;; Open up file in current page.
                (let* ((*error (bytevector->pointer (make-bytevector (sizeof '*) 0)))
                       (success?
                        (catch #t
                          (lambda ()
                            (load-schematic toplevel
                                            (pointer->page *page)
                                            *preview_filename
                                            (logior F_OPEN_RC F_OPEN_RESTORE_CWD)
                                            *error))
                          (lambda (key subr message args rest)
                            (report-error (format #f "~?" message args)
                                          *page)))))
                  (unless success?
                    (report-gerror *error *page))))
              (unless (null-pointer? *preview_buffer)
                (let* ((*error (bytevector->pointer (make-bytevector (sizeof '*) 0)))
                       ;; Load the data buffer.
                       (*objects (o_read_buffer *page
                                                %null-pointer
                                                *preview_buffer
                                                -1
                                                (string->pointer (G_ "Preview Buffer"))
                                                *error)))
                  (if (null-pointer? (dereference-pointer *error))
                      (lepton_page_append_list *page *objects)
                      (report-gerror *error *page)))))
            (let-values (((left top right bottom)
                          (object-list-bounds
                           (lepton_page_objects *page)
                           ;; Do not include hidden text.
                           FALSE)))
              (when left
                ;; Clamp the canvas size to the extents of the
                ;; page being previewed.
                (let ((width-add (inexact->exact (round (* %over-zoom-factor
                                                           (- right left)))))
                      (height-add (inexact->exact (round (* %over-zoom-factor
                                                            (- bottom top)))))
                      (*geometry (schematic_canvas_get_viewport *preview)))
                  (schematic_viewport_set_world_left *geometry
                                                     (- left width-add))
                  (schematic_viewport_set_world_right *geometry
                                                      (+ right width-add))
                  (schematic_viewport_set_world_top *geometry
                                                    (- top height-add))
                  (schematic_viewport_set_world_bottom *geometry
                                                       (+ bottom height-add)))))
            ;; Display current page (possibly empty).
            (schematic_canvas_zoom_extents *preview %null-pointer))))))


(define *update-preview
  (procedure->pointer void update-preview '(* *)))

(define (scroll-preview *preview *scroll-event *window)
  (if (true? (schematic_preview_get_active *preview))
      (scroll-canvas *preview
                     *scroll-event
                     (schematic_preview_get_window *preview))
      TRUE))

(define *scroll-preview
  (procedure->pointer int scroll-preview '(* * *)))


;;; Complete the initialization of the preview *WIDGET after it
;;; has been realized.  *USER-DATA is currently unused.
(define (realize-preview *widget *user-data)
  (when (null-pointer? *widget)
    (error "NULL preview widget."))

  (gtk_widget_grab_focus *widget)
  (schematic_canvas_zoom_extents *widget %null-pointer))

(define *realize-preview
  (procedure->pointer void realize-preview '(* *)))


;;; Handles mouse button press events.
(define (button-press-callback *preview-widget *event *user-data)
  (define *window (schematic_preview_get_window *preview-widget))
  (define window (pointer->window *window))
  (define canvas (pointer->canvas *preview-widget))

  (if (false? (schematic_preview_get_active *preview-widget))
      TRUE

      (let ((position (with-window *window (mouse-pointer-position))))
        (case (schematic_event_get_button *event)
          ;; Left mouse button: zoom in.
          ((1)
           (zoom-in window canvas position)
           (schematic_canvas_invalidate_all *preview-widget))
          ;; Middle mouse button: pan.
          ((2)
           (when position
             (schematic_canvas_pan *preview-widget
                                   (car position)
                                   (cdr position))))
          ;; Right mouse button: zoom out.
          ((3)
           (zoom-out window canvas position)
           (schematic_canvas_invalidate_all *preview-widget)))
        FALSE)))

(define *button-press-callback
  (procedure->pointer int button-press-callback '(* * *)))


;;; The list of pairs (NAME . CALLBACK) for initialization of
;;; preview widgets.
(define %signal-callback-list
  (list
   `(,(if %m4-use-gtk3 "draw" "expose-event") . ,*redraw-canvas)
   `("realize" . ,*realize-preview)
   `("button-press-event" . ,*button-press-callback)
   `("configure-event" . ,*x_event_configure)
   `("scroll-event" . ,*scroll-preview)
   `("update-preview" . ,*update-preview)))


(define (init-preview-widget-signals *preview)
  "Initialize the preview widget *PREVIEW by connecting to it
appropriate signals.  Return *PREVIEW."
  (for-each
   (lambda (element)
     (g_signal_connect *preview
                       (string->pointer (car element))
                       (cdr element)
                       (schematic_preview_get_window *preview)))
   %signal-callback-list)
  *preview)
