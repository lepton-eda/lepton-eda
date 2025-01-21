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


(define-module (schematic callback)
  #:use-module (ice-9 match)
  #:use-module (system foreign)

  #:use-module (lepton config)
  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi gobject)
  #:use-module (lepton ffi)
  #:use-module (lepton gettext)
  #:use-module (lepton log)
  #:use-module (lepton page foreign)

  #:use-module (schematic action)
  #:use-module (schematic action-mode)
  #:use-module (schematic callback cancel)
  #:use-module (schematic dialog close-page)
  #:use-module (schematic dialog component-chooser)
  #:use-module (schematic dialog file-select)
  #:use-module (schematic dialog new-text)
  #:use-module (schematic ffi gtk)
  #:use-module (schematic ffi)
  #:use-module (schematic gtk helper)
  #:use-module (schematic preview-widget)
  #:use-module (schematic window foreign)
  #:use-module (schematic window global)
  #:use-module (schematic window page)
  #:use-module (schematic window)

  #:export (callback-add-bus
            callback-add-component
            callback-add-net
            callback-add-text
            callback-file-new
            *callback-file-new
            callback-file-open
            *callback-file-open
            callback-file-save
            *callback-file-save
            callback-page-close
            *callback-page-close
            callback-edit-select
            callback-toolbar-add-bus
            callback-toolbar-add-net
            callback-toolbar-edit-select))


(define (callback-file-new *widget *window)
  ;; Create a new page.
  (let ((*page (page->pointer (window-open-page! (pointer->window *window) #f))))
    (if (null-pointer? *page)
        (error (G_ "Could not create a new page."))
        (begin
          (*window-set-current-page! *window *page)
          (log! 'message
                (G_ "New page created: ~S")
                (pointer->string (lepton_page_get_filename *page)))))))

(define *callback-file-new
  (procedure->pointer void callback-file-new '(* *)))


(define (callback-file-open *widget *window)
  (file-select-dialog (pointer->window *window)))

(define *callback-file-open
  (procedure->pointer void callback-file-open '(* *)))


(define (callback-file-save *widget *window)
  (window-save-active-page! (pointer->window *window)))

(define *callback-file-save
  (procedure->pointer void callback-file-save '(* *)))


(define (callback-page-close *widget *window)
  (define window (pointer->window *window))
  (define page
    (pointer->page (schematic_window_get_active_page *window)))

  (when (close-page-dialog window page)
    (window-close-page! window page)))

(define *callback-page-close
  (procedure->pointer void callback-page-close '(* *)))


(define (callback-add-bus *window)
  (schematic_draw_clear *window)
  (schematic_draw_invalidate_rubber *window)
  (set-action-mode! 'bus-mode #:window (pointer->window *window))
  (let ((position (action-position)))
    (and position
         (match (snap-point position)
           ((x . y)
            (o_bus_start *window x y))
           (_ #f)))))


(define (callback-add-net *window)
  (schematic_draw_clear *window)
  (set-action-mode! 'net-mode #:window (pointer->window *window))
  (let ((position (action-position)))
    (and position
         (match (snap-point position)
           ((x . y)
            (o_net_reset *window)
            (o_net_start *window x y))
           (_ #f)))))


(define (callback-edit-select *window)
  (schematic_draw_clear *window)
  (set-action-mode! 'select-mode #:window (pointer->window *window))
  (i_action_stop *window))


(define (callback-toolbar-add-bus *widget *window)
  (when (true? (schematic_toolbar_toggle_tool_button_get_active *widget))
    (callback-add-bus *window)))


(define (callback-toolbar-add-net *widget *window)
  (when (true? (schematic_toolbar_toggle_tool_button_get_active *widget))
    (callback-add-net *window)))


(define (callback-toolbar-edit-select *widget *window)
  (when (true? (schematic_toolbar_toggle_tool_button_get_active *widget))
    (unless (true? (schematic_draw_invalidate_rubber *window))
      (callback-cancel *window))
    (callback-edit-select *window)))


(define (close-component-selection-dialog! *dialog *window action-mode)
  (define *chooser (schematic_window_get_compselect_widget *window))

  (unless (= (pointer-address *dialog) (pointer-address *chooser))
    (error "Wrong dialog pointer"))

  (gtk_widget_destroy *dialog)
  (schematic_window_set_compselect_widget *window %null-pointer)

  (when (eq? (action-mode->symbol action-mode) 'component-mode)
    ;; Cancel the place operation currently in progress.
    (schematic_draw_clear *window)

    ;; Return to the default state.
    (i_set_state *window (symbol->action-mode 'select-mode))
    (i_action_stop *window)))


(define (hide-component-selection-dialog *dialog *window)
  (define COMPSELECT_RESPONSE_PLACE 1)
  ;; Response when clicking on the "OK" button.

  ;; If there is no component in the place list set the current
  ;; one.
  (when (null-pointer? (schematic_window_get_place_list *window))
    (gtk_dialog_response *dialog COMPSELECT_RESPONSE_PLACE))

  ;; Hide the component selector.
  (gtk_widget_set_visible *dialog FALSE))


(define (place-component *dialog *window action-mode)
  (define *symbol (schematic_component_chooser_get_symbol *dialog))
  (define behavior (schematic_component_chooser_get_behavior *dialog))
  (define *enum-value
    (schematic_component_chooser_behavior_get_value behavior))

  (define nick
    (match (parse-c-struct *enum-value (list int '* '*))
      ((value *name *nick)
       (string->symbol (pointer->string *nick)))
      (_ #f)))

  (schematic_window_set_embed_component *window 0)
  (schematic_window_set_include_component *window 0)
  (case nick
    ((reference) 'do-nothing)
    ((embed)
     (schematic_window_set_embed_component *window 1))
    ((include)
     (schematic_window_set_include_component *window 1))
    (else (error "Should not be reached")))
  (if (eq? (action-mode->symbol action-mode) 'component-mode)
      (begin
        ;; Delete the component which was being placed.
        (when (schematic_window_get_rubber_visible *window)
          (o_place_invalidate_rubber *window FALSE))
        (schematic_window_set_rubber_visible *window 0)
        (lepton_object_list_delete (schematic_window_get_place_list *window))
        (schematic_window_set_place_list *window %null-pointer))
      ;; Cancel whatever other action is currently in progress.
      (schematic_draw_clear *window))
  (if (null-pointer? *symbol)
      ;; If there is no symbol selected, switch to SELECT mode.
      (begin
        (i_set_state *window (symbol->action-mode 'select-mode))
        (i_action_stop *window))
      ;; Otherwise set the new symbol to place.
      (o_component_prepare_place *window *symbol)))


;;; Process the response RESPONSE-ID returned by the component
;;; selection dialog *DIALOG in *WINDOW.
(define (compselect-response *dialog response-id *window)
  (define action-mode
    (schematic_window_get_action_mode *window))

  (case (component-chooser-response->symbol response-id)
    ((compselect-place)
     (place-component *dialog *window action-mode))
    ((compselect-hide)
     (hide-component-selection-dialog *dialog *window))
    ((close delete-event)
     (close-component-selection-dialog! *dialog *window action-mode))
    ;; Do nothing, in case there's another handler function which
    ;; can handle the response ID received.
    (else #f)))

(define *compselect-response
  (procedure->pointer void compselect-response (list '* int '*)))


(define (callback-add-component *widget *window)
  (define window (pointer->window *window))

  (schematic_draw_clear *window)

  (set-action-mode! 'component-mode #:window window)
  (when (null-pointer? (schematic_window_get_compselect_widget *window))
    (let ((*compselect-widget (make-component-chooser-dialog window)))
      (g_signal_connect *compselect-widget
                        (string->pointer "response")
                        *compselect-response
                        *window)
      (init-preview-widget-signals
       (schematic_component_chooser_get_preview *compselect-widget))
      (schematic_window_set_compselect_widget *window *compselect-widget)))
  (x_compselect_open (schematic_window_get_compselect_widget *window))

  (set-action-mode! 'select-mode #:window window))


(define (callback-add-text *widget *window)
  (new-text-dialog (pointer->window *window)))
