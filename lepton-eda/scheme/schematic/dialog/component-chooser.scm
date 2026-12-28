;;; Lepton EDA Schematic Capture
;;; Scheme API
;;; Copyright (C) 2026 Lepton EDA Contributors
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


(define-module (schematic dialog component-chooser)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (system foreign)

  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi glib)
  #:use-module (lepton ffi gobject)
  #:use-module (lepton ffi)
  #:use-module (lepton gettext)
  #:use-module (lepton m4)
  #:use-module (lepton object foreign)

  #:use-module (schematic action-mode)
  #:use-module (schematic ffi gtk)
  #:use-module (schematic ffi)
  #:use-module (schematic gtk helper)
  #:use-module (schematic hook)
  #:use-module (schematic redraw)
  #:use-module (schematic window foreign)
  #:use-module (schematic window global)

  #:export (make-component-chooser-dialog
            compselect-response
            run-component-place-list-changed-hook))


;;; CompselectResponseType enum values (defined in
;;; component_chooser.h).
(define COMPSELECT_RESPONSE_PLACE 1)
(define COMPSELECT_RESPONSE_HIDE 2)


;;; Return a symbol corresponding to response ID.  The ID can be
;;; either a custom one defined for the Component chooser dialog,
;;; or a GtkResponse enum value.
(define (component-chooser-response->symbol id)
  (cond
   ((= id COMPSELECT_RESPONSE_PLACE) 'compselect-place)
   ((= id COMPSELECT_RESPONSE_HIDE) 'compselect-hide)
   (else (gtk-response->symbol id))))


(define (close-component-selection-dialog! *dialog *window action-mode)
  (define *chooser (schematic_window_get_compselect_widget *window))

  (unless (= (pointer-address *dialog) (pointer-address *chooser))
    (error "Wrong dialog pointer"))

  (gtk_widget_destroy *dialog)
  (schematic_window_set_compselect_widget *window %null-pointer)

  (when (eq? (action-mode->symbol action-mode) 'component-mode)
    ;; Cancel the place operation currently in progress.
    (clean-redraw *window)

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


;;; Run the component place list changed hook in dynamic context
;;; of *WINDOW.  The component place list is usually used when
;;; placing new components in the schematic.  This function should
;;; be called whenever that list is modified.
(define (run-component-place-list-changed-hook *window)
  (define *objects (schematic_window_get_place_list *window))
  (with-window
   *window
   (run-hook complex-place-list-changed-hook
             (glist->list *objects pointer->object))))


(define (prepare-objects *window *symbol *symbol-name *active-page)
  (define **err (bytevector->pointer (make-bytevector (sizeof '*) 0)))
  (define *buffer (s_clib_symbol_get_data *symbol))
  (define *temp-list (o_read_buffer *active-page
                                    %null-pointer
                                    *buffer
                                    -1
                                    *symbol-name
                                    **err))
  (g_free *buffer)

  (if (not (null-pointer? (dereference-pointer **err)))
      (begin
        ;; If an error occurs here, we can assume that the preview
        ;; also has failed to load, and the error message is displayed
        ;; there. We therefore ignore this error, but end the
        ;; component insertion.
        (g_clear_error **err)
        (i_set_state *window (symbol->action-mode 'select-mode))
        (i_action_stop *window))

      (begin
        ;; Take the added objects.
        (schematic_window_set_place_list *window
                                         (g_list_concat (schematic_window_get_place_list *window)
                                                        *temp-list))

        ;; Run the component place list changed hook without redrawing.
        ;; since the place list is going to be redrawn afterwards.
        (run-component-place-list-changed-hook *window))))



(define (prepare-component *window *symbol *symbol-name *active-page)
  (define *new-object (lepton_component_object_new *active-page
                                                   (lepton_color_default_id)
                                                   0
                                                   0
                                                   0
                                                   0
                                                   *symbol
                                                   *symbol-name
                                                   1))

  (if (true? (lepton_component_object_get_missing *new-object))
      (begin
        ;; If created object is missing the loading failed and we
        ;; end the insert action.
        (lepton_object_delete *new-object)
        (i_set_state *window (symbol->action-mode 'select-mode))
        (i_action_stop *window))
      (begin
        (schematic_window_set_place_list
         *window
         (g_list_concat (schematic_window_get_place_list *window)
                        (lepton_component_promote_attribs *new-object)))
        (schematic_window_set_place_list
         *window
         (g_list_append (schematic_window_get_place_list *window)
                        *new-object))

        ;; Flag the symbol as embedded if necessary.
        (when (true? (schematic_window_get_embed_component *window))
          (lepton_component_object_set_embedded *new-object TRUE))

        ;; Run the component place list changed hook without
        ;; redrawing since the place list is going to be redrawn
        ;; afterwards.
        (run-component-place-list-changed-hook *window))))


(define (prepare-component-place *window *symbol)
  (define *symbol-name (s_clib_symbol_get_name *symbol))
  (define *active-page (schematic_window_get_active_page *window))

  (i_set_state *window (symbol->action-mode 'component-mode))
  (i_action_start *window)

  ;; Remove the old place list if it exists.
  (schematic_window_delete_place_list *window)

  ;; Insert the new object into the buffer at world coordinates
  ;; (0,0).  It will be translated to the mouse coordinates during
  ;; placement.
  (schematic_window_set_first_wx *window 0)
  (schematic_window_set_first_wy *window 0)

  (if (true? (schematic_window_get_include_component *window))
      (prepare-objects *window *symbol *symbol-name *active-page)
      (prepare-component *window *symbol *symbol-name *active-page)))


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
      (clean-redraw *window))
  (if (null-pointer? *symbol)
      ;; If there is no symbol selected, switch to SELECT mode.
      (begin
        (i_set_state *window (symbol->action-mode 'select-mode))
        (i_action_stop *window))
      ;; Otherwise set the new symbol to place.
      (prepare-component-place *window *symbol)))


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


(define (make-component-chooser-dialog window)
  "Create and return a new component selection dialog in WINDOW."
  (define *window (check-window window 1))
  (define *main-window (schematic_window_get_main_window *window))
  (define *widget (schematic_compselect_new *window))

  ;; Vertical pane containing preview and attributes.
  (define *vpaned (if %m4-use-gtk3
                      (gtk_paned_new GTK_ORIENTATION_VERTICAL)
                      (gtk_vpaned_new)))
  ;; Horizontal pane containing selection and preview.
  (define *hpaned (if %m4-use-gtk3
                      (gtk_paned_new GTK_ORIENTATION_HORIZONTAL)
                      (gtk_hpaned_new)))
  ;; Notebook for library and in-use views.
  (define *notebook (gtk_notebook_new))
  ;; In-use view.
  (define *in-use-view (schematic_component_chooser_create_inuse_treeview *widget))
  ;; Library view.
  (define *lib-view (schematic_component_chooser_create_lib_treeview *widget))
  ;; Preview area.
  (define *preview-frame
    (gtk_frame_new (string->pointer (G_ "Preview"))))
  ;; Preview widget.
  (define *preview (schematic_preview_new))
  ;; Frame for the list of available attributes.
  (define *attributes-frame
    (gtk_frame_new (string->pointer (G_ "Attributes"))))
  ;; Available attributes tree view.
  (define attributes (schematic_component_chooser_create_attributes_treeview *widget))
  ;; Behavior combo box.
  (define *behavior-combobox (schematic_component_chooser_create_behaviors_combo_box))

  ;; Dialog initialization.
  (gtk_window_set_title *widget
                        (string->pointer (G_ "Add Component")))
  (gtk_window_set_default_size *widget 300 400)

  (gtk_container_set_border_width *hpaned 5)

  (schematic_component_chooser_set_vpaned *widget *vpaned)
  (schematic_component_chooser_set_hpaned *widget *hpaned)

  (schematic_component_chooser_set_notebook *widget *notebook)

  (gtk_notebook_append_page
   *notebook
   *in-use-view
   (gtk_label_new_with_mnemonic (string->pointer (G_ "In Us_e"))))

  (gtk_notebook_append_page
   *notebook
   *lib-view
   (gtk_label_new_with_mnemonic (string->pointer (G_ "Lib_raries"))))

  ;; Include the vertical box in horizontal box.
  (gtk_paned_pack1 *hpaned *notebook TRUE FALSE)

  (if %m4-use-gtk3
      (begin
        (gtk_container_set_border_width *preview-frame 5)
        (gtk_container_add *preview-frame *preview))
      (let ((*alignment (gtk_alignment_new 0.5 0.5 1.0 1.0)))
        (gtk_container_set_border_width *alignment 5)
        (gtk_container_add *alignment *preview)
        (gtk_container_add *preview-frame *alignment)))

  ;; Set *preview of the Component chooser.
  (schematic_component_chooser_set_preview *widget *preview)
  (gtk_widget_set_size_request *preview 160 120)

  (gtk_paned_pack1 *vpaned *preview-frame FALSE FALSE)

  (schematic_component_chooser_set_attrframe *widget
                                             *attributes-frame)
  (gtk_paned_pack2 *vpaned *attributes-frame FALSE FALSE)
  (gtk_container_add *attributes-frame attributes)

  (gtk_paned_pack2 *hpaned *vpaned FALSE FALSE)

  ;; Add the horizontal paned to dialog's vbox.
  (gtk_box_pack_start (gtk_dialog_get_content_area *widget)
                      *hpaned
                      TRUE
                      TRUE
                      0)
  (gtk_widget_show_all *hpaned)

  (g_signal_connect *behavior-combobox
                    (string->pointer "changed")
                    *schematic_component_chooser_callback_behavior_changed
                    *widget)
  (gtk_box_pack_start (gtk_dialog_get_content_area *widget)
                      *behavior-combobox
                      FALSE
                      FALSE
                      10)
  (gtk_widget_show_all *behavior-combobox)
  ;; Set the Behavior combo box of the dialog.
  (schematic_component_chooser_set_combobox_behaviors *widget
                                                      *behavior-combobox)
  ;; Add buttons in the action area.
  (gtk_dialog_add_button *widget
                         (string->pointer (G_ "_Close"))
                         (symbol->gtk-response 'close))
  (gtk_dialog_add_button *widget
                         (string->pointer (G_ "_OK"))
                         COMPSELECT_RESPONSE_HIDE)

  (gtk_window_set_transient_for *widget *main-window)

  (gtk_widget_show *widget)

  *widget)
