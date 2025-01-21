;;; Lepton EDA Schematic Capture
;;; Scheme API
;;; Copyright (C) 2020-2026 Lepton EDA Contributors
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

(define-module (schematic ffi gtk)
  #:use-module (system foreign)
  #:use-module (lepton ffi lff)
  #:use-module (lepton ffi)
  #:use-module (lepton m4)

  #:export (gtk_about_dialog_new
            gtk_about_dialog_set_comments
            gtk_about_dialog_set_copyright
            gtk_about_dialog_set_license
            gtk_about_dialog_set_program_name
            gtk_about_dialog_set_version
            gtk_about_dialog_set_website

            gtk_accelerator_get_label
            gtk_accelerator_name
            gtk_accelerator_parse

            gtk_adjustment_get_page_increment
            gtk_adjustment_get_page_size
            gtk_adjustment_get_upper
            gtk_adjustment_get_value
            gtk_adjustment_set_value
            gtk_adjustment_new

            gtk_alignment_new
            gtk_alignment_set_padding

            gtk_bin_get_child

            gtk_box_new
            gtk_vbox_new
            gtk_box_pack_start
            gtk_box_set_spacing

            gtk_button_new_with_mnemonic

            gtk_check_button_new_with_label
            gtk_check_button_new_with_mnemonic

            gtk_cell_renderer_text_new
            gtk_cell_renderer_toggle_new

            gtk_combo_box_get_active
            gtk_combo_box_set_active
            gtk_combo_box_get_model
            gtk_combo_box_set_model

            gtk_combo_box_text_append_text
            gtk_combo_box_text_new
            gtk_combo_box_text_new_with_entry

            gtk_container_add
            gtk_container_set_border_width

            GTK_DIALOG_MODAL
            GTK_DIALOG_DESTROY_WITH_PARENT
            GTK_DIALOG_NO_SEPARATOR
            GTK_DIALOG_USE_HEADER_BAR

            gtk_dialog_add_button
            gtk_dialog_get_content_area
            gtk_dialog_response
            gtk_dialog_set_default_response
            gtk_dialog_new
            gtk_dialog_run

            gtk_editable_select_region

            gtk_entry_new
            gtk_entry_set_activates_default
            gtk_entry_set_max_length
            gtk_entry_get_text
            gtk_entry_get_text_length
            gtk_entry_set_text

            gtk_entry_completion_new
            gtk_entry_completion_set_inline_completion
            gtk_entry_completion_set_model
            gtk_entry_completion_set_popup_single_match
            gtk_entry_completion_set_text_column
            gtk_entry_set_completion

            gtk_events_pending

            gtk_file_chooser_add_filter
            gtk_file_chooser_dialog_new
            gtk_file_chooser_set_current_folder
            gtk_file_chooser_set_current_name
            gtk_file_chooser_get_filename
            gtk_file_chooser_set_filename
            gtk_file_chooser_get_filenames
            gtk_file_chooser_set_filter
            gtk_file_chooser_set_select_multiple

            gtk_file_filter_add_pattern
            gtk_file_filter_new
            gtk_file_filter_set_name

            gtk_frame_new
            gtk_frame_set_shadow_type

            gtk_grab_add
            gtk_grab_remove

            gtk_grid_attach
            gtk_grid_new
            gtk_grid_set_column_spacing
            gtk_grid_set_row_spacing

            gtk_handle_box_new

            gtk_icon_theme_append_search_path
            gtk_icon_theme_get_default

            gtk_init

            gtk_label_new
            gtk_label_new_with_mnemonic
            gtk_label_set_markup
            gtk_label_set_mnemonic_widget
            gtk_label_set_use_markup

            gtk_label_set_xalign
            gtk_label_set_yalign

            gtk_list_store_clear

            gtk_main_do_event
            gtk_main_iteration
            gtk_main_level
            gtk_main_quit

            gtk_menu_bar_new
            gtk_menu_item_new_with_mnemonic
            gtk_menu_item_set_submenu
            gtk_menu_new
            gtk_menu_shell_append

            gtk_message_dialog_new
            gtk_message_dialog_set_markup

            gtk_misc_set_alignment

            gtk_notebook_append_page
            gtk_notebook_get_n_pages
            gtk_notebook_new
            gtk_notebook_next_page
            gtk_notebook_page_num
            gtk_notebook_prev_page
            gtk_notebook_remove_page
            gtk_notebook_get_current_page
            gtk_notebook_set_current_page
            gtk_notebook_set_show_tabs
            gtk_notebook_set_tab_pos
            gtk_notebook_set_tab_reorderable

            gtk_paned_new
            gtk_hpaned_new
            gtk_vpaned_new
            gtk_paned_pack1
            gtk_paned_pack2

            gtk_radio_button_get_group
            gtk_radio_button_new_with_label

            GTK_RESPONSE_NONE
            GTK_RESPONSE_REJECT
            GTK_RESPONSE_ACCEPT
            GTK_RESPONSE_DELETE_EVENT
            GTK_RESPONSE_OK
            GTK_RESPONSE_CANCEL
            GTK_RESPONSE_CLOSE
            GTK_RESPONSE_YES
            GTK_RESPONSE_NO
            GTK_RESPONSE_APPLY
            GTK_RESPONSE_HELP

            gtk_rc_parse

            gtk_scrolled_window_new
            gtk_scrolled_window_set_hadjustment
            gtk_scrolled_window_set_policy
            gtk_scrolled_window_set_shadow_type
            gtk_scrolled_window_set_vadjustment

            gtk_spin_button_get_value_as_int
            gtk_spin_button_set_value

            gtk_statusbar_new
            gtk_statusbar_get_message_area

            GTK_EXPAND
            GTK_SHRINK
            GTK_FILL

            gtk_table_attach
            gtk_table_new
            gtk_table_set_col_spacings
            gtk_table_set_row_spacings

            gtk_tearoff_menu_item_new

            gtk_text_view_new

            gtk_toggle_button_get_active
            gtk_toggle_button_set_active

            gtk_tree_selection_set_mode

            gtk_tree_view_new_with_model
            gtk_tree_view_set_rules_hint
            gtk_tree_view_get_selection
            gtk_tree_view_append_column
            gtk_tree_view_column_new
            gtk_tree_view_column_pack_start
            gtk_tree_view_column_set_cell_data_func
            gtk_tree_view_column_set_min_width
            gtk_tree_view_column_set_resizable
            gtk_tree_view_column_set_title

            gtk_widget_destroy
            gtk_widget_grab_focus
            gtk_widget_has_focus
            gtk_widget_hide
            gtk_widget_set_can_focus
            gtk_widget_set_hexpand
            gtk_widget_set_sensitive
            gtk_widget_set_size_request
            gtk_widget_set_tooltip_text
            gtk_widget_get_visible
            gtk_widget_set_visible
            gtk_widget_show
            gtk_widget_show_all
            *gtk_widget_hide
            *gtk_widget_hide_on_delete

            gtk_window_set_default_icon_name
            gtk_window_set_default_size
            gtk_window_set_modal
            gtk_window_get_position
            gtk_window_set_position
            gtk_window_get_size
            gtk_window_get_title
            gtk_window_set_title
            gtk_window_set_transient_for
            gtk_window_set_type_hint
            gtk_window_move
            gtk_window_present
            gtk_window_resize

            ;; GDK
            GdkModifierType

            gdk_event_free
            gdk_event_get
            gdk_event_get_coords
            gdk_event_get_scroll_deltas
            gdk_event_get_scroll_direction
            gdk_event_get_state
            gdk_event_get_time
            gdk_event_handler_set
            gdk_event_put))

;;; Simplify definition of functions by omitting the library
;;; argument.
(define-syntax-rule (define-lff arg ...)
  (define-lff-lib arg ... libgtk))

(define-syntax-rule (define-lfc arg ...)
  (define-lfc-lib arg ... libgtk))

;;; Functions for GTK3 only.
(define-syntax define-lff-gtk3
  (lambda (x)
    (syntax-case x ()
      ((_ name type args)
       (when %m4-use-gtk3
         #'(define name
             (let ((proc
                    (delay
                      (pointer->procedure
                       type
                       (dynamic-func (symbol->string (quote name)) libgtk)
                       args))))
               (force proc))))))))

(define GdkModifierType uint32)

(define-lff gtk_about_dialog_new '* '())
(define-lff gtk_about_dialog_set_comments void '(* *))
(define-lff gtk_about_dialog_set_copyright void '(* *))
(define-lff gtk_about_dialog_set_license void '(* *))
(define-lff gtk_about_dialog_set_program_name void '(* *))
(define-lff gtk_about_dialog_set_version void '(* *))
(define-lff gtk_about_dialog_set_website void '(* *))

(define-lff gtk_accelerator_parse void '(* * *))
(define-lff gtk_accelerator_name '* (list int GdkModifierType))
(define-lff gtk_accelerator_get_label '* (list int GdkModifierType))

(define-lff gtk_adjustment_get_page_increment double '(*))
(define-lff gtk_adjustment_get_page_size double '(*))
(define-lff gtk_adjustment_get_upper double '(*))
(define-lff gtk_adjustment_get_value double '(*))
(define-lff gtk_adjustment_set_value void (list '* double))
(define-lff gtk_adjustment_new '* (list double double double double double double))

(define-lff gtk_alignment_new '* (list float float float float))
(define-lff gtk_alignment_set_padding void (list '* unsigned-int unsigned-int unsigned-int unsigned-int))

(define-lff gtk_bin_get_child '* '(*))

(define-lff-gtk3 gtk_box_new '* (list int int))
(define-lff gtk_vbox_new '* (list int int))
(define-lff gtk_box_pack_start void (list '* '* int int int))
(define-lff gtk_box_set_spacing void (list '* int))

(define-lff gtk_button_new_with_mnemonic '* '(*))

(define-lff gtk_check_button_new_with_label '* '(*))
(define-lff gtk_check_button_new_with_mnemonic '* '(*))

(define-lff gtk_cell_renderer_text_new '* '())
(define-lff gtk_cell_renderer_toggle_new '* '())

(define-lff gtk_combo_box_get_active int '(*))
(define-lff gtk_combo_box_set_active void (list '* int))
(define-lff gtk_combo_box_get_model '* '(*))
(define-lff gtk_combo_box_set_model void '(* *))

(define-lff gtk_combo_box_text_append_text void '(* *))
(define-lff gtk_combo_box_text_new '* '())
(define-lff gtk_combo_box_text_new_with_entry '* '())

(define-lff gtk_container_add void '(* *))
(define-lff gtk_container_set_border_width void (list '* unsigned-int))

;;; gtkdialog.h
(define GTK_DIALOG_MODAL (ash 1 0))
(define GTK_DIALOG_DESTROY_WITH_PARENT (ash 1 1))
;;; GTK2
(define GTK_DIALOG_NO_SEPARATOR (ash 1 2))
;;; GTK3
(define GTK_DIALOG_USE_HEADER_BAR (ash 1 2))

(define-lff gtk_dialog_add_button '* (list '* '* int))
(define-lff gtk_dialog_get_content_area '* '(*))
(define-lff gtk_dialog_response void (list '* int))
(define-lff gtk_dialog_set_default_response void (list '* int))
(define-lff gtk_dialog_new '* '())
(define-lff gtk_dialog_run int '(*))

(define-lff gtk_editable_select_region void (list '* int int))

(define-lff gtk_entry_new '* '())
(define-lff gtk_entry_set_activates_default void (list '* int))
(define-lff gtk_entry_set_max_length void (list '* int))
(define-lff gtk_entry_get_text '* '(*))
(define-lff gtk_entry_get_text_length uint16 '(*))
(define-lff gtk_entry_set_text void '(* *))

(define-lff gtk_entry_completion_new '* '())
(define-lff gtk_entry_completion_set_inline_completion void (list '* int))
(define-lff gtk_entry_completion_set_model void '(* *))
(define-lff gtk_entry_completion_set_popup_single_match void (list '* int))
(define-lff gtk_entry_completion_set_text_column void (list '* int))
(define-lff gtk_entry_set_completion void '(* *))

(define-lff gtk_events_pending int '())

(define-lff gtk_file_chooser_add_filter void '(* *))
(define-lff gtk_file_chooser_dialog_new '* (list '* '* int '*))
(define-lff gtk_file_chooser_set_current_folder void '(* *))
(define-lff gtk_file_chooser_set_current_name void '(* *))
(define-lff gtk_file_chooser_get_filename '* '(*))
(define-lff gtk_file_chooser_set_filename void '(* *))
(define-lff gtk_file_chooser_get_filenames '* '(*))
(define-lff gtk_file_chooser_set_filter void '(* *))
(define-lff gtk_file_chooser_set_select_multiple void (list '* int))

(define-lff gtk_file_filter_add_pattern void '(* *))
(define-lff gtk_file_filter_new '* '())
(define-lff gtk_file_filter_set_name void '(* *))

(define-lff gtk_frame_new '* '(*))
(define-lff gtk_frame_set_shadow_type void (list '* int))

(define-lff gtk_grab_add void '(*))
(define-lff gtk_grab_remove void '(*))

(define-lff-gtk3 gtk_grid_attach void (list '* '* int int int int))
(define-lff-gtk3 gtk_grid_new '* '())
(define-lff-gtk3 gtk_grid_set_column_spacing void (list '* unsigned-int))
(define-lff-gtk3 gtk_grid_set_row_spacing void (list '* unsigned-int))

(define-lff gtk_handle_box_new '* '())

(define-lff gtk_icon_theme_append_search_path void '(* *))
(define-lff gtk_icon_theme_get_default '* '())

(define-lff gtk_init void '(* *))

(define-lff gtk_label_new '* '(*))
(define-lff gtk_label_new_with_mnemonic '* '(*))
(define-lff gtk_label_set_markup void '(* *))
(define-lff gtk_label_set_mnemonic_widget void '(* *))
(define-lff gtk_label_set_use_markup void (list '* int))

(define-lff-gtk3 gtk_label_set_xalign void (list '* float))
(define-lff-gtk3 gtk_label_set_yalign void (list '* float))

(define-lff gtk_list_store_clear void '(*))

(define-lff gtk_main_do_event void '(*))
(define-lff gtk_main_iteration int '())
(define-lff gtk_main_level int '())
(define-lff gtk_main_quit void '())

(define-lff gtk_menu_item_new_with_mnemonic '* '(*))
(define-lff gtk_menu_new '* '())
(define-lff gtk_menu_bar_new '* '())
(define-lff gtk_menu_item_set_submenu void '(* *))
(define-lff gtk_menu_shell_append void '(* *))

(define-lff gtk_message_dialog_new '* (list '* int int int '*))
(define-lff gtk_message_dialog_set_markup void '(* *))

(define-lff gtk_misc_set_alignment void (list '* float float))

(define-lff gtk_notebook_append_page int '(* * *))
(define-lff gtk_notebook_get_n_pages int '(*))
(define-lff gtk_notebook_new '* '())
(define-lff gtk_notebook_next_page void '(*))
(define-lff gtk_notebook_page_num int '(* *))
(define-lff gtk_notebook_prev_page void '(*))
(define-lff gtk_notebook_remove_page void (list '* int))
(define-lff gtk_notebook_get_current_page int '(*))
(define-lff gtk_notebook_set_current_page void (list '* int))
(define-lff gtk_notebook_set_show_tabs void (list '* int))
(define-lff gtk_notebook_set_tab_pos void (list '* int))
(define-lff gtk_notebook_set_tab_reorderable void (list '* '* int))

(define-lff-gtk3 gtk_paned_new '* (list int))
(define-lff gtk_hpaned_new '* '())
(define-lff gtk_vpaned_new '* '())
(define-lff gtk_paned_pack1 void (list '* '* int int))
(define-lff gtk_paned_pack2 void (list '* '* int int))

(define-lff gtk_radio_button_get_group '* '(*))
(define-lff gtk_radio_button_new_with_label '* '(* *))

;;; Definitions from gtkdialog.h.
(define GTK_RESPONSE_NONE -1)
(define GTK_RESPONSE_REJECT -2)
(define GTK_RESPONSE_ACCEPT -3)
(define GTK_RESPONSE_DELETE_EVENT -4)
(define GTK_RESPONSE_OK -5)
(define GTK_RESPONSE_CANCEL -6)
(define GTK_RESPONSE_CLOSE -7)
(define GTK_RESPONSE_YES -8)
(define GTK_RESPONSE_NO -9)
(define GTK_RESPONSE_APPLY -10)
(define GTK_RESPONSE_HELP -11)

(define-lff gtk_rc_parse void '(*))

(define-lff gtk_scrolled_window_new '* '(* *))
(define-lff gtk_scrolled_window_set_hadjustment void '(* *))
(define-lff gtk_scrolled_window_set_policy void (list '* int int))
(define-lff gtk_scrolled_window_set_shadow_type void (list '* int))
(define-lff gtk_scrolled_window_set_vadjustment void '(* *))

(define-lff gtk_spin_button_get_value_as_int int '(*))
(define-lff gtk_spin_button_set_value void (list '* double))

(define-lff gtk_statusbar_new '* '())
(define-lff gtk_statusbar_get_message_area '* '(*))

;;; Attach options (for tables) (GtkAttachOptions)
;;; GTK2: gtkenums.h
;;; GTK3: deprecated/gtktable.h
(define GTK_EXPAND (ash 1 0))
(define GTK_SHRINK (ash 1 1))
(define GTK_FILL (ash 1 2))

(define-lff gtk_table_attach void (list '* '* unsigned-int unsigned-int unsigned-int unsigned-int int int unsigned-int unsigned-int))
(define-lff gtk_table_new '* (list unsigned-int unsigned-int int))
(define-lff gtk_table_set_col_spacings void (list '* unsigned-int))
(define-lff gtk_table_set_row_spacings void (list '* unsigned-int))

(define-lff gtk_tearoff_menu_item_new '* '())

(define-lff gtk_text_view_new '* '())

(define-lff gtk_toggle_button_get_active int '(*))
(define-lff gtk_toggle_button_set_active void (list '* int))

(define-lff gtk_tree_selection_set_mode void (list '* int))

(define-lff gtk_tree_view_new_with_model '* '(*))
(define-lff gtk_tree_view_set_rules_hint void (list '* int))
(define-lff gtk_tree_view_get_selection '* '(*))
(define-lff gtk_tree_view_append_column int '(* *))
(define-lff gtk_tree_view_column_new '* '())
(define-lff gtk_tree_view_column_pack_start void (list '* '* int))
(define-lff gtk_tree_view_column_set_cell_data_func void '(* * * * *))
(define-lff gtk_tree_view_column_set_min_width void (list '* int))
(define-lff gtk_tree_view_column_set_resizable void (list '* int))
(define-lff gtk_tree_view_column_set_title void '(* *))

(define-lff gtk_widget_destroy void '(*))
(define-lff gtk_widget_has_focus int '(*))
(define-lff gtk_widget_grab_focus void '(*))
(define-lff gtk_widget_hide void '(*))
(define-lff gtk_widget_set_can_focus void (list '* int))
(define-lff-gtk3 gtk_widget_set_hexpand void (list '* int))
(define-lff gtk_widget_set_sensitive void (list '* int))
(define-lff gtk_widget_set_size_request void (list '* int int))
(define-lff gtk_widget_set_tooltip_text void '(* *))
(define-lff gtk_widget_get_visible int '(*))
(define-lff gtk_widget_set_visible void (list '* int))
(define-lff gtk_widget_show void '(*))
(define-lff gtk_widget_show_all void '(*))
(define-lfc *gtk_widget_hide)
(define-lfc *gtk_widget_hide_on_delete)

(define-lff gtk_window_move void (list '* int int))
(define-lff gtk_window_present void '(*))
(define-lff gtk_window_resize void (list '* int int))
(define-lff gtk_window_set_default_size void (list '* int int))
(define-lff gtk_window_set_default_icon_name void '(*))
(define-lff gtk_window_set_modal void (list '* int))
(define-lff gtk_window_get_position void '(* * *))
(define-lff gtk_window_set_position void (list '* int))
(define-lff gtk_window_get_size void '(* * *))
(define-lff gtk_window_get_title '* '(*))
(define-lff gtk_window_set_title void '(* *))
(define-lff gtk_window_set_transient_for void '(* *))
(define-lff gtk_window_set_type_hint void (list '* int))

(define-lff gdk_event_free void '(*))
(define-lff gdk_event_get '* '())
;;; gdk_event_get_button() can only be used for GTK3.
;; (define-lff gdk_event_get_button int '(* *))
(define-lff gdk_event_get_coords int '(* * *))
(define-lff gdk_event_get_state int '(* *))
(define-lff gdk_event_get_time uint32 '(*))
(define-lff gdk_event_handler_set void '(* * *))
(define-lff gdk_event_put void '(*))

(define gdk_event_get_scroll_deltas
  (if %m4-use-gtk3
      (let ((proc (delay (pointer->procedure
                          int
                          (dynamic-func "gdk_event_get_scroll_deltas" libgtk)
                          '(* * *)))))
        (force proc))
      #f))

(define gdk_event_get_scroll_direction
  (if %m4-use-gtk3
      (let ((proc (delay (pointer->procedure
                          int
                          (dynamic-func "gdk_event_get_scroll_direction" libgtk)
                          '(* *)))))
        (force proc))
      #f))
