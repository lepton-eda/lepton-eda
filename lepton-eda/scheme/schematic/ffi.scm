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

(define-module (schematic ffi)
  #:use-module (system foreign)
  #:use-module (srfi srfi-9)

  #:use-module (lepton ffi lff)
  #:use-module (lepton ffi lib)
  #:use-module (lepton ffi)
  #:use-module (lepton log)

  #:export (lepton_schematic_run
            lepton_schematic_app

            schematic_alignment_combo_get_align

            schematic_integer_combo_box_get_value

            schematic_rotation_combo_get_angle

            g_init_window

            gdk_window_type_hint_to_string
            gdk_string_to_window_type_hint
            gtk_buttons_type_to_string
            gtk_string_to_buttons_type
            gtk_file_chooser_action_to_string
            gtk_string_to_file_chooser_action
            gtk_message_type_to_string
            gtk_string_to_message_type
            schematic_gtk_policy_type_to_string
            schematic_gtk_policy_type_from_string
            gtk_response_to_string
            gtk_string_to_response
            gtk_widget_get_gtk_window
            gtk_widget_pack_child
            schematic_gtk_justification_to_string
            schematic_gtk_justification_from_string
            schematic_gtk_orientation_to_string
            schematic_gtk_orientation_from_string
            schematic_gtk_position_type_to_string
            schematic_gtk_position_type_from_string
            schematic_gtk_selection_mode_to_string
            schematic_gtk_selection_mode_from_string
            schematic_gtk_shadow_type_to_string
            schematic_gtk_shadow_type_from_string
            schematic_gtk_window_position_to_string
            schematic_gtk_window_position_from_string

            schematic_gtk_vbox_new
            schematic_gdk_color_parse
            schematic_pango_text_width
            schematic_string_list_store_new

            generic_confirm_dialog
            generic_error_dialog
            generic_filesel_dialog
            generic_msg_dialog
            major_changed_dialog
            schematic_dialog_load_file_error
            schematic_dialog_new_empty
            x_dialog_validate_attribute

            schematic_dialog_misc_create_section_widget

            schematic_execute_script

            i_action_start
            i_action_stop
            i_set_state
            i_set_state_msg
            i_show_state
            i_update_grid_info
            *i_update_grid_info_callback
            i_update_menus

            i_vars_set

            snap_grid

            do_popup
            make_menu_action
            make_separator_menu_item
            schematic_window_create_main_popup_menu

            o_attrib_add_attrib
            o_attrib_add_selected
            o_attrib_deselect_invisible
            o_attrib_select_invisible

            o_text_change

            schematic_draw_clear
            *schematic_draw_invalidate_object
            schematic_draw_invalidate_object_list
            schematic_draw_invalidate_rubber

            o_arc_end1
            o_arc_invalidate_rubber
            o_arc_motion
            o_arc_start

            o_box_end
            o_box_invalidate_rubber
            o_box_motion
            o_box_start

            o_bus_end
            o_bus_invalidate_rubber
            o_bus_motion
            o_bus_start

            o_circle_end
            o_circle_motion
            o_circle_invalidate_rubber
            o_circle_start

            o_component_place_changed_run_hook
            o_component_prepare_component_place
            o_component_prepare_objects_place
            o_component_translate_all

            schematic_delete
            schematic_delete_dialog

            o_edit_hide_specific_text
            o_edit_show_hidden
            o_edit_show_specific_text

            o_grips_cancel
            o_grips_end
            o_grips_motion
            o_grips_start

            o_line_end
            o_line_invalidate_rubber
            o_line_motion
            o_line_start

            o_move_cancel
            o_move_end
            o_move_invalidate_rubber
            o_move_motion
            o_move_start

            o_net_end
            o_net_invalidate_rubber
            o_net_motion
            o_net_reset
            o_net_start
            o_net_start_magnetic

            o_path_continue
            o_path_end
            o_path_invalidate_rubber
            o_path_motion
            o_path_start

            picture_change_filename_dialog
            o_picture_end
            o_picture_invalidate_rubber
            o_picture_motion
            o_picture_start
            picture_selection_dialog

            o_pin_end
            o_pin_invalidate_rubber
            o_pin_motion
            o_pin_start

            o_place_end
            o_place_invalidate_rubber
            o_place_mirror
            o_place_motion
            o_place_rotate
            o_place_start

            page_select_widget_new
            page_select_widget_update
            schematic_page_select_widget_get_window
            schematic_page_select_widget_set_callback
            pagesel_callback_selection_changed

            get_quiet_mode
            set_quiet_mode
            set_verbose_mode
            x_color_init

            color_edit_widget_new
            color_edit_widget_update

            x_colorcb_get_index
            x_colorcb_update_colors

            schematic_menu_recent_chooser_get_filename
            x_menu_attach_recent_files_submenu

            schematic_autonumber_new
            schematic_autonumber_get_autotext
            schematic_autonumber_set_autotext
            schematic_autonumber_get_autotext_current_searchtext
            schematic_autonumber_set_autotext_current_searchtext
            schematic_autonumber_get_autotext_dialog
            schematic_autonumber_set_autotext_dialog
            schematic_autonumber_get_autotext_free_slots
            schematic_autonumber_set_autotext_free_slots
            schematic_autonumber_get_autotext_removenum
            schematic_autonumber_set_autotext_removenum
            schematic_autonumber_set_autotext_root_page
            schematic_autonumber_get_autotext_scope_number
            schematic_autonumber_set_autotext_scope_number
            schematic_autonumber_get_autotext_scope_overwrite
            schematic_autonumber_set_autotext_scope_overwrite
            schematic_autonumber_get_autotext_scope_skip
            schematic_autonumber_set_autotext_scope_skip
            schematic_autonumber_get_autotext_scope_text
            schematic_autonumber_set_autotext_scope_text
            schematic_autonumber_get_autotext_slotting
            schematic_autonumber_set_autotext_slotting
            schematic_autonumber_get_autotext_sort_order
            schematic_autonumber_set_autotext_sort_order
            schematic_autonumber_get_autotext_startnum
            schematic_autonumber_set_autotext_startnum
            schematic_autonumber_set_autotext_used_numbers
            schematic_autonumber_set_autotext_used_slots
            schematic_autonumber_get_autotext_window
            schematic_autonumber_set_autotext_window
            schematic_autonumber_clear_database
            schematic_autonumber_dialog_lookup_widget
            schematic_autonumber_dialog_new
            *schematic_autonumber_freeslot_compare
            schematic_autonumber_get_free_slot_item_by_name
            schematic_autonumber_get_next_unused_number
            schematic_autonumber_get_used
            schematic_autonumber_history_add
            schematic_autonumber_make_renumber_list
            schematic_autonumber_scope_from_string
            schematic_autonumber_scope_to_string
            schematic_autonumber_slot_get_number
            schematic_autonumber_slot_get_slot_number
            schematic_autonumber_slot_new
            schematic_autonumber_sort_order_from_string
            schematic_autonumber_sort_order_to_string
            schematic_autonumber_sort_order_widget_init
            *schematic_autonumber_sort_yx
            *schematic_autonumber_sort_yx_rev
            *schematic_autonumber_sort_xy
            *schematic_autonumber_sort_xy_rev
            *schematic_autonumber_sort_diagonal

            schematic_bottom_widget_new

            x_clipboard_finish
            x_clipboard_init
            x_clipboard_get
            x_clipboard_set

            x_show_uri

            schematic_stroke_draw_point

            schematic_find_text_state_find
            schematic_find_text_state_new
            schematic_find_text_state_get_selection
            *schematic_find_text_state_select

            schematic_find_text_widget_new
            schematic_find_text_widget_get_cancel_button
            schematic_find_text_widget_set_cancel_button
            schematic_find_text_widget_get_combo
            schematic_find_text_widget_set_combo
            schematic_find_text_widget_get_descend
            schematic_find_text_widget_get_entry
            schematic_find_text_widget_set_entry
            schematic_find_text_widget_get_find_button
            schematic_find_text_widget_set_find_button
            schematic_find_text_widget_get_find_text_string
            schematic_find_text_widget_get_find_type
            *schematic_find_text_widget_activate_entry
            *schematic_find_text_widget_changed_type
            *schematic_find_text_widget_click_cancel
            *schematic_find_text_widget_click_find
            *schematic_find_text_widget_notify_entry_text
            schematic_find_text_widget_show

            hide_text_dialog
            show_text_dialog

            schematic_hierarchy_get_page_control_counter
            schematic_hierarchy_increment_page_control_counter
            s_hierarchy_find_up_page

            schematic_page_revert_dialog

            schematic_show_hide_text_widget_new_hide
            schematic_show_hide_text_widget_new_show
            schematic_show_hide_text_widget_get_text_string

            slot_edit_dialog
            slot_edit_dialog_response
            slot_edit_dialog_get_text
            slot_edit_dialog_quit

            x_compselect_deselect
            x_compselect_open
            schematic_compselect_new
            schematic_component_chooser_set_attrframe
            schematic_component_chooser_set_combobox_behaviors
            schematic_component_chooser_set_hpaned
            schematic_component_chooser_set_notebook
            schematic_component_chooser_get_preview
            schematic_component_chooser_set_preview
            schematic_component_chooser_set_vpaned
            schematic_component_chooser_create_attributes_treeview
            schematic_component_chooser_create_behaviors_combo_box
            schematic_component_chooser_create_inuse_treeview
            schematic_component_chooser_create_lib_treeview
            *schematic_component_chooser_callback_behavior_changed
            schematic_component_chooser_behavior_get_value
            schematic_component_chooser_get_behavior
            schematic_component_chooser_get_symbol

            recent_manager_add
            x_window_untitled_page
            schematic_window_create_app_window
            schematic_window_create_main_box
            schematic_window_create_work_box
            schematic_window_dialog_save_error
            schematic_toolbar_toggle_tool_button_get_active
            schematic_window_get_inside_action
            schematic_window_set_page_select_widget
            schematic_window_create_notebooks
            schematic_window_get_main_window
            schematic_window_set_main_window
            schematic_window_get_pages
            schematic_window_get_tab_info_list
            schematic_window_set_tab_info_list
            schematic_window_get_tab_notebook
            schematic_window_set_toolbar

            schematic_toolbar_new
            schematic_toolbar_activate_button
            schematic_toolbar_button_new
            schematic_toolbar_button_set_icon_widget
            schematic_toolbar_button_set_label
            schematic_toolbar_button_set_tooltip_text
            schematic_toolbar_radio_button_new
            schematic_toolbar_radio_button_get_group
            schematic_toolbar_radio_button_set_group
            schematic_toolbar_insert_button
            schematic_toolbar_insert_separator

            x_tabs_enabled
            x_tabs_hdr_set
            x_tabs_hdr_update
            x_tabs_info_cur
            x_tabs_info_find_by_page
            x_tabs_init
            x_tabs_nbook_create
            schematic_window_set_current_canvas
            schematic_tab_info_new
            schematic_tab_info_get_canvas
            schematic_tab_info_set_canvas
            schematic_tab_info_get_index
            schematic_tab_info_set_index
            schematic_tab_info_get_page
            schematic_tab_info_set_page
            schematic_tab_info_get_tab_widget
            schematic_tab_info_set_tab_widget
            schematic_tab_info_get_window
            schematic_tab_info_set_window
            schematic_tabs_add_canvas
            schematic_tabs_set_callback

            schematic_action_mode_from_string
            schematic_action_mode_to_string

            schematic_bitmap_get_path
            schematic_bitmap_set_path

            schematic_grid_mode_from_string
            schematic_grid_mode_to_string

            schematic_snap_mode_from_string
            schematic_snap_mode_to_string

            about_dialog

            arc_angle_dialog

            schematic_close_confirmation_dialog_run
            schematic_close_confirmation_dialog_get_selected_pages
            schematic_close_confirmation_dialog_new
            schematic_close_page_dialog_new

            coord_dialog
            coord_display_update

            x_dialog_hotkeys

            schematic_hotkey_store_new
            schematic_hotkey_store_clear
            schematic_hotkey_store_append_row

            schematic_macro_widget_get_cancel_button
            schematic_macro_widget_get_entry
            schematic_macro_widget_get_evaluate_button
            schematic_macro_widget_get_store
            schematic_macro_widget_get_window
            schematic_macro_widget_add_history
            schematic_macro_widget_truncate_history
            schematic_macro_widget_save_history
            schematic_macro_widget_new

            schematic_keys_get_event_keyval
            schematic_keys_get_event_modifiers
            schematic_keys_verify_keyval

            lepton_action_create_menu_item
            lepton_menu_set_action_data

            schematic_canvas_get_page
            schematic_canvas_set_page
            schematic_canvas_get_viewport
            schematic_canvas_get_hadjustment
            schematic_canvas_get_vadjustment
            schematic_canvas_invalidate_all
            schematic_canvas_invalidate_world_rect
            schematic_canvas_new_with_page
            schematic_canvas_pan
            schematic_canvas_pan_end
            schematic_canvas_pan_general
            schematic_canvas_pan_mouse
            schematic_canvas_pan_motion
            schematic_canvas_pan_start
            schematic_canvas_redraw
            schematic_canvas_SCREENabs
            schematic_canvas_SCREENtoWORLD
            schematic_canvas_setup_drawing_area
            schematic_canvas_setup_drawing_area_events
            schematic_canvas_WORLDabs
            schematic_canvas_zoom_extents
            schematic_canvas_zoom_object

            schematic_preview_new
            schematic_preview_get_active
            schematic_preview_get_buffer
            schematic_preview_get_filename
            schematic_preview_get_window

            schematic_window_active_page_changed
            schematic_window_add_timer
            schematic_window_destroy_timer
            schematic_window_free
            schematic_window_new
            schematic_window_get_current_canvas
            schematic_window_get_show_hidden_text
            schematic_window_get_toplevel
            schematic_window_set_toplevel
            *schematic_window_notify_page_callback
            schematic_window_page_changed
            schematic_window_page_content_changed
            schematic_window_get_actionfeedback_mode
            schematic_window_set_actionfeedback_mode
            schematic_window_get_action_mode
            schematic_window_get_active_page
            schematic_window_get_bottom_notebook
            schematic_window_set_bottom_notebook
            schematic_window_set_bottom_widget
            schematic_window_set_color_edit_widget
            schematic_window_get_draw_grips
            schematic_window_set_draw_grips
            schematic_window_get_drawing_area
            schematic_window_set_drawing_area
            schematic_window_get_enforce_hierarchy
            schematic_window_get_file_preview
            schematic_window_set_file_preview
            schematic_window_get_first_wx
            schematic_window_set_first_wx
            schematic_window_get_first_wy
            schematic_window_set_first_wy
            schematic_window_get_second_wx
            schematic_window_set_second_wx
            schematic_window_get_second_wy
            schematic_window_set_second_wy
            schematic_window_get_find_text_state_widget
            schematic_window_set_find_text_state_widget
            schematic_window_get_find_text_widget
            schematic_window_set_find_text_widget
            schematic_window_get_hide_text_widget
            schematic_window_set_hide_text_widget
            schematic_window_set_font_select_widget
            schematic_window_get_gdk_display
            schematic_window_get_handleboxes
            schematic_window_get_keyboardpan_gain
            schematic_window_get_macro_widget
            schematic_window_set_macro_widget
            schematic_window_set_menubar
            schematic_window_get_middle_button
            schematic_window_get_mousepan_gain
            schematic_window_set_multiattrib_widget
            schematic_window_get_num_untitled
            schematic_window_set_num_untitled
            schematic_window_get_object_properties_widget
            schematic_window_get_options
            schematic_window_get_options_widget
            schematic_window_delete_place_list
            schematic_window_get_place_list
            schematic_window_set_place_list
            schematic_window_get_right_notebook
            schematic_window_set_right_notebook
            schematic_window_get_rubber_visible
            schematic_window_set_rubber_visible
            schematic_window_get_selection_list
            schematic_window_set_show_text_widget
            schematic_window_get_text_properties_widget
            schematic_window_get_third_button
            schematic_window_get_third_button_cancel
            schematic_window_get_translate_widget
            schematic_window_set_translate_widget
            schematic_window_get_undo_panzoom
            schematic_window_get_keyaccel_string
            schematic_window_set_keyaccel_string
            schematic_window_get_keyaccel_string_source_id
            schematic_window_set_keyaccel_string_source_id
            schematic_window_get_arc_edit_widget
            schematic_window_get_attrib_edit_widget
            schematic_window_set_attrib_edit_widget
            schematic_window_get_compselect_widget
            schematic_window_set_compselect_widget
            schematic_window_get_coord_widget
            schematic_window_get_hotkey_widget
            schematic_window_get_slot_edit_widget
            schematic_window_get_newtext_dialog
            schematic_window_set_newtext_dialog
            schematic_window_set_dont_invalidate
            schematic_window_get_log_widget
            schematic_window_set_log_widget
            schematic_window_get_multiattrib_widget
            schematic_window_set_object_properties_widget
            schematic_window_set_options_widget
            schematic_window_set_text_properties_widget
            schematic_window_get_alt_key_pressed
            schematic_window_set_alt_key_pressed
            schematic_window_get_control_key_pressed
            schematic_window_set_control_key_pressed
            schematic_window_get_shift_key_pressed
            schematic_window_set_shift_key_pressed
            schematic_window_get_scroll_wheel
            schematic_window_get_scrollbars_flag
            schematic_window_set_scrollbars_flag
            schematic_window_get_scrollpan_steps
            schematic_window_set_scrollpan_steps
            schematic_window_get_text_caps
            schematic_window_text_caps_to_string
            schematic_window_get_text_size
            schematic_window_get_warp_cursor
            schematic_window_get_color_edit_widget
            schematic_window_get_color_edit_dialog
            schematic_window_set_color_edit_dialog
            schematic_window_get_find_text_state_dialog
            schematic_window_set_find_text_state_dialog
            schematic_window_get_font_select_widget
            schematic_window_get_font_select_dialog
            schematic_window_set_font_select_dialog
            schematic_window_get_log_widget_dialog
            schematic_window_set_log_widget_dialog
            schematic_window_get_object_properties_dialog
            schematic_window_set_object_properties_dialog
            schematic_window_get_options_widget_dialog
            schematic_window_set_options_widget_dialog
            schematic_window_get_page_select_widget
            schematic_window_get_page_select_dialog
            schematic_window_set_page_select_dialog
            schematic_window_get_text_properties_dialog
            schematic_window_set_text_properties_dialog
            schematic_window_get_zoom_gain
            schematic_window_get_zoom_with_pan
            schematic_window_get_select_slack_pixels
            schematic_window_get_object_lastplace
            schematic_window_set_object_lastplace
            schematic_window_get_net_selection_mode
            schematic_window_get_net_selection_state
            schematic_window_set_net_selection_state
            schematic_window_set_embed_component
            schematic_window_get_include_component
            schematic_window_set_include_component

            font_select_widget_new

            schematic_log_widget_new

            schematic_object_properties_widget_new

            schematic_options_cycle_grid_mode
            schematic_options_get_grid_mode
            schematic_options_cycle_magnetic_net_mode
            schematic_options_get_magnetic_net_mode
            schematic_options_cycle_net_rubber_band_mode
            schematic_options_get_net_rubber_band_mode
            schematic_options_cycle_snap_mode
            schematic_options_get_snap_mode
            schematic_options_set_snap_mode
            schematic_options_get_snap_size
            schematic_options_set_snap_size

            schematic_options_widget_new

            schematic_viewport_get_bottom
            schematic_viewport_get_left
            schematic_viewport_get_right
            schematic_viewport_get_top
            schematic_viewport_pan
            schematic_viewport_pix_x
            schematic_viewport_pix_y
            schematic_viewport_set_world_bottom
            schematic_viewport_set_world_left
            schematic_viewport_set_world_right
            schematic_viewport_set_world_top

            schematic_text_properties_widget_adjust_focus
            schematic_text_properties_widget_new

            schematic_newtext_dialog_get_aligncb
            schematic_newtext_dialog_get_colorcb
            schematic_newtext_dialog_get_rotatecb
            schematic_newtext_dialog_get_window
            schematic_newtext_dialog_new
            schematic_newtext_dialog_run
            schematic_newtext_dialog_get_text
            schematic_newtext_dialog_get_text_view
            schematic_newtext_dialog_get_textsizecb
            schematic_newtext_dialog_textview_select_all

            o_select_return_first_object
            o_select_selected
            o_select_unselect_all

            o_slot_end

            lepton_slot_update_object

            o_undo_savestate
            o_undo_savestate_old
            schematic_undo_get_file_index
            schematic_undo_index_to_filename
            schematic_undo_set_tmp_path

            lepton_log_get_logging_enabled
            lepton_log_set_logging_enabled
            s_log_close

            gdk_event_scroll_direction_from_string
            gdk_event_scroll_direction_to_string
            x_event_faked_motion
            x_event_get_pointer_position
            x_event_key
            *x_event_configure
            schematic_event_get_button
            schematic_event_is_double_button_press
            schematic_event_is_scroll
            schematic_event_get_scroll_direction
            schematic_event_skip_motion_event
            schematic_event_alt_mask
            schematic_event_control_mask
            schematic_event_shift_mask

            schematic_file_select_dialog_overwrite_file
            schematic_file_select_dialog_new
            schematic_file_select_dialog_setup_filters
            schematic_file_select_dialog_filename_sch
            schematic_file_select_dialog_filename_sym
            *schematic_file_select_dialog_filter_changed
            schematic_file_select_dialog_get_filter_sch
            schematic_file_select_dialog_get_filter_sch_sym
            schematic_file_select_dialog_get_filter_sym
            schematic_file_select_dialog_get_filter_all
            x_fileselect_add_preview
            x_fileselect_load_backup
            x_fileselect_open
            *x_fileselect_callback_update_preview
            schematic_file_select_dialog_save_as

            x_image_setup

            schematic_multiattrib_widget_new
            schematic_multiattrib_widget_cell_renderer_multi_line_text_new
            schematic_multiattrib_widget_list_store_new
            schematic_multiattrib_widget_set_add_frame
            schematic_multiattrib_widget_set_button_visible
            schematic_multiattrib_widget_get_combo_name
            schematic_multiattrib_widget_set_combo_name
            schematic_multiattrib_widget_set_list_frame
            schematic_multiattrib_widget_set_object_list
            schematic_multiattrib_widget_set_show_inherited
            schematic_multiattrib_widget_set_show_name_value_combo_box_text
            schematic_multiattrib_widget_set_tree_view
            schematic_multiattrib_widget_set_value_textview
            schematic_multiattrib_widget_init_attrib_names
            schematic_multiattrib_widget_init_text_fg_colors
            schematic_multiattrib_widget_init_visible_types
            schematic_multiattrib_widget_refresh
            schematic_multiattrib_widget_update
            *schematic_multiattrib_widget_callback_button_add
            *schematic_multiattrib_widget_callback_button_pressed
            *schematic_multiattrib_widget_callback_edited_name
            *schematic_multiattrib_widget_callback_edited_value
            *schematic_multiattrib_widget_callback_expander_activate
            *schematic_multiattrib_widget_callback_key_pressed
            *schematic_multiattrib_widget_callback_popup_menu
            *schematic_multiattrib_widget_callback_toggled_show_inherited
            *schematic_multiattrib_widget_callback_toggled_show_name
            *schematic_multiattrib_widget_callback_toggled_show_value
            *schematic_multiattrib_widget_callback_toggled_visible
            *schematic_multiattrib_widget_callback_value_grab_focus
            *schematic_multiattrib_widget_callback_value_key_pressed
            *schematic_multiattrib_widget_column_set_data_name
            *schematic_multiattrib_widget_column_set_data_show_name
            *schematic_multiattrib_widget_column_set_data_show_value
            *schematic_multiattrib_widget_column_set_data_value
            *schematic_multiattrib_widget_column_set_data_visible

            x_print

            schematic_translate_widget_new
            schematic_translate_widget_get_entry
            schematic_translate_widget_get_value

            g_action_eval_by_name

            schematic_world_size_get_default_left
            schematic_world_size_get_default_right
            schematic_world_size_get_default_bottom
            schematic_world_size_get_default_top

            x_basic_warp_cursor

            s_attrib_get
            ))

;;; Simplify definition of functions by omitting the library
;;; argument.
(define-syntax-rule (define-lff arg ...)
  (define-lff-lib arg ... libleptongui))

(define-syntax-rule (define-lfc arg ...)
  (define-lfc-lib arg ... libleptongui))

;;; lepton_schematic.c
(define-lff lepton_schematic_run int '(*))
(define-lff lepton_schematic_app '* '())

;;; alignment_combo.c
(define-lff schematic_alignment_combo_get_align int '(*))

;;; integer_combo_box.c
(define-lff schematic_integer_combo_box_get_value int '(*))

;;; rotation_combo.c
(define-lff schematic_rotation_combo_get_angle int '(*))

;;; g_window.c
(define-lff g_init_window void '(*))

;;; gtk_helper.c
(define-lff gdk_window_type_hint_to_string '* (list int))
(define-lff gdk_string_to_window_type_hint int '(*))
(define-lff gtk_buttons_type_to_string '* (list int))
(define-lff gtk_string_to_buttons_type int '(*))
(define-lff gtk_file_chooser_action_to_string '* (list int))
(define-lff gtk_string_to_file_chooser_action int '(*))
(define-lff gtk_message_type_to_string '* (list int))
(define-lff gtk_string_to_message_type int '(*))
(define-lff schematic_gtk_policy_type_to_string '* (list int))
(define-lff schematic_gtk_policy_type_from_string int '(*))
(define-lff gtk_response_to_string '* (list int))
(define-lff gtk_string_to_response int '(*))
(define-lff gtk_widget_get_gtk_window '* '(*))
(define-lff gtk_widget_pack_child void '(* *))
(define-lff schematic_gtk_justification_to_string '* (list int))
(define-lff schematic_gtk_justification_from_string int '(*))
(define-lff schematic_gtk_orientation_to_string '* (list int))
(define-lff schematic_gtk_orientation_from_string int '(*))
(define-lff schematic_gtk_position_type_to_string '* (list int))
(define-lff schematic_gtk_position_type_from_string int '(*))
(define-lff schematic_gtk_selection_mode_to_string '* (list int))
(define-lff schematic_gtk_selection_mode_from_string int '(*))
(define-lff schematic_gtk_shadow_type_to_string '* (list int))
(define-lff schematic_gtk_shadow_type_from_string int '(*))
(define-lff schematic_gtk_window_position_to_string '* (list int))
(define-lff schematic_gtk_window_position_from_string int '(*))
(define-lff schematic_gtk_vbox_new '* (list int int))
(define-lff schematic_gdk_color_parse '* '(*))
(define-lff schematic_pango_text_width int '(* *))
(define-lff schematic_string_list_store_new '* '())

;;; o_attrib.c
(define-lff o_attrib_add_attrib '* (list '* '* int int '* int int int))
(define-lff o_attrib_add_selected void '(* * *))
(define-lff o_attrib_deselect_invisible void '(* * *))
(define-lff o_attrib_select_invisible void '(* * *))

;;; o_text.c
(define-lff o_text_change void (list '* '* '* int int))

;;; page_select_widget.c
(define-lff page_select_widget_update void '(*))
(define-lff page_select_widget_new '* '(*))
(define-lff schematic_page_select_widget_get_window '* '(*))
(define-lff schematic_page_select_widget_set_callback void '(* *))
(define-lff pagesel_callback_selection_changed '* '(* *))

;;; lepton-schematic.c
(define-lff get_quiet_mode int '())
(define-lff set_quiet_mode void '())
(define-lff set_verbose_mode void '())

;;; x_color.c
(define-lff x_color_init void '())

;;; color_edit_widget.c
(define-lff color_edit_widget_new '* '(*))
(define-lff color_edit_widget_update void '(*))

;;; x_colorcb.c
(define-lff x_colorcb_get_index int '(*))
(define-lff x_colorcb_update_colors void '())

;;; component_chooser.c
(define-lff x_compselect_deselect void '(*))
(define-lff x_compselect_open void '(*))
(define-lff schematic_compselect_new '* '(*))
(define-lff schematic_component_chooser_set_attrframe void '(* *))
(define-lff schematic_component_chooser_set_combobox_behaviors void '(* *))
(define-lff schematic_component_chooser_set_hpaned void '(* *))
(define-lff schematic_component_chooser_set_notebook void '(* *))
(define-lff schematic_component_chooser_get_preview '* '(*))
(define-lff schematic_component_chooser_set_preview void '(* *))
(define-lff schematic_component_chooser_set_vpaned void '(* *))
(define-lff schematic_component_chooser_create_attributes_treeview '* '(*))
(define-lff schematic_component_chooser_create_behaviors_combo_box '* '())
(define-lff schematic_component_chooser_create_inuse_treeview '* '(*))
(define-lff schematic_component_chooser_create_lib_treeview '* '(*))
(define-lfc *schematic_component_chooser_callback_behavior_changed)
(define-lff schematic_component_chooser_behavior_get_value '* (list int))
(define-lff schematic_component_chooser_get_behavior int '(*))
(define-lff schematic_component_chooser_get_symbol '* '(*))

;;; action_mode.c
(define-lff schematic_action_mode_from_string int '(*))
(define-lff schematic_action_mode_to_string '* (list int))

;;; bitmap.c
(define-lff schematic_bitmap_get_path '* '())
(define-lff schematic_bitmap_set_path void '(*))

;;; grid_mode.c
(define-lff schematic_grid_mode_from_string int '(*))
(define-lff schematic_grid_mode_to_string '* (list int))

;;; keys.c
(define-lff schematic_keys_get_event_keyval int '(*))
(define-lff schematic_keys_get_event_modifiers int '(*))
(define-lff schematic_keys_verify_keyval int (list int))

;;; about_dialog.c
(define-lff about_dialog void '(*))

;;; arc_dialog.c
(define-lff arc_angle_dialog void '(* *))

;;; close_confirmation_dialog.c
(define-lff schematic_close_confirmation_dialog_run int '(*))
(define-lff schematic_close_confirmation_dialog_get_selected_pages '* '(*))
(define-lff schematic_close_confirmation_dialog_new '* '(* *))
(define-lff schematic_close_page_dialog_new '* '(*))

;;; coord_dialog.c
(define-lff coord_dialog void (list '* int int))
(define-lff coord_display_update void (list '* int int))

;;; hotkey_dialog.c
(define-lff x_dialog_hotkeys void '(* *))

;;; hotkey_store.c
(define-lff schematic_hotkey_store_new '* '())
(define-lff schematic_hotkey_store_clear void '(*))
(define-lff schematic_hotkey_store_append_row void '(* * * *))

;;; macro_widget.c
(define-lff schematic_macro_widget_get_cancel_button '* '(*))
(define-lff schematic_macro_widget_get_entry '* '(*))
(define-lff schematic_macro_widget_get_evaluate_button '* '(*))
(define-lff schematic_macro_widget_get_store '* '(*))
(define-lff schematic_macro_widget_get_window '* '(*))
(define-lff schematic_macro_widget_add_history void '(* *))
(define-lff schematic_macro_widget_truncate_history void '(*))
(define-lff schematic_macro_widget_save_history '* '(*))
(define-lff schematic_macro_widget_new '* '(*))

;;; canvas.c
(define-lff schematic_canvas_get_page '* '(*))
(define-lff schematic_canvas_set_page void '(* *))
(define-lff schematic_canvas_get_viewport '* '(*))
(define-lff schematic_canvas_get_hadjustment '* '(*))
(define-lff schematic_canvas_get_vadjustment '* '(*))
(define-lff schematic_canvas_invalidate_all void '(*))
(define-lff schematic_canvas_invalidate_world_rect void (list '* int int int int))
(define-lff schematic_canvas_new_with_page '* '(*))
(define-lff schematic_canvas_pan void (list '* int int))
(define-lff schematic_canvas_pan_end int '(*))
(define-lff schematic_canvas_pan_general void (list '* int int double))
(define-lff schematic_canvas_pan_mouse void (list '* int int))
(define-lff schematic_canvas_pan_motion void (list '* int int int))
(define-lff schematic_canvas_pan_start void (list '* int int))
(define-lff schematic_canvas_redraw void '(* * *))
(define-lff schematic_canvas_SCREENabs int (list '* int))
(define-lff schematic_canvas_SCREENtoWORLD void (list '* int int '* '*))
(define-lff schematic_canvas_setup_drawing_area '* '(*))
(define-lff schematic_canvas_setup_drawing_area_events void (list '* int))
(define-lff schematic_canvas_WORLDabs int (list '* int))
(define-lff schematic_canvas_zoom_extents void '(* *))
(define-lff schematic_canvas_zoom_object void '(* *))

;;; preview_widget.c
(define-lff schematic_preview_new '* '())
(define-lff schematic_preview_get_active int '(*))
(define-lff schematic_preview_get_buffer '* '(*))
(define-lff schematic_preview_get_filename '* '(*))
(define-lff schematic_preview_get_window '* '(*))

;;; schematic_hierarchy.c
(define-lff schematic_hierarchy_get_page_control_counter int '())
(define-lff schematic_hierarchy_increment_page_control_counter void '())
(define-lff s_hierarchy_find_up_page '* '(*))

;;; page_revert_dialog.c
(define-lff schematic_page_revert_dialog int '(* *))

;;; show_hide_text_widget.c
(define-lff schematic_show_hide_text_widget_new_hide '* '())
(define-lff schematic_show_hide_text_widget_new_show '* '())
(define-lff schematic_show_hide_text_widget_get_text_string '* '(*))

;;; slot_edit_dialog.c
(define-lff slot_edit_dialog '* '(* * *))
(define-lff slot_edit_dialog_response int (list int))
(define-lff slot_edit_dialog_get_text '* '(*))
(define-lff slot_edit_dialog_quit void '(*))

;;; snap_mode.c
(define-lff schematic_snap_mode_from_string int '(*))
(define-lff schematic_snap_mode_to_string '* (list int))

;;; window.c
(define-lff schematic_window_active_page_changed void '(*))
(define-lff schematic_window_add_timer int (list int '* '*))
(define-lff schematic_window_destroy_timer void (list int))
(define-lff schematic_window_free void '(*))
(define-lff schematic_window_new '* '())
(define-lff schematic_window_get_current_canvas '* '(*))
(define-lff schematic_window_get_show_hidden_text int '(*))
(define-lff schematic_window_get_toplevel '* '(*))
(define-lff schematic_window_set_toplevel void '(* *))
(define-lfc *schematic_window_notify_page_callback)
(define-lff schematic_window_page_changed void '(*))
(define-lff schematic_window_page_content_changed void '(* *))
(define-lff schematic_window_get_actionfeedback_mode int '(*))
(define-lff schematic_window_set_actionfeedback_mode void (list '* int))
(define-lff schematic_window_get_action_mode int '(*))
(define-lff schematic_window_get_active_page '* '(*))
(define-lff schematic_window_get_bottom_notebook '* '(*))
(define-lff schematic_window_set_bottom_notebook void '(* *))
(define-lff schematic_window_set_bottom_widget void '(* *))
(define-lff schematic_window_set_color_edit_widget void '(* *))
(define-lff schematic_window_get_draw_grips int '(*))
(define-lff schematic_window_set_draw_grips void (list '* int))
(define-lff schematic_window_get_drawing_area '* '(*))
(define-lff schematic_window_set_drawing_area void '(* *))
(define-lff schematic_window_get_enforce_hierarchy int '(*))
(define-lff schematic_window_get_file_preview int '(*))
(define-lff schematic_window_set_file_preview void (list int '*))
(define-lff schematic_window_get_first_wx int '(*))
(define-lff schematic_window_set_first_wx void (list '* int))
(define-lff schematic_window_get_first_wy int '(*))
(define-lff schematic_window_set_first_wy void (list '* int))
(define-lff schematic_window_get_second_wx int '(*))
(define-lff schematic_window_set_second_wx void (list '* int))
(define-lff schematic_window_get_second_wy int '(*))
(define-lff schematic_window_set_second_wy void (list '* int))
(define-lff schematic_window_get_find_text_state_widget '* '(*))
(define-lff schematic_window_set_find_text_state_widget void '(* *))
(define-lff schematic_window_get_find_text_widget '* '(*))
(define-lff schematic_window_set_find_text_widget void '(* *))
(define-lff schematic_window_get_hide_text_widget '* '(*))
(define-lff schematic_window_set_hide_text_widget void '(* *))
(define-lff schematic_window_set_font_select_widget void '(* *))
(define-lff schematic_window_get_gdk_display '* '(*))
(define-lff schematic_window_get_handleboxes int '(*))
(define-lff schematic_window_get_keyboardpan_gain int '(*))
(define-lff schematic_window_get_macro_widget '* '(*))
(define-lff schematic_window_set_macro_widget void '(* *))
(define-lff schematic_window_set_menubar void '(* *))
(define-lff schematic_window_get_middle_button int '(*))
(define-lff schematic_window_get_mousepan_gain int '(*))
(define-lff schematic_window_set_multiattrib_widget void '(* *))
(define-lff schematic_window_get_num_untitled int '(*))
(define-lff schematic_window_set_num_untitled void (list '* int))
(define-lff schematic_window_get_object_properties_widget '* '(*))
(define-lff schematic_window_get_options '* '(*))
(define-lff schematic_window_get_options_widget '* '(*))
(define-lff schematic_window_delete_place_list void '(*))
(define-lff schematic_window_get_place_list '* '(*))
(define-lff schematic_window_set_place_list void '(* *))
(define-lff schematic_window_get_right_notebook '* '(*))
(define-lff schematic_window_set_right_notebook void '(* *))
(define-lff schematic_window_get_rubber_visible int '(*))
(define-lff schematic_window_set_rubber_visible void (list '* int))
(define-lff schematic_window_get_selection_list '* '(*))
(define-lff schematic_window_set_show_text_widget void '(* *))
(define-lff schematic_window_get_text_properties_widget '* '(*))
(define-lff schematic_window_get_third_button int '(*))
(define-lff schematic_window_get_third_button_cancel int '(*))
(define-lff schematic_window_get_translate_widget '* '(*))
(define-lff schematic_window_set_translate_widget void '(* *))
(define-lff schematic_window_get_undo_panzoom int '(*))
(define-lff schematic_window_get_keyaccel_string '* '(*))
(define-lff schematic_window_set_keyaccel_string void '(* *))
(define-lff schematic_window_get_keyaccel_string_source_id int '(*))
(define-lff schematic_window_set_keyaccel_string_source_id void (list '* int))
(define-lff schematic_window_get_arc_edit_widget '* '(*))
(define-lff schematic_window_get_attrib_edit_widget '* '(*))
(define-lff schematic_window_set_attrib_edit_widget void '(* *))
(define-lff schematic_window_get_compselect_widget '* '(*))
(define-lff schematic_window_set_compselect_widget void '(* *))
(define-lff schematic_window_get_coord_widget '* '(*))
(define-lff schematic_window_get_hotkey_widget '* '(*))
(define-lff schematic_window_get_slot_edit_widget '* '(*))
(define-lff schematic_window_get_newtext_dialog '* '(*))
(define-lff schematic_window_set_newtext_dialog void '(* *))
(define-lff schematic_window_set_dont_invalidate void (list '* int))
(define-lff schematic_window_get_log_widget '* '(*))
(define-lff schematic_window_set_log_widget void '(* *))
(define-lff schematic_window_get_multiattrib_widget '* '(*))
(define-lff schematic_window_set_object_properties_widget void '(* *))
(define-lff schematic_window_set_options_widget void '(* *))
(define-lff schematic_window_set_text_properties_widget void '(* *))
(define-lff schematic_window_get_alt_key_pressed int '(*))
(define-lff schematic_window_set_alt_key_pressed void (list '* int))
(define-lff schematic_window_get_control_key_pressed int '(*))
(define-lff schematic_window_set_control_key_pressed void (list '* int))
(define-lff schematic_window_get_shift_key_pressed int '(*))
(define-lff schematic_window_set_shift_key_pressed void (list '* int))
(define-lff schematic_window_get_scroll_wheel int '(*))
(define-lff schematic_window_get_scrollbars_flag int '(*))
(define-lff schematic_window_set_scrollbars_flag void (list '* int))
(define-lff schematic_window_get_scrollpan_steps int '(*))
(define-lff schematic_window_set_scrollpan_steps void (list '* int))
(define-lff schematic_window_get_text_caps int '(*))
(define-lff schematic_window_text_caps_to_string '* (list int))
(define-lff schematic_window_get_text_size int '(*))
(define-lff schematic_window_get_warp_cursor int '(*))
(define-lff schematic_window_get_color_edit_widget '* '(*))
(define-lff schematic_window_get_color_edit_dialog '* '(*))
(define-lff schematic_window_set_color_edit_dialog void '(* *))
(define-lff schematic_window_get_find_text_state_dialog '* '(*))
(define-lff schematic_window_set_find_text_state_dialog void '(* *))
(define-lff schematic_window_get_font_select_widget '* '(*))
(define-lff schematic_window_get_font_select_dialog '* '(*))
(define-lff schematic_window_set_font_select_dialog void '(* *))
(define-lff schematic_window_get_log_widget_dialog '* '(*))
(define-lff schematic_window_set_log_widget_dialog void '(* *))
(define-lff schematic_window_get_object_properties_dialog '* '(*))
(define-lff schematic_window_set_object_properties_dialog void '(* *))
(define-lff schematic_window_get_options_widget_dialog '* '(*))
(define-lff schematic_window_set_options_widget_dialog void '(* *))
(define-lff schematic_window_get_page_select_widget '* '(*))
(define-lff schematic_window_get_page_select_dialog '* '(*))
(define-lff schematic_window_set_page_select_dialog void '(* *))
(define-lff schematic_window_get_text_properties_dialog '* '(*))
(define-lff schematic_window_set_text_properties_dialog void '(* *))
(define-lff schematic_window_get_zoom_gain int '(*))
(define-lff schematic_window_get_zoom_with_pan int '(*))
(define-lff schematic_window_get_select_slack_pixels int '(*))
(define-lff schematic_window_get_object_lastplace '* '(*))
(define-lff schematic_window_set_object_lastplace void '(* *))
(define-lff schematic_window_get_net_selection_mode int '(*))
(define-lff schematic_window_get_net_selection_state int '(*))
(define-lff schematic_window_set_net_selection_state void (list '* int))
(define-lff schematic_window_set_embed_component void (list '* int))
(define-lff schematic_window_get_include_component int '(*))
(define-lff schematic_window_set_include_component void (list '* int))

;;; font_select_widget.c
(define-lff font_select_widget_new '* '(*))

;;; log_widget.c
(define-lff schematic_log_widget_new '* '())

;;; object_properties_widget.c
(define-lff schematic_object_properties_widget_new '* '(*))

;;; options.c
(define-lff schematic_options_cycle_grid_mode void '(*))
(define-lff schematic_options_get_grid_mode int '(*))
(define-lff schematic_options_cycle_magnetic_net_mode void '(*))
(define-lff schematic_options_get_magnetic_net_mode int '(*))
(define-lff schematic_options_cycle_net_rubber_band_mode void '(*))
(define-lff schematic_options_get_net_rubber_band_mode int '(*))
(define-lff schematic_options_cycle_snap_mode void '(*))
(define-lff schematic_options_get_snap_mode int '(*))
(define-lff schematic_options_set_snap_mode void (list '* int))
(define-lff schematic_options_get_snap_size int '(*))
(define-lff schematic_options_set_snap_size void (list '* int))

;;; options_widget.c
(define-lff schematic_options_widget_new '* '(*))

;;; viewport.c
(define-lff schematic_viewport_get_bottom int '(*))
(define-lff schematic_viewport_get_left int '(*))
(define-lff schematic_viewport_get_right int '(*))
(define-lff schematic_viewport_get_top int '(*))
(define-lff schematic_viewport_pan void (list '* int int double))
(define-lff schematic_viewport_pix_x int (list '* int))
(define-lff schematic_viewport_pix_y int (list '* int))
(define-lff schematic_viewport_set_world_bottom void (list '* int))
(define-lff schematic_viewport_set_world_left void (list '* int))
(define-lff schematic_viewport_set_world_right void (list '* int))
(define-lff schematic_viewport_set_world_top void (list '* int))

;;; text_properties_widget.c
(define-lff schematic_text_properties_widget_adjust_focus void '(*))
(define-lff schematic_text_properties_widget_new '* '(*))

;;; x_menus.c
(define-lff do_popup int '(* *))
(define-lff make_separator_menu_item '* '())
(define-lff make_menu_action '* '(* * * * *))
(define-lff schematic_menu_recent_chooser_get_filename '* '(* *))
(define-lff x_menu_attach_recent_files_submenu void (list '* '* '* int))
(define-lff lepton_action_create_menu_item '* '(* * *))
(define-lff lepton_menu_set_action_data void '(* * * *))
(define-lff schematic_window_create_main_popup_menu '* '(*))

;;; x_window.c
(define-lff recent_manager_add void '(* *))
(define-lff x_window_untitled_page int '(*))
(define-lff schematic_window_create_app_window '* '(*))
(define-lff schematic_window_create_main_box '* '(*))
(define-lff schematic_window_create_work_box '* '())
(define-lff schematic_window_dialog_save_error void '(* *))
(define-lff schematic_window_get_inside_action int '(*))
(define-lff schematic_window_set_page_select_widget void '(* *))
(define-lff schematic_window_create_notebooks void '(* * * *))
(define-lff schematic_window_get_main_window '* '(*))
(define-lff schematic_window_set_main_window '* '(* *))
(define-lff schematic_window_get_pages '* '(*))
(define-lff schematic_window_get_tab_info_list '* '(*))
(define-lff schematic_window_set_tab_info_list void '(* *))
(define-lff schematic_window_get_tab_notebook '* '(*))
(define-lff schematic_window_set_toolbar void '(* *))

;;; toolbar.c
(define-lff schematic_toolbar_new '* '(* *))
(define-lff schematic_toolbar_activate_button void '(*))
(define-lff schematic_toolbar_button_new '* '())
(define-lff schematic_toolbar_button_set_icon_widget void '(* *))
(define-lff schematic_toolbar_button_set_label void '(* *))
(define-lff schematic_toolbar_button_set_tooltip_text void '(* *))
(define-lff schematic_toolbar_radio_button_new '* '())
(define-lff schematic_toolbar_insert_button void (list '* '* int))
(define-lff schematic_toolbar_insert_separator void (list '* int))
(define-lff schematic_toolbar_radio_button_get_group '* '(*))
(define-lff schematic_toolbar_radio_button_set_group void '(* *))
(define-lff schematic_toolbar_toggle_tool_button_get_active int '(*))

;;; x_tabs.c
(define-lff x_tabs_enabled int '())
(define-lff x_tabs_hdr_set void '(* *))
(define-lff x_tabs_hdr_update void '(* *))
(define-lff x_tabs_info_cur '* '(*))
(define-lff x_tabs_info_find_by_page '* '(* *))
(define-lff x_tabs_init void '())
(define-lff x_tabs_nbook_create '* '(* *))
(define-lff schematic_tabs_add_canvas void '(* *))
(define-lff schematic_window_set_current_canvas void '(* *))
(define-lff schematic_tab_info_new '* '())
(define-lff schematic_tab_info_get_canvas '* '(*))
(define-lff schematic_tab_info_set_canvas void '(* *))
(define-lff schematic_tab_info_get_index int '(*))
(define-lff schematic_tab_info_set_index void (list '* int))
(define-lff schematic_tab_info_get_page '* '(*))
(define-lff schematic_tab_info_set_page void '(* *))
(define-lff schematic_tab_info_get_tab_widget '* '(*))
(define-lff schematic_tab_info_set_tab_widget void '(* *))
(define-lff schematic_tab_info_get_window '* '(*))
(define-lff schematic_tab_info_set_window void '(* *))
(define-lff schematic_tabs_set_callback void '(* *))

;;; find_text_state.c
(define-lff schematic_find_text_state_find int (list '* '* '* int '* int int))
(define-lff schematic_find_text_state_new '* '())
(define-lff schematic_find_text_state_get_selection '* '(*))
(define-lfc *schematic_find_text_state_select)

;;; find_text_widget.c
(define-lff schematic_find_text_widget_new '* '())
(define-lff schematic_find_text_widget_get_cancel_button '* '(*))
(define-lff schematic_find_text_widget_set_cancel_button void '(* *))
(define-lff schematic_find_text_widget_get_combo '* '(*))
(define-lff schematic_find_text_widget_set_combo void '(* *))
(define-lff schematic_find_text_widget_get_descend int '(*))
(define-lff schematic_find_text_widget_get_entry '* '(*))
(define-lff schematic_find_text_widget_set_entry void '(* *))
(define-lff schematic_find_text_widget_get_find_button '* '(*))
(define-lff schematic_find_text_widget_set_find_button void '(* *))
(define-lff schematic_find_text_widget_get_find_text_string '* '(*))
(define-lff schematic_find_text_widget_get_find_type int '(*))
(define-lfc *schematic_find_text_widget_activate_entry)
(define-lfc *schematic_find_text_widget_changed_type)
(define-lfc *schematic_find_text_widget_click_cancel)
(define-lfc *schematic_find_text_widget_click_find)
(define-lfc *schematic_find_text_widget_notify_entry_text)
(define-lff schematic_find_text_widget_show void '(* *))

;;; show_hide_text_widget.c
(define-lff hide_text_dialog void '(*))
(define-lff show_text_dialog void '(*))

;;; x_dialog.c
(define-lff generic_confirm_dialog int '(*))
(define-lff generic_error_dialog void '(* * *))
(define-lff generic_filesel_dialog '* (list '* '* int))
(define-lff generic_msg_dialog void '(*))
(define-lff major_changed_dialog void '(*))
(define-lff schematic_dialog_load_file_error void '(* * *))
(define-lff schematic_dialog_new_empty '* (list '* '* int '* '*))
(define-lff x_dialog_validate_attribute int '(* *))

;;; dialog_misc.c
(define-lff schematic_dialog_misc_create_section_widget '* '(* *))

;;; execute_script.c
(define-lff schematic_execute_script '* '(*))

;;; i_basic.c
(define-lff i_action_start void '(*))
(define-lff i_action_stop void '(*))
(define-lff i_set_state void (list '* int))
(define-lff i_set_state_msg void (list '* int '*))
(define-lff i_show_state void '(* *))
(define-lff i_update_grid_info void '(*))
(define-lfc *i_update_grid_info_callback)
(define-lff i_update_menus void '(*))

;;; i_vars.c
(define-lff i_vars_set void '(*))

;;; m_basic.c
(define-lff snap_grid int (list '* int))

;;; draw.c
(define-lff schematic_draw_clear int '(*))
(define-lfc *schematic_draw_invalidate_object)
(define-lff schematic_draw_invalidate_object_list void '(* *))
(define-lff schematic_draw_invalidate_rubber int '(*))

;;; o_arc.c
(define-lff o_arc_end1 void (list '* int int))
(define-lff o_arc_invalidate_rubber void '(*))
(define-lff o_arc_motion void (list '* int int int))
(define-lff o_arc_start void (list '* int int))

;;; o_box.c
(define-lff o_box_end void (list '* int int))
(define-lff o_box_invalidate_rubber void '(*))
(define-lff o_box_motion void (list '* int int))
(define-lff o_box_start void (list '* int int))

;;; o_bus.c
(define-lff o_bus_end void (list '* int int))
(define-lff o_bus_invalidate_rubber void '(*))
(define-lff o_bus_motion void (list '* int int))
(define-lff o_bus_start void (list '* int int))

;;; o_circle.c
(define-lff o_circle_end void (list '* int int))
(define-lff o_circle_invalidate_rubber void '(*))
(define-lff o_circle_motion void (list '* int int))
(define-lff o_circle_start void (list '* int int))

;;; o_component.c
(define-lff o_component_place_changed_run_hook void '(*))
(define-lff o_component_prepare_component_place void '(* * * *))
(define-lff o_component_prepare_objects_place void '(* * * *))
(define-lff o_component_translate_all void (list '* int))

;;; delete_dialog.c
(define-lff schematic_delete void '(* *))
(define-lff schematic_delete_dialog int '())

;;; o_grips.c
(define-lff o_grips_cancel void '(*))
(define-lff o_grips_end void '(*))
(define-lff o_grips_motion void (list '* int int))
(define-lff o_grips_start void (list '* int int))

;;; o_line.c
(define-lff o_line_end void (list '* int int))
(define-lff o_line_invalidate_rubber void '(*))
(define-lff o_line_motion void (list '* int int))
(define-lff o_line_start void (list '* int int))

;;; o_misc.c
(define-lff o_edit_hide_specific_text void '(* * *))
(define-lff o_edit_show_hidden void '(* *))
(define-lff o_edit_show_specific_text void '(* * *))

;;; o_move.c
(define-lff o_move_cancel void '(*))
(define-lff o_move_end void '(*))
(define-lff o_move_invalidate_rubber void (list '* int))
(define-lff o_move_motion void (list '* int int))
(define-lff o_move_start void (list '* int int))

;;; net.c
(define-lff o_net_end void (list '* int int))
(define-lff o_net_invalidate_rubber void '(*))
(define-lff o_net_motion void (list '* int int))
(define-lff o_net_reset void '(*))
(define-lff o_net_start void (list '* int int))
(define-lff o_net_start_magnetic void (list '* int int))

;;; path.c
(define-lff o_path_continue void (list '* int int))
(define-lff o_path_end void (list '* int int))
(define-lff o_path_invalidate_rubber void '(*))
(define-lff o_path_motion void (list '* int int))
(define-lff o_path_start void (list '* int int))

;;; o_picture.c
(define-lff picture_change_filename_dialog void '(*))
(define-lff o_picture_end void (list '* int int))
(define-lff o_picture_invalidate_rubber void '(*))
(define-lff o_picture_motion void (list '* int int))
(define-lff o_picture_start void (list '* int int))
(define-lff picture_selection_dialog void '(*))

;;; o_pin.c
(define-lff o_pin_end void (list '* int int))
(define-lff o_pin_motion void (list '* int int))
(define-lff o_pin_invalidate_rubber void '(*))
(define-lff o_pin_start void (list '* int int))

;;; o_place.c
(define-lff o_place_end void (list '* int int int '*))
(define-lff o_place_invalidate_rubber void (list '* int))
(define-lff o_place_mirror void '(*))
(define-lff o_place_motion void (list '* int int))
(define-lff o_place_rotate void '(*))
(define-lff o_place_start void (list '* int int))

;;; autonumber_dialog.c
(define-lff schematic_autonumber_new '* '())
(define-lff schematic_autonumber_get_autotext '* '())
(define-lff schematic_autonumber_set_autotext void '(*))
(define-lff schematic_autonumber_get_autotext_current_searchtext '* '(*))
(define-lff schematic_autonumber_set_autotext_current_searchtext void '(* *))
(define-lff schematic_autonumber_get_autotext_dialog '* '(*))
(define-lff schematic_autonumber_set_autotext_dialog void '(* *))
(define-lff schematic_autonumber_get_autotext_free_slots '* '(*))
(define-lff schematic_autonumber_set_autotext_free_slots void '(* *))
(define-lff schematic_autonumber_get_autotext_removenum int '(*))
(define-lff schematic_autonumber_set_autotext_removenum void (list '* int))
(define-lff schematic_autonumber_set_autotext_root_page void (list '* int))
(define-lff schematic_autonumber_get_autotext_scope_number int '(*))
(define-lff schematic_autonumber_set_autotext_scope_number void (list '* int))
(define-lff schematic_autonumber_get_autotext_scope_overwrite int '(*))
(define-lff schematic_autonumber_set_autotext_scope_overwrite void (list '* int))
(define-lff schematic_autonumber_get_autotext_scope_skip int '(*))
(define-lff schematic_autonumber_set_autotext_scope_skip void (list '* int))
(define-lff schematic_autonumber_get_autotext_scope_text '* '(*))
(define-lff schematic_autonumber_set_autotext_scope_text void '(* *))
(define-lff schematic_autonumber_get_autotext_slotting int '(*))
(define-lff schematic_autonumber_set_autotext_slotting void (list '* int))
(define-lff schematic_autonumber_get_autotext_sort_order int '(*))
(define-lff schematic_autonumber_set_autotext_sort_order void (list '* int))
(define-lff schematic_autonumber_get_autotext_startnum int '(*))
(define-lff schematic_autonumber_set_autotext_startnum void (list '* int))
(define-lff schematic_autonumber_set_autotext_used_numbers void '(* *))
(define-lff schematic_autonumber_set_autotext_used_slots void '(* *))
(define-lff schematic_autonumber_get_autotext_window '* '(*))
(define-lff schematic_autonumber_set_autotext_window void '(* *))
(define-lff schematic_autonumber_clear_database void '(*))
(define-lff schematic_autonumber_dialog_lookup_widget '* '(* *))
(define-lff schematic_autonumber_dialog_new '* '(*))
(define-lfc *schematic_autonumber_freeslot_compare)
(define-lff schematic_autonumber_get_free_slot_item_by_name '* '(* *))
(define-lff schematic_autonumber_get_next_unused_number int '(*))
(define-lff schematic_autonumber_get_used void '(* *))
(define-lff schematic_autonumber_history_add '* '(* *))
(define-lff schematic_autonumber_make_renumber_list '* '(* *))
(define-lff schematic_autonumber_scope_from_string int '(*))
(define-lff schematic_autonumber_scope_to_string '* (list int))
(define-lff schematic_autonumber_slot_get_number int '(*))
(define-lff schematic_autonumber_slot_get_slot_number int '(*))
(define-lff schematic_autonumber_slot_new '* (list int int '*))
(define-lff schematic_autonumber_sort_order_from_string int '(*))
(define-lff schematic_autonumber_sort_order_to_string '* (list int))
(define-lff schematic_autonumber_sort_order_widget_init void '(*))
(define-lfc *schematic_autonumber_sort_yx)
(define-lfc *schematic_autonumber_sort_yx_rev)
(define-lfc *schematic_autonumber_sort_xy)
(define-lfc *schematic_autonumber_sort_xy_rev)
(define-lfc *schematic_autonumber_sort_diagonal)

;;; bottom_widget.c
(define-lff schematic_bottom_widget_new '* (list '* '* '* int int int int int))

;;; x_clipboard.c
(define-lff x_clipboard_finish void '(*))
(define-lff x_clipboard_init void '(*))
(define-lff x_clipboard_get '* '(*))
(define-lff x_clipboard_set int '(* *))

;;; x_misc.c
(define-lff x_show_uri int '(* * *))

;;; x_event.c
(define-lff gdk_event_scroll_direction_from_string int '(*))
(define-lff gdk_event_scroll_direction_to_string '* (list int))
(define-lff x_event_faked_motion int '(* *))
(define-lff x_event_get_pointer_position int (list '* int '* '*))
(define-lff x_event_key '* '(* * *))
(define-lfc *x_event_configure)
(define-lff schematic_event_get_button int '(*))
(define-lff schematic_event_is_double_button_press int '(*))
(define-lff schematic_event_is_scroll int '(*))
(define-lff schematic_event_get_scroll_direction int '(*))
(define-lff schematic_event_skip_motion_event int '(*))
(define-lff schematic_event_alt_mask int '())
(define-lff schematic_event_control_mask int '())
(define-lff schematic_event_shift_mask int '())

;;; x_fileselect.c
(define-lff schematic_file_select_dialog_overwrite_file '* '(* *))
(define-lff schematic_file_select_dialog_new '* '(*))
(define-lff schematic_file_select_dialog_setup_filters void '(*))
(define-lff schematic_file_select_dialog_filename_sch int '(*))
(define-lff schematic_file_select_dialog_filename_sym int '(*))
(define-lfc *schematic_file_select_dialog_filter_changed)
(define-lff schematic_file_select_dialog_get_filter_sch '* '())
(define-lff schematic_file_select_dialog_get_filter_sch_sym '* '())
(define-lff schematic_file_select_dialog_get_filter_sym '* '())
(define-lff schematic_file_select_dialog_get_filter_all '* '())
(define-lff x_fileselect_add_preview void '(* *))
(define-lff x_fileselect_load_backup int '(* *))
(define-lff x_fileselect_open '* '(* *))
(define-lfc *x_fileselect_callback_update_preview)
(define-lff schematic_file_select_dialog_save_as '* '(*))

;;; x_image.c
(define-lff x_image_setup void '(*))

;;; multiattrib_widget.c
(define-lff schematic_multiattrib_widget_new '* '(* *))
(define-lff schematic_multiattrib_widget_cell_renderer_multi_line_text_new '* '())
(define-lff schematic_multiattrib_widget_list_store_new '* '())
(define-lff schematic_multiattrib_widget_set_add_frame void '(* *))
(define-lff schematic_multiattrib_widget_set_button_visible void '(* *))
(define-lff schematic_multiattrib_widget_get_combo_name '* '(*))
(define-lff schematic_multiattrib_widget_set_combo_name void '(* *))
(define-lff schematic_multiattrib_widget_set_list_frame void '(* *))
(define-lff schematic_multiattrib_widget_set_object_list void '(* *))
(define-lff schematic_multiattrib_widget_set_show_inherited void '(* *))
(define-lff schematic_multiattrib_widget_set_show_name_value_combo_box_text void '(* *))
(define-lff schematic_multiattrib_widget_set_tree_view void '(* *))
(define-lff schematic_multiattrib_widget_set_value_textview void '(* *))
(define-lff schematic_multiattrib_widget_init_attrib_names void '(*))
(define-lff schematic_multiattrib_widget_init_text_fg_colors void '(* *))
(define-lff schematic_multiattrib_widget_init_visible_types void '(*))
(define-lff schematic_multiattrib_widget_refresh void '(*))
(define-lff schematic_multiattrib_widget_update void '(*))
(define-lfc *schematic_multiattrib_widget_callback_button_add)
(define-lfc *schematic_multiattrib_widget_callback_button_pressed)
(define-lfc *schematic_multiattrib_widget_callback_edited_name)
(define-lfc *schematic_multiattrib_widget_callback_edited_value)
(define-lfc *schematic_multiattrib_widget_callback_expander_activate)
(define-lfc *schematic_multiattrib_widget_callback_key_pressed)
(define-lfc *schematic_multiattrib_widget_callback_popup_menu)
(define-lfc *schematic_multiattrib_widget_callback_toggled_show_inherited)
(define-lfc *schematic_multiattrib_widget_callback_toggled_show_name)
(define-lfc *schematic_multiattrib_widget_callback_toggled_show_value)
(define-lfc *schematic_multiattrib_widget_callback_toggled_visible)
(define-lfc *schematic_multiattrib_widget_callback_value_grab_focus)
(define-lfc *schematic_multiattrib_widget_callback_value_key_pressed)
(define-lfc *schematic_multiattrib_widget_column_set_data_name)
(define-lfc *schematic_multiattrib_widget_column_set_data_show_name)
(define-lfc *schematic_multiattrib_widget_column_set_data_show_value)
(define-lfc *schematic_multiattrib_widget_column_set_data_value)
(define-lfc *schematic_multiattrib_widget_column_set_data_visible)

;;; new_text_dialog.c
(define-lff schematic_newtext_dialog_get_aligncb '* '(*))
(define-lff schematic_newtext_dialog_get_colorcb '* '(*))
(define-lff schematic_newtext_dialog_get_rotatecb '* '(*))
(define-lff schematic_newtext_dialog_get_window '* '(*))
(define-lff schematic_newtext_dialog_new '* '(*))
(define-lff schematic_newtext_dialog_run void '(*))
(define-lff schematic_newtext_dialog_get_text '* '(*))
(define-lff schematic_newtext_dialog_get_text_view '* '(*))
(define-lff schematic_newtext_dialog_get_textsizecb '* '(*))
(define-lff schematic_newtext_dialog_textview_select_all void '(*))

;;; x_print.c
(define-lff x_print void '(*))

;;; selection.c
(define-lff o_select_return_first_object '* '(*))
(define-lff o_select_selected int '(*))
(define-lff o_select_unselect_all void '(*))

;;; o_slot.c
(define-lff o_slot_end void '(* * *))

;;; slot.c
(define-lff lepton_slot_update_object void '(*))

;;; x_tabs.c

;;; translate_widget.c
(define-lff schematic_translate_widget_new '* '())
(define-lff schematic_translate_widget_get_entry '* '(*))
(define-lff schematic_translate_widget_get_value int '(*))

;;; o_undo.c
(define-lff o_undo_savestate void (list '* '* int))
(define-lff o_undo_savestate_old void '(*))
(define-lff schematic_undo_get_file_index int '())
(define-lff schematic_undo_index_to_filename '* (list int))
(define-lff schematic_undo_set_tmp_path void '(*))

;;; s_log.c
(define-lff lepton_log_get_logging_enabled int '())
(define-lff lepton_log_set_logging_enabled void (list int))
(define-lff s_log_close void '())

;;; x_menus.c
(define-lff g_action_eval_by_name int (list '* '*))

;;; world_size.c
(define-lff schematic_world_size_get_default_left int '())
(define-lff schematic_world_size_get_default_right int '())
(define-lff schematic_world_size_get_default_bottom int '())
(define-lff schematic_world_size_get_default_top int '())

;;; x_basic.c
(define-lff x_basic_warp_cursor void (list '* int int))

;;; x_stroke.c
(define-lff schematic_stroke_draw_point void (list '* int int))

;;; s_attrib.c
(define-lff s_attrib_get '* (list int))
