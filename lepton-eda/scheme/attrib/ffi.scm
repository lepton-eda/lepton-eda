;;; Lepton EDA attribute editor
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

(define-module (attrib ffi)
  #:use-module (system foreign)

  #:use-module (lepton ffi lff)
  #:use-module (lepton ffi lib)
  #:use-module (lepton m4)

  #:export (gtk_sheet_set_active_cell
            gtk_sheet_cell_get_text
            gtk_sheet_column_button_add_label
            gtk_sheet_column_button_get_label
            gtk_sheet_column_button_justify
            gtk_sheet_delete_columns
            gtk_sheet_get_active_cell
            gtk_sheet_get_description
            gtk_sheet_set_description
            gtk_sheet_get_entry
            gtk_sheet_get_entry_text
            gtk_sheet_get_selection
            gtk_sheet_insert_columns
            gtk_sheet_new
            gtk_sheet_range_set_foreground
            gtk_sheet_row_button_add_label
            gtk_sheet_row_button_justify
            gtk_sheet_set_cell
            gtk_sheet_set_clip_text
            gtk_sheet_set_entry_text
            gtk_sheet_set_locked
            gtk_sheet_set_row_titles_width
            gtk_sheet_unselect_range

            attrib_gtksheet_state_from_string
            attrib_gtksheet_state_to_string

            x_dialog_fatal_error
            x_dialog_unimplemented_feature

            attrib_run
            attrib_window_menubar_new
            attrib_window_new
            attrib_window_set_menu_callback
            separator_new
            ))

;;; Simplify definition of functions by omitting the library
;;; argument.
(define-syntax-rule (define-lff arg ...)
  (define-lff-lib arg ... libleptonattrib))

(define-syntax-rule (define-lfc arg ...)
  (define-lfc-lib arg ... libleptonattrib))


(define %libgtksheet
  (if %m4-use-gtk3 "libgtksheet-4.0" "libgtkextra-x11-3.0"))

(define libgtksheet (dynamic-link %libgtksheet))

(define-lff-lib gtk_sheet_set_active_cell int (list '* int int) libgtksheet)
(define-lff-lib gtk_sheet_cell_get_text '* (list '* int int) libgtksheet)
(define-lff-lib gtk_sheet_column_button_add_label void (list '* int '*) libgtksheet)
(define-lff-lib gtk_sheet_column_button_get_label '* (list '* int) libgtksheet)
(define-lff-lib gtk_sheet_column_button_justify void (list '* int int) libgtksheet)
(define-lff-lib gtk_sheet_delete_columns void (list '* unsigned-int unsigned-int) libgtksheet)
(define-lff-lib gtk_sheet_get_active_cell void '(* * *) libgtksheet)
(define-lff-lib gtk_sheet_get_description '* '(* *) libgtksheet)
(define-lff-lib gtk_sheet_set_description void '(* *) libgtksheet)
(define-lff-lib gtk_sheet_get_entry '* '(*) libgtksheet)
(define-lff-lib gtk_sheet_get_entry_text '* '(*) libgtksheet)
(define-lff-lib gtk_sheet_get_selection int '(* * *) libgtksheet)
(define-lff-lib gtk_sheet_insert_columns void (list '* unsigned-int unsigned-int) libgtksheet)
(define-lff-lib gtk_sheet_new '* (list unsigned-int unsigned-int '*) libgtksheet)
(define-lff-lib gtk_sheet_range_set_foreground void '(* * *) libgtksheet)
(define-lff-lib gtk_sheet_row_button_add_label void (list '* int '*) libgtksheet)
(define-lff-lib gtk_sheet_row_button_justify void (list '* int int) libgtksheet)
(define-lff-lib gtk_sheet_set_cell void (list '* int int int '*) libgtksheet)
(define-lff-lib gtk_sheet_set_clip_text void (list '* int) libgtksheet)
(define-lff-lib gtk_sheet_set_entry_text void '(* *) libgtksheet)
(define-lff-lib gtk_sheet_set_locked void (list '* int) libgtksheet)
(define-lff-lib gtk_sheet_set_row_titles_width void (list '* unsigned-int) libgtksheet)
(define-lff-lib gtk_sheet_unselect_range void '(*) libgtksheet)

;;; attrib.c
(define-lff attrib_gtksheet_state_from_string int '(*))
(define-lff attrib_gtksheet_state_to_string '* (list int))

;;; x_dialog.c
(define-lff x_dialog_fatal_error void (list '* int))
(define-lff x_dialog_unimplemented_feature void '())

;;; x_window.c
(define-lff attrib_run int '(* *))
(define-lff attrib_window_menubar_new '* '(*))
(define-lff attrib_window_new '* '(*))
(define-lff attrib_window_set_menu_callback void '(* *))
(define-lff separator_new '* '())
