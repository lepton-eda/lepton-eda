;;; Lepton EDA Schematic Capture
;;; Scheme API
;;; Copyright (C) 2025-2026 Lepton EDA Contributors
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


(define-module (schematic redraw)
  #:use-module (system foreign)

  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi)

  #:use-module (schematic action-mode)
  #:use-module (schematic ffi)

  #:export (clean-redraw))


(define (clean-redraw *window)
  "Redraw the drawing area of the current canvas in *WINDOW.  It is
neccesary when jumping between action modes. If we are inside a
drawing action that created something on the canvas, e.g. if we
are drawing a box and then jump to line drawing without leaving
the box drawing mode first, there will remain some artifacts on
the screen that have to be eliminated."
  ;; Return FALSE if redrawing isn't necessary.
  (if (zero? (schematic_window_get_inside_action *window))
      FALSE
      (let ((current-action-mode
             (action-mode->symbol
              (schematic_window_get_action_mode *window))))
        (case current-action-mode
          ;; Process all the states that draw something on the
          ;; canvas.
          ((component-mode)
           ;; Deselect the lists in the component selector.
           (x_compselect_deselect *window))

          ((arc-mode
            box-mode
            bus-mode
            circle-mode
            line-mode
            net-mode
            path-mode
            picture-mode
            pin-mode
            copy-mode
            multiple-copy-mode
            move-mode
            paste-mode
            text-mode
            grips-mode
            zoom-box-mode
            stroke-mode)

           ;; It is possible to cancel in the middle of placement, so
           ;; let's be sure to clean up the placement list.

           ;; If we're cancelling from a move action, re-wind the
           ;; page contents back to their state before we started.
           (when (eq? current-action-mode 'move-mode)
             (o_move_cancel *window))

           ;; If we're cancelling from a grip action, call the
           ;; specific cancel routine to reset the visibility of the
           ;; object being modified.
           (when (eq? current-action-mode 'grips-mode)
             (o_grips_cancel *window))

           ;; Free the place list and its contents. If we were in a
           ;; move action, the list (referring to objects on the
           ;; page) would already have been cleared in
           ;; o_move_cancel(), so this is OK.
           (lepton_object_list_delete
            (schematic_window_get_place_list *window))
           (schematic_window_set_place_list *window %null-pointer)

           (i_action_stop *window)

           ;; Touch the select state.
           (i_set_state *window (symbol->action-mode 'select-mode))

           ;; Invalidate canvas.
           (schematic_canvas_invalidate_all
            (schematic_window_get_current_canvas *window))

           TRUE)

          ;; All remaining states without canvas changes.
          ((select-mode
            pan-mode
            mirror-mode
            rotate-mode
            box-select-mode)
           FALSE)

          (else FALSE)))))
