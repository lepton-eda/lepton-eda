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
  #:use-module (lepton ffi boolean)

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
      (schematic_draw_clear *window)))
