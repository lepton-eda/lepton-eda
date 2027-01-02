;;; Lepton EDA Schematic Capture
;;; Scheme API
;;; Copyright (C) 2021-2027 Lepton EDA Contributors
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

(define-module (schematic rc)
  #:use-module (system foreign)

  #:use-module (lepton config)
  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi)
  #:use-module (lepton gerror)
  #:use-module (lepton gettext)
  #:use-module (lepton log)
  #:use-module (lepton rc)
  #:use-module (lepton toplevel foreign)

  #:use-module (schematic dialog)
  #:use-module (schematic ffi)

  #:export (parse-gschemrc))


;;; Parse error handler for "gschemrc" files.
(define (parse-error message)
  (define program-name (basename (car (program-arguments))))

  (define more-info-message
    (format #f
            (G_ "The ~A log may contain more information.")
            program-name))

  (define primary-dialog-message
    (format #f (G_ "Cannot load ~A configuration.") program-name))

  ;; Secondary dialog text.
  (define secondary-dialog-message
    (string-append message "\n\n" more-info-message))

  (log! 'message (G_ "ERROR: ~A") message)

  (schematic-error-dialog primary-dialog-message
                          #:secondary-text secondary-dialog-message
                          #:title program-name))


(define toplevel-initialized? #f)

(define (parse-gschemrc toplevel)
  "Loads old (system, user, etc.) \"gschemrc\" files and new
configuration \".conf\" files.  Saves the values in the TOPLEVEL
argument and returns it.  Instead of exiting on error as CLI tools
do, displays error dialogs with explanatory messages."
  (unless toplevel-initialized?
    ;; Load cached GUI configuration.
    (catch #t
      (lambda () (config-load! (cache-config-context)))
      (lambda (key subr message args rest)
        (parse-error
         (format #f (G_ "~A (~A): ~?\n") key subr message args))))

    (parse-rc "gschemrc"
              #:handler parse-error
              #:toplevel toplevel)
    (set! toplevel-initialized? #t))
  toplevel)
