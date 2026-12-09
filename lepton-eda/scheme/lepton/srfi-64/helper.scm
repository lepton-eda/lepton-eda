;;; Lepton EDA Unit Tests -- helper functions.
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

(define-module (lepton srfi-64 helper)
  #:use-module (srfi srfi-64)

  #:export (test-assert-thrown))

;;; Syntax and procedure for Guile 2.2 that check exception type.
;;; SRFI-64 in Guile 3.0 supports a better alternative,
;;; test-error().
(define (%assert-thrown key thunk)
  (catch key
    (lambda ()
      (thunk)
      (throw 'test-failed-exception
             (simple-format #f "  assert-thrown: expected exception: ~S"
                            key)))
    (lambda (key . args) #t)))

(define-syntax test-assert-thrown
  (syntax-rules ()
    ((_ key . test-forms)
     (test-assert (%assert-thrown key (lambda () . test-forms))))))
