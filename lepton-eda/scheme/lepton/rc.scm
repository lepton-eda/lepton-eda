;;; Lepton EDA library - Scheme API
;;; Copyright (C) 2007-2016 gEDA Contributors
;;; Copyright (C) 2017-2027 Lepton EDA Contributors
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

;;; Legacy Scheme RC interface.

(define-module (lepton rc)
  #:use-module (srfi srfi-1)
  #:use-module (rnrs bytevectors)
  #:use-module (system foreign)

  #:use-module (lepton eval)
  #:use-module (lepton ffi boolean)
  #:use-module (lepton ffi check-args)
  #:use-module (lepton ffi glib)
  #:use-module (lepton ffi)
  #:use-module (lepton file-system)
  #:use-module (lepton gerror)
  #:use-module (lepton gettext)
  #:use-module (lepton log)
  #:use-module (lepton os)
  #:use-module (lepton toplevel foreign)
  #:use-module (lepton toplevel)

  #:export (build-path
            geda-data-path
            geda-rc-path
            path-sep
            load-scheme-dir
            load-rc-from-sys-config-dirs
            parse-rc
            parse-rc-file
            process-gafrc
            system-rc-file-names
            user-rc-file-name
            local-rc-file-name))

(define path-sep file-name-separator-string)

(define geda-data-path (last (sys-data-dirs)))
(define geda-rc-path (last (sys-config-dirs)))

(define (build-path first . rest)
  "Build path from one or more path components, separating them by
system file name separator string."
  (string-join (cons first rest) file-name-separator-string))

(define (load-scheme-dir scheme-dir)
  "Evaluate any scheme files found in the given directory SCHEME-DIR."
  (if (and (file-exists? scheme-dir)
           (directory? scheme-dir)
           (access? scheme-dir R_OK))
      (let ((dir (opendir scheme-dir)))
        (do ((entry (readdir dir) (readdir dir)))
            ((eof-object? entry))
          (let ((path (build-path scheme-dir entry)))
            (if (and (regular-file? path)
                     (string-suffix? ".scm" path)
                     (access? path R_OK))
                (eval-protected `(primitive-load ,path))
                #f
                )))
        (closedir dir))
      #f))


(define (build-filename dir name)
  (string-append dir file-name-separator-string name))


(define (parse-rc-file toplevel rcfile *conf **err)
  (define *toplevel (check-toplevel toplevel 1))
  (define *rcfile (and (check-string rcfile 2)
                       (string->pointer rcfile)))

  ;; If no configuration context was specified, get the context for
  ;; the RC file path.
  (let ((*cfg (if (null-pointer? *conf)
                  (eda_config_get_context_for_path *rcfile)
                  *conf)))
    ;; If the configuration wasn't loaded yet, attempt to load
    ;; it. Config loading is on a best-effort basis; if we fail,
    ;; just print a warning.
    (when (false? (eda_config_is_loaded *cfg))
      (let ((**tmp-err (bytevector->pointer (make-bytevector (sizeof '*) 0))))
        (eda_config_load *cfg **tmp-err)
        (let ((*tmp-err (dereference-pointer **tmp-err)))
          (when (and (not (null-pointer? *tmp-err))
                     (false? (config_error_file_not_found *tmp-err)))
            (log! 'warning
                  (G_ "Failed to load config from ~S: ~S")
                  (pointer->string (eda_config_get_filename *cfg))
                  (gerror-message *tmp-err)))
          (g_clear_error **tmp-err))))
    (g_rc_parse_file *toplevel *rcfile **err)))


(define* (local-rc-file-name #:optional (file #f) (rc-path #f))
  "Return the local RC file name for provided file basename FILE
and RC-PATH.  RC-PATH can be a file or a directory.  The resulting
file name is combined from RC-PATH if it is a directory, or its
parent directory if it is a file, and the basename RC-NAME.  If
FILE is #f, the default value of \"gafrc\" is used."
  ;; Path defaults to cwd.
  (define path (or rc-path "."))
  ;; If given path isn't a directory, get the dirname.
  (define dir (if (directory? path) path (dirname path)))

  (build-filename dir (or file "gafrc")))


(define (parse-local-rc toplevel rc-name rc-path **err)
  "Attempts to load a local Scheme initialisation RC file with
basename RC-NAME corresponding to RC-PATH in the toplevel
environment TOPLEVEL, reporting errors via **ERR.  If RC-PATH is a
directory, looks for a file named RC-NAME in that directory.
Otherwise, looks for a file named RC-NAME in the same directory as
RC-PATH.  If RC-PATH is #f, looks in the current directory.  If
RC-NAME is #f, the default value of \"gafrc\" is used.  Returns
TRUE on success, FALSE on failure."
  (parse-rc-file toplevel
                 (local-rc-file-name rc-name rc-path)
                 %null-pointer
                 **err))


(define* (user-rc-file-name #:optional (file #f))
  "Return the full name of an RC file in the user config directory
for a file named FILE.  If the argument FILE is omitted or #f, the
default file name, \"gafrc\", is used instead."
  (build-filename (user-config-dir) (or file "gafrc")))


;;; Attempts to load the user Scheme initialisation file with
;;; basename RC-NAME in TOPLEVEL.  If RC-NAME is #f, the default
;;; value of "gafrc" is used.  Errors, if any, are reported via
;;; **ERR.  Returns TRUE on success, FALSE on failure.
(define (parse-user-rc toplevel rc-name **err)
  (parse-rc-file toplevel
                 (user-rc-file-name rc-name)
                 (eda_config_get_user_context)
                 **err))


(define* (system-rc-file-names #:optional (file #f))
  "Return a list of possible system RC file names in each of the
system config directories for a file named FILE.  If the argument
FILE is omitted or #f, the default file name, \"system-gafrc\", is
used instead."
  (define sysname (or (and file (check-string file 1))
                      "system-gafrc"))
  (define (build-system-rc-file-name path)
    (build-filename path sysname))

  (map build-system-rc-file-name (sys-config-dirs)))


;;; Attempts to load and run the system Scheme initialisation file
;;; with basename RC-NAME in TOPLEVEL, reporting errors via **ERR.
;;; The string "system-" is prefixed to RC-NAME.  If RC-NAME is
;;; #f, the default value of "gafrc" is used.  Returns the
;;; processed file name as a Scheme string on success, #f on
;;; failure.
(define (parse-system-rc toplevel rc-name **err)
  (define (regular-existing-file? name)
    (and (file-exists? name)
         (regular-file? name)))

  (and=> (find regular-existing-file? (system-rc-file-names rc-name))
         (lambda (rcfile)
           (parse-rc-file toplevel
                          rcfile
                          (eda_config_get_system_context)
                          **err)
           rcfile)))


;;; Loads cache configuration data, reporting errors via **ERR.
;;; Returns TRUE on success, FALSE on failure.
(define (load-cache-config! **err)
  (let ((*cfg (eda_config_get_cache_context)))
    (when (and (not (null-pointer? *cfg))
               (false? (eda_config_load *cfg **err))
               (true? (config_error_file_not_found (dereference-pointer **err))))
      ;; It's OK if file is not found (e.g. on first
      ;; program run).
      (g_clear_error **err))))


(define (load-rc-from-sys-config-dirs basename)
  "Load rc file BASENAME from the system configuration
path (rather than the regular Scheme load path)."
  (let ((rc-file (search-path (sys-config-dirs) basename '("" ".scm"))))
    ;; Use primitive-load to suppress autocompilation
    (if rc-file (primitive-load rc-file))))


(define (process-parse-error **err *program-name)
  (define (log-n-exit)
    (format (current-error-port)
            (G_ "ERROR: The ~A log may contain more information.\n")
            (basename (pointer->string *program-name)))
    (exit 1))

  (define *err (dereference-pointer **err))
  (define msgl
    (G_ "ERROR: An unknown error occurred while parsing configuration files."))

  ;; Take no chances; if *err was not set for some reason, bail out.
  (when (null-pointer? *err)
    (log! 'message "~A" msgl)
    (format (current-error-port) "~A\n" msgl))

  (unless (and (not (null-pointer? *err))
               ;; RC files are allowed to be missing or skipped;
               ;; check for this.
               (or (true? (config_error_file_noent *err))
                   (true? (config_error_rc_twice *err))))
    (unless (null-pointer? *err)
      (let ((msg (gerror-message *err)))
        (log! 'message (G_ "ERROR: ~A") msg)
        (format (current-error-port) (G_ "ERROR: ~A\n") msg)))

    (log-n-exit)))


;;; General RC file parsing function.
;;;
;;; Attempt to load and run system, user and local (current
;;; working directory) Scheme initialisation files in *TOPLEVEL,
;;; first with the default "gafrc" basename and then with the
;;; basename RCNAME.
;;;
;;; If an error occurs, the function calls HANDLER with the
;;; provided PROGRAM-NAME and a GError.
;;;
;;; The default error handler is currently the function
;;; process-parse-error().  If any error other than ENOENT
;;; occurs while loading or running a Scheme initialisation file,
;;; it prints an informative message and calls exit(1).
;;;
;;; Bug: liblepton shouldn't call exit() - the function
;;;      process-parse-error() does.
;;;
;;; Warning: Since this function may not return, it should only be
;;; used on application startup or when there is no chance of data
;;; loss from an unexpected exit().
(define* (parse-rc rc-name
                   #:key
                   (handler process-parse-error)
                   (toplevel (current-toplevel)))
  "Parses RC file RC-NAME in the namespace of PROGRAM-NAME.
RC-NAME should be a basename of RC file, such as, for example,
\"gafrc\"."
  (define *program-name (string->pointer (basename (car (command-line)))))
  (define *rcname (string->pointer rc-name))
  ;; Backwards compatibility stuff ("gschemrc" and "gnetlistrc"
  ;; are used only).
  (define system-rc-name (string-append "system-" rc-name))
  (define (handler-dispatch *error)
    (unless (or (null-pointer? *error)
                (null-pointer? (dereference-pointer *error)))
      (handler *error *program-name)
      (g_clear_error *error)))

  (define *error
    (bytevector->pointer (make-bytevector (sizeof '*) 0)))

  ;; Load cache configuration:
  (load-cache-config! *error)
  (handler-dispatch *error)

  ;; Load RC files in order.
  ;; First gafrc files.
  (parse-system-rc toplevel #f *error)
  (handler-dispatch *error)
  (parse-user-rc toplevel #f *error)
  (handler-dispatch *error)
  (parse-local-rc toplevel #f #f *error)
  (handler-dispatch *error)
  ;; Next application-specific rcname.
  (unless (string= rc-name "gafrc")
    (parse-system-rc toplevel system-rc-name *error)
    (handler-dispatch *error)
    (parse-user-rc toplevel rc-name *error)
    (handler-dispatch *error)
    (parse-local-rc toplevel rc-name #f *error)
    (handler-dispatch *error)))


;;; List of processed rc directories.
(define %rc-dirs (make-hash-table))


;;; Backward compatibility stuff.
(define (process-gafrc schematic)
  "Process \"gafrc\" file for PROGRAM in the directory SCHEMATIC
resides in."
  (let ((cwd (getcwd)))
    (unless (hash-ref %rc-dirs cwd)
      (let ((dir (dirname schematic)))
        (if (directory? dir)
            (begin
              (chdir dir)
              (parse-rc "gafrc")
              (hash-set! %rc-dirs cwd cwd)
              (chdir cwd))
            (log! 'message
                  (G_ "Could not process \"gafrc\" in the directory ~S: the directory does not exist.")
                  dir))))))
