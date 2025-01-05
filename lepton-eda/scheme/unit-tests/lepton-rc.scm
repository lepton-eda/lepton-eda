(use-modules (lepton rc)

             (rnrs bytevectors)
             (srfi srfi-64)
             (system foreign)

             (lepton ffi glib)
             (lepton ffi)
             (lepton gerror)
             (lepton toplevel)
             (lepton toplevel foreign))

(define (make-**err)
  (bytevector->pointer (make-bytevector (sizeof '*) 0) 0))


(define cwd (getcwd))
(define *testdir*
  (string-append (getcwd)
                 file-name-separator-string
                 "lepton-rc-parse-tmp"))

;;; Setup/teardown directories/files needed by tests.
(define (test-setup)
  (mkdir *testdir*)
  (chdir *testdir*))

(define (test-teardown)
  (chdir cwd)
  (system* "rm" "-rf" *testdir*))


(define (touch file)
  (with-output-to-file file (lambda () (display ""))))


(test-begin "system-rc-file-names")

(test-assert (system-rc-file-names))
(test-assert (system-rc-file-names #f))
(test-assert (system-rc-file-names "x"))
(test-assert-thrown 'wrong-type-arg (system-rc-file-names 'x))
(test-assert
    (apply string=? (cons "system-gafrc"
                          (map basename (system-rc-file-names)))))
(test-assert
    (apply string=?
           (cons "foo"
                 (map basename (system-rc-file-names "foo")))))
(test-end)


(test-begin "user-rc-file-name")

(test-assert-thrown 'wrong-type-arg (user-rc-file-name 'x))
(test-equal (user-rc-file-name) (user-rc-file-name #f))
(test-equal "gafrc" (basename (user-rc-file-name)))
(test-equal "foo" (basename (user-rc-file-name "foo")))

(test-end)


(test-begin "local-rc-file-name")

(define *local-testdir* "tmp-local-rc")
(define localrc
  (string-append *local-testdir*
                 file-name-separator-string
                 "localrc"))

(test-group-with-cleanup "local-rc-file-name"
  (test-setup)

  (mkdir *local-testdir*)
  (touch localrc)

  ;; Test optional arguments.
  (test-equal (local-rc-file-name) (local-rc-file-name #f #f))

  ;; RC name and path are both NULLs.
  (let ((rc-name (local-rc-file-name)))
    (test-equal "gafrc" (basename rc-name))
    (test-equal (getcwd) (canonicalize-path (dirname rc-name))))

  ;; RC name is NULL, path is a file name.
  (let ((rc-name (local-rc-file-name #f localrc)))
    (test-equal "gafrc" (basename rc-name))
    (test-equal
        (string-append (getcwd)
                       file-name-separator-string
                       *local-testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is NULL, path is a directory name.
  (let ((rc-name (local-rc-file-name #f *local-testdir*)))
    (test-equal "gafrc" (basename rc-name))
    (test-equal
        (string-append (getcwd)
                       file-name-separator-string
                       *local-testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is NULL.
  (let ((rc-name (local-rc-file-name "foo")))
    (test-equal "foo" (basename rc-name))
    (test-equal (getcwd) (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is a file name.
  (let ((rc-name (local-rc-file-name "foo" localrc)))
    (test-equal "foo" (basename rc-name))
    (test-equal
        (string-append (getcwd)
                       file-name-separator-string
                       *local-testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is a directory name.
  (let ((rc-name (local-rc-file-name "foo" *local-testdir*)))
    (test-equal "foo" (basename rc-name))
    (test-equal
        (string-append (getcwd)
                       file-name-separator-string
                       *local-testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; Wrong type RC name.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name 'x))

  ;; Wrong type path.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name #f 'x))

  ;; Clean up.
  (test-teardown))

(test-end)


(test-begin "parse-rc-file wrong toplevel")

(test-assert-thrown
 'wrong-type-arg
 (parse-rc-file #f %null-pointer %null-pointer %null-pointer))

(test-assert-thrown
 'wrong-type-arg
 (parse-rc-file #f %null-pointer %null-pointer %null-pointer))

(test-assert-thrown
 'wrong-type-arg
 (parse-rc-file 'x %null-pointer %null-pointer %null-pointer))

(test-end "parse-rc-file wrong toplevel")


(test-begin "parse-rc-file without file name")

;;; Use only toplevel without any other arguments.  An assertion
;;; is thrown since the second argument must be non-NULL.
(test-assert-thrown 'misc-error (parse-rc-file (make-toplevel)
                                               %null-pointer
                                               %null-pointer
                                               %null-pointer))

;;; Nothing will change if an error pointer argument is not NULL.
(let ((**err (make-**err)))
  (test-assert-thrown 'misc-error (parse-rc-file (make-toplevel)
                                                 %null-pointer
                                                 %null-pointer
                                                 **err))
  (test-eq %null-pointer (dereference-pointer **err)))

(test-end "parse-rc-file without file name")


(test-begin "parse-rc-file missing file or config path")
(test-group-with-cleanup "parse-rc-file missing file or config path"
  (test-setup)

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err))
         (rc-file "lepton-rc")
         (missing-rc-file "some-missing-file")
         (missing-rc-dir "some-missing-dir")
         (*cfg (eda_config_get_context_for_path
                (string->pointer missing-rc-dir))))
    (test-assert (not (file-exists? missing-rc-file)))

    ;; Missing RC file and NULL config path without error reporting.
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer missing-rc-file)
                              %null-pointer
                              %null-pointer))

    ;; Missing RC file and NULL config path with error reporting.
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer missing-rc-file)
                              %null-pointer
                              **err))
    (let ((*err (dereference-pointer **err)))
      (test-assert (not (null-pointer? *err)))
      (test-equal "No such file or directory" (gerror-message *err)))

    (g_clear_error **err)

    (test-eq '()
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    (test-assert (not (file-exists? missing-rc-dir)))

    ;; Missing RC file and config path without error reporting.
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer missing-rc-file)
                              *cfg
                              %null-pointer))

    ;; Missing RC file and config path with error reporting.
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer missing-rc-file)
                              *cfg
                              **err))

    (let ((*err (dereference-pointer **err)))
      (test-assert (not (null-pointer? *err)))
      (test-equal "No such file or directory" (gerror-message *err)))

    (g_clear_error **err)

    (touch rc-file)

    ;; Existing RC file and missing config path without error
    ;; reporting.
    (test-eq 1 (parse-rc-file toplevel
                              (string->pointer rc-file)
                              *cfg
                              %null-pointer))
    (test-equal (list (string-append (getcwd)
                                     file-name-separator-string
                                     rc-file))
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    ;; Existing RC file and missing config path with error reporting.
    ;; Use fresh toplevel to avoid errors about already loaded files.
    (test-eq 1 (parse-rc-file (make-toplevel)
                              (string->pointer rc-file)
                              *cfg
                              **err)))
  ;; Clean up.
  (test-teardown))

(test-end "parse-rc-file missing file or config path")


(test-begin "parse-rc-file existing file missing config path")
(test-group-with-cleanup "parse-rc-file existing file missing config path"
  (test-setup)

  (let* ((toplevel (make-toplevel))
         (rc-file "localrc")
         (**err (make-**err))
         (missing-config-dir (tmpnam))
         (*cfg (eda_config_get_context_for_path
                (string->pointer missing-config-dir))))
    (touch rc-file)

    (test-eq 1 (parse-rc-file toplevel
                              (string->pointer rc-file)
                              *cfg
                              **err))

    (test-assert (null-pointer? (dereference-pointer **err)))

    ;; The second time, after the RC file has been already
    ;; processed, the function with the same arguments exits with
    ;; error.
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer rc-file)
                              *cfg
                              **err))
    (let ((*err (dereference-pointer **err))
          (rc-path (canonicalize-path rc-file)))
      (test-assert (not (null-pointer? *err)))
      (test-equal (string-append (getcwd)
                                 file-name-separator-string
                                 rc-file)
        rc-path)
      (test-equal (string-append "Failed to load RC file ["
                                 rc-path
                                 "]: RC file already loaded")
        (gerror-message *err)))

    (g_clear_error **err))

  ;; Clean up.
  (test-teardown))
(test-end)


(test-begin "parse-rc-file two RC files")
(test-group-with-cleanup "parse-rc-file two RC files"
  (test-setup)

  ;; Create "gafrc" in the local directory.
  (touch "gafrc")
  ;; Create another file in the local directory.
  (touch "localrc")

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err))
         (local-gafrc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "gafrc")
                         file-name-separator-string))))
         (local-rc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "localrc")
                         file-name-separator-string)))))

    ;; Both files exist.
    (test-assert local-gafrc-name)
    (test-assert local-rc-name)

    (test-eq 1 (parse-rc-file toplevel
                              (string->pointer "gafrc")
                              %null-pointer
                              **err))
    (test-eq 1 (parse-rc-file toplevel
                              (string->pointer "localrc")
                              %null-pointer
                              **err))
    ;; Both files have been processed.
    (test-equal (list local-gafrc-name local-rc-name)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string)))
  ;; Clean up.
  (test-teardown))
(test-end)


(test-begin "parse-rc-file unreadable RC file directory or unreadable files")
(test-group-with-cleanup
    "parse-rc-file unreadable RC file directory or unreadable files"
  (test-setup)

  (mkdir "dir")
  ;; Create "gafrc" in the local directory.
  (touch "./dir/gafrc")
  ;; Create another file in the local directory.
  (touch "./dir/localrc")

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err))
         (local-dir-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir")
                         file-name-separator-string))))
         (local-gafrc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir" "gafrc")
                         file-name-separator-string))))
         (local-rc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir" "localrc")
                         file-name-separator-string)))))

    (test-assert local-dir-name)
    (test-assert local-gafrc-name)
    (test-assert local-rc-name)

    ;; Make the directory unreadable.
    (chmod local-dir-name #o000)

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/gafrc")
                              %null-pointer
                              **err))

    (let ((*err (dereference-pointer **err)))
      (test-assert (not (null-pointer? *err)))
      (test-equal "No such file or directory"
        (gerror-message *err)))

    (g_clear_error **err)

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/localrc")
                              %null-pointer
                              **err))
    (let ((*err (dereference-pointer **err)))
      (test-assert (not (null-pointer? *err)))
      (test-equal "No such file or directory"
        (gerror-message *err)))

    (g_clear_error **err)

    ;; Both files have been processed.
    (test-equal '()
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    ;; Restore directory permissions.
    (chmod local-dir-name #o755)

    ;; Make RC files unreadable.
    (chmod local-gafrc-name #o000)
    (chmod local-rc-name #o000)

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/gafrc")
                              %null-pointer
                              **err))
    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err)))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg "gafrc"))
      (test-assert (string-contains error-msg "Permission denied")))

    (g_clear_error **err)

    ;; The list of processed RC files is still empty.
    (test-equal (list local-gafrc-name)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/localrc")
                              %null-pointer
                              **err))
    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err)))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg "localrc"))
      (test-assert (string-contains error-msg "Permission denied")))

    (g_clear_error **err)

    ;; Test the contents of the list of processed RC files.
    (test-equal (list local-gafrc-name local-rc-name)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    ;; Restore permissions.
    (chmod local-gafrc-name #o644)
    (chmod local-rc-name #o644))

  ;; Clean up.
  (test-teardown))
(test-end)


(test-begin "parse-rc-file corrupted file")
(test-group-with-cleanup "parse-rc-file corrupted file"
  (test-setup)

  (mkdir "dir")
  ;; Create "gafrc" in the local directory.
  (with-output-to-file "./dir/gafrc"
    (lambda () (display "(corrupted-contents")))
  ;; Create another file in the local directory.
  (with-output-to-file "./dir/localrc"
    (lambda () (display "(corrupted-contents")))

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err))
         (local-dir-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir")
                         file-name-separator-string))))
         (local-gafrc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir" "gafrc")
                         file-name-separator-string))))
         (local-rc-name
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "dir" "localrc")
                         file-name-separator-string)))))

    (test-assert local-dir-name)
    (test-assert local-gafrc-name)
    (test-assert local-rc-name)

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/gafrc")
                              %null-pointer
                              **err))
    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err)))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg local-gafrc-name)))

    (g_clear_error **err)

    ;; The list of processed RC files is still empty.
    (test-equal (list local-gafrc-name)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string))

    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "./dir/localrc")
                              %null-pointer
                              **err))
    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err)))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg local-rc-name)))

    (g_clear_error **err)

    ;; Test the contents of the list of processed RC files.
    (test-equal (list local-gafrc-name local-rc-name)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string)))

  ;; Clean up.
  (test-teardown))
(test-end)


(test-begin "parse-rc-file symlink to non-existing file")
(test-group-with-cleanup "parse-rc-file symlink to non-existing file"
  (test-setup)

  (symlink "non-existing-file" "localrc")

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err)))
    (test-eq 0 (parse-rc-file toplevel
                              (string->pointer "localrc")
                              %null-pointer
                              **err))
    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err))
           (localrc-path (string-append (getcwd)
                                        file-name-separator-string
                                        "localrc")))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg localrc-path))
      (test-assert (string-contains error-msg "No such file or directory"))

      (test-equal (list localrc-path)
        (glist->list (lepton_toplevel_get_rc_list *toplevel)
                     pointer->string)))
    (g_clear_error **err))

  ;; Clean up.
  (test-teardown))
(test-end)


(test-begin "parse-rc-file file name is a directory name")
(test-group-with-cleanup "parse-rc-file file name is a directory name"
  (test-setup)

  (mkdir "localrc")

  (let* ((toplevel (make-toplevel))
         (*toplevel (toplevel->pointer toplevel))
         (**err (make-**err))
         (localrc
          (false-if-exception
           (canonicalize-path
            (string-join (list (getcwd) "localrc")
                         file-name-separator-string)))))

    (test-eq 0
      (parse-rc-file toplevel
                     (string->pointer "localrc")
                     %null-pointer
                     **err))

    (let* ((*err (dereference-pointer **err))
           (error-msg (gerror-message *err)))
      (test-assert (not (null-pointer? *err)))
      (test-assert (string-contains error-msg "Failed to load RC file"))
      (test-assert (string-contains error-msg localrc))
      (test-assert
          (string-contains error-msg "Is a directory")))

    (g_clear_error **err)

    (test-equal (list localrc)
      (glist->list (lepton_toplevel_get_rc_list *toplevel)
                   pointer->string)))
  ;; Clean up.
  (test-teardown))
(test-end)
