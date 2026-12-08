(use-modules (lepton rc)

             (rnrs bytevectors)
             (system foreign)

             (lepton ffi glib)
             (lepton ffi)
             (lepton gerror)
             (lepton toplevel)
             (lepton toplevel foreign))

(define (make-**err)
  (bytevector->pointer (make-bytevector (sizeof '*) 0) 0))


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


(define *testdir* "tmp-local-rc")
(define localrc
  (string-append *testdir* file-name-separator-string "localrc"))

;;; Setup/teardown of directories / files needed by tests.
(define (test-setup)
  (mkdir *testdir*)
  (touch localrc))

(define (test-teardown)
  (delete-file localrc)
  (rmdir *testdir*))


(test-begin "local-rc-file-name")
(test-group-with-cleanup "local-rc-file-name"
  (test-setup)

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
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is NULL, path is a directory name.
  (let ((rc-name (local-rc-file-name #f *testdir*)))
    (test-equal "gafrc" (basename rc-name))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is NULL.
  (let ((rc-name (local-rc-file-name "foo")))
    (test-equal "foo" (basename rc-name))
    (test-equal (getcwd) (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is a file name.
  (let ((rc-name (local-rc-file-name "foo" localrc)))
    (test-equal "foo" (basename rc-name))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; RC name is defined, path is a directory name.
  (let ((rc-name (local-rc-file-name "foo" *testdir*)))
    (test-equal "foo" (basename rc-name))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname rc-name))))

  ;; Wrong type RC name.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name 'x))

  ;; Wrong type path.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name #f 'x))

  (test-teardown))

(test-end)


(test-begin "parse-rc-file wrong toplevel")

(test-eq 0
  (parse-rc-file %null-pointer %null-pointer %null-pointer %null-pointer))

(test-assert-thrown
 'wrong-type-arg
 (parse-rc-file #f %null-pointer %null-pointer %null-pointer))

(test-assert-thrown
 'wrong-type-arg
 (parse-rc-file 'x %null-pointer %null-pointer %null-pointer))

(test-end "parse-rc-file wrong toplevel")


(test-begin "parse-rc-file without file name")

;;; Use only toplevel without any other arguments.  A critical
;;; warning on failed assertion is thrown.
(test-eq 0 (parse-rc-file (toplevel->pointer (make-toplevel))
                          %null-pointer
                          %null-pointer
                          %null-pointer))

;;; Nothing will change if an error pointer argument is not NULL.
(let ((**err (make-**err)))
  (test-eq 0 (parse-rc-file (toplevel->pointer (make-toplevel))
                            %null-pointer
                            %null-pointer
                            **err))
  (test-eq %null-pointer (dereference-pointer **err)))

(test-end "parse-rc-file without file name")


(test-begin "parse-rc-file missing file")

(let ((*toplevel (toplevel->pointer (make-toplevel)))
      (**err (make-**err))
      (rc-file "some-missing-file"))
  (test-assert (not (file-exists? rc-file)))
  (test-eq 0 (parse-rc-file *toplevel
                            (string->pointer rc-file)
                            %null-pointer
                            **err))
  (let ((*err (dereference-pointer **err)))
    (test-assert (not (null-pointer? *err)))
    (test-equal "No such file or directory" (gerror-message *err)))

  (g_clear_error **err)

  (test-eq '()
    (glist->list (lepton_toplevel_get_rc_list *toplevel)
                 pointer->string)))

(test-end "parse-rc-file missing file")
