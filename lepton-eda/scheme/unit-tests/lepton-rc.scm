(use-modules (lepton rc)

             (system foreign))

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

(test-assert (not (null-pointer? (user-rc-file-name %null-pointer))))
(test-assert (not (null-pointer? (user-rc-file-name (string->pointer "x")))))
(test-assert-thrown 'wrong-type-arg (user-rc-file-name 'x))
(test-equal "gafrc" (basename (pointer->string (user-rc-file-name %null-pointer))))
(test-equal "foo" (basename (pointer->string (user-rc-file-name (string->pointer "foo")))))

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

  ;; RC name and path are both NULLs.
  (let ((rc-name (local-rc-file-name %null-pointer %null-pointer)))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "gafrc" (basename (pointer->string rc-name)))
    (test-equal (getcwd) (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; RC name is NULL, path is a file name.
  (let ((rc-name (local-rc-file-name %null-pointer (string->pointer localrc))))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "gafrc" (basename (pointer->string rc-name)))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; RC name is NULL, path is a directory name.
  (let ((rc-name (local-rc-file-name %null-pointer (string->pointer *testdir*))))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "gafrc" (basename (pointer->string rc-name)))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; RC name is defined, path is NULL.
  (let ((rc-name (local-rc-file-name (string->pointer "foo") %null-pointer)))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "foo" (basename (pointer->string rc-name)))
    (test-equal (getcwd) (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; RC name is defined, path is a file name.
  (let ((rc-name (local-rc-file-name (string->pointer "foo") (string->pointer localrc))))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "foo" (basename (pointer->string rc-name)))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; RC name is defined, path is a directory name.
  (let ((rc-name (local-rc-file-name (string->pointer "foo") (string->pointer *testdir*))))
    (test-assert (not (null-pointer? rc-name)))
    (test-equal "foo" (basename (pointer->string rc-name)))
    (test-equal
        (string-append (getcwd) file-name-separator-string *testdir*)
      (canonicalize-path (dirname (pointer->string rc-name)))))

  ;; Wrong type RC name.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name 'x %null-pointer))

  ;; Wrong type path.
  (test-assert-thrown 'wrong-type-arg (local-rc-file-name %null-pointer 'x))

  (test-teardown))

(test-end)
