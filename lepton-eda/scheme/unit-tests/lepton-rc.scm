(use-modules (lepton rc)

             (system foreign))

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
