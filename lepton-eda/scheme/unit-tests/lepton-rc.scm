(use-modules (lepton rc))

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
