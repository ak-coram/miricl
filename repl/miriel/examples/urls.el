;;; -*- lexical-binding: t; -*-

(defun host-name (address)
  (condition-case nil
      (js-get (js-new (js-global "URL") address) "hostname")
    (js-error 'invalid-url)))

(mapcar #'host-name
        '("https://example.org/books?year=2026"
          "missing a scheme"
          "https://shop.example.net:8443/"))
