;;; -*- lexical-binding: t; -*-

;; Create a response locally so this example works offline.
(let* ((body "{\"city\":\"Oslo\",\"temperature\":7}")
       (response (js-new (js-global "Response") body))
       (weather (js-await (js-invoke response "json"))))
  (format "%s reported %d °C"
          (js-get weather "city")
          (js-get weather "temperature")))
