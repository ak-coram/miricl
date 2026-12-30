;; Exercise a project override, as in scripts/setup-application.mjs.
(asdf:initialize-output-translations
 '(:output-translations (t "/build/cache/") :ignore-inherited-configuration))
