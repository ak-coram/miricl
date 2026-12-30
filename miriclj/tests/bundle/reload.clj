;; A second load skips dependency initializers. Even with direct linking,
;; the call to direct/add-to in the entry file must still work.
(assert (= [42 42 41] result))
(assert (= [:before :after :before-binding] (mapv first @events)))
(assert (not first-failed?))
(assert (= 2 retry-result))
:bundle-passed
