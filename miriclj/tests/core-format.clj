(ns core-format-check)

;; Decimal precision, sign and exponent width.
(assert (= "1.23e+00" (format "%.2e" 1.234)))
(assert (= "1.234000E+00" (format "%E" 1.234)))
(assert (= "1.3e+00" (format "%.1e" 1.25)))
(assert (= "-2e+00" (format "%.0e" -1.5)))
(assert (= "-0.000e+00" (format "%.3e" -0.0)))
(assert (= "0.00e-02" (format "%.2e" 0.00M)))
(assert (= "1.00e+01" (format "%.2e" 9.995)))
(assert (= "1.00e-150" (format "%.2e" 1.0E-150M)))
(assert (= "1.00E+1234" (format "%.2E" 1.0E+1234M)))
(assert (= "1.e+00" (format "%#.0e" 1.0)))
(assert (= "2.68" (format "%.2f" 2.675)))
(assert (= "-0.00" (format "%.2f" -0.00009M)))
(assert (= "1." (format "%#.0f" 1.0)))

;; %g counts significant digits and chooses notation after rounding.
(assert (= "1.25000" (format "%g" 1.25)))
(assert (= "1.00E+03" (format "%.3G" 999.5)))
(assert (= "10.0" (format "%.3g" 9.995)))
(assert (= "0.000100" (format "%.3g" 0.0001)))
(assert (= "1.00e-05" (format "%.3g" 0.00001)))
(assert (= "1e+01" (format "%.0g" 10.1)))

;; Padding follows a sign or radix prefix. Left alignment and argument
;; reuse can combine in either flag order.
(assert (= "+001.23E+00" (format "%+011.2E" 1.234)))
(assert (= "(000001,234.560)" (format "%(,016.7g" -1234.56)))
(assert (= " 1,234.50" (format "% ,.2f" 1234.5M)))
(assert (= "1,234,567" (format "%,d" 1234567)))
(assert (= "(00000042)" (format "%(010d" -42)))
(assert (= "0x00002a 0X2A   052" (format "%#08x %<#-6X %#<o" 42)))
(assert (= "pear 0031 % 1f" (format "%2$s %1$04d %% %<x" 31 "pear")))
(assert (= "    null" (format "%08d" nil)))
(assert (= "nu" (format "%.2f" nil)))
(assert (= "      NAN" (format "%+09E" ##NaN)))
(assert (= "  +Infinity" (format "%+011e" ##Inf)))
(assert (= "(INFINITY)" (format "%(G" ##-Inf)))
(assert (= "1.23e+00\n" (with-out-str (printf "%.2e%n" 1.234))))

(doseq [template ["%e" "%g" "%+ d" "%#d" "%0d" "%++d" "%<d" "%<n"
                  "%2$d" "%0$d" "%-04d" "%..2f" "%.d" "%+x" "%,e" "%#g" "%"]]
  (assert (try (format template 42) false (catch Exception _ true))))
(assert (= "42" (format "%d" 42)))

;; cl-format returns a string for nil and writes to the selected stream otherwise.
(assert (= "first\nsecond\n"
           (with-out-str
             (assert (nil? (clojure.pprint/cl-format true "~a~%" "first")))
             (assert (nil? (clojure.pprint/cl-format *out* "~a~%" "second"))))))

(let [summary (fn [xs]
                (clojure.pprint/cl-format nil
                  "There ~[are~;is~:;are~]~:* ~d item~:p (~{~d~^, ~})"
                  (count xs) xs))]
  (assert (= "There are 0 items ()" (summary [])))
  (assert (= "There is 1 item (5)" (summary [5])))
  (assert (= "There are 3 items (5, 6, 7)" (summary [5 6 7]))))
(assert (= "north [1, 2]\nsouth [3]\n"
           (clojure.pprint/cl-format nil "~:{~a [~{~d~^, ~}]~%~}"
                                     '(("north" (1 2)) ("south" (3))))))

(assert (= "x    |    x|00042|+42|1,234|3.50"
           (clojure.pprint/cl-format nil "~5a|~5@a|~5,'0d|~@d|~:d|~,2f"
                                     "x" "x" 42 42 1234 3.5)))
(assert (= "101010 52 42 1120"
           (clojure.pprint/cl-format nil "~b ~o ~x ~3r" 42 42 66 42)))
(assert (= "{[1 2]} ~{false" (clojure.pprint/cl-format nil "{~a} ~~{~a" [1 2] false)))
(assert (= "one" (clojure.pprint/cl-format nil "~1{~a~}" ["one" "two"])))
(assert (= "" (clojure.pprint/cl-format nil "~{~a~}" nil)))
(assert (= "no yes" (clojure.pprint/cl-format nil "~:[no~;yes~] ~:[no~;yes~]" false true)))

(doseq [x [:test/key 'MiXeD nil false "quoted \"text\"" [:k "s" 42]]]
  (assert (= (print-str x) (clojure.pprint/cl-format nil "~a" x)))
  (assert (= (pr-str x) (clojure.pprint/cl-format nil "~s" x))))

(doseq [template ["unfinished ~" "~{~d"]]
  (assert (try (clojure.pprint/cl-format nil template [42]) false
               (catch Exception _ true))))
(assert (= "42" (clojure.pprint/cl-format nil "~d" 42)))
:format-passed
