(ns core-regex-check
  (:require [clojure.string :as s]))

;; Lookbehind inspects the original subject and keeps the match itself
;; at the current position. Positive assertions publish their captures.
(assert (= "ac" (s/replace "ab" #"(?<=a)b" "c")))
(assert (= "baX" (s/replace "bab" #"(?<!^)b" "X")))
(assert (= "b" (re-find #"(?<=a(?=b))b" "ab")))
(assert (nil? (re-find #"(?<=a$)b" "ab")))
(assert (= "b" (re-find #"(?<=.)b" "😀b")))
(assert (= ["d" "bc"] (re-find #"(?<=(a|bc))d" "xbcd")))
(assert (= ["b" "a"] (re-find #"(?<=(a+))b" "aaab")))
(assert (= ["b" "aa"] (re-find #"(?<=(a{2,4}))b" "aaaab")))
(assert (= ["x" nil] (re-find #"(?<!([ab]))x" "cx")))
(assert (= ["ab" "cd" "e"] (s/split "abcde" #"(?<=[bd])")))
(assert (= "a-b-c" (s/replace "abc" #"(?<=.)(?=.)" "-")))

;; Numbering follows open parentheses, including named groups. Ordinary
;; numbered and named substitutions can refer to the same group.
(assert (= "a" (s/replace "ab" #"(?<letter>a)b" "${letter}")))
(assert (= ["xy" "xy" "x" "y"] (re-find #"((?<a1>x)(y))" "xy")))
(assert (= "ba:ab dc:cd" (s/replace "ab cd" #"(?<x>\w)(?<y>\w)" "${y}$1:$0")))
(assert (= "ab-ab ab" (s/replace-first "ab ab" #"(?<pair>ab)" "${pair}-$1")))
(assert (= "a/" (s/replace "ab" #"(?<x>a)?b" "${x}/")))
(assert (= "/" (s/replace "b" #"(?<x>a)?b" "${x}/")))
(assert (= "${x}" (s/replace "ab" #"(?<x>a)b" (s/re-quote-replacement "${x}"))))

;; Backtracking restores the previous capture, including inside repetitions.
(assert (= ["aa" "a"] (re-matches #"(.)\1" "aa")))
(assert (= ["aaaa" "aa"] (re-matches #"(?<x>a+)\k<x>" "aaaa")))
(assert (= ["abb" "b"] (re-matches #"([ab])+\1" "abb")))
(assert (= ["aA" "a"] (re-matches #"(?i)(.)\1" "aA")))
(assert (= ["zz" "z"] (re-matches #"(?=(z))z\1" "zz")))
(assert (= ["z" "z"] (re-find #"(?<=(?<q>.))\k<q>" "zz")))
(assert (= ["aa2" "a"] (re-matches #"(a)\12" "aa2")))
(assert (= "a\\1" (re-matches #"a\\1" "a\\1")))
(assert (nil? (re-matches #"(x)?y\1" "y")))
(assert (nil? (re-find #"(a)\2" "aa")))
(assert (= [["11" "1"] ["22" "2"]]
           (vec (re-seq (re-pattern "(?<d>\\d)\\k<d>") "1122"))))
(let [m (re-matcher #"(?<=:)(?<id>[a-z]+)" ":foo:bar")]
  (assert (= ["foo" "foo"] (re-find m)))
  (assert (= ["bar" "bar"] (re-find m)))
  (assert (= ["bar" "bar"] (re-groups m)))
  (assert (nil? (re-find m))))

;; Unicode letter and decimal digit properties also work inside classes.
(assert (= "Ω" (re-find #"\p{L}" "Ω")))
(assert (= "Ωǅ汉𐐀" (re-matches #"\pL+" "Ωǅ汉𐐀")))
(assert (= "1́" (re-find #"\P{L}+" "Å1́β")))
(assert (= "٣" (re-find #"\p{Nd}" "٣")))
(assert (= "β٣_" (re-matches #"[\p{L}\p{Nd}_]+" "β٣_")))
(assert (= ["ΩΩ" "Ω"] (re-matches #"([^\P{L}])\1" "ΩΩ")))
(assert (= "a" (re-find #"\P{Nd}" "٣a")))
(assert (nil? (re-find #"\d" "٣")))

(doseq [source ["(?<>a)" "(?<1>a)" "(?<x_y>a)" "(?<xx>a)(?<xx>b)"
                "(?<bad" "(?<=x" "(?<!x" "\\k" "\\k<nope>" "(?<x>a)\\k<y>"
                "[\\1]" "\\p{}" "\\p{missing}" "\\p{L"]]
  (assert (try (re-pattern source) false (catch Exception _ true))))
(doseq [replacement ["${bad}" "${x" "${}" "$2" "$"]]
  (assert (try (s/replace "a" #"(?<x>a)" replacement) false (catch Exception _ true))))
(assert (= "aa" (s/replace "a" #"(?<x>a)" "${x}${x}")))
:regex-passed
