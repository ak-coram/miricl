(equal (maxima::meval '((maxima::$diff) ((maxima::mexpt) maxima::$x 3) maxima::$x))
       (maxima::meval '((maxima::mtimes) 3 ((maxima::mexpt) maxima::$x 2))))
