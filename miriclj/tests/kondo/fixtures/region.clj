; edit this section without changing any definitions
(let [x {:value "😸"}] (:value x))
#?(:clj {:bad 1 :bad 2} :miriclj :ok)
