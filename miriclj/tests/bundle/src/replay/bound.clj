(ns replay.bound)
(assert (not (contains? (ns-publics *ns*) 'later)))
(replay.app/record! replay.app/*phase*)
(def later :ok)
