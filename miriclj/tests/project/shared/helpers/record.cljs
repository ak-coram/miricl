(ns helpers.record)
(swap! project-check.resources/events conj [*file* (ns-name *ns*)])
