(ns counter
  (:require ["react" :as r :refer [createElement]]
            ["react-dom/client" :as dom]))

(def clicks (atom 0))
(def root (atom nil))

(defn button [& _]
  (let [state (r/useState @clicks)
        set-count (aget state 1)]
    (createElement "button" #js {:onClick (fn [_] (set-count (swap! clicks inc)))}
                   (str (aget state 0)))))

(defn redraw! []
  (when-let [renderer @root]
    (.render renderer (r/createElement button nil)))
  nil)

(defn unmount! []
  (when-let [renderer @root]
    (reset! root nil)
    (.unmount renderer))
  nil)

(defn mount! [element]
  (unmount!)
  (reset! root (dom/createRoot element))
  (redraw!))
