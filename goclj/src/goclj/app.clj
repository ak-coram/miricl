(ns goclj.app
  (:require [goclj.model :as m]
            [goclj.sgf :as sgf]
            [goclj.dom :refer [h elements]]
            ["react" :as r]
            ["react-dom/client" :as dom]))

;; Only the revision crosses into React's external store. All board and
;; history snapshots stay in the application, including across remounts.
(defonce state (atom (assoc (m/new-study) :revision 0)))
(defonce renderer (volatile! nil))

(defn revision [] (:revision @state))

(defn subscribe [notify]
  (let [key (gensym "render")]
    (add-watch state key (fn [_ _ _ _] (notify)))
    (fn [] (remove-watch state key) nil)))

(defn commit! [[command arg :as action]]
  (loop []
    (let [before @state
          [after omitted] (if (= command :import)
                            (sgf/import-sgf before arg)
                            [(m/step before action) false])]
      (cond
        (identical? before after)
        (when (= command :play)
          (case (m/placement (m/tree before) arg)
            :occupied "Point occupied"
            :suicide "Suicide"
            :ko "Ko"
            "Outside board"))
        (compare-and-set! state before (update after :revision inc))
        (when omitted "SGF loaded · annotations omitted")
        :else (recur)))))

(def colors {:black "Black" :white "White" nil "empty"})
(def stones {:black "B" :white "W" nil "."})

(defn header [tree]
  (let [{:keys [turn parent children]} (m/position tree)]
    (h :header nil
       (h :h1 nil "goclj")
       (h :div #js {:className "sizes"}
          (elements [n m/sizes]
            (h :button #js {:key n :data-size n :data-selected (= n (:size tree))}
               (str n "×" n))))
       (h :div #js {:className "commands"}
          (h :button #js {:id "pass"} "Pass")
          (h :button #js {:id "undo" :disabled (nil? parent)} "Undo")
          (h :button #js {:id "redo" :disabled (empty? children)} "Redo"))
       (h :span #js {:id "turn" :data-color (stones turn)}
          (str (colors turn) " to move")))))

(defn stars [size]
  (if (= size 9)
    [[3 3] [3 7] [5 5] [7 3] [7 7]]
    (let [lines [4 (quot (inc size) 2) (- size 3)]]
      (for [x lines y lines] [x y]))))

(defn grid [size]
  (let [end (* size 100) span (- end 100) far (+ end 65)]
    (h :g nil
       (h :rect #js {:className "edge" :x 100 :y 100 :width span :height span})
       (elements [i (range 1 (inc size))]
         (let [p (* i 100) column (str (nth m/columns (dec i))) row (- (inc size) i)]
           (h :g #js {:key i}
              (when (< 1 i size)
                (h :path #js {:className "grid" :d (str "M100 " p "H" end "M" p " 100V" end)}))
              (h :text #js {:x p :y 35} column)
              (h :text #js {:x p :y far} column)
              (h :text #js {:x 35 :y p} row)
              (h :text #js {:x far :y p} row))))
       (elements [[x y] (stars size)]
         (h :circle #js {:className "star" :key (+ x (* size y))
                         :cx (* 100 x) :cy (* 100 y) :r 7})))))

(defn point [size node p center]
  (let [x (* 100 (inc (mod p size)))
        y (* 100 (- size (quot p size)))
        stone (nth (:board node) p)
        move (m/coordinate size p)]
    (h :g #js {:className "point" :key p :transform (str "translate(" x " " y ")")
               :data-point move :data-stone (stones stone)
               :title (str move " " (colors stone)) :tabIndex (if (= center p) 0 -1)}
       (h :rect #js {:x -50 :y -50 :width 100 :height 100 :fill "transparent"})
       (h :circle #js {:className "stone" :r 46})
       (when (= p (:point node)) (h :circle #js {:className "last" :r 17})))))

(defn board [tree lines]
  (let [size (:size tree) node (m/position tree)
        side (* (inc size) 100) cells (* size size) center (quot cells 2)]
    (h :div #js {:className "board"}
       (h :svg #js {:key size :viewBox (str "0 0 " side " " side)
                    :data-turn (stones (:turn node))}
          lines
          (elements [p (range cells)] (point size node p center))))))

(defn ^:redef move-label [{:keys [depth turn move]}]
  (if (zero? depth) "Start" (str "Move " depth ", " (colors (m/opponent turn)) " " move)))

(defn branch [node path current built]
  (let [{:keys [id turn move depth children]} node
        color (when (pos? depth) (m/opponent turn))]
    (h :li #js {:key id :className (when (contains? path id) "path")}
       (h :button #js {:data-id id :data-color (if color (stones color) "")
                       :title (move-label node) :data-pass (when (= move "Pass") "true")
                       :data-current (when current "true") :tabIndex (if current 0 -1)})
       (when (seq children)
         (h :ul nil (elements [child children] (get built child)))))))

(defn read-sgf! [event notice]
  (let [input (.-target event)
        file (.item (.-files input) 0)]
    ;; Reset the input so the user can load the same file again.
    (set! (.-value input) "")
    (when file
      (if (> (.-size file) sgf/file-limit)
        (notice "SGF files must be at most 1 MiB.")
        (let [reader (js/FileReader.)]
          (set! (.-onloadend reader)
                (fn [_]
                  (when (.-isConnected input)
                    (set! (.-disabled input) false)
                    (notice
                     (if (.-error reader)
                       "Cannot read SGF file."
                       (try (commit! [:import (.-result reader)])
                            (catch ExceptionInfo e (str "Cannot load SGF · " (ex-message e)))))))))
          (.readAsText reader file)
          (set! (.-disabled input) true))))))

(defn download-sgf! [tree notice]
  (try
    (let [link (.createElement js/document "a")]
      (set! (.-download link) "game.sgf")
      (set! (.-href link) (str "data:application/x-go-sgf;charset=utf-8,"
                               (js/encodeURIComponent (sgf/export-sgf tree))))
      (.click link))
    (catch ExceptionInfo e (notice (str "Cannot export SGF · " (ex-message e))))))

(defn history [tree panel notice]
  ;; Children always have larger IDs than their parent. Build leaves first
  ;; so a long main line takes no recursive calls on the Clojure stack.
  (let [nodes (:nodes tree) path (set (m/active-path tree))
        root (loop [id (dec (count nodes)) built {}]
               (let [item (branch (nth nodes id) path (= (:cursor tree) id) built)]
                 (if (zero? id) item (recur (dec id) (assoc built id item)))))]
    (h :aside nil
       (h :div #js {:className "history-title"}
          (h :h2 nil "History")
          (h :button #js {:id "promote" :disabled (not-any? #(m/variation? nodes %) path)
                          :title "Move the selected variation to the left at every fork"}
             "Make main line"))
       (h :div #js {:className "files"}
          (h :input #js {:id "sgf-file" :type "file" :accept ".sgf,application/x-go-sgf"
                         :hidden true :onChange (fn [event] (read-sgf! event notice))})
          (h :button #js {:id "load-sgf"} "Load SGF")
          (h :button #js {:id "export-sgf"} "Export SGF"))
       (h :div #js {:className "tree" :ref panel} (h :ul nil root))
       (h :div #js {:className "keys"} "↑ ↓ moves · ← → variations"))))

(defn player-captures [color player captures]
  (let [label (colors color) id (name color)]
    (h :span #js {:className "player" :data-color (stones color)
                  :role "group" :aria-label (str label " captures")}
       (h :bdi #js {:id (str id "-player")
                    :title (if player (str label " · " player) label)}
          (or player label))
       (h :b #js {:id id} (get captures color)))))

(defn footer [tree error]
  (let [node (m/position tree)
        captures (:captures node)
        komi (:komi tree)]
    (h :footer nil
       (h :span nil "Move " (h :b #js {:id "move"} (:depth node)))
       (h :span #js {:className "captures"} "Captures "
          (player-captures :black (:black-name tree) captures)
          (player-captures :white (:white-name tree) captures))
       (h :span nil "Komi "
          (h :b #js {:id "komi" :title (or komi "Unspecified komi")} (or komi "—")))
       (h :span #js {:id "notice" :role "status"}
          (when (m/review? node) (str "Review · Two passes" (when error " · "))) error))))

(defn show-cursor! [panel]
  (let [cursor (.querySelector panel "[data-current]")
        item (.getBoundingClientRect cursor)
        box (.getBoundingClientRect panel)]
    (when (.contains panel js/document.activeElement)
      (.focus cursor #js {:preventScroll true}))
    (when (or (< (.-top item) (.-top box)) (> (.-bottom item) (.-bottom box))
              (< (.-left item) (.-left box)) (> (.-right item) (.-right box)))
      (.scrollIntoView cursor #js {:block "nearest" :inline "nearest" :container "nearest"})))
  js/undefined)

(defn focus-point! [cell]
  (let [svg (.-ownerSVGElement cell)
        previous (.querySelector svg "[data-point][tabindex='0']")]
    (when previous (.setAttribute previous "tabindex" "-1"))
    (.setAttribute cell "tabindex" "0")
    (.focus cell #js {:preventScroll true})))

(def arrows {"ArrowUp" :undo "ArrowDown" :redo "ArrowLeft" :previous "ArrowRight" :next})

(defn move-focus! [cell key]
  (let [size (:size @state)
        p (m/point-at size (.getAttribute cell "data-point"))
        next (+ p (case key "ArrowLeft" -1 "ArrowRight" 1 "ArrowUp" size "ArrowDown" (- size)))]
    (when (some #{next} (m/neighbors size p))
      (let [move (m/coordinate size next)]
        (focus-point! (.querySelector (.-ownerSVGElement cell) (str "[data-point='" move "']")))))))

;; Delegate events at the study boundary. No callback per intersection or
;; tree node needs to cross the host bridge on an update.
(defn click! [event dispatch]
  (let [target (.-target event)]
    (if-let [cell (.closest target "[data-point]")]
      (do (focus-point! cell) (dispatch [:play (.getAttribute cell "data-point")]))
      (when-let [button (.closest target "button")]
        (cond
          (.hasAttribute button "data-size") (dispatch [:size (parse-long (.getAttribute button "data-size"))])
          (.hasAttribute button "data-id") (dispatch [:select (parse-long (.getAttribute button "data-id"))])
          (= "load-sgf" (.-id button)) (.click (.querySelector (.-parentElement button) "#sgf-file"))
          :else (dispatch [(keyword (.-id button))]))))))

(defn key! [event dispatch]
  (let [target (.-target event) key (.-key event) direction (arrows key)]
    (if-let [cell (.closest target "[data-point]")]
      (when (or direction (= key "Enter") (= key " "))
        (.preventDefault event)
        (if direction (move-focus! cell key) (dispatch [:play (.getAttribute cell "data-point")])))
      (when (and direction (.closest target "[data-id]"))
        (.preventDefault event)
        (dispatch [direction])))))

(defn app [& _]
  (let [version (r/useSyncExternalStore subscribe revision)
        tree (m/tree @state)
        panel (r/useRef nil)
        status (r/useState nil)
        notice (aget status 1)
        dispatch (fn [action]
                   (if (= :export-sgf (first action))
                     (download-sgf! tree notice)
                     (notice (commit! action))))
        lines (r/useMemo (fn [] (grid (:size tree))) #js [(:size tree)])]
    (r/useLayoutEffect (fn [] (show-cursor! (.-current panel))) #js [version])
    (h :div #js {:className "study"
                 :onClick (fn [event] (click! event dispatch))
                 :onKeyDown (fn [event] (key! event dispatch))}
       (header tree)
       (h :div #js {:className "workspace"} (board tree lines) (history tree panel notice))
       (footer tree (aget status 0)))))

(defn redraw! []
  (when-let [root @renderer] (.render root (h app nil)))
  nil)

(defn unmount! []
  (when-let [root @renderer]
    (vreset! renderer nil)
    (.unmount root))
  nil)

(defn mount! [element]
  (unmount!)
  (vreset! renderer (dom/createRoot element))
  (redraw!))
