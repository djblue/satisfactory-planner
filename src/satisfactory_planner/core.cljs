(ns satisfactory-planner.core
  (:require
   ["@viz-js/viz/dist/viz.cjs" :refer [instance]]
   ["react" :as react]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [portal.colors :as c]
   [portal.ui.icons :as icons]
   [portal.ui.inspector :as ins]
   [portal.ui.styled :as d]
   [portal.ui.theme :as theme]))

(defn- use-viz []
  (let [[viz set-viz!] (react/useState)]
    (react/useEffect
     (fn []
       (.then (instance) set-viz!))
     #js [])
    viz))

(def ^:private rgba-re #"^rgba?\((\d+),\s*(\d+),\s*(\d+)(?:,\s*(\d+(?:\.\d+)?))?\)$")

(defn- rgba->hex [x]
  (if-let [[_ r g b a] (re-matches rgba-re x)]
    (let [r (js/parseInt r)
          g (js/parseInt g)
          b (js/parseInt b)
          a (js/parseFloat a)]
      (str "#"
           (.toString r 16)
           (.toString g 16)
           (.toString b 16)
           (.substring (.toString (Math/round (* a 255)) 16) 0 2)))
    x))

(defn- ->svg-file [svg]
  (js/File. #js [svg], "graph.svg" #js {:type "image/svg+xml"}))

(defn- download-file [^js/File file]
  (let [link (js/document.createElement "a")
        url (js/URL.createObjectURL file)]
    (try
      (set! (.-href link) url)
      (set! (.-download link) (.-name file))
      (js/document.body.appendChild link)
      (js/console.log link)
      (.click link)
      (finally
        (js/document.body.removeChild link)
        (js/URL.revokeObjectURL  url)))))

(defn- find-edges [filtered-nodes edges]
  (let [node? (into #{} (map :name) filtered-nodes)]
    (filter (comp node? :head) edges)))

(defn- find-transitive-nodes [all-nodes all-edges node]
  (distinct
   (keep
    (fn [edge]
      (when (= (:head edge) (:name node))
        (some
         (fn [node]
           (when (= (:tail edge) (:name node))
             node))
         all-nodes)))
    all-edges)))

(defn- filter-graph
  ([all-nodes all-edges nodes]
   (filter-graph all-nodes all-edges nodes 1))
  ([all-nodes all-edges parent-nodes depth]
   (when-not (zero? depth)
     (distinct
      (let [nodes (mapcat
                   (fn [node]
                     (find-transitive-nodes all-nodes all-edges node))
                   parent-nodes)]
        (concat parent-nodes (filter-graph all-nodes all-edges nodes (dec depth))))))))

(defn inspect-dot [s]
  (let [viz (use-viz)
        ref (react/useRef)
        [depth set-depth!] (react/useState 2)
        theme (theme/use-theme)
        bg (ins/get-background)
        fg (ins/get-background2)
        colors {:blue (::c/boolean theme)
                "blue" (::c/boolean theme)
                :green (::c/string theme)
                "green" (::c/string theme)
                :red (::c/exception theme)
                "red" (::c/exception theme)}
        search-text (ins/use-search-text)
        search-tokens (when-not (str/blank? search-text)
                        (filter #(not (str/blank? %)) (str/split search-text #"\W")))
        s (if (string? s)
            s
            (let [{:keys [nodes edges] :as s}
                  (-> (walk/postwalk-replace colors s)
                      (update :graphAttributes merge {:bgcolor bg})
                      (update :nodeAttributes merge {:color (rgba->hex (::c/border theme))
                                                     :fontsize (:font-size theme)
                                                     :shape :box
                                                     :fillcolor fg
                                                     :fontcolor (::c/text theme)
                                                     :style "filled,dashed"
                                                     :border (rgba->hex (::c/border theme))})
                      (update :edgeAttributes merge {:color (rgba->hex (::c/border theme))}))
                  filtered-nodes
                  (when (seq search-tokens)
                    (filter-graph
                     nodes edges
                     (filter
                      (fn [node]
                        (when-let [text (some-> node :name name str/lower-case)]
                          (some
                           (fn [token]
                             (str/includes? text (str/lower-case token)))
                           search-tokens)))
                      nodes)
                     depth))]
              (cond-> s
                filtered-nodes
                (assoc :nodes filtered-nodes
                       :edges (find-edges filtered-nodes edges)))))]
    (react/useEffect
     (fn []
       (when viz
         (when-let [el (.-current ref)]
           (let [graph (clj->js s)]
             (.replaceChildren el (.renderSVGElement
                                   viz
                                   graph
                                   (when (map? s)
                                     (clj->js (select-keys s [:images])))))))))
     #js [ref viz search-text depth])
    [d/div
     {:style {:position :relative}}
     [d/div
      {:style {:position :absolute
               :top (* 2 (:padding theme))
               :right (* 2 (:padding theme))
               :display :flex
               :gap (:padding theme)}
       :on-click (fn [e]
                   (.stopPropagation e))}
      (when-not (str/blank? search-text)
        [:<>
         [d/button {:style {:color (::c/diff-remove theme)
                            :background (ins/get-background2)
                            :padding (:padding theme)
                            :border [1 :solid (::c/border theme)]
                            :cursor :pointer
                            :border-radius (:border-radius theme)}
                    :on-click (fn [_]
                                (when-not (= 1 depth)
                                  (set-depth! (dec depth))))}
          [icons/minus-circle]]
         [d/button {:style {:color (::c/diff-add theme)
                            :background (ins/get-background2)
                            :padding (:padding theme)
                            :border [1 :solid (::c/border theme)]
                            :cursor :pointer
                            :border-radius (:border-radius theme)}
                    :on-click (fn [_]
                                (set-depth! (inc depth)))}
          [icons/plus-circle]]
         [d/button {:style {:color (::c/string theme)
                            :background (ins/get-background2)
                            :padding (:padding theme)
                            :border [1 :solid (::c/border theme)]
                            :cursor :pointer
                            :border-radius (:border-radius theme)}
                    :on-click (fn [_]
                                (set-depth! 1))}
          [icons/stop-circle]]])
      [d/button {:style {:color (::c/boolean theme)
                         :background (ins/get-background2)
                         :padding (:padding theme)
                         :border [1 :solid (::c/border theme)]
                         :cursor :pointer
                         :border-radius (:border-radius theme)}
                 :on-click (fn [_]
                             (let [graph (clj->js s)]
                               (download-file
                                (->svg-file
                                 (.-svg
                                  (.-output
                                   (.renderFormats
                                    viz
                                    graph
                                    #js ["svg"]
                                    (when (map? s)
                                      (clj->js (select-keys s [:images]))))))))))}
       [icons/external-link]]]
     [d/div {:ref ref
             :on-click (fn [e]
                         (js/console.log (take 10 (iterate #(.-parentNode %) (.-target e)))))
             :style {:border [1 :solid (::c/border theme)]
                     :background bg}}]]))

(defn graph? [x]
  (or (string? x)
      (and (map? x)
           (:nodes x) (:edges x))))

(def viewer
  {:predicate graph?
   :component inspect-dot
   :name      ::graph})

:portal.api/ignore