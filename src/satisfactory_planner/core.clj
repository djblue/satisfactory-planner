(ns satisfactory-planner.core
  (:require
   [clojure.data.json :as json]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [hiccup2.core :as h]
   [portal.runtime.jvm.server :as server]
   [portal.viewer :as v]))

(defn parse-json [path] (json/read (io/reader path)))

(defn fetch-json []
  (parse-json "https://static.satisfactory-calculator.com/data/json/gameData/en-Stable.json"))

(defn ->part-id [className]
  (some->> className (re-find #"(Build_|Desc_|BP_ItemDescriptor|Recipe_)([^.]+)_C$") last keyword))

(defn- ->local-img [src]
  (str "http://localhost:4444/image/satisfactory?" (last (re-find #"\.com(.*)\?" src))))

(def source? #{:MinerMk1 :WaterPump :OilPump :FrackingExtractor})

(defn ->preview
  ([in] (->preview in 0.35))
  ([{image "image"} scale]
   (when image
     (v/hiccup
      [:div {:style {:width (* scale 256)}}
       [:img {:width (* scale 256) :height (* scale 256) :src (->local-img image)}]]))))

(defn find-item [docs className]
  (some
   (fn [[_ data]]
     (when (= (name className) (data "className"))
       data))
   (docs "itemsData")))

(defn find-building [docs className]
  (some
   (fn [[_ data]]
     (when (or (= (name className) (data "className"))
               (str/includes? (data "className") (name className)))
       data))
   (docs "buildingsData")))

(defn find-tool [docs className]
  (some
   (fn [[_ data]]
     (when (or (= (name className) (data "className"))
               (str/includes? (data "className") (name className)))
       data))
   (docs "toolsData")))

(declare find-by-output)
(declare all-recipes)
(declare recipes-by-output-id)

(defn parse-ingredients [docs ingredients build-time machine-id]
  (v/table
   (for [[item-id amount] ingredients
         :let [id (->part-id item-id)
               item (or (find-item docs item-id)
                        (when id (find-building docs id))
                        (find-tool docs item-id))]]
     (with-meta
       (cond-> {:part (->preview item 0.25)
                :part-id id}
         machine-id
         (assoc :parts-per-minute (* amount (/ 60.0 build-time)))
         (= :WaterPump machine-id)
         (assoc :parts-per-minute 120000)
         (= :MinerMk1 machine-id)
         (assoc :parts-per-minute 240))
       {'clojure.core.protocols/nav (fn [_ _ _]
                                      (find-by-output recipes-by-output-id id))}))))

(defn ->recipe [docs id {name "name"
                        ;;  className "className"
                         ingredients "ingredients"
                         mProducedIn "mProducedIn"
                         build-time "mManufactoringDuration"
                         produce "produce"
                         :as info}]
  (let [machine-id (->part-id (first mProducedIn))
        input (parse-ingredients docs ingredients build-time machine-id)
        output (parse-ingredients docs produce build-time machine-id)]
    (with-meta
      (cond-> {:id (->part-id id) :name name}
        machine-id
        (assoc :machine-id machine-id
               :machine (->preview (find-building docs (first mProducedIn)) 0.5))

        (seq input)
        (assoc :input input)

        (seq output)
        (assoc :output output))
      info)))

(defn compute-all-recipe [docs]
  (v/table
   (sort-by
    (fn [info]
      [(count (:output info))
       (:name info)])
    (map
     (fn [[id recipe]]
       (->recipe docs id recipe))
     (docs "recipesData")))
   {:columns [:id :name :machine-id :machine :input :output]}))

(def all-recipes (compute-all-recipe (parse-json (io/resource "game-data.json"))))

(defn group-recipes-by-id [recipes]
  (with-meta
    (reduce
     (fn [out {:keys [output] :as recipe}]
       (reduce
        (fn  [out {:keys [part-id]}]
          (cond-> out
            part-id
            (update part-id (fnil conj []) recipe)))
        out
        output))
     {}
     recipes)
    (meta recipes)))

(def recipes-by-output-id (group-recipes-by-id all-recipes))

(defn find-by-input [docs match]
  (v/table
   (filter
    (fn [recipe]
      (contains? (into #{} (map :part-id) (:input recipe)) match))
    docs)))

(defn find-by-output [recipes-by-id match]
  (with-meta (get recipes-by-id match) (meta recipes-by-id)))

(defn find-by-name [docs match]
  (v/table
   (filter
    (fn [recipe]
      (and (string? match)
           (str/includes? (:name recipe) match)))
    docs)))

(def somersloop-per-machine
  {:ConstructorMk1 1.0
   :ManufacturerMk1 4.0
   :AssemblerMk1 2.0
   :HadronCollider 4.0})

(defn trunc [v]
  (/ (Math/floor (* 100 v)) 100.0))

(defn resolve-factory-recipes
  ([output opts]
   (resolve-factory-recipes {} output opts))
  ([out output {:keys [preferred-recipe skip] :as opts}]
   (reduce
    (fn [out {:keys [part-id parts-per-minute]}]
      (if (contains? skip part-id)
        out
        (let [found-recipes (get recipes-by-output-id part-id)
              {:keys [id machine-id input output] :as selected-recipe}
              (or (some
                   (fn [{:keys [id] :as recipe}]
                     (when (contains? preferred-recipe id)
                       recipe))
                   found-recipes)
                  (first found-recipes))

              selected-output (some #(when (= part-id (:part-id %)) %) output)
              parts-per-minute (or parts-per-minute (:parts-per-minute selected-output))
              input-ratio (/ parts-per-minute (:parts-per-minute selected-output))

              somersloop (get-in opts [:somersloop id] 0)
              max-sloops (get somersloop-per-machine machine-id 0)
              sloop-ratio (if (zero? max-sloops)
                            1
                            (/ (+ max-sloops somersloop) max-sloops))

              input-ratio (/ input-ratio sloop-ratio)]
          (resolve-factory-recipes
           (update out {;;:recipe-id id
                          ;; :part-id part-id
                        :selected-output selected-output
                        ;; :parent-id parent-id
                        :sloop-per-machine somersloop
                        :recipe selected-recipe}
                   (fnil + 0)
                   parts-per-minute)
           (when-not (#{:MinerMk1 :WaterPump :OilPump :FrackingExtractor} machine-id)
             (keep
              (fn [{:keys [parts-per-minute] :as input}]
                (when-not (contains? skip (:part-id input))
                  {;:parent-id id
                   :part-id (:part-id input)
                   :parts-per-minute (* input-ratio parts-per-minute)}))
              input))
           opts))))
    out
    output)))

(defn next-divisible [x n] (if (zero? (mod x n)) x (* n (inc (quot x n)))))

(defn ->auto-machine-count [{:keys [machine-id]} current-machine-count]
  (next-divisible
   current-machine-count
   (case machine-id
     :ConstructorMk1 8
     :AssemblerMk1 2
     :ManufacturerMk1 1
     1)))

(defn resolve-factory-machines [factory-recipes opts]
  (reduce-kv
   (fn [out {:keys [recipe selected-output parent-id sloop-per-machine] :as info} parts-per-minute]
     (let [max-sloops (get somersloop-per-machine (:machine-id recipe) 0)
           sloop-ratio (if (zero? max-sloops)
                         1
                         (/ (+ max-sloops sloop-per-machine) max-sloops))

           overclock (get-in opts [:overclock (:id recipe)] 100)

           output-ratio (/ parts-per-minute (* sloop-ratio (:parts-per-minute selected-output)))
           input-ratio  (/ parts-per-minute (* #_sloop-ratio (:parts-per-minute selected-output)))

           machines (trunc (/ output-ratio (/ overclock 100)))


           [machines overclock]
           (if (or (not= overclock 100) (source? (:machine-id recipe)))
             [machines (trunc overclock)]
             (let [machines (->auto-machine-count recipe machines)]
               [machines
                (trunc (* 100 (/ parts-per-minute
                                 (* (:parts-per-minute selected-output) sloop-ratio machines))))]))]
       (assoc out (:id recipe)
              (cond-> recipe
                ;; parent-id
                ;; (assoc :parent-id parent-id)

                (not (zero? sloop-per-machine))
                (assoc :somersloop (* machines sloop-per-machine) #_#_:sloop-ratio sloop-ratio)

                :always
                (->
                 (assoc :overclock overclock :machines machines)
                 (update :input
                         (fn [input]
                           (with-meta
                             (map
                              (fn [item]
                                (update item :parts-per-minute (comp trunc *) output-ratio))
                              input)
                             (meta input))))
                 (update :output
                         (fn [output]
                           (with-meta
                             (map
                              (fn [item]
                                (update item :parts-per-minute (comp trunc *) input-ratio))
                              output)
                             (meta output)))))))))
   (v/table {} {:columns [#_:id :name :machine :machines :overclock :somersloop :input :output]})
   factory-recipes))

(defn- ->file [path]
  (let [f (io/file "resources" path)]
    (.mkdirs (.getParentFile f))
    f))

(defn- get-image [path]
  (let [path (subs path 1)]
    (or (io/resource path)
        (do (io/copy (io/input-stream (io/as-url (str "https://static.satisfactory-calculator.com/" path)))
                     (->file path))
            (io/resource path)))))

(defmethod server/route [:get "/image/satisfactory"] [request]
  {:headers {"content-type" "image/png"}
   :body (io/input-stream (get-image (:query-string request)))})

(def preferred-recipe
  #{:Alternate_PureCateriumIngot
    :Alternate_PureCopperIngot
    :Alternate_PureIronIngot
    :Alternate_Quickwire
    :Alternate_Silica
    :Alternate_PureQuartzCrystal
      ;; :Alternate_CoolingDevice
    :SpaceElevatorPart_3
    :CoolingSystem
    :Alternate_HeatSink_1
    :Alternate_AlcladCasing
    :Alternate_Rotor
    :Coal
    :Motor
    :CrudeWater
    :PureAluminumIngot
    :AluminumScrap
    :Alternate_SloppyAlumina
      ;; :Alternate_SteelPipe_Iron
    :Alternate_SteelPipe_Molded
    :Alternate_CircuitBoard_1
    :IronPlate
    :ElectromagneticControlRod
    :ModularFrame
      ;; :Alternate_Stator
    :Stator
    :Alternate_EncasedIndustrialBeam
    :SpaceElevatorPart_1
    :Alternate_ReinforcedIronPlate_2
    :MotorTurbo
    :Alternate_WetConcrete
    :RadioControlUnit
    :Alternate_ModularFrameHeavy
    :CrystalOscillator
    :Alternate_Computer_2
      ;; :Alternate_OCSupercomputer
    :ComputerSuper
    :Alternate_DarkMatter_Crystallization
    :FusedModularFrame
    :Alternate_FusedWire
    :Alternate_Cable_2
    :SpaceElevatorPart_2
    :Alternate_IngotSteel_1})

(comment
  (-> all-recipes)
  (first all-recipes)
  (-> recipes-by-output-id)
  (require 'portal.api)
  (add-tap #'portal.api/submit)
  (find-by-output all-recipes :Rotor)
  (find-by-name all-recipes "Water")

  (:ComputerSuper recipes-by-output-id)

  (:SpaceElevatorPart_7
   (resolve-factory-machines
    (resolve-factory-recipes
     [{:part-id :SpaceElevatorPart_6 :parts-per-minute 10}
      {:part-id :SpaceElevatorPart_7 :parts-per-minute 10}
      {:part-id :SpaceElevatorPart_8 :parts-per-minute 10}
      {:part-id :SpaceElevatorPart_9 :parts-per-minute 10}
    ;;  {:part-id :SpaceElevatorPart_10 :parts-per-minute 10}
    ;;  {:part-id :SpaceElevatorPart_11 :parts-per-minute 10}
      ]
     {:somersloop {:SpaceElevatorPart_6 2
                   :SpaceElevatorPart_7 2
                   :SpaceElevatorPart_8 4
                   :SpaceElevatorPart_9 4}
      :skip #{:Plastic :Rubber
              ;; :IronIngot :CopperIngot :GoldIngot :AluminumIngot
              ;; :Silica :QuartzCrystal
              ;; :NitrogenGas
              }
      :preferred-recipe preferred-recipe})
    {:overclock {:SpaceElevatorPart_6  250
                ;;  :SpaceElevatorPart_7 222.222
                 :SpaceElevatorPart_8 250
                 :ComputerSuper (* 100 2/3)
                 :SpaceElevatorPart_9 250}}))

  (spit (fetch-json) "resources/game-data.json")

  comment)

(defn ->input [{:keys [part parts-per-minute part-id]}]
  (let [img (last part)]
    (with-meta
      (list [:td {:title part-id :port part-id} parts-per-minute]
            [:td {:title part-id} img])
      {:img (second img)})))

(defn ->output [{:keys [part parts-per-minute part-id]}]
  (let [img (last part)]
    (with-meta
      (list [:td {:title part-id} img]
            [:td {:title part-id :port part-id} parts-per-minute])
      {:img (second img)})))

(defn ->node [{:keys [machine-id machine machines overclock somersloop input output name]}]
  (let [node-id (:part-id (first output))
        input (when-not (source? machine-id) (mapv ->input input))
        output (mapv ->output output)
        images (concat
                (map (comp :img meta) (concat input output))
                (when-let [x (second (last machine))]
                  [x]))]
    {:name node-id
     :images images
     :attributes
     {:label
      {:html
       (str (h/html
             [:table
              {:align :center
               :border "0"
               :style "rounded"}
              [:tr [:td {:title name :align :center :colspan "4"} [:b node-id]]]
              [:tr
               [:td {:title machine-id :align :center :colspan "4"}
                (last machine)]]
              [:tr
               [:td {:colspan 4} machines "X"
                (when (not= 100.0 overclock)
                  (str " at " overclock "%"))
                (when somersloop
                  (str " with " somersloop "S"))]]
              [:tr
               (get input 0)
               (get output 0)]
              (when (or (get input 1) (get output 1))
                [:tr
                 (get input 1)
                 (get output 1)])
              (when (or (get input 2) (get output 2))
                [:tr
                 (get input 2)
                 (get output 2)])
              (when (or (get input 3) (get output 3))
                [:tr
                 (get input 3)
                 (get output 3)])]))}
      :shape :none}}))

(defn ->edge [{:keys [input output]}]
  (let [node-id (:part-id (first output))]
    (for [{:keys [part-id]} input
          :when (not= node-id part-id)]
      {:head node-id
       :tail part-id
       :attributes
       {:tailport part-id
        :headport part-id}})))

(defn ->graph [nodes edges]
  (let [images (mapcat :images nodes)]
    (v/default
     {:graphAttributes {:rankdir "LR"}
      :nodes (map #(dissoc % :images) nodes)
      :edges edges
      :images (for [{:keys [src width height]} images]
                {:name src
                 :width (* 0.5 (or width 128))
                 :height (* 0.5 (or height 128))})}
     ::graph)))

(def factory
  (resolve-factory-machines
   (resolve-factory-recipes
    [;;  {:part-id :SpaceElevatorPart_6 :parts-per-minute 10}
    ;;  {:part-id :SpaceElevatorPart_7 :parts-per-minute 10}
     {:part-id :SpaceElevatorPart_8 :parts-per-minute 10}
     {:part-id :SpaceElevatorPart_9 :parts-per-minute 10}
     {:part-id :SpaceElevatorPart_10 :parts-per-minute 10}
     {:part-id :SpaceElevatorPart_11 :parts-per-minute 10}]
    {:somersloop {:SpaceElevatorPart_6 2
                  :SpaceElevatorPart_7 2
                  :SpaceElevatorPart_8 4
                  :SpaceElevatorPart_9 4
                  :SpaceElevatorPart_10 4
                  :SpaceElevatorPart_11 4}
     :skip #{:Plastic :Rubber
            ;;  :ModularFrameLightweight
            ;;  :IronIngot :CopperIngot :GoldIngot :AluminumIngot :SteelIngot
            ;;  :Silica :QuartzCrystal
            ;;  :Coal
            ;;  :Stone
            ;;  :Water
            ;;  :NitrogenGas
             }
     :preferred-recipe preferred-recipe})
   {:overclock {:SpaceElevatorPart_6  250
                ;; :SpaceElevatorPart_7 222.222
                :SpaceElevatorPart_10 250
                :SpaceElevatorPart_11 250
                :SpaceElevatorPart_8 250
                ;; :ComputerSuper (* 100 2/3)
                :CrudeWater 250
                :PureAluminumIngot 250
                :Alternate_WetConcrete 250
                :SpaceElevatorPart_9 250}}))

(defn viz [factory]
  (->graph
   (map
    ->node
    (vals factory))
   (mapcat
    ->edge
    (vals factory))))

(-> factory viz)