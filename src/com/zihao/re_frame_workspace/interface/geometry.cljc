(ns com.zihao.re-frame-workspace.interface.geometry
  (:require [com.zihao.re-frame-workspace.interface :as model]))

(def gap 8)
(def bar-height 30)
(def ^:private outer-dock-band 16)

(defn- gutter [span n] (min gap (/ span n)))

(defn opening-fraction [span {:keys [ratio min-px max-px min-remaining-px]}]
  (let [available (- span (gutter span 2))
        size (max (or min-px 0) (min (or max-px available) (* available ratio)))]
    (when (and (< 0 size available) (>= (- available size) (or min-remaining-px 0)))
      (/ size available))))

(defn display-mode [width {:keys [small-below icon-below]}]
  (cond
    (and icon-below (< width icon-below)) :icon
    (and small-below (< width small-below)) :small
    :else :default))

(defn geometry
  "Project a subtree into flat panel and seam rectangles, in workspace pixels."
  [root width height]
  (letfn [(place [node [x y w h :as rect]]
            (case (:kind node)
              :panel [{:panel node :rect rect}]
              :split
              (let [{:keys [id axis weights children]} node
                    horizontal? (= axis :x)
                    length (if horizontal? w h)
                    n (count children)
                    gutter (gutter length n)
                    available (- length (* gutter (dec n)))
                    total (reduce + weights)
                    spans (mapv #(* available (/ % total)) weights)
                    offsets (reductions + 0 (map #(+ % gutter) spans))
                    at (if horizontal?
                         (fn [start size] [(+ x start) y size h])
                         (fn [start size] [x (+ y start) w size]))]
                (into (mapcat place children (map at offsets spans))
                      (map-indexed
                       (fn [i [left right]]
                         (let [left-span (nth spans i)]
                           {:seam {:node-id id :left-id (:id left) :right-id (:id right)}
                            :axis axis :span (+ left-span (nth spans (inc i)))
                            :rect (at (+ (nth offsets i) left-span) gutter)}))
                       (partition 2 1 children))))
              []))]
    (let [items (place root [0 0 width height])]
      {:panels (filterv :panel items) :seams (filterv :seam items)})))

(defn- inside? [[x y w h] px py]
  (and (<= x px (+ x w)) (<= y py (+ y h))))

(defn step-in-target
  "Return the immediate child of the visible root towards the panel at the pointer."
  [root {:keys [panels]} [x y]]
  (when (= :split (:kind root))
    (when-let [panel-id (some #(when (inside? (:rect %) x y) (get-in % [:panel :id])) panels)]
      (:id (second (model/lineage root panel-id))))))

(defn- nearest-edge [dx dy w h]
  (first (apply min-key second [[:left dx] [:right (- w dx)] [:top dy] [:bottom (- h dy)]])))

(defn- panel-target [{:keys [panel rect]} px py]
  (let [[x y w h] rect
        dx (- px x)
        dy (- py y)
        tab-target {:kind :tab :node-id (:id panel)}
        edge (cond-> []
               (<= dx (* w 0.28)) (conj [:left dx])
               (<= (- w dx) (* w 0.28)) (conj [:right (- w dx)])
               (<= dy (* h 0.28)) (conj [:top dy])
               (<= (- h dy) (* h 0.28)) (conj [:bottom (- h dy)]))]
    (cond
      (< dy bar-height) tab-target
      (seq edge) {:kind :edge :node-id (:id panel) :edge (first (apply min-key second edge))}
      :else tab-target)))

(defn drop-target [root {:keys [panels seams]} [w h] x y]
  (when (and root (inside? [0 0 w h] x y))
    (or (when (<= (min x y (- w x) (- h y)) outer-dock-band)
          {:kind :edge :node-id (:id root) :edge (nearest-edge x y w h)})
        (when-let [hit (first (filter #(inside? (:rect %) x y) seams))]
          (assoc (:seam hit) :kind :seam))
        (some #(when (inside? (:rect %) x y) (panel-target % x y)) panels))))
