(ns com.zihao.re-frame-workspace.interface-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [com.zihao.re-frame-workspace.interface.geometry :as geo]
            [com.zihao.re-frame-workspace.interface :as model]))

(defn- panel [id view-id]
  {:kind :panel :id id :tabs [view-id] :selected view-id})

(def ^:private layout
  {:root {:id :root :kind :split :axis :x :weights [2 7 3]
          :children [(panel :a :list)
                     {:id :group :kind :split :axis :y :weights [4 1]
                      :children [(panel :b :history) (panel :c :draft)]}
                     (panel :d :detail)]}})

(defn- root [state] (get-in state [:layout :root]))
(defn- node [state id] (peek (model/lineage (root state) id)))
(defn- move [from view-id target]
  {:op :move :panel-id from :view-id view-id :target target})

(defn- resize [state i span delta]
  (let [{:keys [id children]} (root state)]
    (-> state
        (model/transition {:op :resize-start :span span
                           :seam {:node-id id :left-id (:id (children i)) :right-id (:id (children (inc i)))}})
        (model/transition {:op :resize-end :delta delta}))))

(deftest temporary-tabs-replace-only-the-preview-of-the-destination-panel
  (let [preview (fn [s panel id]
                  (model/transition s {:op :open-tab :node-id panel :view-id id :preview? true
                                       :record {:title (name id)}}))
        state (-> (model/initial-state layout [])
                  (preview :a :one) (preview :b :two) (preview :a :three)
                  (model/transition {:op :keep-open :view-id :three})
                  (preview :a :four))]
    (is (= [:list :three :four] (:tabs (node state :a))))
    (is (= [:history :two] (:tabs (node state :b))))
    (is (not (contains? (get-in state [:layout :views]) :one)))
    (is (= :three (:selected (node (preview state :b :three) :a))))
    (is (not (get-in (model/transition state (move :a :four {:kind :tab :node-id :b}))
                     [:layout :views :four :preview?])))))

(deftest resize-weights-follow-the-same-split
  (let [state (resize (model/initial-state layout []) 1 1000 -300)
        selected (model/transition state {:op :select :view-id :detail})
        hidden (model/transition state {:op :hide-view :view-id :detail})
        restored (model/transition hidden {:op :show-view :view-id :detail})]
    (is (= [2 4 6] (:weights (root state))))
    (is (= [2 4 6] (:weights (root selected))))
    (is (= [2 4] (:weights (root hidden))))
    (is (= [2 4 6] (:weights (root restored))))))

(deftest only-willing-columns-share-released-width
  (let [initial (model/initial-state
                 {:root {:kind :split :id :row :axis :x :weights [600 440 360]
                         :children [(panel :a :chat) (panel :b :music) (panel :c :detail)]}
                  :views {:music {:closable? true} :detail {:grow? false}}} [])
        widths (fn [s] (mapv #(get-in % [:rect 2]) (:panels (geo/geometry (root s) 1416 800))))
        close {:op :close-tab :view-id :music :workspace-width 1416}
        hidden (model/transition initial (assoc close :op :hide-view))]
    (is (= [1048 360] (widths hidden)))
    (is (= [600 440 360] (widths (model/transition hidden {:op :show-view :view-id :music}))))
    (is (= [1008 400] (widths (model/transition (resize initial 1 800 -40) close))))
    (is (= [880 528] (widths (model/transition (assoc-in initial [:layout :views :chat :grow?] false) close))))
    (testing "closing a grouped outer column expands only the willing inner column"
      (let [[a b c] (:children (root initial))
            grouped (assoc-in initial [:layout :root]
                              {:kind :split :axis :x :id :outer :grouped? true :weights [968 440]
                               :children [(assoc (root initial) :children [a c] :weights [600 360]) b]})]
        (is (= [1048 360] (widths (model/transition grouped close))))))))

(deftest live-divider-has-no-release-handoff
  (let [initial (model/initial-state layout [])
        start {:op :resize-start :span 1000 :seam {:node-id :root :left-id :group :right-id :d}}
        drag (-> initial (model/transition start)
                 (model/transition {:op :resize-move :delta 100})
                 (model/transition {:op :resize-move :delta -200}))
        released (model/transition drag {:op :resize-end :delta -200})
        hidden (model/transition drag {:op :hide-view :view-id :detail})]
    (is (= [2 5 5] (:weights (root drag))))
    (is (= (:layout drag) (:layout released)))
    (is (= released (model/transition released {:op :resize-cancel})))
    (is (= initial (model/transition drag {:op :resize-cancel})))
    (is (= hidden (model/transition hidden {:op :resize-end :delta 80})))
    (testing "a second press before repaint uses the new weights, even without a move frame"
      (let [again (-> released (model/transition start)
                      (model/transition {:op :resize-end :delta 100}))]
        (is (= [2 6 4] (:weights (root again))))))
    (testing "a nested vertical split clamps only the adjacent panes"
      (let [nested (-> released
                       (model/transition {:op :resize-start :span 500
                                          :seam {:node-id :group :left-id :b :right-id :c}})
                       (model/transition {:op :resize-end :delta 900}))]
        (is (= [2 5 5] (:weights (root nested))))
        (is (= [113/25 12/25] (:weights (node nested :group))))))))

(deftest dock-multisplit
  (let [state (model/initial-state layout [])
        seam {:kind :seam :node-id :root :left-id :a :right-id :group}
        docked (model/transition state (move :d :detail seam))
        edged (model/transition state (move :d :detail {:kind :edge :node-id :a :edge :right}))]
    (is (= [:a :d :group] (mapv :id (:children (root docked)))))
    (is (= [1 1 1] (:weights (root docked))))
    (is (= (root docked) (root edged)))
    (is (= docked (model/transition docked (move :b :history seam))))))

(deftest details-restore-by-view-id
  (let [state (model/initial-state layout [:detail])
        toggle {:op :toggle-view :view-id :detail}
        shown (model/transition state toggle)
        merged (model/transition shown (move :d :detail {:kind :tab :node-id :b :before-tab :history}))
        hidden (model/transition merged toggle)
        restored (model/transition hidden toggle)]
    (is (model/hidden? state :detail))
    (is (= (:root layout) (root shown)))
    (is (nil? (node merged :d)))
    (is (= [:history] (:tabs (node hidden :b))))
    (is (= [:detail :history] (:tabs (node restored :b))))
    (testing "the old group can vanish between hide and restore"
      (let [next (-> hidden
                     (model/transition (move :b :history {:kind :tab :node-id :a}))
                     (model/transition toggle))]
        (is (= [:list :detail :history] (:tabs (node next :a))))))))

(deftest focus-is-hierarchical-without-mutating-layout
  (let [state (model/initial-state layout [:detail])
        conversation (model/transition state {:op :focus :node-id :group})
        history (model/transition conversation {:op :focus :node-id :b})
        step-out {:op :step-out}]
    (is (= (:layout state) (:layout history)))
    (is (= conversation (model/transition history step-out)))
    (is (= state (model/transition conversation step-out)))
    (let [removed (model/transition history (move :b :history {:kind :tab :node-id :a}))]
      (is (nil? (:focused-node-id removed))))))

(deftest step-in-target-uses-the-next-visible-level
  (let [root (:root layout)
        group (second (:children root))
        leaf (second (:children group))
        hit (fn [node point] (geo/step-in-target node (geo/geometry node 616 408) point))]
    (is (= :group (hit root [300 370]))) ; over :c, but enter its group first
    (is (= :c (hit group [300 370])))
    (is (= :d (hit root [540 370])))
    (is (nil? (hit root [104 370]))) ; split gutter
    (is (nil? (hit leaf [300 370])))))

(deftest hits-outer-band-before-seam-before-panel
  (let [root (:root layout)
        size [616 408]
        geometry (apply geo/geometry root size)
        hit (fn [x y] (geo/drop-target root geometry size x y))]
    (doseq [[edge x y] [[:left 16 200] [:right 600 200]
                        [:top 104 16] [:bottom 300 392]
                        [:top 12 10] [:left 10 12]]]
      (is (= {:kind :edge :node-id :root :edge edge} (hit x y))))
    (is (= 8 (get-in geometry [:seams 0 :rect 2])))
    (is (= {:kind :seam :node-id :root :left-id :a :right-id :group} (hit 104 200)))
    (is (= {:kind :edge :node-id :b :edge :left} (hit 113 155)))
    (is (= {:kind :edge :node-id :d :edge :right} (hit 599 200)))
    (is (= {:kind :tab :node-id :b} (hit 130 17) (hit 270 150)))
    (is (nil? (hit -1 150)))))

(deftest document-tab-opens-docks-and-closes
  (let [initial (model/initial-state
                 {:root (panel :chat :conversation)
                  :views {:conversation {:type :conversation}}} [])
        doc "markdown:/project/report.md"
        open {:op :open-tab :with-view-id :conversation :view-id doc
              :record {:type :markdown :closable? true}}
        opened (model/transition initial open)
        docked (model/transition opened (move :chat doc {:kind :edge :node-id :chat :edge :right}))
        docs-panel (second (:children (root docked)))
        focused (model/transition docked {:op :focus :node-id :chat})
        reopened (model/transition focused open)
        closed (model/transition reopened {:op :close-tab :view-id doc})]
    (is (= [:conversation doc] (:tabs (root opened))))
    (is (= doc (:selected (root opened))))
    (is (= [[:conversation] [doc]] (mapv :tabs (:children (root docked)))))
    (is (= doc (:selected docs-panel)))
    (is (= docked reopened))
    (is (= initial (model/transition initial {:op :close-tab :view-id :conversation})))
    (is (= (root initial) (root closed)))
    (is (= #{:conversation} (set (keys (get-in closed [:layout :views])))))))

(deftest split-active-moves-only-the-active-panels-selected-tab
  (let [state (-> (model/initial-state layout [])
                  (model/transition {:op :open-tab :node-id :b :view-id :notes :record {}})
                  (model/transition {:op :focus :node-id :b}))
        {:keys [shake-panel-id] split :state} (model/command-result state {:op :split-active :edge :right})
        notes (model/active-panel split)
        parent (peek (pop (model/lineage (root split) (:id notes))))]
    (is (nil? shake-panel-id))
    (is (= :x (:axis parent)))
    (is (= [[:history] [:notes]] (mapv :tabs (:children parent))))
    (is (= :notes (:selected notes)))
    (is (= split (model/transition split {:op :split-active :edge :bottom})))
    (let [other (-> state
                    (model/transition {:op :focus :node-id nil})
                    (model/transition {:op :activate :node-id :c}))]
      (doseq [edge [:right :bottom]]
        (is (= {:state other :shake-panel-id :c}
               (model/command-result other {:op :split-active :edge edge})))))))

(deftest opening-a-view-on-the-right-creates-one-closable-pane
  (let [initial (model/initial-state layout [])
        focused (model/transition initial {:op :focus :node-id :b})
        command {:op :open-tab :edge :right :view-id :changes :record {:closable? true}}
        opened (model/transition focused command)
        last-pane (peek (:children (root opened)))
        closed (model/transition opened {:op :close-tab :view-id :changes})]
    (is (= [:changes] (:tabs last-pane)))
    (is (nil? (:focused-node-id opened)))
    (is (= (root opened) (root (model/transition opened command))))
    (is (= (mapv :id (:children (root initial))) (mapv :id (:children (root closed)))))))

(defn- rectangles [state w h]
  (into {} (map (fn [{:keys [panel rect]}] [(:id panel) rect]))
        (:panels (geo/geometry (root state) w h))))

(defspec sized-split-keeps-the-target-local 200
  (prop/for-all [outer (gen/elements [:x :y])
                 inner (gen/elements [:x :y])
                 edge (gen/elements [:left :right :top :bottom])
                 root? gen/boolean
                 a (gen/choose 1 7)
                 b (gen/choose 9 17)
                 width (gen/choose 700 2200)
                 height (gen/choose 600 1700)]
    (let [split (fn [id axis weights children]
                  {:kind :split :id id :axis axis :weights weights :children children})
          initial (model/initial-state
                   {:root (split :outer outer [b a]
                                 [(split :inner inner [a b] [(panel :a :a) (panel :b :b)])
                                  (panel :c :c)])} [])
          target (if root? :outer :a)
          before (rectangles initial width height)
          [x y w h] (if root? [0 0 width height] (before :a))
          horizontal? (#{:left :right} edge)
          axis-size (if horizontal? w h)
          fraction 1/3
          expected (* (- axis-size geo/gap) fraction)
          next (model/transition initial {:op :open-tab :view-id :new :record {:type :preview}
                                          :target {:kind :edge :node-id target :edge edge :fraction fraction}})
          new-id (:id (model/panel-of (root next) :new))
          after (rectangles next width height)
          actual (after new-id)
          expected-rect (case edge
                          :left [x y expected h]
                          :right [(+ x (- w expected)) y expected h]
                          :top [x y w expected]
                          :bottom [x (+ y (- h expected)) w expected])
          close? (fn [x y] (< (abs (- (double x) (double y))) 1e-8))
          span (fn [rect axis] (nth rect (if (= :x axis) 2 3)))]
      (and (= (set (keys after)) (conj (set (keys before)) new-id))
           actual (every? true? (map close? actual expected-rect))
           (if root?
             (close? (/ (span (after :a) inner) (span (after :b) inner)) (/ a b))
             (= (select-keys before [:b :c]) (select-keys after [:b :c])))))))

(defspec opening-fraction-honors-all-three-size-regimes 150
  (prop/for-all [minimum (gen/choose 50 90)
                 step (gen/choose 1 20)
                 denominator (gen/choose 2 7)]
    (let [maximum (+ minimum (* 3 step))
          cfg {:ratio (/ 1 denominator) :min-px minimum :max-px maximum}
          size (fn [unclamped]
                 (let [available (* denominator unclamped)]
                   (* available (geo/opening-fraction (+ geo/gap available) cfg))))]
      (and (= minimum (size (- minimum step)))
           (= (+ minimum step) (size (+ minimum step)))
           (= maximum (size (+ maximum step)))
           (nil? (geo/opening-fraction (+ geo/gap minimum) cfg))))))

(defspec display-mode-is-ordered-by-actual-width 100
  (prop/for-all [icon (gen/choose 1 200)
                 distance (gen/choose 1 300)
                 widths (gen/vector (gen/choose 0 800) 2 12)]
    (let [small (+ icon distance)
          modes (map #(geo/display-mode % {:icon-below icon :small-below small})
                     (sort (into widths [(dec icon) icon (dec small) small])))]
      (and (apply <= (map {:icon 0 :small 1 :default 2} modes))
           (= #{:icon :small :default} (set modes))))))

(deftest display-breakpoint-boundaries
  (let [breakpoints {:icon-below 40 :small-below 120}]
    (is (= [:icon :small :small :default]
           (mapv #(geo/display-mode % breakpoints) [39 40 119 120])))
    (is (= :default (geo/display-mode 39 nil)))))
