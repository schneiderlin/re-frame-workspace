(ns com.zihao.re-frame-workspace.interface.view
  (:require [com.zihao.re-frame-workspace.interface.geometry :as geo]
            [com.zihao.re-frame-workspace.interface :as model]
            [re-frame.core :as rf]
            [reagent.core :as r]))

(rf/reg-fx ::shake-panel
 (fn [_ [region panel-id]]
   (when-not (.-matches (js/window.matchMedia "(prefers-reduced-motion: reduce)"))
     (when-let [workspace (.querySelector js/document (str region " [data-workspace]"))]
       (doseq [^js node (array-seq (.-children workspace))
               :when (= (pr-str panel-id) (.getAttribute node "data-pane-id"))]
         (doseq [^js animation (array-seq (.getAnimations node))
                 :when (= "workspace-split-rejected" (.-id animation))]
           (.cancel animation))
         (.animate node #js {:translate #js ["0px" "-7px" "6px" "-4px" "2px" "0px"]}
                   #js {:id "workspace-split-rejected" :duration 280 :easing "ease-out"}))))))

(defn- box [[x y w h]]
  {:position "absolute" :left x :top y :width w :height h})

(defn- tab-boxes [hide-bar? {:keys [panel rect]}]
  (let [[x y w h] rect
        bar (if (hide-bar? panel w) 0 (min h geo/bar-height))]
    (map (fn [id] [id {:selected? (= id (:selected panel))
                        :panel-id (:id panel)
                        :titleless? (zero? bar)
                        :rect [x (+ y bar) w (- h bar)]}]) (:tabs panel))))

(defn- start? [e]
  (and (= 0 (.-button e)) (not (or (.-altKey e) (.-shiftKey e) (.-ctrlKey e) (.-metaKey e)))))

(defn- pointer [node e]
  (let [rect (.getBoundingClientRect node)]
    [(- (.-clientX e) (.-left rect)) (- (.-clientY e) (.-top rect))]))

(defn- wheel-step! [state* height e]
  (let [dy (.-deltaY e)
        now (.-timeStamp e)
        {:keys [last-at step-at delta] :or {last-at -1000 step-at -1000 delta 0}} @state*]
    ;; Ignore the burst immediately after a step, then accumulate small trackpad deltas.
    (when (and (not (zero? dy)) (>= (- now step-at) 160))
      (let [total (+ (if (and (< (- now last-at) 250) (pos? (* dy delta))) delta 0)
                     (* dy (case (.-deltaMode e) 1 16 2 height 1)))]
        (if (< -12 total 12)
          (do (reset! state* {:last-at now :step-at step-at :delta total}) nil)
          (do (reset! state* {:last-at now :step-at now :delta 0})
              (if (pos? total) :out :in)))))))

(defn- resize-delta [e {:keys [axis origin]}]
  (- (if (= axis :x) (.-clientX e) (.-clientY e)) origin))

(defn- tab-rows [node panels]
  (let [by-key (into {} (map (fn [{:keys [panel]}] [(pr-str (:id panel)) panel])) panels)]
    (into {}
          (keep (fn [bar]
                  (when-let [row (.querySelector bar "[role=tablist]")]
                    (let [{:keys [id tabs]} (get by-key (.getAttribute bar "data-panel"))]
                      [id {:bounds (.getBoundingClientRect row)
                           :centers (mapv (fn [id tab]
                                            (let [rect (.getBoundingClientRect tab)]
                                              [id (+ (.-left rect) (/ (.-width rect) 2))]))
                                          tabs (array-seq (.querySelectorAll row "[role=tab]")))}]))))
          (array-seq (.querySelectorAll node ":scope > [data-panel]")))))

(defn- sample [node e {:keys [start source hit-root hit-geometry hit-size rows phase]}]
  (let [[x y :as at] (pointer node e)
        px (.-clientX e)
        py (.-clientY e)
        {:keys [panel-id view-id]} source
        bounds (when view-id (get-in rows [panel-id :bounds]))
        phase (cond
                (= :lifted phase) :lifted
                (and (nil? phase) (< (apply js/Math.hypot (mapv - at start)) 6)) nil
                (and bounds (<= (.-left bounds) px (.-right bounds))
                     (<= (.-top bounds) py (.-bottom bounds))) :sorting
                :else :lifted)
        target (case phase
                 :sorting {:kind :tab :node-id panel-id}
                 :lifted (geo/drop-target hit-root hit-geometry hit-size x y)
                 nil)
        target (if (= :tab (:kind target))
                 (let [{:keys [bounds centers]} (get rows (:node-id target))]
                   (if (or (= :sorting phase)
                           (and bounds (<= (.-top bounds) py) (< py (.-bottom bounds))))
                     (assoc target :before-tab
                            (some (fn [[id center]]
                                    (when (and (not= id view-id) (< px center)) id)) centers))
                     target))
                 target)]
    {:at at :phase phase :candidate (when target (assoc source :op :move :target target))}))

(defn- same-preview? [state a b]
  (or (= a b) (= (model/transition state a) (model/transition state b))))

(defn- drag-card [{:keys [at start origin title source]} [workspace-w workspace-h]]
  (let [[x y] at
        [sx sy] start
        [ox oy w h] origin
        compact? (or (:view-id source)
                     (not (and (<= ox x (+ ox w)) (<= oy y (+ oy h)))))
        scale (if compact? (min 1 (/ 380 w) (/ 260 h)) 1)
        grab-x (* -100 (/ (- sx ox) w))]
    [:div {:data-lifted-tab (if compact? "compact" "full") :aria-hidden true
           :style (assoc (box [0 0 (* w scale) (* h scale)])
                         :transform (str "translate3d(clamp(0px, calc(" x "px + " grab-x "%), "
                                         "calc(" workspace-w "px - 100%)), "
                                         "clamp(0px, " (- y (- sy oy)) "px, calc(" workspace-h "px - 100%)), 0)"))}
     [:div title]]))

(defn- icon [path]
  [:svg {:width 14 :height 14 :view-box "0 0 16 16" :fill "none" :stroke "currentColor"
         :stroke-width 1.4 :stroke-linecap "round" :stroke-linejoin "round" :aria-hidden true}
   [:path {:d path}]])

(defn- default-tab [{:keys [attrs title indicator close-attrs]}]
  [:div.workspace-tab {:role "presentation"}
   [:button attrs indicator [:span.workspace-tab-title title]]
   (when close-attrs [:button close-attrs (icon "M5 5l6 6m0-6-6 6")])])

(defn- default-topbar [{:keys [tabs handle focus]}]
  [:<> tabs handle focus])

(defn workspace
  "The host owns live split sizes. Only pointer capture and docking previews stay local."
  [{:keys [state renderers on-command slots hide-bar? workspace-layout empty drop-type on-drop]}]
  (r/with-let [node* (atom nil)
               size* (r/atom [0 0])
               incoming* (r/atom nil)
               gesture* (r/atom nil)
               resize-frame* (volatile! nil)
               delta* (volatile! 0)
               timer* (atom nil)
               content-boxes* (atom {})
               command* (atom nil)
               wheel-handler* (atom nil)
               wheel-state* (atom {})
               wheel! (fn [e] (when-let [handler @wheel-handler*] (handler e)))
               observer (js/ResizeObserver.
                          (fn [entries]
                            (let [rect (.-contentRect (aget entries 0))]
                              (reset! size* [(.-width rect) (.-height rect)]))))
               observe! (fn [node]
                          (.disconnect observer)
                          (when-let [previous @node*]
                            (.removeEventListener previous "wheel" wheel! true))
                          (reset! node* node)
                          (when node
                            (.observe observer node)
                            (.addEventListener node "wheel" wheel! #js {:capture true :passive false})))
               finish! (fn []
                         (let [id (:pointer-id @gesture*)]
                           (when-let [frame @resize-frame*]
                             (js/cancelAnimationFrame frame)
                             (vreset! resize-frame* nil))
                           (js/clearTimeout @timer*)
                           (reset! gesture* nil)
                           (when (and id @node* (.hasPointerCapture @node* id))
                             (.releasePointerCapture @node* id))))
               cancel! (fn []
                         (when (:resize @gesture*)
                           (@command* {:op :resize-cancel}))
                         (finish!))
               escape! (fn [e]
                         (when (and @gesture* (= "Escape" (.-key e)))
                           (.preventDefault e)
                           (.stopPropagation e)
                           (cancel!)))
               blur! (fn [e] (when (= js/window (.-target e)) (cancel!)))
               cancel-pointer! (fn [e] (when (= (:pointer-id @gesture*) (.-pointerId e)) (cancel!)))
               move! (fn [e]
                       (let [drag @gesture*]
                         (when (= (:pointer-id drag) (.-pointerId e))
                           (if (:resize drag)
                             (do
                               (vreset! delta* (resize-delta e drag))
                               (when-not @resize-frame*
                                 (vreset! resize-frame*
                                          (js/requestAnimationFrame
                                           (fn [_]
                                             (vreset! resize-frame* nil)
                                             (@command* {:op :resize-move :delta @delta*}))))))
                             (let [{:keys [candidate phase] :as next} (sample @node* e drag)
                                   phase-changed? (not= phase (:phase drag))
                                   lifted-now? (and phase-changed? (= :lifted phase))]
                               (when (and (get-in drag [:source :view-id]) phase (nil? (:phase drag)))
                                 (.setPointerCapture @node* (:pointer-id drag)))
                               (swap! gesture* merge (if lifted-now? (assoc next :preview nil) next))
                               (when (or phase-changed? (not= candidate (:candidate drag)))
                                 (if (= :lifted phase)
                                   (let [state (:hit-state drag)]
                                     ;; A seam and its neighboring edge can produce the same layout.
                                     (when (or lifted-now? (not (same-preview? state candidate (:candidate drag))))
                                       (js/clearTimeout @timer*)
                                       (when-not (same-preview? state candidate (when-not lifted-now? (:preview drag)))
                                         (reset! timer* (js/setTimeout #(swap! gesture* assoc :preview candidate) 150)))))
                                   (swap! gesture* assoc :preview candidate))))))))
               release! (fn [e]
                          (let [drag @gesture*]
                            (when (= (:pointer-id drag) (.-pointerId e))
                              (if (:resize drag)
                                (do
                                  (@command* {:op :resize-end :delta (resize-delta e drag)})
                                  (finish!))
                                (let [{:keys [candidate phase]} (sample @node* e drag)
                                      view-id (get-in drag [:source :view-id])]
                                  (finish!)
                                  (cond
                                    candidate (@command* candidate)
                                    (and view-id (nil? phase)) (@command* {:op :select :view-id view-id})))))))
               ;; Capture normally keeps gestures on the surface, but Chrome can
               ;; deliver uncaptured events to the Playbook chrome instead.
               listeners {"blur" blur! "keydown" escape! "pointermove" move!
                          "pointerup" release! "pointercancel" cancel-pointer!}
               _listen (doseq [[event handler] listeners] (.addEventListener js/window event handler true))]
    (let [[w h] @size*
          root (model/visible-root state)
          current (geo/geometry root w h)
          incoming-target (fn [e]
                            (when (and on-drop (some #{drop-type} (array-seq (.. e -dataTransfer -types))))
                              (.preventDefault e)
                              (let [[x y] (pointer @node* e)]
                                (or (geo/drop-target root current [w h] x y)
                                    (when-not root {:kind :tab})))))
          {:keys [preview phase carried-view] :as gesture} @gesture*
          lifted? (= :lifted phase)
          preview-state (when preview (model/transition state preview))
          changed? (and preview-state (not= state preview-state))
          projected (when changed?
                      (geo/geometry (model/visible-root preview-state) w h))
          target (:target preview)
          tab-drop? (= :tab (:kind target))
          dock-slot (when (and lifted? (not tab-drop?))
                      (some #(when (some #{carried-view} (get-in % [:panel :tabs])) %) (:panels projected)))
          tab-slot (when (and lifted? tab-drop? projected)
                     (some #(when (= (:node-id target) (get-in % [:panel :id])) %) (:panels current)))
          ;; Reserve the incoming panel's rectangle without moving its mounted view into it.
          shown (cond
                  dock-slot (update projected :panels #(filterv (partial not= dock-slot) %))
                  lifted? current
                  :else (or projected current))
          hide-bar? (or hide-bar? (constantly false))
          visible (into {} (mapcat (partial tab-boxes hide-bar?) (:panels (if dock-slot shown current))))
          tab-render (or (:tab slots) default-tab)
          topbar-render (or (:topbar slots) default-topbar)
          begin! (fn [e data]
                   (when (and (not @gesture*) (start? e))
                     (let [id (.-pointerId e)
                           at (pointer @node* e)
                           data (if-let [{:keys [seam axis span]} (:resize data)]
                                  (do
                                    (on-command {:op :resize-start :seam seam :span span})
                                    {:resize true :axis axis :origin (if (= axis :x) (.-clientX e) (.-clientY e))})
                                  ;; Preview can move the tab chrome. Measure before it changes.
                                  (assoc data :rows (tab-rows @node* (:panels current))))]
                       (when (:resize data) (.preventDefault e))
                       ;; Leave ordinary tab clicks targeted at the tab, including dblclick.
                       (when-not (get-in data [:source :view-id]) (.setPointerCapture @node* id))
                       (reset! gesture* (assoc data :pointer-id id :start at :at at
                                               :hit-state state :hit-root root :hit-geometry current :hit-size [w h])))))
          tabs-style {:display "flex" :flex "1" :min-width 0 :gap 4 :padding "3px 4px"}
          tab-action-style {:flex-basis "min(33px, 18%)"}]
      (reset! command* on-command)
      (reset! wheel-handler*
              (fn [e]
                (when (and (.-metaKey e) (.-altKey e)
                           (not (or (.-ctrlKey e) (.-shiftKey e))))
                  (.preventDefault e)
                  (.stopPropagation e)
                  (when (and (not @gesture*) (pos? w) (pos? h))
                    (case (wheel-step! wheel-state* h e)
                      :out (when (:focused-node-id state) (on-command {:op :step-out}))
                      :in (when-let [id (geo/step-in-target root current (pointer @node* e))]
                            (on-command {:op :focus :node-id id}))
                      nil)))))
      (when (and (pos? w) (pos? h))
        (swap! content-boxes* into (keep (fn [[id {:keys [rect selected?]}]]
                                          (when selected? [id rect])) visible)))
      [:div {:ref observe! :data-workspace "true"
             :on-drag-over #(reset! incoming* (incoming-target %))
             :on-drag-leave #(when-not (.contains (.-currentTarget %) (.-relatedTarget %)) (reset! incoming* nil))
             :on-drop (fn [e]
                        (reset! incoming* nil)
                        (when-let [target (incoming-target e)]
                          (on-drop (.getData (.-dataTransfer e) drop-type) target)))
             :data-focus (some-> (:focused-node-id state) pr-str)
             :data-dragging (when lifted? "true")
             :data-resizing (when (or (:resize gesture) (:resize state)) "true")
             :tab-index -1
             :on-key-down (fn [e]
                            (when (and (= "Escape" (.-key e))
                                       (:focused-node-id state)
                                       (not (or (.-defaultPrevented e) (.-repeat e))))
                              (.preventDefault e)
                              (.stopPropagation e)
                              (on-command {:op :step-out})))
             :style {:position "relative" :overflow "hidden" :height "100%"}
             :on-lost-pointer-capture cancel-pointer!}
       (when-not root empty)
       ;; Chrome can be rebuilt from either tree; React content never changes parent.
       (into [:<>]
             (for [[id {:keys [type] :as record}] (get-in state [:layout :views])
                   :let [{:keys [rect selected? titleless? panel-id]} (get visible id)
                         breakpoints (get-in workspace-layout [type :breakpoints] (:breakpoints record))
                         display-mode (geo/display-mode (nth (or rect (get @content-boxes* id) [0 0 w h]) 2) breakpoints)
                         renderer (get renderers type)]]
               ^{:key (pr-str id)}
               [:div {:data-content (name id) :aria-hidden (not selected?)
                      :inert (not selected?)
                      :data-view-type (name type)
                      :data-highlighted (when (:highlighted? record) "true")
                      :data-display-mode (name display-mode)
                      :data-pane-id (when selected? (pr-str panel-id))
                      :on-pointer-down-capture #(on-command {:op :activate :node-id panel-id})
                      :on-focus-capture #(on-command {:op :activate :node-id panel-id})
                      :data-titleless (when titleless? "true")
                      :style (merge (box (or (when selected? rect) (get @content-boxes* id) [0 0 w h]))
                                    {:overflow "hidden" :opacity (if selected? 1 0)})}
                (renderer (assoc record :id id :display-mode display-mode :panel-id panel-id :visible? (boolean selected?)))]))
       (for [{:keys [panel rect]} (:panels shown)
             :let [{:keys [id tabs selected]} panel
                   selected-title (get-in state [:layout :views selected :title])
                   [x y w h] rect]]
         ^{:key (pr-str id)}
         [:<>
          (when-not (hide-bar? panel w)
           [:div {:data-panel (pr-str id) :data-pane-id (pr-str id)
                 :data-active-panel (when (= id (:active-panel-id state)) "true")
                 :on-focus-capture #(on-command {:op :activate :node-id id})
                 :style (merge (box [x y w (min h geo/bar-height)])
                               {:display "flex" :overflow "hidden"})}
           [topbar-render
            {:tabs
             (into [:div {:role "tablist" :aria-label selected-title :style tabs-style}]
                   (for [view-id tabs
                         :let [label (get-in state [:layout :views view-id :title])
                               preview? (get-in state [:layout :views view-id :preview?])]]
                     ^{:key (pr-str view-id)}
                     [tab-render
                      {:title label
                       :indicator (get-in state [:layout :views view-id :tab-indicator])
                       :close-attrs (when (get-in state [:layout :views view-id :closable?])
                                      {:type "button" :class "workspace-action" :aria-label (str "Close " label)
                                       :on-click #(on-command {:op :close-tab :view-id view-id :workspace-width (first @size*)})})
                       :attrs {:type "button" :role "tab" :title label :aria-selected (= view-id selected)
                               :data-view-tab (name view-id)
                               :data-preview (when preview? "true")
                               :style (when preview? {:font-style "italic"})
                               :data-tab-type (some-> (get-in state [:layout :views view-id :type]) name)
                               :data-highlighted (when (get-in state [:layout :views view-id :highlighted?]) "true")
                               :on-pointer-down #(begin! % {:source {:panel-id id :view-id view-id}
                                                            :origin rect
                                                            :title label :carried-view view-id})
                               :on-double-click (fn [_]
                                                  (if preview?
                                                    (on-command {:op :keep-open :view-id view-id})
                                                    (when-not (= id (:id root))
                                                      ;; The title can remount as the tree is reframed.
                                                      (.focus @node* #js {:preventScroll true})
                                                      (on-command {:op :focus :node-id id}))))
                               :on-click #(when (zero? (.-detail %)) (on-command {:op :select :view-id view-id}))}}]))
             :handle [:button.workspace-action {:type "button" :data-panel-handle (pr-str id) :aria-label "Drag panel"
                               :style tab-action-style
                               :on-pointer-down #(begin! % {:source {:panel-id id} :origin rect
                                                            :title selected-title :carried-view selected})}
                      (icon "M5 4h.01M11 4h.01M5 8h.01M11 8h.01M5 12h.01M11 12h.01")]
             :focus [:button.workspace-action {:type "button" :aria-label (str "Focus " selected-title)
                              :data-focus-panel (pr-str id) :style tab-action-style
                              :on-click #(on-command {:op :focus :node-id id})}
                     (icon "M9 3h4v4m0-4L9 7M7 13H3V9m0 4 4-4")]}]])])
       (when-let [[x y w h :as rect] (:rect (or dock-slot tab-slot))]
         [:div {:data-drop-slot (if dock-slot "dock" "tab")
                :style (box (if dock-slot rect [x y w (min h geo/bar-height)]))}
          (if dock-slot "Dock here" "Add as tab")])
       (for [{:keys [seam axis rect] :as divider} (:seams shown)]
         ^{:key (pr-str seam)}
         [:div {:role "separator" :aria-orientation (if (= axis :x) "vertical" "horizontal")
                :data-divider (pr-str (:node-id seam))
                :style (merge (box rect) {:cursor (if (= axis :x) "col-resize" "row-resize")
                                          :touch-action "none"})
                :on-pointer-down #(begin! % {:resize divider})}])
       (when-let [target @incoming*]
         (let [preview (model/transition state {:op :open-tab :view-id ::incoming :target target})
               rect (some #(when (= ::incoming (get-in % [:panel :selected])) (:rect %))
                          (:panels (geo/geometry (model/visible-root preview) w h)))]
           (when rect [:div.workspace-drop-preview {:style (box rect)}])))
       (when lifted? (drag-card gesture [w h]))])
    (finally
      (cancel!)
      (observe! nil)
      (doseq [[event handler] listeners] (.removeEventListener js/window event handler true)))))
