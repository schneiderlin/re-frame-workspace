(ns com.zihao.re-frame-workspace.interface)

(defn lineage
  "Nodes from root to id, inclusive."
  [root id]
  (when root
    (if (= id (:id root))
      [root]
      (when-let [path (some #(lineage % id) (:children root))]
        (into [root] path)))))

(defn panel-of [root view-id]
  (some #(when (some #{view-id} (:tabs %)) %)
        (tree-seq :children :children root)))

(defn- edit [node id f]
  (cond
    (= id (:id node)) (f node)
    (:children node) (update node :children #(mapv (fn [child] (edit child id f)) %))
    :else node))

(defn- insert-at [xs i items]
  (into (into (subvec xs 0 i) items) (subvec xs i)))

(defn- without [xs item]
  (filterv #(not= item %) xs))

(defn- proportion [weights]
  (let [total (reduce + weights)]
    (mapv #(/ % total) weights)))

(def gap 8)

(defn gutter [span n] (min gap (/ span n)))

(defn split-spans [length weights]
  (let [n (count weights)
        available (- length (* (gutter length n) (dec n)))]
    (mapv #(* available %) (proportion weights))))

(defn normalize
  "Prune empty branches and flatten ungrouped splits on the same axis."
  [node]
  (if (= :split (:kind node))
    (let [branches (mapcat (fn [weight child]
                             (when-let [child (normalize child)]
                               ;; A sized split owns its gutter and keeps the target region intact.
                               (if (and (= (:axis node) (:axis child))
                                        (not (:grouped? node)) (not (:grouped? child)))
                                 (map vector (:children child)
                                      (map #(* weight %) (proportion (:weights child))))
                                 [[child weight]])))
                           (:weights node) (:children node))]
      (case (count branches)
        0 nil
        1 (ffirst branches)
        (assoc node :children (mapv first branches) :weights (mapv second branches))))
    (when (seq (:tabs node)) node)))

(defn- remove-tabs [panel views]
  (let [tabs (filterv (complement (set views)) (:tabs panel))]
    (assoc panel :tabs tabs :selected (if (some #{(:selected panel)} tabs)
                                       (:selected panel)
                                       (first tabs)))))

(defn- index-of [xs x]
  (first (keep-indexed #(when (= x %2) %1) xs)))

(defn- edge-axis [edge]
  (if (#{:left :right} edge) :x :y))

(defn- trailing? [edge] (#{:right :bottom} edge))

(defn- add-child [split i panel weight]
  (let [children (insert-at (:children split) i [panel])]
    (assoc split :children children
           :weights (if weight
                      (insert-at (:weights split) i [weight])
                      (vec (repeat (count children) 1))))))

(defn- wrap [root target panel axis after? split-id weights]
  (edit root (:id target)
        (fn [node] {:kind :split :id split-id :axis axis :weights weights
                    :children (if after? [node panel] [panel node])})))

(defn- dock [root panel {:keys [kind node-id edge before-tab left-id right-id fraction]} split-id]
  (let [path (lineage root node-id)
        target (peek path)
        parent (peek (pop (or path [nil])))
        axis (edge-axis edge)]
    (if-not root
      panel
      (case kind
      :tab (when (= :panel (:kind target))
             (when-let [i (if before-tab (index-of (:tabs target) before-tab) (count (:tabs target)))]
               (edit root node-id #(-> %
                                       (update :tabs insert-at i (:tabs panel))
                                       (assoc :selected (:selected panel))))))
      :seam (let [ids (mapv :id (:children target))
                  i (index-of ids right-id)]
              (when (and i (pos? i) (= left-id (nth ids (dec i))))
                (edit root node-id #(add-child % i panel nil))))
      :edge (when (and target (#{:left :right :top :bottom} edge))
              (cond
                 (and fraction (< 0 fraction 1))
                 (let [remaining (- 1 fraction)
                       weights (if (trailing? edge) [remaining fraction] [fraction remaining])]
                   (-> (wrap root target panel axis (trailing? edge) split-id weights)
                       (edit split-id #(assoc % :grouped? true))))

                 fraction nil

                (= axis (:axis target))
                (edit root node-id #(add-child % (if (trailing? edge) (count (:children %)) 0) panel nil))

                (= axis (:axis parent))
                (let [i (index-of (mapv :id (:children parent)) node-id)]
                  (edit root (:id parent) #(add-child % (if (trailing? edge) (inc i) i) panel nil)))

                :else (wrap root target panel axis (trailing? edge) split-id [1 1])))
      nil))))

(defn- move-view [root {:keys [view-id panel-id target]} generation]
  (when-let [source (if view-id (panel-of root view-id) (peek (lineage root panel-id)))]
    (let [source-id (:id source)
          tabs (if view-id [view-id] (:tabs source))
          {:keys [kind node-id before-tab left-id right-id]} target
          same-panel? (= node-id source-id)
          whole? (= tabs (:tabs source))]
      (when (and (= source-id panel-id) (seq tabs))
        (cond
          (and same-panel? (= :tab kind) (not whole?) (not= view-id before-tab))
          (let [remaining (without (:tabs source) view-id)
                i (if before-tab (index-of remaining before-tab) (count remaining))]
            (when i
              (let [reordered (insert-at remaining i tabs)]
                (when (not= reordered (:tabs source))
                  (edit root source-id #(assoc % :tabs reordered :selected view-id))))))

          (and same-panel? (or whole? (= :tab kind))) nil
          (and whole? (= :seam kind) (or (= source-id left-id) (= source-id right-id))) nil

          :else
          ;; Keep the original tree until the target has been resolved. Pruning first
          ;; would erase a split whose seam is a valid target for its own child.
          (let [moving-id [::panel generation]
                moving {:kind :panel :id moving-id :tabs tabs
                        :selected (or view-id (:selected source))}]
            (when-let [placed (dock root moving target [::split generation])]
              (let [next (-> placed
                             (edit source-id #(remove-tabs % tabs))
                             normalize)]
                (if whole? (edit next moving-id #(assoc % :id source-id)) next)))))))))

(defn- redistribute-width [root views removed width]
  ;; Work before pruning: a surviving group can itself receive extra width
  ;; when its parent collapses. Vertical siblings share the same width.
  (letfn [(grow? [{:keys [axis children selected]}]
            (case axis
              :x (some grow? children)
              :y (every? grow? children)
              (not (false? (get-in views [selected :grow?])))))
          (place [{:keys [axis weights children] :as node} before after]
            (case axis
              :y (assoc node :children (mapv #(place % before after) children))
              :x (let [old (split-spans before weights)
                       kept (keep-indexed #(when (not= removed (:id %2)) %1) children)
                       willing (filter #(grow? (children %)) kept)
                       n (count kept)
                       available (- after (* (dec n) (gutter after n)))
                       extra (if (and (= before after) (= n (count weights))) 0
                                 (- available (reduce + (map old kept))))
                       recipients (if (seq willing) willing kept)
                       total (reduce + (map weights recipients))
                       sizes (reduce (fn [xs i] (update xs i + (* extra (/ (weights i) total)))) old recipients)
                       scale (/ (reduce + (map weights kept)) available)]
                   (cond-> (assoc node :children (mapv place children old sizes))
                     (and (pos? extra) (seq willing) (< (count willing) n))
                     (assoc :weights (reduce #(assoc %1 %2 (* scale (sizes %2))) weights kept))))
              node))]
    (place root width width)))

(defn- hide-view [layout view-id root]
  (let [changes (when-not (identical? root (:root layout))
                  (for [[old new] (map vector (tree-seq :children :children (:root layout))
                                       (tree-seq :children :children root))
                        :when (not= (:weights old) (:weights new))]
                    [(:id old) (mapv :id (:children old)) (:weights old) (:weights new)]))]
    (when-let [{:keys [id tabs] :as panel} (panel-of root view-id)]
      (let [parent (peek (pop (lineage root id)))
            i (index-of tabs view-id)
            sibling-index (index-of (mapv :id (:children parent)) id)
            siblings (:children parent)
            restore (if (> (count tabs) 1)
                      {:into id :before-tab (get tabs (inc i))
                       :tab-neighbors (without tabs view-id)}
                      {:parent (:id parent) :axis (:axis parent)
                       :grouped? (:grouped? parent)
                       :before (:id (get siblings (some-> sibling-index inc)))
                       :after (:id (get siblings (some-> sibling-index dec)))
                       :weight (get (:weights parent) sibling-index)
                       :after-weight (get (:weights parent) (some-> sibling-index dec))
                       :before-weight (get (:weights parent) (some-> sibling-index inc))})]
        (-> layout
            (assoc :root (normalize (edit root id #(remove-tabs % [view-id]))))
            (assoc-in [:hidden view-id] {:panel (assoc panel :tabs [view-id] :selected view-id)
                                         :restore (cond-> restore (seq changes) (assoc :growth (vec changes)))}))))))

(defn- show-view [{:keys [root generation] :as layout} view-id fallback]
  (when-let [{:keys [panel restore]} (get-in layout [:hidden view-id])]
    (let [{:keys [into before-tab tab-neighbors parent axis before after weight before-weight after-weight grouped?]} restore
          p (peek (lineage root parent))
          ids (mapv :id (:children p))
          group (or (peek (lineage root into)) (some #(panel-of root %) tab-neighbors))
          i (or (index-of ids before) (some-> (index-of ids after) inc) (count ids))
          panel (if (lineage root (:id panel)) (assoc panel :id [::panel generation]) panel)
          anchor (or (peek (lineage root before)) (peek (lineage root after)))
          after? (= (:id anchor) after)
          next-root
          (cond
            (nil? root) panel
            group (dock root panel {:kind :tab :node-id (:id group)
                                    :before-tab (when (some #{before-tab} (:tabs group)) before-tab)} nil)
            (= :split (:kind p)) (edit root parent #(add-child % i panel weight))
            anchor (let [split-id (if p [::split generation] parent)]
                     (cond-> (wrap root anchor panel axis after? split-id
                                   (if after? [after-weight weight] [weight before-weight]))
                       grouped? (edit split-id #(assoc % :grouped? true))))
            :else (dock root panel (or fallback {:kind :edge :node-id (:id root) :edge :right})
                        [::split generation]))]
      (when next-root
        ;; Undo automatic growth only if no drag or rearrangement superseded it.
        (let [restored (reduce (fn [tree [id children old grown]]
                                 (edit tree id #(if (and (= grown (:weights %)) (= children (mapv :id (:children %))))
                                                  (assoc % :weights old) %)))
                               next-root (:growth restore))]
          (-> layout (assoc :root (normalize restored)) (update :hidden dissoc view-id)))))))

(defn hidden? [state view-id]
  (contains? (get-in state [:layout :hidden]) view-id))

(defn initial-state [layout initially-hidden]
  {:layout (reduce #(or (hide-view %1 %2 (:root %1)) %1)
                   (-> layout (assoc :generation 0) (update :root normalize)) initially-hidden)
   :focused-node-id nil})

(defn visible-root [{:keys [layout focused-node-id]}]
  (let [root (:root layout)]
    (or (peek (lineage root focused-node-id)) root)))

(defn visible-panels [state]
  (filter #(= :panel (:kind %)) (tree-seq :children :children (visible-root state))))

(defn active-panel [state]
  (or (peek (lineage (visible-root state) (:active-panel-id state)))
      (first (visible-panels state))))

(defn- start-resize [state {:keys [seam span]}]
  (let [{:keys [node-id left-id right-id]} seam
        path (lineage (get-in state [:layout :root]) node-id)
        split (peek path)
        weights (:weights split)
        i (index-of (mapv :id (:children split)) left-id)]
    ;; A new press can arrive before the last release has painted. Always take
    ;; the starting proportions from the live layout, not the rendered divider.
    (if (and i (= right-id (get-in split [:children (inc i) :id])) (pos? span))
      (let [target (reduce (fn [p [parent child]]
                             (conj p :children (index-of (:children parent) child)))
                           [:layout :root] (partition 2 1 path))]
        (assoc state :resize {:target (conj target :weights) :weights weights :i i :span span}))
      state)))

(defn- resize-to [{:keys [resize] :as state} delta]
  (if-not resize
    state
    (let [{:keys [target weights i span]} resize
          total (+ (weights i) (weights (inc i)))
          minimum (min 48 (/ span 3))
          left (+ (* span (/ (weights i) total)) delta)
          size (max minimum (min (- span minimum) left))
          next-left (* total (/ size span))
          next-weights (if (zero? delta) weights
                         (assoc weights i next-left (inc i) (- total next-left)))]
      (assoc-in state target next-weights))))

(defn- activate-panel [state root id]
  (-> state
      (assoc :active-panel-id id)
      (update :recent-panel-ids
              #(into [id] (filter (fn [other] (and (not= id other) (lineage root other)))) %))))

(defn- keep-open [layout id]
  (if (get-in layout [:views id :preview?])
    (update-in layout [:views id] dissoc :preview?) layout))

(defn- open-tab [{:keys [root views] :as layout} {:keys [view-id record target edge node-id with-view-id preview?]}]
  (if-let [existing (panel-of root view-id)]
    (-> (if preview? layout (keep-open layout view-id))
        (assoc :root (edit root (:id existing) #(assoc % :selected view-id))))
    (let [target (or target (if edge {:kind :edge :node-id (:id root) :edge edge}
                                {:kind :tab :node-id (or node-id (:id (panel-of root with-view-id)))}))
          replace-id (when (and preview? (= :tab (:kind target)))
                       (some #(when (:preview? (get views %)) %)
                             (:tabs (peek (lineage root (:node-id target))))))
          next (if replace-id
                 (edit root (:node-id target)
                       #(assoc % :selected view-id :tabs (mapv (fn [id] (if (= id replace-id) view-id id)) (:tabs %))))
                 (dock root {:kind :panel :id [::panel view-id] :tabs [view-id] :selected view-id}
                       target [::split view-id]))]
      (when next
        (cond-> (-> layout (assoc :root next)
                    (assoc-in [:views view-id] (cond-> record preview? (assoc :preview? true :closable? true))))
          replace-id (update :views dissoc replace-id))))))

(defn transition
  "Apply a semantic command to the current host-owned state. Invalid targets are no-ops."
  [{:keys [layout focused-node-id] :as state} {:keys [op node-id view-id workspace-width] :as command}]
  ;; A structural command supersedes the gesture. Late pointer events must
  ;; never write through an index path into a replacement layout.
  (let [state (if (and (:resize state) (not (#{:resize-move :resize-end :resize-cancel :activate} op)))
                (dissoc state :resize) state)
        root (:root layout)
        path (when focused-node-id (lineage root focused-node-id))
        root (if (and (#{:close-tab :hide-view :toggle-view} op) (pos? (or workspace-width 0))
                      (some #(false? (:grow? %)) (vals (:views layout))))
               (let [visible (visible-root state)
                     panel (panel-of visible view-id)]
                 (if (= 1 (count (:tabs panel)))
                   (edit root (:id visible) #(redistribute-width % (:views layout) (:id panel) workspace-width))
                   root))
               root)]
    (case op
      :resize-start (start-resize state command)
      :resize-move (resize-to state (:delta command))
      :resize-end (dissoc (resize-to state (:delta command)) :resize)
      :resize-cancel (dissoc (resize-to state 0) :resize)
      :activate (if (= :panel (:kind (peek (lineage root node-id))))
                  (activate-panel state root node-id) state)
      :split-active (let [{:keys [id selected]} (active-panel state)
                          moved (transition state {:op :move :panel-id id :view-id selected
                                                   :target {:kind :edge :node-id id :edge (:edge command)}})]
                      (if (and (not= moved state) (= id focused-node-id))
                        (transition moved {:op :step-out})
                        moved))
      :focus (if (or (nil? node-id) (lineage root node-id))
               (assoc state :focused-node-id (when (not= node-id (:id root)) node-id)) state)
      :step-out (transition state {:op :focus :node-id (:id (when path (peek (pop path))))})
      (if-let [next-layout
               (case op
                 :open-tab (open-tab layout command)
                 :keep-open (keep-open layout view-id)
                 :close-tab (when-let [panel (when (get-in layout [:views view-id :closable?])
                                               (panel-of root view-id))]
                              (-> layout
                                  (assoc :root (normalize (edit root (:id panel) #(remove-tabs % [view-id]))))
                                  (update :views dissoc view-id)))
                 :move (when-let [next (move-view root command (:generation layout))]
                         (reduce keep-open (assoc layout :root next)
                                 (if view-id [view-id] (:tabs (peek (lineage root (:panel-id command)))))))
                 :select (when-let [panel (panel-of root view-id)]
                           (assoc layout :root (edit root (:id panel) #(assoc % :selected view-id))))
                 :hide-view (hide-view layout view-id root)
                 :show-view (or (show-view layout view-id (:target command))
                                (:layout (when (panel-of root view-id)
                                           (transition state {:op :select :view-id view-id}))))
                 :toggle-view (if (hidden? state view-id) (show-view layout view-id (:target command)) (hide-view layout view-id root))
                 nil)]
        (let [next-root (:root next-layout)
              focus (some #(when (lineage next-root (:id %)) (:id %)) (reverse path))
              focus (when (or (not (#{:open-tab :show-view} op))
                              (panel-of (peek (lineage next-root focus)) view-id))
                      focus)]
          (cond-> (assoc state :layout (if (and (not= layout next-layout) (#{:move :show-view :toggle-view} op))
                                 (update next-layout :generation inc) next-layout)
                                :focused-node-id (when (not= focus (:id next-root)) focus))
             (and view-id (#{:move :select :open-tab :show-view} op))
             (activate-panel next-root (:id (panel-of next-root view-id)))))
        state))))

(defn reveal
  "Select an existing tab, leaving zoom only if it obscures the tab."
  [state view-id]
  (let [selected (transition state {:op :select :view-id view-id})]
    (if (and (:focused-node-id selected)
             (not (panel-of (visible-root selected) view-id))
             (panel-of (get-in selected [:layout :root]) view-id))
      (assoc selected :focused-node-id nil)
      selected)))

(defn open-view
  "Reveal an existing view, otherwise replace the host's anchor tab unless
   opening another tab, splitting beside it, or docking at an explicit target."
  [state id record anchor {:keys [new-tab? edge target]}]
  (let [root (get-in state [:layout :root])
        panel (or (when anchor (panel-of root anchor)) (active-panel state))]
    (if (panel-of root id)
      (-> state (assoc-in [:layout :views id] record) (reveal id))
      (let [replace-id (when-not (or new-tab? edge target) anchor)
            opened (transition state {:op :open-tab :view-id id :record record
                                      :target (or target {:kind :tab :node-id (:id panel) :before-tab replace-id})})]
        (cond
          target opened
          replace-id (transition opened {:op :close-tab :view-id replace-id})
          ;; Splitting selects the first remaining tab, which may be a list
          ;; instead of the view the user wants to compare.
          (and panel edge) (-> opened (transition {:op :split-active :edge edge})
                               (reveal (or anchor (:selected panel))) (reveal id))
          :else opened)))))

(defn command-result [state {:keys [op edge] :as command}]
  (let [panel (when (and (= :split-active op) (#{:right :bottom} edge))
                (active-panel state))]
    (if (= 1 (count (:tabs panel)))
      {:state state :shake-panel-id (:id panel)}
      {:state (transition state command)})))
