(ns com.zihao.re-frame-workspace.interface.click)

(defn capture-new-tab [open!]
  ;; Capture before the row selects or the link navigates normally.
  (fn [event]
    (when (or (.-metaKey event) (.-ctrlKey event))
      (.preventDefault event)
      (.stopPropagation event)
      (open! {:new-tab? true}))))
