# re-frame-workspace

Build a dockable workspace with tabs, split panes and zoom in Reagent and
re-frame2. The layout model and geometry also run on the JVM.

## Use in an application

From the application repository, add the library as a pinned submodule:

```sh
git submodule add https://github.com/schneiderlin/re-frame-workspace.git components/re-frame-workspace
```

Add `schneiderlin/re-frame-workspace {:local/root "components/re-frame-workspace"}`
to `:deps` in the application's `deps.edn`. On other machines, run
`git submodule update --init -- components/re-frame-workspace` after checkout.

The host owns the state and interprets product commands. Require
`com.zihao.re-frame-workspace.interface` for the model, `.interface.geometry`
for sizing and hit testing, and `.interface.view` for the Reagent surface.
Serve `resources/public` and load `/re-frame-workspace/workspace.css` with
the host's `--web-ui-*` theme tokens.

```clojure
(workspace/initial-state
 {:root {:kind :panel :id :main :tabs [:editor] :selected :editor}
  :views {:editor {:type :editor :title "Editor" :closable? true}}} [])

[view/workspace {:state state :renderers {:editor render-editor}
                 :on-command dispatch-command!}]
```

Feed commands to `workspace/command-result` and store its `:state`. On a
rejected split the host can emit `[::view/shake-panel [region-selector
shake-panel-id]]`. Use `workspace/reveal` to select an existing tab outside
the zoomed region. `workspace/visible-panels` gives the selected views that
can demand live resources.

Use stable keyword or string view IDs. The renderer receives the view record
with `:id`, `:panel-id`, `:display-mode` and `:visible?`. Return a stable
component keyed by view identity, never by panel or tab position. Hidden views
stay mounted. The host controls bindings, persistence and resource lifetimes.

Set `:grow? false` on a view to prefer keeping its panel's current width when
another column closes or hides. The selected tab controls this preference.
Pass the visible workspace width in pixels as `:workspace-width` on `:close-tab`,
`:hide-view` or `:toggle-view` (the built-in close button does this). Remaining
columns share freed space by weight, excluding opted-out columns unless all opt
out. Without a width the usual proportional layout applies. Dragging a divider
and resizing the workspace still use the normal weights.

## Test the layout model

Run from the library root with the Clojure CLI:

```sh
clojure -M:test -e "(require 'com.zihao.re-frame-workspace.interface-test) (when-not (clojure.test/successful? (clojure.test/run-tests 'com.zihao.re-frame-workspace.interface-test)) (System/exit 1))"
```

## License

[MIT](LICENSE)
