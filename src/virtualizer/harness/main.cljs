(ns ^:virtualizer/skip virtualizer.harness.main
  (:require [reagent.core :as r]
            [reagent.dom.client :as rdom]
            [goog.object :as gobj]
            [virtualizer.core :refer [virtualized-list]]
            [virtualizer.harness.css :as css]
            [virtualizer.client.hydrator :as hydrator]
            [virtualizer.harness.spec :as spec]
            [virtualizer.harness.verifier :as verifier]))

(defn ensure-harness-styles! []
  (when-not (js/document.getElementById "virtualizer-harness-css")
    (let [style-el (js/document.createElement "style")]
      (set! (.-id style-el) "virtualizer-harness-css")
      (set! (.-textContent style-el) css/harness-css)
      (.appendChild js/document.head style-el))))

(defonce !worker (atom nil))
(defonce !raw-corpus (atom (spec/generate-synthetic-batch 100 100 1700000000000)))
(defonce !hydrated-items (r/atom []))
(defonce !mismeasured (r/atom []))
(defonce !loading-older? (r/atom false))
(defonce !loading-newer? (r/atom false))
(defonce !forward-load-count (atom 0))
(defonce !width-override (r/atom nil))
(defonce !root (atom nil))
(defonce !focus-mode? (r/atom false))
(defonce !jump-target-id (r/atom nil))

(defn send-worker! [payload]
  (when-let [w @!worker]
    (.postMessage w (clj->js payload))))

(defn prepend-older-batch! []
  (when-not @!loading-older?
    (reset! !loading-older? true)
    (js/setTimeout
     (fn []
       (let [current   @!raw-corpus
             oldest-ts (:ts (first current) 1700000000000)
             base-ts   (- oldest-ts (* 25 60000))
             older     (spec/generate-synthetic-batch (+ 1000 (count current)) 25 base-ts)
             combined  (into older current)]
         (reset! !raw-corpus combined)
         (reset! !loading-older? false)
         (send-worker! {:op        :set-items
                        :stream-id "harness-room"
                        :items     combined})))
     60)))

(defn append-live-item! []
  (let [current   @!raw-corpus
        newest-ts (:ts (last current) 1700000000000)
        next-idx  (+ 5000 (count current))
        new-item  (first (spec/generate-synthetic-batch next-idx 1 (+ newest-ts 60000)))
        combined  (conj current new-item)]
    (reset! !raw-corpus combined)
    (send-worker! {:op        :set-items
                   :stream-id "harness-room"
                   :items     combined})))

(defn toggle-deferred! []
  (send-worker! {:op "toggle-deferred-preview"}))

(defn inject-chaos! [extra-h]
  (let [updated (mapv (fn [idx item]
                        (if (and (= (keyword (:type item)) :message) (zero? (mod idx 6)))
                          (assoc item :unmeasured-extra-h extra-h)
                          (dissoc item :unmeasured-extra-h)))
                      (range)
                      @!raw-corpus)]
    (reset! !raw-corpus updated)
    (send-worker! {:op        :set-items
                   :stream-id "harness-room"
                   :items     updated})))

(defn append-newer-batch! []
  (let [current   @!raw-corpus
        newest-ts (:ts (last current) 1700000000000)
        next-idx  (+ 8000 (count current))
        newer     (spec/generate-synthetic-batch next-idx 25 (+ newest-ts 60000))
        combined  (into current newer)]
    (reset! !raw-corpus combined)
    (send-worker! {:op        :set-items
                   :stream-id "harness-room"
                   :items     combined})))

(defn forward-paginate! []
  (when-not @!loading-newer?
    (swap! !forward-load-count inc)
    (reset! !loading-newer? true)
    (js/setTimeout
     (fn []
       (reset! !loading-newer? false))
     40)))

(defn jump-to-live! []
  (reset! !jump-target-id nil)
  (reset! !focus-mode? false)
  (when-let [el (.querySelector js/document ".timeline-messages")]
    (set! (.-scrollTop el) 0)
    (.dispatchEvent el (js/Event. "scroll" #js {:bubbles true}))))

(defn reset-harness! []
  (let [fresh (spec/generate-synthetic-batch 100 100 1700000000000)]
    (reset! !raw-corpus fresh)
    (reset! !focus-mode? false)
    (reset! !jump-target-id nil)
    (reset! !width-override nil)
    (reset! !loading-older? false)
    (reset! !loading-newer? false)
    (reset! !forward-load-count 0)
    (reset! spec/!client-click-log [])
    (send-worker! {:op    "reset-harness"
                   :items fresh})))

(defn harness-app []
  (let [items       @!hydrated-items
        items-map   (reduce (fn [acc it] (assoc acc (:id it) it)) {} items)
        mismeasured @!mismeasured
        clicks      @spec/!client-click-log
        loading?    @!loading-older?
        loading-fw? @!loading-newer?
        w-override  @!width-override
        report      @verifier/!test-report]
    [:div {:style {:display "flex" :height "100vh" :width "100vw" :background "#313338" :color "#dbdee1" :font-family "Inter, sans-serif"}}
     [:div {:style {:width (if (and (:running? report) w-override) "220px" "420px")
                    :border-right "1px solid #1e1f22" :padding "16px" :display "flex" :flex-direction "column" :gap "12px" :overflow-y "auto"}}
      [:h3 {:style {:margin 0}} "Virtualizer Parity Harness"]
      [:div {:style {:display "flex" :flex-direction "column" :gap "8px"}}
       [:button
        {:style {:background "#5865f2" :color "#fff" :border "none" :padding "8px 12px" :border-radius "4px" :font-weight 600 :cursor "pointer"}
         :disabled (:running? report)
         :on-click #(verifier/run-suite! {:reset-fn!           reset-harness!
                                          :!width-override     !width-override
                                          :!hydrated-items     !hydrated-items
                                          :!mismeasured        !mismeasured
                                          :!loading-older?     !loading-older?
                                          :!loading-newer?     !loading-newer?
                                          :!forward-load-count !forward-load-count
                                          :prepend-fn!         prepend-older-batch!
                                          :append-fn!          append-live-item!
                                          :toggle-defer-fn!    toggle-deferred!
                                          :inject-chaos-fn!    inject-chaos!
                                          :!focus-mode?        !focus-mode?
                                          :!jump-target-id     !jump-target-id
                                          :append-batch-fn!    append-newer-batch!})}
        (if (:running? report) "Running Empirical Suite..." "Run Automated Empirical Suite")]
       [:button {:on-click reset-harness!} "Reset Corpus (100 Items)"]
       [:button {:on-click prepend-older-batch!} "Prepend 25 Older Items"]
       [:button {:on-click append-live-item!} "Append 1 Live Item"]
       [:button {:on-click toggle-deferred!} "Toggle Worker ^:defer Previews"]]

      (when (seq (:results report))
        [:div {:style {:background "#2b2d31" :padding "10px" :border-radius "6px" :font-size "12px" :display "flex" :flex-direction "column" :gap "6px"}}
         [:div {:style {:font-weight 700 :color (if (:all-passed? report) "#2dc770" "#f04747")}}
          (if (:running? report)
            "Suite In Progress..."
            (if (:all-passed? report) "ALL INVARIANTS PASSED" "INVARIANT FAILURE DETECTED"))]
         (for [{:keys [name pass? metric]} (:results report)]
           ^{:key name}
           [:div {:style {:border-top "1px solid #1e1f22" :padding-top "6px"}}
            [:div {:style {:display "flex" :justify-content "space-between" :font-weight 600}}
             [:span name]
             [:span {:style {:color (if pass? "#2dc770" "#f04747")}}
              (if pass? "PASS" "FAIL")]]
            [:div {:style {:color "#949ba4" :font-family "monospace" :margin-top "2px"}}
             metric]])])

      [:div {:style {:padding "10px" :background "#2b2d31" :border-radius "6px" :font-size "13px"}}
       [:div (str "Total Items: " (count items))]
       [:div {:style {:color (if (empty? mismeasured) "#2dc770" "#f04747") :font-weight 600}}
        (str "Active Mismeasurements (>0.75px): " (count mismeasured))]]

      (when (seq mismeasured)
        [:div {:style {:background "#2b2d31" :padding "10px" :border-radius "6px" :font-size "12px"}}
         [:div {:style {:font-weight 600 :margin-bottom "6px"}} "Mismeasured Items (DOM vs Calc):"]
         (for [{:keys [id dom calc diff]} mismeasured]
           ^{:key id}
           [:div {:style {:display "flex" :justify-content "space-between" :padding "2px 0" :border-bottom "1px solid #1e1f22"}}
            [:span id]
            [:span (str "DOM: " (.toFixed (js/Number dom) 2)
                        " | Calc: " (.toFixed (js/Number calc) 2)
                        " (diff " (.toFixed (js/Number diff) 2) ")")]])])

      [:div {:style {:background "#2b2d31" :padding "10px" :border-radius "6px" :font-size "12px" :flex 1 :overflow-y "auto"}}
       [:div {:style {:font-weight 600 :margin-bottom "6px"}}
        (str "Hydrated Lambda Clicks (" (count clicks) "):")]
       (for [[idx entry] (map-indexed vector (take 10 (reverse clicks)))]
         ^{:key idx}
         [:div {:style {:padding "2px 0" :font-family "monospace"}}
          (pr-str entry)])]]

     [:div {:style {:flex 1 :display "flex" :flex-direction "column" :min-width 0 :min-height 0
                    :max-width (if w-override (str w-override "px") "100%")}}
      [virtualized-list
       {:items                    items
        :items-map                items-map
        :loading-older?           loading?
        :loading-newer?           loading-fw?
        :older-dead?              false
        :focus-mode?              @!focus-mode?
        :jump-target-id           @!jump-target-id
        :on-load-older            prepend-older-batch!
        :on-load-newer            forward-paginate!
        :on-jump-live             jump-to-live!
        :on-viewport-change       #(send-worker! {:op :set-viewport :visible-ids %})
        :on-scroll-state-change   #(send-worker! {:op :set-scrolling-state :scrolling? %})
        :on-layout-context-change (fn [w t m]
                                    (send-worker! {:op        :update-layout-context
                                                   :stream-id "harness-room"
                                                   :width     w
                                                   :theme     t
                                                   :measured  m}))
        :extract-metrics-fn       spec/extract-timeline-metrics
        :default-theme-metrics    {:font "15.2px Inter, sans-serif" :line-height 22.8}
        :wrapper-class            "timeline-wrapper"
        :scroll-container-class   "timeline-messages"
        :render-item              hydrator/render-virtual-tile
        :render-empty-state       (fn [] [:div.timeline-empty "Empty Timeline"])
        :render-measuring-sticks  (fn [ref-fn] [spec/timeline-measuring-sticks ref-fn])
        :render-jump-button       (fn [do-jump! is-focused?]
                                    [:button.jump-to-bottom
                                     {:on-click do-jump!}
                                     (if is-focused? "Return to Live" "Jump to Bottom")])}]]]))

(defn init! []
  (ensure-harness-styles!)
  (let [w (js/Worker. "/js/compiled/worker.js")]
    (set! (.-onmessage w)
          (fn [e]
            (let [data (.-data e)]
              (when (= (gobj/get data "type") "virtualizer:layout-ready")
                (let [ast-nodes    (gobj/get data "ast-nodes")
                      lambda-paths (gobj/get data "lambda-paths")
                      mis          (js->clj (gobj/get data "mismeasured") :keywordize-keys true)
                      hydrated     (hydrator/hydrate-stream-batch! ast-nodes lambda-paths)]
                  (reset! !mismeasured mis)
                  (reset! !hydrated-items hydrated))))))
    (reset! !worker w)
    (send-worker! {:op        :set-items
                   :stream-id "harness-room"
                   :items     @!raw-corpus}))
  (let [el (js/document.getElementById "app")]
    (when-not @!root
      (reset! !root (rdom/create-root el)))
    (rdom/render @!root [harness-app])))
