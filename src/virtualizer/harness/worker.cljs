(ns ^:virtualizer/skip virtualizer.harness.worker
  (:require [virtualizer.worker.ast :as ast]
            [virtualizer.worker.engine :as engine]
            [virtualizer.worker.pretext :as pretext]
            [virtualizer.harness.spec :as spec]))

(defonce !defer-flush-timer (atom nil))

(defn- post-remote-stats! [stats]
  (.postMessage js/self #js {"type"  "virtualizer:remote-stats"
                             "stats" (clj->js stats)}))

(defn- schedule-deferred-refresh! [_stats]
  (when-not @!defer-flush-timer
    (reset! !defer-flush-timer
            (js/setTimeout
             (fn []
               (reset! !defer-flush-timer nil)
               (post-remote-stats! (spec/remote-cache-stats))
               (engine/refresh-deferred!))
             16))))

(defn init! []
  (reset! spec/!on-remote-resolve schedule-deferred-refresh!)
  (engine/init-engine! spec/harness-layout
                       (fn [payload] (.postMessage js/self payload)))
  (set! (.-onmessage js/self)
        (fn [e]
          (let [data (.-data e)
                op   (.-op data)]
            (cond
              (= op "toggle-deferred-preview")
              (do
                (swap! spec/!worker-preview-state update :enabled? not)
                (engine/refresh-deferred!))

              (= op "set-remote-deferred")
              (let [enabled? (boolean (.-enabled data))
                    delay-ms (or (.-delayMs data) (:delay-ms @spec/!worker-preview-state 100))]
                (swap! spec/!worker-preview-state assoc
                       :remote-enabled? enabled?
                       :delay-ms        delay-ms)
                (engine/refresh-deferred!)
                (post-remote-stats! (spec/remote-cache-stats)))

              (= op "flush-remote-caches")
              (do
                (spec/flush-remote-caches!)
                (engine/refresh-deferred!)
                (post-remote-stats! (spec/remote-cache-stats)))

              (= op "reset-harness")
              (let [items (js->clj (.-items data) :keywordize-keys true)]
                (reset! spec/!worker-preview-state {:enabled?        false
                                                    :remote-enabled? false
                                                    :delay-ms        100
                                                    :fetch-gen       0})
                (spec/flush-remote-caches!)
                (reset! engine/!item-cache {})
                (ast/flush-ast-cache!)
                (pretext/flush-cache!)
                (engine/set-stream-items! "harness-room" items)
                (post-remote-stats! (spec/remote-cache-stats)))

              :else
              (engine/handle-rpc! data))))))
