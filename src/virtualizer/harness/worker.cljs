(ns ^:virtualizer/skip virtualizer.harness.worker
  (:require [virtualizer.worker.ast :as ast]
            [virtualizer.worker.engine :as engine]
            [virtualizer.worker.pretext :as pretext]
            [virtualizer.harness.spec :as spec]))

(defn init! []
  (engine/init-engine! (spec/->HarnessTimelineSpec)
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

              (= op "reset-harness")
              (let [items (js->clj (.-items data) :keywordize-keys true)]
                (reset! spec/!worker-preview-state {:enabled? false})
                (reset! engine/!item-cache {})
                (ast/flush-ast-cache!)
                (pretext/flush-cache!)
                (engine/set-stream-items! "harness-room" items))

              :else
              (engine/handle-rpc! data))))))
