(ns ^:virtualizer/skip virtualizer.harness.worker
  (:require [virtualizer.worker.engine :as engine]
            [virtualizer.harness.spec :as spec]))

(defn init! []
  (engine/init-engine! (spec/->HarnessTimelineSpec)
                       (fn [payload] (.postMessage js/self payload)))
  (set! (.-onmessage js/self)
        (fn [e]
          (let [data (.-data e)]
            (if (= (.-op data) "toggle-deferred-preview")
              (do
                (swap! spec/!worker-preview-state update :enabled? not)
                (engine/refresh-deferred!))
              (engine/handle-rpc! data))))))
