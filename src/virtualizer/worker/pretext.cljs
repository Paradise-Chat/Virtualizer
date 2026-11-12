(ns ^:virtualizer/skip virtualizer.worker.pretext
  (:require [virtualizer.worker.dom-shim]
            ["@chenglou/pretext" :refer [prepareWithSegments layoutWithLines]]))

(defonce !layout-cache (atom {}))

(defn flush-cache! []
  (reset! !layout-cache {}))

(defn prepare-text [text font-str opts]
  (try
    (prepareWithSegments (str text) font-str (clj->js (merge {:whiteSpace "pre-wrap" :wordBreak "normal"} opts)))
    (catch :default e
      (js/console.error "[Pretext Prepare Error]" e)
      nil)))

(defn measure-text [cache-key pretext-prep safe-width line-height]
  (let [safe-lh   (if (and (number? line-height) (js/Number.isFinite line-height) (pos? line-height))
                    line-height
                    22.8)
        clamped-w (if (and (number? safe-width) (js/Number.isFinite safe-width) (pos? safe-width))
                    safe-width
                    400.0)
        full-key  [cache-key clamped-w safe-lh]]
    (if-let [cached (get @!layout-cache full-key)]
      cached
      (let [raw         (try
                          (when pretext-prep
                            (layoutWithLines pretext-prep clamped-w safe-lh))
                          (catch :default e
                            (js/console.error "[Pretext Layout Error]" e)
                            nil))
            raw-h       (when raw (.-height raw))
            valid-raw?  (and (number? raw-h) (js/Number.isFinite raw-h) (pos? raw-h))
            height      (if valid-raw? raw-h safe-lh)
            lines-arr   (if raw (.-lines raw) #js [])
            line-count  (.-length lines-arr)
            last-line-w (if (pos? line-count) (.-width (aget lines-arr (dec line-count))) 0)
            result      {:height          height
                         :line-count      line-count
                         :last-line-width last-line-w}]
        (when (and pretext-prep valid-raw?)
          (swap! !layout-cache assoc full-key result))
        result))))

(def pretext-api
  {:prepare     prepare-text
   :measure     measure-text
   :flush-cache flush-cache!})
