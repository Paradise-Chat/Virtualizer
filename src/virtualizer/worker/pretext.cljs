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
  (if-let [cached (get @!layout-cache cache-key)]
    cached
    (let [raw         (try
                        (when pretext-prep
                          (layoutWithLines pretext-prep safe-width line-height))
                        (catch :default e
                          (js/console.error "[Pretext Layout Error]" e)
                          nil))
          height      (if (and raw (pos? (.-height raw))) (.-height raw) line-height)
          lines-arr   (if raw (.-lines raw) #js [])
          line-count  (.-length lines-arr)
          last-line-w (if (pos? line-count) (.-width (aget lines-arr (dec line-count))) 0)
          result      {:height          height
                       :line-count      line-count
                       :last-line-width last-line-w}]
      (swap! !layout-cache assoc cache-key result)
      result)))

(def pretext-api
  {:prepare     prepare-text
   :measure     measure-text
   :flush-cache flush-cache!})
