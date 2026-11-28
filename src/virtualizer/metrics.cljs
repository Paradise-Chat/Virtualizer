(ns ^:virtualizer/skip virtualizer.metrics
  (:require [reagent.core :as r]))

(defn check-item-element! [el measured-cache]
  (let [id       (or (.getAttribute el "data-item-id")
                     (.getAttribute el "data-event-id"))
        layout-w (js/parseFloat (or (.getAttribute el "data-layout-width") "0"))
        rect     (.getBoundingClientRect el)
        dom-w    (.-width rect)
        dom-h    (.-height rect)]
    (when (and id
               (pos? dom-h)
               (pos? dom-w)
               (or (zero? layout-w)
                   (<= (js/Math.abs (- layout-w dom-w)) 1.5)))
      (let [entry            (get measured-cache id)
            current-measured (if (map? entry) (:height entry) entry)
            raw-layout-h     (.getAttribute el "data-layout-height")
            raw-calc-h       (.getAttribute el "data-calc-height")
            ast-ver          (or (.getAttribute el "data-ast-version") "")
            layout-h         (if (and raw-layout-h (pos? (.-length raw-layout-h)))
                               (let [v (js/parseFloat raw-layout-h)]
                                 (if (js/isNaN v) 0.0 v))
                               0.0)
            calc-h           (when (and raw-calc-h (pos? (.-length raw-calc-h)))
                               (let [v (js/parseFloat raw-calc-h)]
                                 (when (and (not (js/isNaN v)) (pos? v))
                                   v)))
            used-h           (or current-measured layout-h)
            diff             (js/Math.abs (- dom-h used-h))
            calc-diff        (when calc-h (js/Math.abs (- dom-h calc-h)))]
        (cond
          (and (some? current-measured) (some? calc-diff) (<= calc-diff 0.5))
          [id :clear]

          (and (> diff 0.75)
               (or (nil? current-measured)
                   (> (js/Math.abs (- dom-h current-measured)) 0.5)))
          [id {:height      dom-h
               :calc-height calc-h
               :ast-version ast-ver}]

          :else nil)))))

(defn prune-stale-measurements [measured-map items-map]
  (if (empty? measured-map)
    measured-map
    (reduce-kv
     (fn [acc id entry]
       (if-let [item (get items-map id)]
         (if (map? entry)
           (let [item-ver  (str (:ast-version item ""))
                 entry-ver (str (:ast-version entry ""))
                 item-calc (:calc-height item)
                 same-ver? (or (empty? item-ver) (empty? entry-ver) (= item-ver entry-ver))
                 same-calc? (or (nil? item-calc)
                                (nil? (:calc-height entry))
                                (<= (js/Math.abs (- item-calc (:calc-height entry))) 0.5))]
             (if (and same-ver? same-calc?)
               acc
               (dissoc acc id)))
           acc)
         acc))
     measured-map
     measured-map)))

(defn export-heights [measured-map]
  (if (empty? measured-map)
    {}
    (reduce-kv
     (fn [acc id entry]
       (assoc acc id (if (map? entry) (:height entry) entry)))
     {}
     measured-map)))

(defn- apply-measurement-updates [measured-map updates]
  (reduce-kv
   (fn [m id v]
     (if (= v :clear)
       (dissoc m id)
       (assoc m id v)))
   measured-map
   updates))

(defn create-item-observer
  ([!latest-items !measured]
   (create-item-observer !latest-items !measured nil))
  ([_!latest-items !measured on-dom-resize!]
   (let [!pending-updates (atom {})
         !flush-scheduled (atom false)
         !micro-burst     (atom 0)
         flush-updates!   (fn []
                            (reset! !flush-scheduled false)
                            (let [updates @!pending-updates]
                              (when (seq updates)
                                (reset! !pending-updates {})
                                (swap! !measured apply-measurement-updates updates)
                                (r/flush))))
         schedule-flush!  (fn []
                            (when-not @!flush-scheduled
                              (reset! !flush-scheduled true)
                              (let [n (swap! !micro-burst inc)]
                                (if (<= n 6)
                                  (js/queueMicrotask flush-updates!)
                                  (js/setTimeout
                                   (fn []
                                     (reset! !micro-burst 0)
                                     (flush-updates!))
                                   0)))))
         queue-measurement! (fn [id entry]
                              (swap! !pending-updates assoc id entry)
                              (schedule-flush!))
         obs (js/ResizeObserver.
              (fn [entries]
                (when on-dom-resize!
                  (on-dom-resize!))
                (let [measured-cache @!measured
                      updates        (reduce
                                      (fn [acc entry]
                                        (if-let [[id val] (check-item-element! (.-target entry) measured-cache)]
                                          (assoc acc id val)
                                          acc))
                                      {} entries)]
                  (when (seq updates)
                    (swap! !pending-updates merge updates)
                    (schedule-flush!)))))]
     {:observer          obs
      :channel           nil
      :clear-pending!    (fn []
                           (reset! !pending-updates {})
                           (reset! !flush-scheduled false))
      :check-element-fn! (fn [el]
                           (when el
                             (when-let [[id val] (check-item-element! el @!measured)]
                               (queue-measurement! id val))))})))

(defn create-theme-observer [!theme-metrics extract-metrics-fn]
  (if-not extract-metrics-fn
    nil
    (let [!pending (atom [])
          !timer   (atom nil)
          obs      (js/ResizeObserver.
                    (fn [entries]
                      (swap! !pending into (array-seq entries))
                      (when-not @!timer
                        (reset! !timer
                                (js/requestAnimationFrame
                                 (fn []
                                   (reset! !timer nil)
                                   (let [batch       @!pending
                                         _           (reset! !pending [])
                                         new-metrics (reduce extract-metrics-fn @!theme-metrics batch)]
                                     (when (not= new-metrics @!theme-metrics)
                                       (reset! !theme-metrics new-metrics)
                                       (r/flush)))))))))]
      {:observer obs :channel nil})))

(defn create-container-observer
  ([!container-width]
   (create-container-observer !container-width nil))
  ([!container-width !client-height]
   (let [!timer (atom nil)
         obs    (js/ResizeObserver.
                 (fn [entries]
                   (let [el (.-target (aget entries 0))]
                     (when-let [t @!timer]
                       (js/cancelAnimationFrame t))
                     (reset! !timer
                             (js/requestAnimationFrame
                              (fn []
                                (reset! !timer nil)
                                (when (and el (.-isConnected el))
                                  (let [cw       (.-clientWidth el)
                                        ch       (.-clientHeight el)
                                        w-chg?   (and (pos? cw) (not= cw @!container-width))
                                        prev-ch  (when !client-height @!client-height)
                                        h-chg?   (and !client-height
                                                      (pos? ch)
                                                      (or (nil? prev-ch)
                                                          (> (js/Math.abs (- ch prev-ch)) 2)))]
                                    (when w-chg?
                                      (reset! !container-width cw))
                                    (when h-chg?
                                      (reset! !client-height ch))
                                    (when (or w-chg? h-chg?)
                                      (r/flush))))))))))]
     {:observer obs :channel nil})))

(defn observe! [obs-map el]
  (when (and obs-map el (:observer obs-map))
    (.observe (:observer obs-map) el)))

(defn unobserve! [obs-map el]
  (when (and obs-map el (:observer obs-map))
    (.unobserve (:observer obs-map) el)))

(defn disconnect-all! [obs-map]
  (when obs-map
    (when-let [clear-fn (:clear-pending! obs-map)] (clear-fn))
    (when-let [o (:observer obs-map)] (.disconnect o))))
