(ns ^:virtualizer/skip virtualizer.worker.engine
  (:require [virtualizer.protocol :as proto]
            [virtualizer.worker.pretext :as pretext]
            [virtualizer.worker.ast :as ast]))

(defonce !active-spec (atom nil))
(defonce !send-fn (atom (fn [msg] (.postMessage js/self msg))))
(defonce !item-cache (atom {}))
(defonce !stream-items (atom {}))
(defonce !layout-context (atom {}))

(defn init-engine! [spec send-fn]
  (ast/install-dom-shims!)
  (reset! !active-spec spec)
  (when send-fn
    (reset! !send-fn send-fn)))

(defn apply-layout [spec items width theme measured]
  (let [events-seq (rseq (vec items))]
    (loop [evs         events-seq
           total       0
           acc         ()
           mismeasured []]
      (if (seq evs)
        (let [item       (first evs)
              id         (:id item)
              measured-h (or (get measured id)
                             (get measured (keyword id))
                             (get measured (str id))
                             (when (keyword? id) (get measured (name id))))
              calc-h     (proto/estimate-height spec item width theme pretext/pretext-api)
              diff       (when measured-h (- measured-h calc-h))
              bad?       (and diff (> (js/Math.abs diff) 0.75))
              h          (if bad? measured-h calc-h)]
          (recur (next evs)
                 (+ total h)
                 (conj acc (assoc item :bottom total :height h :calc-height calc-h :layout-width width))
                 (if bad?
                   (conj mismeasured {:id   id
                                      :dom  measured-h
                                      :calc calc-h
                                      :diff diff})
                   mismeasured)))
        {:total       total
         :items       (vec acc)
         :mismeasured mismeasured}))))

(defn precompile-batch [spec raw-items stream-id]
  (mapv (fn [raw-item]
          (let [id     (proto/extract-id spec raw-item)
                cached (get @!item-cache id)]
            (if (and cached (= (:raw cached) raw-item))
              cached
              (let [compiled (-> (proto/precompile-item spec raw-item stream-id pretext/pretext-api)
                                 (assoc :raw raw-item))]
                (swap! !item-cache assoc id compiled)
                (swap! !layout-context update-in [stream-id :measured] dissoc id (keyword id) (str id))
                compiled))))
        raw-items))

(defn strip-layout-metadata [items]
  (mapv #(dissoc % :pretext-prep :measured) items))

(defn recalculate-and-stream! [stream-id]
  (when-let [spec @!active-spec]
    (let [raw-items    (get @!stream-items stream-id [])
          ctx          (get @!layout-context stream-id {:width 600 :theme {} :measured {}})
          layout       (apply-layout spec raw-items (:width ctx) (:theme ctx) (:measured ctx))
          laid-out     (strip-layout-metadata (:items layout))
          ast-nodes    (ast/build-ast-tree spec laid-out)
          js-ast       (to-array
                        (map (fn [node]
                               #js {"id"           (:id node)
                                    "bottom"       (:bottom node)
                                    "height"       (:height node)
                                    "calc-height"  (:calc-height node)
                                    "layout-width" (:layout-width node)
                                    "type"         (when-let [t (:type node)]
                                                     (if (keyword? t) (name t) (str t)))
                                    "ts"           (:ts node)
                                    "unread?"      (:unread? node)
                                    "read-by"      (to-array (:read-by node []))
                                    "worker-data"  (:worker-data node)})
                             ast-nodes))
          lambda-paths (ast/collect-batch-lambda-paths ast-nodes)]
      (@!send-fn
       #js {"type"         "virtualizer:layout-ready"
            "stream-id"    stream-id
            "ast-nodes"    js-ast
            "lambda-paths" lambda-paths
            "mismeasured"  (clj->js (:mismeasured layout))}))))

(defn set-stream-items! [stream-id raw-items]
  (when-let [spec @!active-spec]
    (let [prev-items  (get @!stream-items stream-id [])
          prev-merged (reduce (fn [m it] (assoc m (:id it) (:merge-with-prev? it))) {} prev-items)
          precompiled (precompile-batch spec raw-items stream-id)
          enriched    (proto/enrich-items spec precompiled)
          seam-ids    (keep (fn [it]
                              (let [id (:id it)]
                                (when (and (contains? prev-merged id)
                                           (not= (get prev-merged id) (:merge-with-prev? it)))
                                  id)))
                            enriched)]
      (when (seq seam-ids)
        (swap! !layout-context update-in [stream-id :measured]
               (fn [m]
                 (reduce (fn [acc id]
                           (dissoc acc id (keyword id) (str id)))
                         (or m {})
                         seam-ids))))
      (swap! !stream-items assoc stream-id enriched)
      (recalculate-and-stream! stream-id))))

(defn update-layout-context! [stream-id width theme measured]
  (let [old-ctx (get @!layout-context stream-id)]
    (when (or (not= width (:width old-ctx))
              (not= theme (:theme old-ctx)))
      (pretext/flush-cache!))
    (swap! !layout-context assoc stream-id {:width width :theme theme :measured measured})
    (recalculate-and-stream! stream-id)))

(defn refresh-deferred! []
  (let [changed-ids (ast/check-deferred-components!)]
    (when (seq changed-ids)
      (doseq [stream-id (keys @!stream-items)]
        (recalculate-and-stream! stream-id)))))

(defn handle-rpc! [msg]
  (let [{:keys [op stream-id items width theme measured visible-ids scrolling?]} (js->clj msg :keywordize-keys true)]
    (case (keyword op)
      :set-items
      (set-stream-items! stream-id items)

      :update-layout-context
      (update-layout-context! stream-id width theme measured)

      :set-viewport
      (do
        (reset! ast/!visible-active-ids (set visible-ids))
        (when (ast/consume-newly-visible-dirty! visible-ids)
          (doseq [s-id (keys @!stream-items)]
            (recalculate-and-stream! s-id))))

      :set-scrolling-state
      (do
        (reset! ast/!is-scrolling? scrolling?)
        (when (and (not scrolling?) @ast/!pending-defer-check?)
          (reset! ast/!pending-defer-check? false)
          (refresh-deferred!)))

      :refresh-deferred
      (refresh-deferred!)

      nil)))
