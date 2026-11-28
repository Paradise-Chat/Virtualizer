(ns ^:virtualizer/skip virtualizer.worker.engine
  (:require [virtualizer.spec :as vspec]
            [virtualizer.worker.pretext :as pretext]
            [virtualizer.worker.ast :as ast]))

(defonce !active-spec (atom nil))
(defonce !send-fn (atom (fn [msg] (.postMessage js/self msg))))
(defonce !item-cache (atom {}))
(defonce !stream-items (atom {}))
(defonce !layout-context (atom {}))
(defonce !default-layout-context
  (atom {:width    600
         :theme    vspec/default-theme-metrics
         :measured {}}))

(defn init-engine! [spec send-fn]
  (ast/install-dom-shims!)
  (let [compiled (vspec/ensure-layout spec)]
    (reset! !active-spec compiled)
    (when-let [default-theme (:default-theme-metrics compiled)]
      (swap! !default-layout-context update :theme #(merge default-theme %))))
  (when send-fn
    (reset! !send-fn send-fn)))

(defn- dedupe-by-id [id-fn coll]
  (let [latest-by-id (reduce (fn [m item]
                               (if-let [id (id-fn item)]
                                 (assoc m id item)
                                 m))
                             {}
                             coll)
        seen         (js/Set.)]
    (persistent!
     (reduce (fn [acc item]
               (if-let [id (id-fn item)]
                 (let [k (str id)]
                   (if (.has seen k)
                     acc
                     (do
                       (.add seen k)
                       (conj! acc (get latest-by-id id item)))))
                 (conj! acc item)))
             (transient [])
             coll))))

(defn apply-layout [spec items width theme measured]
  (let [compiled   (vspec/ensure-layout spec)
        est-fn     (vspec/layout-hook compiled :estimate-height)
        fallback-h (:default-item-height compiled 50.0)
        validate?  (vspec/validate-specs?)
        safe-w     (if (and (number? width) (js/Number.isFinite width) (pos? width))
                     width
                     (:width @!default-layout-context 600))
        safe-theme (if (and (map? theme) (seq theme))
                     theme
                     (:theme @!default-layout-context vspec/default-theme-metrics))
        deduped    (dedupe-by-id :id items)
        events-seq (rseq (vec deduped))]
    (loop [evs         events-seq
           total       0.0
           acc         ()
           mismeasured []]
      (if (seq evs)
        (let [item       (first evs)
              id         (:id item)
              raw-meas   (or (get measured id)
                             (get measured (keyword id))
                             (get measured (str id))
                             (when (keyword? id) (get measured (name id))))
              measured-h (when (and (number? raw-meas) (js/Number.isFinite raw-meas) (pos? raw-meas))
                           raw-meas)
              raw-calc   (est-fn item safe-w safe-theme pretext/pretext-api)
              valid-h?   (and (number? raw-calc) (js/Number.isFinite raw-calc) (pos? raw-calc))
              _          (when (and validate? (not valid-h?))
                           (js/console.warn "[Virtualizer Spec] Invalid estimate-height return for item"
                                            id raw-calc (:explain (vspec/validate-height raw-calc))))
              calc-h     (if valid-h?
                           raw-calc
                           (or measured-h fallback-h))
              diff       (when measured-h (- measured-h calc-h))
              bad?       (and diff (> (js/Math.abs diff) 0.75))
              h          (if bad? measured-h calc-h)]
          (recur (next evs)
                 (+ total h)
                 (conj acc (assoc item :bottom total :height h :calc-height calc-h :layout-width safe-w))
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
  (let [compiled      (vspec/ensure-layout spec)
        extract-id-fn (vspec/layout-hook compiled :extract-id)
        precompile-fn (vspec/layout-hook compiled :precompile-item)
        deduped       (dedupe-by-id extract-id-fn raw-items)]
    (mapv (fn [raw-item]
            (let [id     (extract-id-fn raw-item)
                  cached (get @!item-cache id)]
              (if (and cached (= (:raw cached) raw-item))
                cached
                (let [compiled-item (-> (precompile-fn raw-item stream-id pretext/pretext-api)
                                        (assoc :raw raw-item))]
                  (swap! !item-cache assoc id compiled-item)
                  (when (contains? @!layout-context stream-id)
                    (swap! !layout-context update-in [stream-id :measured] dissoc id (keyword id) (str id)))
                  compiled-item))))
          deduped)))

(defn strip-layout-metadata [items]
  (mapv #(dissoc % :pretext-prep :measured) items))

(defn recalculate-and-stream! [stream-id]
  (when-let [spec @!active-spec]
    (let [raw-items    (get @!stream-items stream-id [])
          default-ctx  @!default-layout-context
          stream-ctx   (get @!layout-context stream-id)
          eff-width    (or (:width stream-ctx) (:width default-ctx) 600)
          eff-theme    (let [t (:theme stream-ctx)]
                         (if (and (map? t) (seq t))
                           t
                           (or (:theme default-ctx) {:font "400 15.2px Inter, sans-serif" :line-height 22.8})))
          eff-measured (or (:measured stream-ctx) (:measured default-ctx) {})
          layout       (apply-layout spec raw-items eff-width eff-theme eff-measured)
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
                                    "is-local?"    (boolean (:is-local? node))
                                    "is-own?"      (boolean (:is-own? node))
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
    (let [compiled     (vspec/ensure-layout spec)
          enrich-fn    (vspec/layout-hook compiled :enrich-items)
          eff-id       (or stream-id "default")
          prev-items   (get @!stream-items eff-id [])
          prev-merged  (reduce (fn [m it] (assoc m (:id it) (:merge-with-prev? it))) {} prev-items)
          precompiled  (precompile-batch compiled raw-items eff-id)
          raw-enriched (enrich-fn precompiled)
          _            (when (vspec/validate-specs?)
                         (let [batch-check (vspec/validate-prepared-batch raw-enriched)]
                           (when-not (:valid? batch-check)
                             (js/console.warn "[Virtualizer Spec] Enriched batch invariant violation"
                                              (clj->js batch-check)))))
          enriched     (dedupe-by-id :id raw-enriched)
          seam-ids     (keep (fn [it]
                               (let [id (:id it)]
                                 (when (and (contains? prev-merged id)
                                            (not= (get prev-merged id) (:merge-with-prev? it)))
                                   id)))
                             enriched)]
      (when (and (seq seam-ids) (contains? @!layout-context eff-id))
        (swap! !layout-context update-in [eff-id :measured]
               (fn [m]
                 (reduce (fn [acc id]
                           (dissoc acc id (keyword id) (str id)))
                         (or m {})
                         seam-ids))))
      (swap! !stream-items assoc eff-id enriched)
      (recalculate-and-stream! eff-id))))

(defn update-layout-context! [stream-id width theme measured]
  (let [eff-id  (or stream-id "default")
        old-ctx (get @!layout-context eff-id @!default-layout-context)
        safe-w  (if (and (number? width) (js/Number.isFinite width) (pos? width))
                  width
                  (:width old-ctx 600))
        safe-t  (if (and (map? theme) (seq theme))
                  theme
                  (:theme old-ctx {:font "400 15.2px Inter, sans-serif" :line-height 22.8}))
        safe-m  (or measured {})]
    (when (or (not= safe-w (:width old-ctx))
              (not= safe-t (:theme old-ctx)))
      (pretext/flush-cache!))
    (reset! !default-layout-context {:width safe-w :theme safe-t :measured safe-m})
    (swap! !layout-context assoc eff-id {:width safe-w :theme safe-t :measured safe-m})
    (if (contains? @!stream-items eff-id)
      (recalculate-and-stream! eff-id)
      (doseq [s-id (keys @!stream-items)]
        (swap! !layout-context assoc s-id {:width safe-w :theme safe-t :measured safe-m})
        (recalculate-and-stream! s-id)))))

(defn refresh-deferred! []
  (let [changed-ids (ast/check-deferred-components!)]
    (when (seq changed-ids)
      (doseq [stream-id (keys @!stream-items)]
        (recalculate-and-stream! stream-id)))))

(defn handle-rpc! [msg]
  (let [parsed (js->clj msg :keywordize-keys true)
        {:keys [op stream-id room-id items width theme measured visible-ids scrolling?]} parsed
        eff-stream-id (or stream-id room-id "default")]
    (when (vspec/validate-specs?)
      (let [{:keys [valid? explain]} (vspec/validate-worker-rpc parsed)]
        (when-not valid?
          (js/console.warn "[Virtualizer Spec] Invalid worker RPC" (pr-str op) explain))))
    (case (keyword op)
      :set-items
      (set-stream-items! eff-stream-id items)

      :update-layout-context
      (update-layout-context! eff-stream-id width theme measured)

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
