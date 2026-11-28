(ns ^:virtualizer/skip virtualizer.spec
  (:require #?(:clj [clojure.spec.alpha :as s]
               :cljs [cljs.spec.alpha :as s])
            [clojure.string :as str]))

;; =============================================================================
;; Runtime Validation Toggle
;; =============================================================================

(defonce !validate-specs?
  (atom #?(:clj true
           :cljs (boolean js/goog.DEBUG))))

(defn set-spec-validation!
  "Enables or disables runtime spec validation for layout definitions, worker
  RPCs, batch invariants, and list props. Defaults to `goog.DEBUG` in CLJS and
  `true` in CLJ."
  [enabled?]
  (reset! !validate-specs? (boolean enabled?)))

(defn validate-specs?
  "Returns true when runtime spec validation is currently enabled."
  []
  (boolean @!validate-specs?))

;; =============================================================================
;; Primitives & Wire-Boundary Helpers
;; =============================================================================

(defn finite-number?
  "Cross-platform predicate for finite numbers (excludes NaN and +/-Infinity)."
  [x]
  (and (number? x)
       #?(:clj  (Double/isFinite (double x))
          :cljs (js/Number.isFinite x))))

(defn pos-finite?
  "Predicate for strictly positive finite numbers."
  [x]
  (and (finite-number? x) (pos? x)))

(defn nonneg-finite?
  "Predicate for non-negative finite numbers (>= 0)."
  [x]
  (and (finite-number? x) (>= x 0)))

(defn non-blank-string?
  "Predicate for strings with at least one non-whitespace character."
  [x]
  (and (string? x) (not (str/blank? x))))

(defn normalize-kw
  "Normalizes a keyword or string value to a keyword, or nil."
  [x]
  (cond
    (keyword? x) x
    (string? x)  (keyword x)
    :else        nil))

(defn kw-enum
  "Builds a spec predicate accepting either a keyword or string whose
  keywordized value is a member of `allowed` (handles postMessage coercion)."
  [allowed]
  (fn [x]
    (if-let [kw (normalize-kw x)]
      (contains? allowed kw)
      false)))

(s/def ::non-blank-string non-blank-string?)
(s/def ::finite-number finite-number?)
(s/def ::pos-finite pos-finite?)
(s/def ::nonneg-finite nonneg-finite?)
(s/def ::callable ifn?)

(s/def ::item-id
  (s/or :string non-blank-string?
        :keyword keyword?
        :number finite-number?))

(s/def ::stream-id
  (s/or :string non-blank-string?
        :keyword keyword?))

(s/def ::item-type
  (s/nilable (s/or :keyword keyword?
                   :string non-blank-string?)))

;; =============================================================================
;; Theme Metrics, Measurements & Layout Context
;; =============================================================================

(s/def :virtualizer.theme/font (s/nilable string?))
(s/def :virtualizer.theme/code-font (s/nilable string?))
(s/def :virtualizer.theme/line-height ::pos-finite)
(s/def :virtualizer.theme/code-line-height ::pos-finite)
(s/def :virtualizer.theme/row-w ::nonneg-finite)
(s/def :virtualizer.theme/content-w ::nonneg-finite)
(s/def :virtualizer.theme/text-node-w ::nonneg-finite)
(s/def :virtualizer.theme/avatar-h ::nonneg-finite)
(s/def :virtualizer.theme/header-h ::nonneg-finite)
(s/def :virtualizer.theme/seq-padding ::nonneg-finite)
(s/def :virtualizer.theme/merged-padding ::nonneg-finite)
(s/def :virtualizer.theme/media-margin ::nonneg-finite)
(s/def :virtualizer.theme/code-padding ::nonneg-finite)
(s/def :virtualizer.theme/code-padding-x ::nonneg-finite)
(s/def :virtualizer.theme/reply-banner-h ::nonneg-finite)
(s/def :virtualizer.theme/reaction-row-h ::nonneg-finite)
(s/def :virtualizer.theme/reaction-pill-h ::nonneg-finite)
(s/def :virtualizer.theme/edited-label-h ::nonneg-finite)
(s/def :virtualizer.theme/edited-label-w ::nonneg-finite)
(s/def :virtualizer.theme/text-vertical-tax ::nonneg-finite)
(s/def :virtualizer.theme/html-vertical-tax ::nonneg-finite)
(s/def :virtualizer.theme/system-event-h ::nonneg-finite)
(s/def :virtualizer.theme/virtual-divider-h ::nonneg-finite)
(s/def :virtualizer.theme/thread-pill-h ::nonneg-finite)
(s/def :virtualizer.theme/audio-player-h ::nonneg-finite)
(s/def :virtualizer.theme/poll-chrome-h ::nonneg-finite)
(s/def :virtualizer.theme/poll-option-h ::nonneg-finite)
(s/def :virtualizer.theme/quote-wrap-buffer ::nonneg-finite)

(s/def ::theme-metrics
  (s/keys :opt-un [:virtualizer.theme/font
                   :virtualizer.theme/code-font
                   :virtualizer.theme/line-height
                   :virtualizer.theme/code-line-height
                   :virtualizer.theme/row-w
                   :virtualizer.theme/content-w
                   :virtualizer.theme/text-node-w
                   :virtualizer.theme/avatar-h
                   :virtualizer.theme/header-h
                   :virtualizer.theme/seq-padding
                   :virtualizer.theme/merged-padding
                   :virtualizer.theme/media-margin
                   :virtualizer.theme/code-padding
                   :virtualizer.theme/code-padding-x
                   :virtualizer.theme/reply-banner-h
                   :virtualizer.theme/reaction-row-h
                   :virtualizer.theme/reaction-pill-h
                   :virtualizer.theme/edited-label-h
                   :virtualizer.theme/edited-label-w
                   :virtualizer.theme/text-vertical-tax
                   :virtualizer.theme/html-vertical-tax
                   :virtualizer.theme/system-event-h
                   :virtualizer.theme/virtual-divider-h
                   :virtualizer.theme/thread-pill-h
                   :virtualizer.theme/audio-player-h
                   :virtualizer.theme/poll-chrome-h
                   :virtualizer.theme/poll-option-h
                   :virtualizer.theme/quote-wrap-buffer]))

(s/def :virtualizer.measurement/height ::pos-finite)
(s/def :virtualizer.measurement/calc-height (s/nilable ::pos-finite))
(s/def :virtualizer.measurement/ast-version (s/nilable string?))

(s/def ::measurement-record
  (s/keys :req-un [:virtualizer.measurement/height]
          :opt-un [:virtualizer.measurement/calc-height
                   :virtualizer.measurement/ast-version]))

(s/def ::measurement-entry
  (s/or :height ::pos-finite
        :record ::measurement-record))

(s/def ::measured-map
  (s/nilable (s/map-of ::item-id ::measurement-entry)))

(s/def :virtualizer.ctx/width ::pos-finite)
(s/def :virtualizer.ctx/theme ::theme-metrics)
(s/def :virtualizer.ctx/measured ::measured-map)

(s/def ::layout-context
  (s/keys :req-un [:virtualizer.ctx/width :virtualizer.ctx/theme]
          :opt-un [:virtualizer.ctx/measured]))

;; =============================================================================
;; Pretext API & Measurement Contracts
;; =============================================================================

(s/def :virtualizer.pretext/prepare fn?)
(s/def :virtualizer.pretext/measure fn?)
(s/def :virtualizer.pretext/flush-cache fn?)

(s/def ::pretext-api
  (s/keys :req-un [:virtualizer.pretext/prepare :virtualizer.pretext/measure]
          :opt-un [:virtualizer.pretext/flush-cache]))

(s/def :virtualizer.pretext-res/height ::pos-finite)
(s/def :virtualizer.pretext-res/line-count (s/and integer? #(>= % 0)))
(s/def :virtualizer.pretext-res/last-line-width ::nonneg-finite)

(s/def ::pretext-measurement
  (s/keys :req-un [:virtualizer.pretext-res/height
                   :virtualizer.pretext-res/line-count
                   :virtualizer.pretext-res/last-line-width]))

;; =============================================================================
;; Pipeline Items, Layout Output & Hiccup
;; =============================================================================

(s/def ::raw-item map?)

(s/def :virtualizer.item/id ::item-id)
(s/def :virtualizer.item/raw any?)
(s/def :virtualizer.item/type ::item-type)
(s/def :virtualizer.item/ts (s/nilable ::finite-number))
(s/def :virtualizer.item/bottom ::nonneg-finite)
(s/def :virtualizer.item/height ::pos-finite)
(s/def :virtualizer.item/calc-height (s/nilable ::pos-finite))
(s/def :virtualizer.item/layout-width (s/nilable ::nonneg-finite))
(s/def :virtualizer.item/ast-version any?)
(s/def :virtualizer.item/merge-with-prev? (s/nilable boolean?))
(s/def :virtualizer.item/unread? (s/nilable boolean?))
(s/def :virtualizer.item/is-local? (s/nilable boolean?))
(s/def :virtualizer.item/is-own? (s/nilable boolean?))
(s/def :virtualizer.item/read-by (s/nilable (s/coll-of any?)))
(s/def :virtualizer.item/worker-data any?)

(s/def ::prepared-item
  (s/keys :req-un [:virtualizer.item/id]
          :opt-un [:virtualizer.item/raw
                   :virtualizer.item/type
                   :virtualizer.item/ts
                   :virtualizer.item/merge-with-prev?
                   :virtualizer.item/unread?
                   :virtualizer.item/is-local?
                   :virtualizer.item/is-own?
                   :virtualizer.item/read-by]))

(s/def ::laid-out-item
  (s/keys :req-un [:virtualizer.item/id :virtualizer.item/bottom :virtualizer.item/height]
          :opt-un [:virtualizer.item/calc-height
                   :virtualizer.item/layout-width
                   :virtualizer.item/ast-version
                   :virtualizer.item/type
                   :virtualizer.item/ts
                   :virtualizer.item/unread?
                   :virtualizer.item/is-local?
                   :virtualizer.item/is-own?
                   :virtualizer.item/read-by
                   :virtualizer.item/worker-data]))

(s/def :virtualizer.mis/id ::item-id)
(s/def :virtualizer.mis/dom ::pos-finite)
(s/def :virtualizer.mis/calc ::pos-finite)
(s/def :virtualizer.mis/diff ::finite-number)

(s/def ::mismeasured-entry
  (s/keys :req-un [:virtualizer.mis/id
                   :virtualizer.mis/dom
                   :virtualizer.mis/calc
                   :virtualizer.mis/diff]))

(s/def :virtualizer.layout-res/total ::nonneg-finite)
(s/def :virtualizer.layout-res/items (s/coll-of ::laid-out-item))
(s/def :virtualizer.layout-res/mismeasured (s/coll-of ::mismeasured-entry))

(s/def ::layout-result
  (s/keys :req-un [:virtualizer.layout-res/total :virtualizer.layout-res/items]
          :opt-un [:virtualizer.layout-res/mismeasured]))

(defn valid-hiccup-node?
  "Shallow structural predicate for a Hiccup / AST value returned by
  `:render-item-hiccup`."
  [node]
  (or (nil? node)
      (string? node)
      (number? node)
      (boolean? node)
      (seq? node)
      (and (map? node) (contains? node :tag))
      (and (vector? node)
           (pos? (count node))
           (let [head (first node)]
             (or (keyword? head)
                 (fn? head)
                 (string? head)
                 #?(:cljs (object? head)))))
      #?(:cljs (object? node))))

(s/def ::hiccup-node valid-hiccup-node?)

;; =============================================================================
;; Worker RPC & Stream Protocol Specs
;; =============================================================================

(def valid-worker-ops
  #{:set-items :update-layout-context :set-viewport :set-scrolling-state :refresh-deferred})

(s/def :virtualizer.rpc/op (kw-enum valid-worker-ops))
(s/def :virtualizer.rpc/stream-id (s/nilable ::stream-id))
(s/def :virtualizer.rpc/room-id (s/nilable ::stream-id))
(s/def :virtualizer.rpc/items (s/coll-of ::raw-item))
(s/def :virtualizer.rpc/width (s/nilable ::finite-number))
(s/def :virtualizer.rpc/theme (s/nilable map?))
(s/def :virtualizer.rpc/measured (s/nilable map?))
(s/def :virtualizer.rpc/visible-ids (s/nilable (s/coll-of ::item-id)))
(s/def :virtualizer.rpc/scrolling? boolean?)

(def rpc-specs
  "Canonical specification table for worker RPC operations handled by
  `virtualizer.worker.engine/handle-rpc!`."
  {:set-items             {:args ::rpc-set-items}
   :update-layout-context {:args ::rpc-update-layout-context}
   :set-viewport          {:args ::rpc-set-viewport}
   :set-scrolling-state   {:args ::rpc-set-scrolling-state}
   :refresh-deferred      {:args ::rpc-refresh-deferred}})

(s/def ::rpc-set-items
  (s/keys :req-un [:virtualizer.rpc/op :virtualizer.rpc/items]
          :opt-un [:virtualizer.rpc/stream-id :virtualizer.rpc/room-id]))

(s/def ::rpc-update-layout-context
  (s/keys :req-un [:virtualizer.rpc/op]
          :opt-un [:virtualizer.rpc/stream-id
                   :virtualizer.rpc/room-id
                   :virtualizer.rpc/width
                   :virtualizer.rpc/theme
                   :virtualizer.rpc/measured]))

(s/def ::rpc-set-viewport
  (s/keys :req-un [:virtualizer.rpc/op :virtualizer.rpc/visible-ids]))

(s/def ::rpc-set-scrolling-state
  (s/keys :req-un [:virtualizer.rpc/op :virtualizer.rpc/scrolling?]))

(s/def ::rpc-refresh-deferred
  (s/keys :req-un [:virtualizer.rpc/op]))

(defmulti worker-rpc-spec
  (fn [msg]
    (or (normalize-kw (:op msg)) ::unknown)))

(defmethod worker-rpc-spec :set-items [_] ::rpc-set-items)
(defmethod worker-rpc-spec :update-layout-context [_] ::rpc-update-layout-context)
(defmethod worker-rpc-spec :set-viewport [_] ::rpc-set-viewport)
(defmethod worker-rpc-spec :set-scrolling-state [_] ::rpc-set-scrolling-state)
(defmethod worker-rpc-spec :refresh-deferred [_] ::rpc-refresh-deferred)

(s/def ::worker-rpc (s/multi-spec worker-rpc-spec :op))

(s/def :virtualizer.stream/type (kw-enum #{:virtualizer:layout-ready :timeline-ready}))
(s/def :virtualizer.stream/stream-id ::stream-id)
(s/def :virtualizer.stream/room-id ::stream-id)
(s/def :virtualizer.stream/ast-nodes any?)
(s/def :virtualizer.stream/lambda-paths any?)
(s/def :virtualizer.stream/mismeasured (s/nilable (s/coll-of ::mismeasured-entry)))

(s/def ::layout-ready-message
  (s/and (s/keys :req-un [:virtualizer.stream/type
                          :virtualizer.stream/ast-nodes
                          :virtualizer.stream/lambda-paths]
                 :opt-un [:virtualizer.stream/stream-id
                          :virtualizer.stream/room-id
                          :virtualizer.stream/mismeasured])
         #(or (contains? % :stream-id) (contains? % :room-id))))

;; =============================================================================
;; Client Component (`virtualizer.core/virtualized-list`) Props Spec
;; =============================================================================

(s/def :virtualizer.list-props/items (s/nilable sequential?))
(s/def :virtualizer.list-props/items-map (s/nilable map?))
(s/def :virtualizer.list-props/render-item fn?)
(s/def :virtualizer.list-props/loading-older? (s/nilable boolean?))
(s/def :virtualizer.list-props/loading-newer? (s/nilable boolean?))
(s/def :virtualizer.list-props/older-dead? (s/nilable boolean?))
(s/def :virtualizer.list-props/newer-dead? (s/nilable boolean?))
(s/def :virtualizer.list-props/focus-mode? (s/nilable boolean?))
(s/def :virtualizer.list-props/jump-target-id (s/nilable (s/or :id ::item-id :map map?)))
(s/def :virtualizer.list-props/on-load-older (s/nilable fn?))
(s/def :virtualizer.list-props/on-load-newer (s/nilable fn?))
(s/def :virtualizer.list-props/on-return-to-live (s/nilable fn?))
(s/def :virtualizer.list-props/on-jump-live (s/nilable fn?))
(s/def :virtualizer.list-props/on-viewport-change (s/nilable fn?))
(s/def :virtualizer.list-props/on-scroll-state-change (s/nilable fn?))
(s/def :virtualizer.list-props/on-layout-context-change (s/nilable fn?))
(s/def :virtualizer.list-props/extract-metrics-fn (s/nilable fn?))
(s/def :virtualizer.list-props/default-theme-metrics (s/nilable ::theme-metrics))
(s/def :virtualizer.list-props/wrapper-class (s/nilable string?))
(s/def :virtualizer.list-props/scroll-container-class (s/nilable string?))
(s/def :virtualizer.list-props/render-measuring-sticks (s/nilable fn?))
(s/def :virtualizer.list-props/render-jump-button (s/nilable fn?))
(s/def :virtualizer.list-props/render-empty (s/nilable fn?))
(s/def :virtualizer.list-props/render-empty-state (s/nilable fn?))
(s/def :virtualizer.list-props/render-loading-overlay (s/nilable fn?))
(s/def :virtualizer.list-props/count-new-item? (s/nilable fn?))

(s/def ::list-props
  (s/keys :req-un [:virtualizer.list-props/render-item]
          :opt-un [:virtualizer.list-props/items
                   :virtualizer.list-props/items-map
                   :virtualizer.list-props/loading-older?
                   :virtualizer.list-props/loading-newer?
                   :virtualizer.list-props/older-dead?
                   :virtualizer.list-props/newer-dead?
                   :virtualizer.list-props/focus-mode?
                   :virtualizer.list-props/jump-target-id
                   :virtualizer.list-props/on-load-older
                   :virtualizer.list-props/on-load-newer
                   :virtualizer.list-props/on-return-to-live
                   :virtualizer.list-props/on-jump-live
                   :virtualizer.list-props/on-viewport-change
                   :virtualizer.list-props/on-scroll-state-change
                   :virtualizer.list-props/on-layout-context-change
                   :virtualizer.list-props/extract-metrics-fn
                   :virtualizer.list-props/default-theme-metrics
                   :virtualizer.list-props/wrapper-class
                   :virtualizer.list-props/scroll-container-class
                   :virtualizer.list-props/render-measuring-sticks
                   :virtualizer.list-props/render-jump-button
                   :virtualizer.list-props/render-empty
                   :virtualizer.list-props/render-empty-state
                   :virtualizer.list-props/render-loading-overlay
                   :virtualizer.list-props/count-new-item?]))

;; =============================================================================
;; Layout Hook Contract Table & Declarative Layout Definition
;; =============================================================================

(def default-theme-metrics
  "Baseline theme metrics used when no ruler measurements have arrived yet."
  {:font        "400 15.2px Inter, sans-serif"
   :line-height 22.8})

(def default-item-height
  "Fallback item height (px) used when neither an estimate nor DOM measurement
  yields a valid positive height."
  56.0)

(def hook-specs
  "Canonical specification table for every Virtualizer layout hook.
  Provides a data-first contract where optional hooks carry spec-compliant
  defaults."
  {:extract-id
   {:required? false
    :arity     1
    :doc       "(fn [raw-item] -> item-id) Extracts a stable unique ID from a raw item."
    :default   (fn [raw-item] (:id raw-item))}

   :precompile-item
   {:required? false
    :arity     3
    :doc       "(fn [raw-item stream-id pretext-api] -> prepared-item) Off-thread item precompilation."
    :default   (fn [raw-item _stream-id _pretext-api] raw-item)}

   :enrich-items
   {:required? false
    :arity     1
    :doc       "(fn [prepared-items] -> enriched-items) Batch-level enrichment (merging, dividers, flags)."
    :default   vec}

   :estimate-height
   {:required? true
    :arity     4
    :doc       "(fn [item width theme-metrics pretext-api] -> pos-finite) Predicts item height in px."}

   :ast-cache-key
   {:required? false
    :arity     2
    :doc       "(fn [item revision] -> cache-key) Produces an equality-comparable AST cache key."
    :default   (fn [item revision] (hash [(:raw item item) revision]))}

   :render-item-hiccup
   {:required? true
    :arity     1
    :doc       "(fn [item] -> hiccup-node) Renders item data to Hiccup AST inside the worker."}})

(def known-hook-keys
  "Canonical set of recognized layout hook keywords."
  (set (keys hook-specs)))

(defn required-hooks
  "Returns the set of strictly required layout hook keywords. When
  `:default-item-height` is supplied on a layout descriptor, `:estimate-height`
  is auto-satisfied with a constant-height estimator."
  ([] (required-hooks {}))
  ([descriptor]
   (let [base (into #{}
                    (keep (fn [[k {:keys [required?]}]]
                            (when required? k)))
                    hook-specs)]
     (if (pos-finite? (:default-item-height descriptor))
       (disj base :estimate-height)
       base))))

(s/def :virtualizer.hook/extract-id ::callable)
(s/def :virtualizer.hook/precompile-item ::callable)
(s/def :virtualizer.hook/enrich-items ::callable)
(s/def :virtualizer.hook/estimate-height ::callable)
(s/def :virtualizer.hook/ast-cache-key ::callable)
(s/def :virtualizer.hook/render-item-hiccup ::callable)

(s/def ::hooks-map
  (s/and (s/map-of keyword? ::callable)
         (s/keys :opt-un [:virtualizer.hook/extract-id
                          :virtualizer.hook/precompile-item
                          :virtualizer.hook/enrich-items
                          :virtualizer.hook/estimate-height
                          :virtualizer.hook/ast-cache-key
                          :virtualizer.hook/render-item-hiccup])))

(s/def :virtualizer.layout-def/id keyword?)
(s/def :virtualizer.layout-def/hooks ::hooks-map)
(s/def :virtualizer.layout-def/default-item-height ::pos-finite)
(s/def :virtualizer.layout-def/default-theme-metrics (s/nilable ::theme-metrics))
(s/def :virtualizer.layout-def/extract-metrics (s/nilable fn?))
(s/def :virtualizer.layout-def/render-measuring-sticks (s/nilable fn?))
(s/def :virtualizer.layout-def/meta (s/nilable map?))
(s/def :virtualizer.layout-def/strict? boolean?)

(s/def ::layout-definition
  (s/keys :req-un [:virtualizer.layout-def/id :virtualizer.layout-def/hooks]
          :opt-un [:virtualizer.layout-def/default-item-height
                   :virtualizer.layout-def/default-theme-metrics
                   :virtualizer.layout-def/extract-metrics
                   :virtualizer.layout-def/render-measuring-sticks
                   :virtualizer.layout-def/meta
                   :virtualizer.layout-def/strict?]))

;; =============================================================================
;; Validation & Audit Functions
;; =============================================================================

(defn- explain-result [spec-kw val]
  (if (s/valid? spec-kw val)
    {:valid? true :explain nil}
    {:valid?  false
     :explain (s/explain-str spec-kw val)
     :data    (s/explain-data spec-kw val)}))

(defn validate-layout-definition
  "Validates a `define-layout` descriptor map against `::layout-definition`."
  [descriptor]
  (explain-result ::layout-definition descriptor))

(defn validate-height
  "Validates a predicted or measured item height against `::pos-finite`."
  [h]
  (explain-result ::pos-finite h))

(defn validate-layout-context
  "Validates a `{:width :theme :measured}` layout context map."
  [ctx]
  (explain-result ::layout-context ctx))

(defn validate-layout-result
  "Validates the output of `virtualizer.worker.engine/apply-layout`."
  [res]
  (explain-result ::layout-result res))

(defn validate-pretext-api
  "Validates a Pretext API map (`{:prepare :measure :flush-cache}`)."
  [api]
  (explain-result ::pretext-api api))

(defn validate-worker-rpc
  "Validates an inbound worker RPC message map against `::worker-rpc`."
  [msg]
  (explain-result ::worker-rpc msg))

(defn validate-layout-ready
  "Validates an outbound worker->client layout-ready message."
  [msg]
  (explain-result ::layout-ready-message msg))

(defn validate-list-props
  "Validates the props map passed to `virtualizer.core/virtualized-list`."
  [props]
  (explain-result ::list-props props))

(defn validate-hiccup
  "Validates a value returned from `:render-item-hiccup`."
  [node]
  (explain-result ::hiccup-node node))

(defn validate-prepared-batch
  "Validates batch-level invariants on a sequence of prepared/enriched items:
  every item must be a map with a valid `:id`, and IDs must be unique across
  the batch (catching duplicate-key bugs at the source)."
  [items]
  (if-not (sequential? items)
    {:valid?       false
     :reason       :not-sequential
     :missing-ids  []
     :duplicate-ids []
     :invalid-items []}
    (let [{:keys [missing duplicates invalid]}
          (loop [idx        0
                 remaining  items
                 seen       #{}
                 missing    []
                 duplicates []
                 invalid    []]
            (if (empty? remaining)
              {:missing missing :duplicates duplicates :invalid invalid}
              (let [it (first remaining)]
                (cond
                  (not (map? it))
                  (recur (inc idx) (rest remaining) seen missing duplicates (conj invalid idx))

                  (not (s/valid? ::item-id (:id it)))
                  (recur (inc idx) (rest remaining) seen (conj missing idx) duplicates invalid)

                  :else
                  (let [id-key (str (:id it))]
                    (if (contains? seen id-key)
                      (recur (inc idx) (rest remaining) seen missing (conj duplicates (:id it)) invalid)
                      (recur (inc idx) (rest remaining) (conj seen id-key) missing duplicates invalid)))))))]
      {:valid?        (and (empty? missing) (empty? duplicates) (empty? invalid))
       :missing-ids   missing
       :duplicate-ids duplicates
       :invalid-items invalid})))

(defn audit-layout-hooks
  "Checks a layout descriptor's `:hooks` map against `hook-specs`.
  Returns `{:valid? :missing :unknown :provided :defaulted}`."
  [{:keys [hooks] :as descriptor}]
  (let [provided  (set (keys (or hooks {})))
        required  (required-hooks descriptor)
        missing   (sort (remove provided required))
        unknown   (sort (remove known-hook-keys provided))
        defaulted (sort (remove provided (remove required known-hook-keys)))]
    {:valid?    (empty? missing)
     :missing   (vec missing)
     :unknown   (vec unknown)
     :provided  (vec (sort provided))
     :defaulted (vec defaulted)}))

;; =============================================================================
;; Declarative Layout Constructor & Hook Dispatch
;; =============================================================================

(defn- warn-spec! [msg data]
  #?(:cljs (js/console.warn (str "[Virtualizer Spec] " msg) (clj->js data))
     :clj  nil))

(defn- build-effective-hooks
  [{:keys [hooks default-item-height]}]
  (let [base-hooks (or hooks {})
        fallback-h (when (pos-finite? default-item-height)
                     default-item-height)]
    (reduce-kv
     (fn [acc hook-k {:keys [default]}]
       (cond
         (contains? acc hook-k)
         acc

         (and (= hook-k :estimate-height) fallback-h)
         (assoc acc :estimate-height (fn [_item _width _theme _pretext] fallback-h))

         default
         (assoc acc hook-k default)

         :else
         acc))
     base-hooks
     hook-specs)))

(defn define-layout
  "Declares and validates a Virtualizer layout specification against
  `virtualizer.spec`, filling in spec-compliant defaults for omitted optional
  hooks.

  Options map:
  - `:id`                      (required keyword, e.g. `:paradise-timeline`)
  - `:hooks`                   (required map of `{hook-kw fn}`, where
                                `:render-item-hiccup` is required and
                                `:estimate-height` is required unless
                                `:default-item-height` is supplied)
  - `:default-item-height`     (optional positive finite px fallback; default 56.0)
  - `:default-theme-metrics`   (optional baseline theme metrics map)
  - `:extract-metrics`         (optional client ruler ResizeObserver reducer fn)
  - `:render-measuring-sticks` (optional client ruler Hiccup component fn)
  - `:meta`                    (optional arbitrary consumer metadata map)
  - `:strict?`                 (optional boolean; throws on spec or audit errors)

  Returns a normalized layout map tagged with `:virtualizer/layout? true`."
  [{:keys [id extract-metrics render-measuring-sticks meta strict?]
    user-theme :default-theme-metrics
    user-item-h :default-item-height
    :as   descriptor}]
  (let [validation (when (or (validate-specs?) strict?)
                     (validate-layout-definition descriptor))
        audit      (audit-layout-hooks descriptor)]
    (when (and validation (not (:valid? validation)))
      (let [msg (str "Invalid layout definition for " id)]
        (if strict?
          (throw (ex-info msg {:id id :explain (:explain validation)}))
          (warn-spec! msg {:id id :explain (:explain validation)}))))
    (when (seq (:missing audit))
      (let [msg (str "Layout " id " is missing required hooks: " (pr-str (:missing audit)))]
        (if strict?
          (throw (ex-info msg audit))
          (warn-spec! msg audit))))
    (when (seq (:unknown audit))
      (warn-spec! (str "Layout " id " registers unknown hooks")
                  {:id id :unknown (:unknown audit)}))
    {:virtualizer/layout?     true
     :id                      id
     :hooks                   (build-effective-hooks descriptor)
     :default-item-height     (if (pos-finite? user-item-h)
                                user-item-h
                                default-item-height)
     :default-theme-metrics   (merge default-theme-metrics user-theme)
     :extract-metrics         extract-metrics
     :render-measuring-sticks render-measuring-sticks
     :meta                    meta
     :audit                   audit
     :validation              validation}))

(defn layout?
  "Returns true if `x` is a compiled layout produced by `define-layout`."
  [x]
  (boolean (and (map? x) (:virtualizer/layout? x))))

(defn ensure-layout
  "Returns `x` unchanged when it is already a compiled layout, or compiles a
  raw descriptor map via `define-layout`."
  [x]
  (cond
    (layout? x) x
    (map? x)    (define-layout x)
    :else       (throw (ex-info "Expected a Virtualizer layout map produced by `virtualizer.spec/define-layout`"
                                {:value x}))))

(defn layout-hook
  "Resolves `hook-k` from a compiled or raw layout map, falling back to the
  spec default when present."
  [layout hook-k]
  (or (get-in layout [:hooks hook-k])
      (get layout hook-k)
      (get-in hook-specs [hook-k :default])))

(defn extract-id
  "Invokes the layout's `:extract-id` hook on `raw-item`."
  [layout raw-item]
  ((layout-hook layout :extract-id) raw-item))

(defn precompile-item
  "Invokes the layout's `:precompile-item` hook."
  [layout raw-item stream-id pretext-api]
  ((layout-hook layout :precompile-item) raw-item stream-id pretext-api))

(defn enrich-items
  "Invokes the layout's `:enrich-items` hook."
  [layout prepared-items]
  ((layout-hook layout :enrich-items) prepared-items))

(defn estimate-height
  "Invokes the layout's `:estimate-height` hook."
  [layout item width theme-metrics pretext-api]
  ((layout-hook layout :estimate-height) item width theme-metrics pretext-api))

(defn ast-cache-key
  "Invokes the layout's `:ast-cache-key` hook."
  [layout item revision]
  ((layout-hook layout :ast-cache-key) item revision))

(defn render-item-hiccup
  "Invokes the layout's `:render-item-hiccup` hook."
  [layout item]
  ((layout-hook layout :render-item-hiccup) item))
