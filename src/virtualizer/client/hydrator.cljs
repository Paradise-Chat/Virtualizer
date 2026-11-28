(ns ^:virtualizer/skip virtualizer.client.hydrator
  (:require [clojure.string :as str]
            [goog.object :as gobj]
            ["react" :as react]
            [reagent.core :as r]
            [virtualizer.registry :as reg]))

(defonce !shallow-cache #js {})
(defonce !kw-cache #js {})
(defonce !kebab-cache #js {})
(defonce !gen-fn-cache #js {})
(defonce !tag-cache #js {})
(defonce !react-tree-cache #js {})
(defonce !void-elements
  #js {"br" true "hr" true "img" true "input" true "meta" true "link" true
       "area" true "base" true "col" true "embed" true "param" true
       "source" true "track" true "wbr" true
       "BR" true "HR" true "IMG" true "INPUT" true})

(defn fast-camel->kebab [s]
  (if-some [cached (gobj/get !kebab-cache s)]
    cached
    (let [res (str/lower-case (str/replace (name s) #"([a-z])([A-Z])" "$1-$2"))]
      (gobj/set !kebab-cache s res)
      res)))

(defn fast-keyword [k]
  (if-some [cached (gobj/get !kw-cache k)]
    cached
    (let [kw (keyword k)]
      (gobj/set !kw-cache k kw)
      kw)))

(defn get-gen-fn [raw-ptr]
  (let [k (if (string? raw-ptr) raw-ptr (str raw-ptr))]
    (if-some [cached (gobj/get !gen-fn-cache k)]
      cached
      (let [clean-n (cond
                      (.startsWith k ":fn/") (.substring k 4)
                      (.startsWith k "fn/")  (.substring k 3)
                      (.startsWith k ":")    (.substring k 1)
                      :else                  k)
            kw-ptr  (keyword "fn" clean-n)
            gen-fn  (get @reg/!anon-fns kw-ptr)]
        (gobj/set !gen-fn-cache k gen-fn)
        gen-fn))))

(defn fast-env-hydrate [raw-env]
  (let [m        (transient {})
        keys-arr (js/Object.keys raw-env)
        len      (.-length keys-arr)]
    (loop [i 0]
      (when (< i len)
        (let [k (aget keys-arr i)]
          (assoc! m (fast-keyword k) (gobj/get raw-env k))
          (recur (inc i)))))
    (persistent! m)))

(declare compile-lambda)

(defn fast-js->clj [x]
  (if-not x
    x
    (cond
      (or (string? x) (number? x) (boolean? x) (fn? x) (keyword? x) (symbol? x) (instance? js/Date x))
      x

      (js/Array.isArray x)
      (let [len (.-length x)
            arr (js/Array. len)]
        (loop [i 0]
          (if (< i len)
            (do
              (aset arr i (fast-js->clj (aget x i)))
              (recur (inc i)))
            (vec arr))))

      (and (identical? (js* "typeof ~{}" x) "object")
           (not (coll? x)))
      (if (or (gobj/get x "$fn_ptr") (gobj/get x "$fn-ptr"))
        (compile-lambda x)
        (let [keys-arr (js/Object.keys x)
              len      (.-length keys-arr)]
          (loop [i 0
                 m (transient {})]
            (if (< i len)
              (let [raw-k (aget keys-arr i)
                    val   (fast-js->clj (gobj/get x raw-k))]
                (recur (inc i) (assoc! m (fast-keyword raw-k) val)))
              (persistent! m)))))

      (vector? x) (mapv fast-js->clj x)
      (map? x)    (reduce-kv (fn [m k v] (assoc m k (fast-js->clj v))) {} x)
      (coll? x)   (map fast-js->clj x)
      :else       x)))

(defn compile-lambda [target]
  (if (fn? target)
    target
    (let [fn-id     (reg/extract-fn-ptr target)
          raw-env   (reg/extract-fn-env target)
          env-map   (if raw-env (fast-js->clj raw-env) {})
          target-fn (reg/resolve-anon-fn fn-id)]
      (if target-fn
        (let [compiled (fn [& runtime-args]
                         (let [res (apply target-fn env-map runtime-args)]
                           (if (fn? res)
                             (apply res runtime-args)
                             res)))]
          (gobj/set compiled "$fn_ptr" (str fn-id))
          (gobj/set compiled "$env" env-map)
          compiled)
        (fn [& _]
          (js/console.error "[Virtualizer Hydrator] Unresolved $fn_ptr:" fn-id))))))


(defn resolve-react-type [type-str]
  (if-some [cached (gobj/get !tag-cache type-str)]
    (if (keyword? cached)
      (or (:fn (get @reg/!active-overrides cached))
          (get @reg/!components cached)
          "div")
      cached)
    (cond
      (identical? type-str "<>")
      (do
        (gobj/set !tag-cache type-str react/Fragment)
        react/Fragment)

      (.startsWith type-str "comp:")
      (let [kw (fast-keyword (subs type-str 5))]
        (gobj/set !tag-cache type-str kw)
        (or (:fn (get @reg/!active-overrides kw))
            (get @reg/!components kw)
            "div"))

      :else
      (do
        (gobj/set !tag-cache type-str type-str)
        type-str))))

(declare pojo->react)

(defn- push-react-child! [target-arr raw-child]
  (when (some? raw-child)
    (if (js/Array.isArray raw-child)
      (loop [i   0
             len (.-length raw-child)]
        (when (< i len)
          (push-react-child! target-arr (aget raw-child i))
          (recur (inc i) len)))
      (let [rendered (pojo->react raw-child)]
        (if (js/Array.isArray rendered)
          (loop [i   0
                 len (.-length rendered)]
            (when (< i len)
              (.push target-arr (aget rendered i))
              (recur (inc i) len)))
          (when (some? rendered)
            (.push target-arr rendered)))))))

(defn pojo->react [node]
  (if-not node
    nil
    (cond
      (or (string? node) (number? node) (boolean? node)) node

      (js/Array.isArray node)
      (let [out #js []]
        (push-react-child! out node)
        out)

      (object? node)
      (let [type-val   (gobj/get node "type")
            raw-props  (gobj/get node "props")
            kids       (gobj/get node "children")
            react-type (resolve-react-type type-val)]
        (if (fn? react-type)
          (let [clj-props (when raw-props (fast-js->clj raw-props))
                base-arr  (js/Array. react-type)]
            (when clj-props (.push base-arr clj-props))
            (when kids (push-react-child! base-arr kids))
            (r/as-element (vec base-arr)))
          (let [args #js [react-type raw-props]]
            (when (and kids (not (gobj/get !void-elements (if (string? react-type) react-type ""))))
              (push-react-child! args kids))
            (.apply react/createElement nil args))))

      :else node)))


(defn get-cached-react-tree [id pojo]
  (if-not pojo
    nil
    (let [cache-entry (aget !react-tree-cache id)
          ast-version (gobj/get pojo "ast-version")]
      (if (and cache-entry (identical? ast-version (.-version cache-entry)))
        (.-tree cache-entry)
        (let [new-tree (pojo->react pojo)]
          (aset !react-tree-cache id #js {:version ast-version :tree new-tree})
          new-tree)))))

(defn hydrate-by-paths!
  ([ast-root paths]
   (hydrate-by-paths! ast-root paths nil))
  ([ast-root paths reused-idxs]
   (when (and ast-root paths)
     (let [len (.-length paths)]
       (loop [i 0]
         (when (< i len)
           (let [path     (aget paths i)
                 path-len (.-length path)]
             (when (and (pos? path-len)
                        (not (and reused-idxs (gobj/get reused-idxs (aget path 0)))))
               (let [last-idx (dec path-len)
                     parent   (loop [curr ast-root
                                     p    0]
                                (if (and curr (< p last-idx))
                                  (recur (gobj/get curr (aget path p)) (inc p))
                                  curr))]
                 (when parent
                   (let [last-key (aget path last-idx)
                         target   (gobj/get parent last-key)]
                     (when (and target (not (fn? target)) (reg/extract-fn-ptr target))
                       (gobj/set parent last-key (compile-lambda target))))))))
           (recur (inc i))))))))

(defn hydrate-stream-batch! [ast-nodes lambda-paths]
  (let [len         (.-length ast-nodes)
        reused-idxs #js {}
        compiled    (js/Array. len)]
    (loop [i 0]
      (when (< i len)
        (let [layout-node (aget ast-nodes i)
              id          (gobj/get layout-node "id")
              wd          (gobj/get layout-node "worker-data")
              ast-ver     (when wd (gobj/get wd "ast-version"))
              cached-wrap (when id (gobj/get !shallow-cache id))]
          (when (and cached-wrap
                     (some? ast-ver)
                     (= ast-ver (.-astVersion cached-wrap)))
            (gobj/set layout-node "worker-data" (.-workerData cached-wrap))
            (gobj/set reused-idxs i true)))
        (recur (inc i))))
    (hydrate-by-paths! ast-nodes lambda-paths reused-idxs)
    (loop [i 0]
      (when (< i len)
        (let [layout-node (aget ast-nodes i)
              id          (gobj/get layout-node "id")
              wd          (gobj/get layout-node "worker-data")
              ast-ver     (when wd (gobj/get wd "ast-version"))
              bottom      (gobj/get layout-node "bottom")
              height      (gobj/get layout-node "height")
              calc-h      (gobj/get layout-node "calc-height")
              layout-w    (gobj/get layout-node "layout-width")
              unread?     (gobj/get layout-node "unread?")
              is-local?   (boolean (gobj/get layout-node "is-local?"))
              is-own?     (boolean (gobj/get layout-node "is-own?"))
              send-state  (when-let [ss (gobj/get layout-node "send-state")]
                            (if (keyword? ss) ss (fast-keyword (str ss))))
              cached-wrap (when id (gobj/get !shallow-cache id))
              prev-map    (when cached-wrap (.-wrapped cached-wrap))
              final-node  (if (and prev-map
                                   (identical? wd (:worker-data prev-map))
                                   (= bottom (:bottom prev-map))
                                   (= height (:height prev-map))
                                   (= calc-h (:calc-height prev-map))
                                   (= layout-w (:layout-width prev-map))
                                   (= unread? (:unread? prev-map))
                                   (= is-local? (:is-local? prev-map))
                                   (= is-own? (:is-own? prev-map))
                                   (= send-state (:send-state prev-map)))
                            prev-map
                            (let [wrapped {:id           id
                                           :type         (when-let [t (gobj/get layout-node "type")]
                                                           (cond
                                                             (keyword? t) t
                                                             (string? t)  (fast-keyword t)
                                                             (object? t)  (when-let [n (.-name t)] (fast-keyword n))
                                                             :else        nil))
                                           :ts           (gobj/get layout-node "ts")
                                           :bottom       bottom
                                           :height       height
                                           :calc-height  calc-h
                                           :layout-width layout-w
                                           :ast-version  ast-ver
                                           :unread?      unread?
                                           :is-local?    is-local?
                                           :is-own?      is-own?
                                           :send-state   send-state
                                           :read-by      (gobj/get layout-node "read-by")
                                           :worker-data  wd}]
                              (when id
                                (gobj/set !shallow-cache id #js {:astVersion ast-ver
                                                                 :workerData wd
                                                                 :wrapped    wrapped}))
                              wrapped))]
          (aset compiled i final-node)
          (recur (inc i)))))
    (vec compiled)))

(defonce !streams (r/atom {}))

(defn sanitize-dispatch-context
  "Re-frame interceptor `:before` fn that converts JS payloads emitted by
   lifted worker lambdas into ClojureScript data before handlers execute."
  [context]
  (update-in context [:coeffects :event] fast-js->clj))

(defn ingest-stream-batch!
  "Hydrates a worker AST batch and stores it reactively under `[stream-id (keyword source)]`."
  [stream-id source ast-nodes paths]
  (let [compiled (hydrate-stream-batch! ast-nodes paths)]
    (swap! !streams assoc-in [stream-id (keyword source)] compiled)
    compiled))

(defn get-stream
  "Returns the hydrated vector for `[stream-id (keyword source)]`, defaulting to `[]`."
  [stream-id source]
  (get-in @!streams [stream-id (keyword source)] []))

(defn get-stream-sources
  "Returns the map of `{source -> hydrated-items}` for `stream-id`."
  [stream-id]
  (get @!streams stream-id {}))

(defn clear-stream!
  "Removes all sources (or a single `source`) for `stream-id` from `!streams`."
  ([stream-id]
   (swap! !streams dissoc stream-id))
  ([stream-id source]
   (swap! !streams update stream-id dissoc (keyword source))))

(defn clear-all-streams!
  "Clears all hydrated streams (e.g. on logout or account switch)."
  []
  (reset! !streams {}))

(defn render-virtual-tile [layout-node]
  (let [id         (:id layout-node)
        pojo       (:worker-data layout-node)
        react-tree (get-cached-react-tree id pojo)]
    (react/createElement "div"
                         #js {:key           id
                              :data-event-id id
                              :style         #js {:width "100%"}}
                         react-tree)))
