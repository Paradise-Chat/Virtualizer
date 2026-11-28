(ns ^:virtualizer/skip virtualizer.worker.ast
  (:require [virtualizer.worker.dom-shim :as dom-shim]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [goog.object :as gobj]
            [virtualizer.spec :as vspec]))

(def install-dom-shims! dom-shim/install-dom-shims!)
(defonce !ast-node-cache (atom {}))
(defonce !deferred-component-cache (atom {}))
(defonce !current-event-id (atom nil))
(defonce !visible-active-ids (atom #{}))
(defonce !is-scrolling? (atom false))
(defonce !pending-defer-check? (atom false))
(defonce !item-revisions (atom {}))
(defonce !cache-epoch (atom 0))

(defonce !dirty-offscreen-ids (atom #{}))

(defn flush-ast-cache! []
  (swap! !cache-epoch inc)
  (reset! !ast-node-cache {})
  (reset! !deferred-component-cache {})
  (reset! !dirty-offscreen-ids #{})
  (reset! !pending-defer-check? false)
  (reset! !item-revisions {}))

(defn strip-fns [form]
  (walk/postwalk
   (fn [x]
     (if (or (fn? x) (= "function" (goog/typeOf x)))
       :fn
       x))
   form))

(defn- eval-defer-chain [comp-fn args]
  (loop [f   comp-fn
         a   args
         hop 0]
    (let [raw-res (apply f a)
          res     (if (fn? raw-res) (apply raw-res a) raw-res)]
      (if (and (< hop 6)
               (vector? res)
               (fn? (first res))
               (or (.-$defer_boundary (first res))
                   (gobj/get (first res) "$defer_boundary")))
        (recur (first res) (rest res) (inc hop))
        res))))

(defn check-deferred-components! []
  (if @!is-scrolling?
    (do
      (reset! !pending-defer-check? true)
      #{})
    (let [visible-changed (transient #{})
          active-ids      @!visible-active-ids]
      (doseq [[e-id deferreds] @!deferred-component-cache]
        (let [changed? (atom false)]
          (doseq [{:keys [comp-fn args last-result]} deferreds]
            (when-not @changed?
              (try
                (let [new-result (eval-defer-chain comp-fn args)
                      stripped   (strip-fns new-result)]
                  (when (not= stripped last-result)
                    (reset! changed? true)))
                (catch :default e
                  (js/console.warn "Deferred evaluation error:" e)))))
          (when @changed?
            (swap! !item-revisions update e-id (fnil inc 0))
            (swap! !ast-node-cache dissoc e-id)
            (swap! !deferred-component-cache dissoc e-id)
            (if (or (empty? active-ids) (contains? active-ids e-id))
              (conj! visible-changed e-id)
              (swap! !dirty-offscreen-ids conj e-id)))))
      (persistent! visible-changed))))

(defn consume-newly-visible-dirty! [visible-ids]
  (let [vis-set (set visible-ids)
        dirty   @!dirty-offscreen-ids
        hit     (some vis-set dirty)]
    (when hit
      (swap! !dirty-offscreen-ids #(reduce disj % vis-set)))
    (boolean hit)))

(defn camel-case [s]
  (if (string? s)
    (str/replace s #"-([a-z])" (fn [[_ c]] (str/upper-case c)))
    s))


(defn- attach-meta-key [node meta-key]
  (if (and (some? meta-key) (vector? node))
    (with-meta node (assoc (meta node) :key meta-key))
    node))

(defn expand-hiccup [node]
  (let [meta-key (:key (meta node))]
    (cond
      (and (map? node) (contains? node :tag))
      (let [tag     (:tag node)
            attrs   (:attrs node)
            content (:content node)
            kids    (cond
                      (nil? content) []
                      (sequential? content) content
                      :else [content])]
        (attach-meta-key
         (if attrs
           (expand-hiccup (into [tag attrs] kids))
           (expand-hiccup (into [tag] kids)))
         meta-key))

      (and (vector? node) (string? (first node)) (str/starts-with? (first node) "comp:"))
      (let [tag        (first node)
            has-attrs? (map? (second node))
            attrs      (if has-attrs? (second node) nil)
            children   (if has-attrs? (drop 2 node) (drop 1 node))]
        (attach-meta-key
         (if attrs
           (into [tag attrs] (map expand-hiccup children))
           (into [tag] (map expand-hiccup children)))
         meta-key))

      (and (vector? node) (fn? (first node)))
      (let [comp-fn        (first node)
            react-boundary (or (.-$react_boundary comp-fn) (gobj/get comp-fn "$react_boundary"))
            defer-boundary (or (.-$defer_boundary comp-fn) (gobj/get comp-fn "$defer_boundary"))]
        (if react-boundary
          (let [has-attrs? (map? (second node))
                attrs      (if has-attrs? (second node) nil)
                children   (if has-attrs? (drop 2 node) (drop 1 node))]
            (attach-meta-key
             (if attrs
               (into [react-boundary attrs] (map expand-hiccup children))
               (into [react-boundary] (map expand-hiccup children)))
             meta-key))
          (let [args         (rest node)
                final-result (if defer-boundary
                               (eval-defer-chain comp-fn args)
                               (let [raw-res (apply comp-fn args)]
                                 (if (fn? raw-res) (apply raw-res args) raw-res)))]
            (when (and defer-boundary @!current-event-id)
              (swap! !deferred-component-cache update @!current-event-id
                     (fnil conj [])
                     {:comp-fn comp-fn :args args :last-result (strip-fns final-result)}))
            (attach-meta-key (expand-hiccup final-result) meta-key))))

      (and (vector? node) (keyword? (first node)))
      (let [tag        (first node)
            has-attrs? (map? (second node))
            attrs      (if has-attrs? (second node) nil)
            children   (if has-attrs? (drop 2 node) (drop 1 node))]
        (attach-meta-key
         (if attrs
           (into [tag attrs] (map expand-hiccup children))
           (into [tag] (map expand-hiccup children)))
         meta-key))

      (seq? node)
      (doall (map expand-hiccup node))

      :else node)))


(defn get-fn-ptr [v]
  (when (some? v)
    (cond
      (map? v)
      (or (:$fn_ptr v) (:$fn-ptr v) (get v "$fn_ptr") (get v "$fn-ptr"))

      (or (fn? v) (object? v))
      (or (.-$fn_ptr v) (gobj/get v "$fn_ptr") (gobj/get v "$fn-ptr"))

      :else nil)))

(defn get-fn-env [v]
  (when (some? v)
    (cond
      (map? v)
      (or (:$env v) (get v "$env"))

      (or (fn? v) (object? v))
      (or (.-$env v) (gobj/get v "$env"))

      :else nil)))

(defn serialize-env [x]
  (cond
    (nil? x) nil

    (or (string? x) (number? x) (boolean? x)) x

    (keyword? x)
    (if-let [ns-str (namespace x)]
      (str ns-str "/" (name x))
      (name x))

    (symbol? x) (str x)

    (some? (get-fn-ptr x))
    (let [ptr       (get-fn-ptr x)
          env       (get-fn-env x)
          fn-str    (str ptr)
          clean-ptr (if (str/starts-with? fn-str ":")
                      (subs fn-str 1)
                      fn-str)]
      #js {"$fn_ptr" clean-ptr
           "$env"    (serialize-env (or env {}))})

    (fn? x) nil

    (map? x)
    (let [out #js {}]
      (doseq [[k v] x]
        (when-not (or (identical? k :pretext-prep)
                      (identical? k :worker-pojo)
                      (identical? k :pre-compiled-hiccup))
          (let [k-str (if (keyword? k)
                        (if-let [ns-str (namespace k)]
                          (str ns-str "/" (name k))
                          (name k))
                        (str k))]
            (gobj/set out k-str (serialize-env v)))))
      out)

    (or (vector? x) (seq? x) (set? x) (coll? x))
    (let [out #js []]
      (doseq [elem x]
        (.push out (serialize-env elem)))
      out)

    (js/Array.isArray x)
    (.map x serialize-env)

    (object? x)
    (let [out      #js {}
          keys-arr (js/Object.keys x)
          len      (.-length keys-arr)]
      (loop [i 0]
        (when (< i len)
          (let [k (aget keys-arr i)]
            (gobj/set out k (serialize-env (gobj/get x k)))
            (recur (inc i)))))
      out)

    :else x))


(defn process-props
  ([attrs]
   (process-props attrs false))
  ([attrs is-comp?]
   (let [js-props #js {}
         safe-val (fn sanitize [v]
                    (cond
                      (fn? v)     (if-let [bound (or (.-$react_boundary v) (gobj/get v "$react_boundary"))]
                                    bound
                                    v)
                      (map? v)    (if (some? (get-fn-ptr v))
                                    v
                                    (reduce-kv (fn [m k val] (assoc m k (sanitize val))) {} v))
                      (vector? v) (mapv sanitize v)
                      (seq? v)    (map sanitize v)
                      :else       v))
         process-kv (fn [k-name raw-v]
                      (let [v           (safe-val raw-v)
                            is-handler? (boolean (re-find #"^on(?:-[a-z]|[A-Z])" k-name))
                            prop-key    (if is-comp? k-name (camel-case k-name))]
                        (cond
                          is-handler?
                          (when-let [ptr (get-fn-ptr v)]
                            (let [env       (get-fn-env v)
                                  fn-str    (str ptr)
                                  clean-ptr (if (str/starts-with? fn-str ":")
                                              (subs fn-str 1)
                                              fn-str)]
                              (aset js-props prop-key #js {"$fn_ptr" clean-ptr
                                                           "$env"    (serialize-env (or env {}))})))

                          (and (= k-name "style") (not is-comp?))
                          (let [style-obj #js {}
                                style-map (if (map? v) v (js->clj v))]
                            (doseq [[sk sv] style-map]
                              (aset style-obj (camel-case (name sk)) sv))
                            (aset js-props "style" style-obj))

                          (and (or (= k-name "class") (= k-name "className")) (not is-comp?))
                          (aset js-props "className" (if (coll? v) (str/join " " v) v))

                          (and (not is-comp?)
                               (str/includes? k-name "-")
                               (not (str/starts-with? k-name "data-"))
                               (not (str/starts-with? k-name "aria-")))
                          (aset js-props (camel-case k-name) (serialize-env v))

                          :else
                          (aset js-props k-name (serialize-env v)))))]
     (if (map? attrs)
       (doseq [[k v] attrs]
         (process-kv (name k) v))
       (when (object? attrs)
         (let [keys-arr (js/Object.keys attrs)
               len      (.-length keys-arr)]
           (loop [i 0]
             (when (< i len)
               (let [k (aget keys-arr i)]
                 (process-kv k (gobj/get attrs k))
                 (recur (inc i))))))))
     js-props)))

(declare hiccup->pojo)

(defn- push-pojo-child! [out-arr child]
  (when (some? child)
    (if (seq? child)
      (doseq [c child]
        (push-pojo-child! out-arr c))
      (let [pojo (hiccup->pojo child)]
        (if (js/Array.isArray pojo)
          (loop [i   0
                 len (.-length pojo)]
            (when (< i len)
              (.push out-arr (aget pojo i))
              (recur (inc i) len)))
          (when (some? pojo)
            (.push out-arr pojo)))))))

(defn- children->pojo-array [children]
  (let [out #js []]
    (doseq [c children]
      (push-pojo-child! out c))
    out))

(defn hiccup->pojo [node]
  (cond
    (nil? node)     nil
    (boolean? node) node

    (vector? node)
    (if (or (keyword? (first node))
            (and (string? (first node)) (.startsWith (first node) "comp:"))
            (fn? (first node))
            (= "<>" (first node))
            (and (object? (first node)) (not (string? (first node)))))
      (let [tag-kw   (first node)
            tag-name (cond
                       (keyword? tag-kw) (name tag-kw)
                       (string? tag-kw)  tag-kw
                       (fn? tag-kw)      (if-let [bound (or (.-$react_boundary tag-kw) (gobj/get tag-kw "$react_boundary"))]
                                           bound
                                           (if-let [ptr (get-fn-ptr tag-kw)]
                                             (str "comp:" (if (keyword? ptr) (subs (str ptr) 1) (str ptr)))
                                             (or (.-displayName tag-kw) (.-name tag-kw) "unknown-fn")))
                       (object? tag-kw)  (if-let [ptr (get-fn-ptr tag-kw)]
                                           (str "comp:" (if (keyword? ptr) (subs (str ptr) 1) (str ptr)))
                                           (or (.-displayName tag-kw) (.-name tag-kw) "unknown-object"))
                       :else             "div")
            is-comp? (or (and (keyword? tag-kw) (= (namespace tag-kw) "comp"))
                         (and (string? tag-name) (.startsWith tag-name "comp:")))
            [tag & classes] (if is-comp?
                              [tag-name]
                              (str/split tag-name #"\."))
            has-attrs? (map? (second node))
            attrs      (if has-attrs? (second node) {})
            meta-key   (:key (meta node))
            children   (if has-attrs? (drop 2 node) (drop 1 node))
            js-props   (process-props attrs is-comp?)
            ]
        (when (and (some? meta-key) (nil? (gobj/get js-props "key")))
          (aset js-props "key" (str meta-key)))
        (when (seq classes)
          (let [existing       (gobj/get js-props "className")
                joined-classes (str/join " " classes)
                final-class    (if existing (str joined-classes " " existing) joined-classes)]
            (aset js-props "className" final-class)))
        #js {:type     (cond
                         is-comp?     (if (.startsWith tag "comp:") tag (str "comp:" tag))
                         (empty? tag) "div"
                         :else        tag)
             :props    (if (zero? (alength (js/Object.keys js-props))) nil js-props)
             :children (children->pojo-array children)})
      (children->pojo-array node))

    (seq? node)    (children->pojo-array node)
    (string? node) node
    (number? node) (str node)

    (object? node)
    (if (gobj/containsKey node "_owner")
      (let [raw-props (.-props node)
            children  (gobj/get raw-props "children")
            js-props  (process-props raw-props)]
        (js/Reflect.deleteProperty js-props "children")
        #js {:type     (.-type node)
             :props    (if (zero? (alength (js/Object.keys js-props))) nil js-props)
             :children (cond
                         (array? children) (.map children hiccup->pojo)
                         (some? children)  #js [(hiccup->pojo children)]
                         :else             #js [])})
      node)

    :else ""))



(defn extract-lambda-paths [js-ast]
  (let [paths #js []]
    (letfn [(crawl [obj current-path]
              (when (and obj (not (string? obj)) (not (number? obj)) (not (boolean? obj)))
                (if (or (gobj/get obj "$fn_ptr") (gobj/get obj "$fn-ptr"))
                  (do
                    (.push paths current-path)
                    (when-let [env (gobj/get obj "$env")]
                      (let [env-path (.slice current-path)]
                        (.push env-path "$env")
                        (crawl env env-path))))
                  (if (js/Array.isArray obj)
                    (loop [i   0
                           len (.-length obj)]
                      (when (< i len)
                        (let [next-path (.slice current-path)]
                          (.push next-path i)
                          (crawl (aget obj i) next-path))
                        (recur (inc i) len)))
                    (let [keys-arr (js/Object.keys obj)
                          len      (.-length keys-arr)]
                      (loop [i 0]
                        (when (< i len)
                          (let [k         (aget keys-arr i)
                                next-path (.slice current-path)]
                            (.push next-path k)
                            (crawl (gobj/get obj k) next-path))
                          (recur (inc i)))))))))]
      (crawl js-ast #js [])
      (.reverse paths)
      paths)))



(defn collect-batch-lambda-paths [ast-nodes]
  (let [out #js []
        n   (count ast-nodes)]
    (loop [idx (dec n)]
      (when (>= idx 0)
        (let [node       (nth ast-nodes idx)
              item-paths (:lambda-paths node)]
          (when item-paths
            (let [plen (.-length item-paths)]
              (loop [j 0]
                (when (< j plen)
                  (let [sub-p     (aget item-paths j)
                        full-path (.concat #js [idx "worker-data"] sub-p)]
                    (.push out full-path)
                    (recur (inc j))))))))
        (recur (dec idx))))
    out))

(defn build-ast-tree [spec laid-out]
  (let [compiled  (vspec/ensure-layout spec)
        key-fn    (vspec/layout-hook compiled :ast-cache-key)
        render-fn (vspec/layout-hook compiled :render-item-hiccup)]
    (mapv (fn [item]
            (let [id           (:id item)
                  rev          (+ (* @!cache-epoch 1000000) (get @!item-revisions id 0))
                  cache-key    (key-fn item rev)
                  cached-entry (get @!ast-node-cache id)]
              (if (and cached-entry (= (:cache-key cached-entry) cache-key))
                (assoc item
                       :worker-data (:pojo cached-entry)
                       :lambda-paths (:lambda-paths cached-entry))
                (let [previous-id @!current-event-id]
                  (reset! !current-event-id id)
                  (try
                    (swap! !deferred-component-cache dissoc id)
                    (let [hiccup-ast     (render-fn item)
                          expanded       (expand-hiccup hiccup-ast)
                          pojo           (hiccup->pojo expanded)
                          versioned-pojo (when (and pojo (object? pojo))
                                           (gobj/set pojo "ast-version" cache-key)
                                           pojo)
                          item-paths     (if versioned-pojo
                                           (extract-lambda-paths versioned-pojo)
                                           #js [])]
                      (swap! !ast-node-cache
                             (fn [m]
                               (let [m' (assoc m id {:cache-key    cache-key
                                                     :pojo         versioned-pojo
                                                     :lambda-paths item-paths})]
                                 (if (> (count m') 2000)
                                   (let [evictable  (remove @!visible-active-ids (keys m'))
                                         evicted-id (first evictable)]
                                     (if evicted-id
                                       (do
                                         (swap! !deferred-component-cache dissoc evicted-id)
                                         (dissoc m' evicted-id))
                                       m'))
                                   m'))))
                      (assoc item
                             :worker-data versioned-pojo
                             :lambda-paths item-paths))
                    (catch :default e
                      (js/console.error "[Virtualizer AST Error] item:" id e)
                      (assoc item :worker-data nil :lambda-paths #js []))
                    (finally
                      (reset! !current-event-id previous-id)))))))
          laid-out)))
