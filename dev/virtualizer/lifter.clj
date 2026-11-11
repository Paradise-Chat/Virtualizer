(ns virtualizer.lifter
  (:require [rewrite-clj.zip :as z]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [clojure.pprint :as pprint]))

(def default-config
  {:src-dir          "src"
   :out-dir          "src-gen"
   :registry-ns      'virtualizer.registry
   :wrap-all-defns?  true
   :skip-namespaces  #{'virtualizer.registry
                       'virtualizer.protocol
                       'virtualizer.core
                       'virtualizer.scroll
                       'virtualizer.metrics
                       'virtualizer.layout
                       'virtualizer.client.core
                       'virtualizer.client.scroll
                       'virtualizer.client.metrics
                       'virtualizer.client.hydrator
                       'virtualizer.worker.ast
                       'virtualizer.worker.engine
                       'virtualizer.worker.pretext
                       'virtualizer.harness.main
                       'virtualizer.harness.worker
                       're-frame.db}})

(defn read-cljs [s]
  (binding [*data-readers* {}
            *default-data-reader-fn* tagged-literal]
    (read-string s)))

(defn clean-meta [form]
  (walk/postwalk
   (fn [x]
     (if (instance? clojure.lang.IObj x)
       (if-let [m (meta x)]
         (with-meta x (dissoc m :line :column :end-line :end-column :file :source :name :ns))
         x)
       x))
   form))

(defn- extract-binding-symbols [binding-form]
  (let [syms (atom #{})]
    (walk/postwalk
     (fn [x]
       (cond
         (and (symbol? x)
              (not= x '&)
              (not= x ':as)
              (not= x ':or)
              (not (str/starts-with? (name x) "_")))
         (swap! syms conj (name x))

         (and (keyword? x) (nil? (namespace x)))
         x

         :else x))
     binding-form)
    @syms))

(defn- collect-local-bindings [form]
  (let [locals (atom #{})]
    (walk/prewalk
     (fn [x]
       (when (seq? x)
         (let [head (first x)]
           (cond
             (#{'fn 'fn*} head)
             (let [rest-forms (rest x)
                   rest-forms (if (symbol? (first rest-forms)) (rest rest-forms) rest-forms)]
               (if (vector? (first rest-forms))
                 (swap! locals into (extract-binding-symbols (first rest-forms)))
                 (doseq [arity rest-forms]
                   (when (and (seq? arity) (vector? (first arity)))
                     (swap! locals into (extract-binding-symbols (first arity)))))))

             (#{'let 'let* 'loop 'loop* 'when-let 'if-let 'when-some 'if-some 'with-open 'dotimes} head)
             (when (vector? (second x))
               (doseq [[lhs _] (partition 2 (second x))]
                 (swap! locals into (extract-binding-symbols lhs))))

             (#{'for 'doseq} head)
             (when (vector? (second x))
               (doseq [[lhs rhs] (partition 2 (second x))]
                 (if (= lhs :let)
                   (doseq [[llhs _] (partition 2 rhs)]
                     (swap! locals into (extract-binding-symbols llhs)))
                   (when-not (keyword? lhs)
                     (swap! locals into (extract-binding-symbols lhs))))))

             (= 'catch head)
             (when (symbol? (nth x 2 nil))
               (swap! locals conj (name (nth x 2)))))))
       x)
     form)
    @locals))

(defn get-top-level-defs [zloc]
  (let [defs (atom #{})]
    (loop [loc (z/down zloc)]
      (when loc
        (when (= :list (z/tag loc))
          (let [fst (some-> loc z/down z/string)]
            (when (#{"def" "defn" "defn-" "defonce" "defui" "defmacro" "defmulti" "defrecord"} fst)
              (loop [sym-loc (-> loc z/down z/right)]
                (when sym-loc
                  (if (= :meta (z/tag sym-loc))
                    (recur (-> sym-loc z/down z/right))
                    (when (= :token (z/tag sym-loc))
                      (let [v (z/sexpr sym-loc)]
                        (when (symbol? v)
                          (swap! defs conj (name v)))))))))))
        (recur (z/right loc))))
    @defs))

(defn extract-free-vars [zloc top-level-defs]
  (let [syms   (atom #{})
        sexpr  (try (read-cljs (z/string zloc)) (catch Throwable _ nil))
        locals (if sexpr (collect-local-bindings sexpr) #{})]
    (z/postwalk
     zloc
     (fn [loc]
       (when (= :token (z/tag loc))
         (let [v (try (z/sexpr loc) (catch Throwable _ nil))]
           (when (symbol? v)
             (let [s (name v)]
               (when-not (or (str/includes? s ".")
                             (str/includes? s "/")
                             (str/starts-with? s "-")
                             (str/starts-with? s "?")
                             (str/starts-with? s "%")
                             (str/starts-with? s "_")
                             (str/ends-with? s "#")
                             (= s "&")
                             (special-symbol? (symbol s))
                             (contains? locals s)
                             (contains? top-level-defs s)
                             (ns-resolve 'clojure.core (symbol s)))
                 (swap! syms conj s))))))
       loc))
    @syms))

(defn rewrite-lambdas [code registry-ns]
  (let [zloc           (z/of-string code {:track-position? true})
        root-zloc      (or (z/up zloc) zloc)
        top-level-defs (get-top-level-defs root-zloc)
        match?         (fn [loc]
                         (let [tag (z/tag loc)]
                           (or (= tag :fn)
                               (and (= tag :list)
                                    (let [fst (z/down loc)]
                                      (and fst (= :token (z/tag fst)) (#{"fn" "fn*"} (z/string fst))))))))
        registry       (atom {})
        mod-zloc       (z/postwalk
                        root-zloc
                        match?
                        (fn [loc]
                          (let [form-str        (z/string loc)
                                free-vars       (extract-free-vars loc top-level-defs)
                                fn-hash         (keyword "fn" (str "h" (hash form-str)))
                                env-map         (into {} (map (fn [s] [(keyword s) (symbol s)]) free-vars))
                                dehydrate-sym   (str registry-ns "/dehydrate")
                                replacement-str (str "(clojure.core/let [f# " form-str "]\n"
                                                     "  (clojure.core/aset f# \"$fn_ptr\" " fn-hash ")\n"
                                                     "  (clojure.core/aset f# \"$env\" (" dehydrate-sym " " (pr-str env-map) "))\n"
                                                     "  f#)")]
                            (swap! registry assoc fn-hash {:code form-str :free free-vars})
                            (z/replace loc (z/node (z/of-string replacement-str))))))]
    {:new-source (z/root-string mod-zloc)
     :registry   @registry}))

(defn generate-registry-code [registry registry-ns]
  (if (empty? registry)
    ""
    (let [anon-atom (str registry-ns "/!anon-fns")
          swaps     (map (fn [[hash-kw {:keys [code free]}]]
                           (let [free-syms (map #(name %) free)
                                 bind-str  (if (empty? free-syms)
                                             "_"
                                             (str "{:keys [" (str/join " " free-syms) "]}"))]
                             (str "(clojure.core/swap! " anon-atom " clojure.core/assoc " hash-kw "\n"
                                  "  (fn [" bind-str "]\n"
                                  "    " code "))")))
                         registry)]
      (str "\n" (str/join "\n" swaps) "\n"))))

(defn inject-requires [ns-form requires-list]
  (if (empty? requires-list)
    ns-form
    (let [ns-name    (second ns-form)
          valid-reqs (remove (fn [req]
                               (let [req-name (if (coll? req) (first req) req)]
                                 (= req-name ns-name)))
                             requires-list)]
      (if (empty? valid-reqs)
        ns-form
        (let [clauses      (drop 2 ns-form)
              has-req?     (some #(and (seq? %) (= (first %) :require)) clauses)
              missing-reqs (remove (fn [req]
                                     (let [req-name (if (coll? req) (first req) req)]
                                       (some (fn [clause]
                                               (and (seq? clause)
                                                    (= (first clause) :require)
                                                    (some #(= (if (coll? %) (first %) %) req-name) (rest clause))))
                                             clauses)))
                                   valid-reqs)]
          (if (empty? missing-reqs)
            ns-form
            (let [new-clauses (if has-req?
                                (map (fn [clause]
                                       (if (and (seq? clause) (= (first clause) :require))
                                         (concat clause missing-reqs)
                                         clause))
                                     clauses)
                                (concat clauses (list (concat '(:require) missing-reqs))))]
              (with-meta (apply list 'ns ns-name new-clauses) (meta ns-form)))))))))

(defn instrument-host-file [ast-form {:keys [registry-ns skip-namespaces wrap-all-defns?]}]
  (let [current-ns       (atom "user")
        skip-instrument? (atom false)
        comp-atom        (symbol (str registry-ns) "!components")
        pure-atom        (symbol (str registry-ns) "!pure-fns")
        override-atom    (symbol (str registry-ns) "!active-overrides")]
    (cons 'do
          (map (fn [x]
                 (if (seq? x)
                   (cond
                     (= (first x) 'ns)
                     (let [ns-sym  (second x)
                           ns-meta (merge (meta x) (meta ns-sym))
                           skip?   (or (:virtualizer/skip ns-meta)
                                       (contains? skip-namespaces ns-sym))
                           reqs    (if skip? [] [[registry-ns]])]
                       (reset! current-ns ns-sym)
                       (reset! skip-instrument? skip?)
                       (inject-requires x reqs))

                     (and (= (first x) 'defn) (not @skip-instrument?))
                     (let [fn-name      (second x)
                           meta-map     (meta fn-name)
                           is-ui?       (:ui meta-map)
                           is-react?    (:react meta-map)
                           is-defer?    (:defer meta-map)
                           is-ui-bound? (or is-ui? is-react? is-defer?)
                           should-wrap? (or is-ui-bound? (:overridable meta-map) wrap-all-defns?)]
                       (if-not should-wrap?
                         x
                         (let [fqn          (keyword (str @current-ns) (str fn-name))
                               comp-str     (str "comp:" (str @current-ns) "/" (str fn-name))
                               default-name (symbol (str fn-name "-default"))
                               registry     (if is-ui-bound? comp-atom pure-atom)
                               default-defn (cons 'defn (cons default-name (drop 2 x)))
                               args-sym     (gensym "args")
                               override-sym (gensym "override")
                               live-fn-sym  (gensym "live-fn")]
                           `(do
                              ~default-defn
                              (clojure.core/aset ~default-name "$fn_ptr" ~fqn)
                              ~(when is-react?
                                 `(clojure.core/aset ~default-name "$react_boundary" ~comp-str))
                              ~(when is-defer?
                                 `(clojure.core/aset ~default-name "$defer_boundary" true))
                              (swap! ~registry #(if (contains? % ~fqn) % (assoc % ~fqn ~default-name)))
                              (defn ~fn-name [& ~args-sym]
                                (let [~override-sym (get @~override-atom ~fqn)
                                      ~live-fn-sym  (if ~override-sym
                                                      (:fn ~override-sym)
                                                      (get @~registry ~fqn))]
                                  ~(if is-ui-bound?
                                     `(into [~live-fn-sym] ~args-sym)
                                     `(apply ~live-fn-sym ~args-sym))))
                              (clojure.core/aset ~fn-name "$fn_ptr" ~fqn)
                              ~(when is-react?
                                 `(clojure.core/aset ~fn-name "$react_boundary" ~comp-str))
                              ~(when is-defer?
                                 `(clojure.core/aset ~fn-name "$defer_boundary" true))))))

                     :else x)
                   x))
               (rest ast-form)))))

(defn skip-source? [raw-code skip-namespaces]
  (try
    (let [first-form (read-cljs raw-code)]
      (and (seq? first-form)
           (= (first first-form) 'ns)
           (let [ns-sym  (second first-form)
                 ns-meta (merge (meta first-form) (meta ns-sym))]
             (or (:virtualizer/skip ns-meta)
                 (contains? skip-namespaces ns-sym)))))
    (catch Throwable _ false)))

(defn process-file [file out-file config]
  (let [raw-code    (slurp file)
        registry-ns (:registry-ns config)]
    (if (skip-source? raw-code (:skip-namespaces config))
      (do
        (io/make-parents out-file)
        (spit out-file raw-code))
      (let [{:keys [new-source registry]} (rewrite-lambdas raw-code registry-ns)
            registry-code                 (generate-registry-code registry registry-ns)
            lifted-code                   (if (empty? registry)
                                            new-source
                                            (str new-source "\n\n" registry-code))
            wrapped-text                  (str "(do\n" lifted-code "\n)")
            ast-form                      (read-cljs wrapped-text)
            instrumented                  (instrument-host-file ast-form config)]
        (io/make-parents out-file)
        (with-open [w (io/writer out-file)]
          (binding [*out* w
                    *print-meta* true
                    pprint/*print-right-margin* 100]
            (doseq [form (rest instrumented)]
              (pprint/write (clean-meta form) :dispatch pprint/code-dispatch)
              (.write w "\n\n"))))))))

(defn process-directory [config]
  (let [{:keys [src-dir out-dir]} (merge default-config config)
        dir          (io/file src-dir)
        out-dir-file (io/file out-dir)
        _            (.mkdirs out-dir-file)
        files        (if (.exists dir) (filter #(.isFile %) (file-seq dir)) [])
        out-files    (if (.exists out-dir-file) (filter #(.isFile %) (file-seq out-dir-file)) [])
        src-paths    (set (map #(subs (.getPath %) (inc (count (.getPath dir)))) files))]
    (doseq [out-file out-files]
      (let [rel-path (subs (.getPath out-file) (inc (count (.getPath out-dir-file))))]
        (when-not (contains? src-paths rel-path)
          (io/delete-file out-file true))))
    (doseq [f files]
      (let [rel-path (subs (.getPath f) (inc (count (.getPath dir))))
            out-file (io/file out-dir rel-path)
            filename (.getName f)]
        (when (or (not (.exists out-file))
                  (> (.lastModified f) (.lastModified out-file)))
          (if (str/ends-with? filename ".cljs")
            (process-file f out-file (merge default-config config))
            (do
              (io/make-parents out-file)
              (io/copy f out-file))))))))

(defonce _initial-extract
  (process-directory default-config))

(defn hook
  {:shadow.build/stage :configure}
  [build-state & [opts]]
  (let [merged (-> (merge default-config opts)
                   (update :skip-namespaces into (:skip-namespaces default-config)))]
    (process-directory merged)
    build-state))


