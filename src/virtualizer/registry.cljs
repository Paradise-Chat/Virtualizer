(ns ^:virtualizer/skip virtualizer.registry
  (:require [reagent.core :as r]
            [goog.object :as gobj]))

(defonce !anon-fns (atom {}))
(defonce !components (r/atom {}))
(defonce !pure-fns (atom {}))
(defonce !active-overrides (r/atom {}))

(defn resolve-anon-fn [ptr]
  (when ptr
    (let [reg @!anon-fns]
      (or (get reg ptr)
          (get reg (keyword ptr))
          (get reg (str ptr))
          (when (and (string? ptr) (.startsWith ptr ":"))
            (let [stripped (subs ptr 1)]
              (or (get reg stripped)
                  (get reg (keyword stripped)))))))))

(defn extract-fn-ptr [x]
  (when (some? x)
    (cond
      (map? x)
      (or (:$fn_ptr x) (:$fn-ptr x) (get x "$fn_ptr") (get x "$fn-ptr"))

      (or (fn? x) (object? x))
      (or (.-$fn_ptr x) (gobj/get x "$fn_ptr") (gobj/get x "$fn-ptr"))

      :else nil)))

(defn extract-fn-env [x]
  (when (some? x)
    (cond
      (map? x)
      (or (:$env x) (get x "$env"))

      (or (fn? x) (object? x))
      (or (.-$env x) (gobj/get x "$env"))

      :else nil)))

(defn dehydrate
  ([x]
   (cond
     (some? (extract-fn-ptr x))
     {:$fn_ptr (extract-fn-ptr x)
      :$env    (dehydrate (or (extract-fn-env x) {}))}

     (map? x)
     (reduce-kv (fn [m k v] (assoc m k (dehydrate v))) {} x)

     (vector? x)
     (mapv dehydrate x)

     (sequential? x)
     (map dehydrate x)

     :else x))
  ([id env]
   (let [clean-id (if (keyword? id) (subs (str id) 1) (str id))
         safe-env (dehydrate (or env {}))
         wrapper  (fn [& args]
                    (if-let [target-fn (resolve-anon-fn clean-id)]
                      (let [res (apply target-fn safe-env args)]
                        (if (fn? res)
                          (apply res args)
                          res))
                      (js/console.error "[Virtualizer Registry] Missing lifted fn:" clean-id)))]
     (gobj/set wrapper "$fn_ptr" clean-id)
     (gobj/set wrapper "$env" safe-env)
     wrapper)))

(defn register-override! [k f]
  (swap! !active-overrides assoc k f))

(defn clear-overrides! []
  (reset! !active-overrides {}))
