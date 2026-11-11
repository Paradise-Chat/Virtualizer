(ns ^:virtualizer/skip virtualizer.worker.dom-shim
  (:require ["@xmldom/xmldom" :as xmldom]
            [clojure.string :as str]))

(defn- decorate-xml-element [el]
  (when el
    (when-not (.-style el)
      (set! (.-style el) #js {}))
    (when-not (.-getBoundingClientRect el)
      (set! (.-getBoundingClientRect el)
            (fn []
              #js {:width 0 :height 0 :top 0 :left 0 :right 0 :bottom 0}))))
  el)

(defn install-dom-shims! []
  (set! js/globalThis.DOMParser
        (fn []
          (this-as this
            (let [options     #js {:onError (fn [& _] nil)}
                  real-parser (new (.-DOMParser xmldom) options)]
              (set! (.-parseFromString this)
                    (fn [html mime-type]
                      (let [safe-html (if (and (string? html) (not (str/includes? html "<body")))
                                        (str "<html><body>" html "</body></html>")
                                        (or html ""))]
                        (try
                          (let [doc  (.parseFromString real-parser safe-html mime-type)
                                body (aget (.getElementsByTagName doc "body") 0)]
                            (set! (.-body doc) body)
                            doc)
                          (catch :default _
                            (let [fallback-doc  (.parseFromString real-parser "<html><body></body></html>" mime-type)
                                  fallback-body (aget (.getElementsByTagName fallback-doc "body") 0)]
                              (set! (.-body fallback-doc) fallback-body)
                              fallback-doc))))))
              this))))

  (set! js/globalThis.document
        #js {:createElement   (fn [tag]
                                (if (= (.toLowerCase (str tag)) "canvas")
                                  (js/OffscreenCanvas. 1 1)
                                  (decorate-xml-element
                                   (.createElement
                                    (.parseFromString
                                     (new (.-DOMParser xmldom) #js {:onError (fn [& _] nil)})
                                     "<html/>" "text/xml")
                                    tag))))
             :documentElement #js {:lang "en"}
             :body            nil}))

(install-dom-shims!)
