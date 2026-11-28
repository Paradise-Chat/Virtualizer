(ns ^:virtualizer/skip virtualizer.scroll)

(defn- valid-anchor-el? [id el]
  (let [id-str    (str id)
        item-type (when el (.getAttribute el "data-item-type"))]
    (and (not= item-type "virtual")
         (not= id-str "read-marker")
         (not (.startsWith id-str "virtual-"))
         (not (.startsWith id-str "date-divider-")))))

(defn- parse-layout-top [el]
  (when el
    (let [bot (js/parseFloat (or (.getAttribute el "data-layout-bottom") "0"))
          h   (js/parseFloat (or (.getAttribute el "data-layout-height") "0"))
          b0  (if (js/isNaN bot) 0.0 bot)
          h0  (if (js/isNaN h) 0.0 h)]
      (+ b0 h0))))

(defn compute-c-offset [scroll-el item-el]
  (let [s-rect (.getBoundingClientRect scroll-el)
        i-rect (.getBoundingClientRect item-el)
        y-rel  (- (.-top i-rect) (.-top s-rect))
        st     (.-scrollTop scroll-el)
        ch     (.-clientHeight scroll-el)]
    {:c-offset   (+ y-rel st (- ch))
     :y-rel      y-rel
     :vis-offset (- ch y-rel)
     :layout-top (parse-layout-top item-el)}))

(defn scan-mounted-candidates [scroll-el dom-nodes]
  (when (and scroll-el dom-nodes)
    (let [s-rect (.getBoundingClientRect scroll-el)
          s-top  (.-top s-rect)
          ch     (.-clientHeight scroll-el)]
      (when (pos? ch)
        (let [st      (.-scrollTop scroll-el)
              entries (es6-iterator-seq (.entries ^js dom-nodes))
              all     (persistent!
                       (reduce
                        (fn [acc [id el]]
                          (if (and el (.-isConnected el))
                            (let [r          (.getBoundingClientRect el)
                                  y-rel      (- (.-top r) s-top)
                                  h          (.-height r)
                                  mid        (+ y-rel (* 0.5 h))
                                  in-vp?     (and (> (+ y-rel h) 4) (< y-rel (- ch 4)))
                                  valid?     (valid-anchor-el? id el)
                                  layout-top (parse-layout-top el)]
                              (conj! acc {:id         id
                                          :el         el
                                          :valid?     valid?
                                          :c-offset   (+ y-rel st (- ch))
                                          :vis-offset (- ch y-rel)
                                          :layout-top layout-top
                                          :in-vp?     in-vp?
                                          :dist       (js/Math.abs (- mid (* 0.5 ch)))}))
                            acc))
                        (transient [])
                        entries))]
          (vec (sort-by (fn [c]
                          [(if (:valid? c) 0 1)
                           (if (:in-vp? c) 0 1)
                           (:dist c)])
                        all)))))))

(defn refresh-anchors!
  ([scroll-el dom-nodes !anchor-state]
   (refresh-anchors! scroll-el dom-nodes !anchor-state true))
  ([scroll-el dom-nodes !anchor-state force-rebaseline?]
   (when (and scroll-el dom-nodes)
     (let [prev-by-id (:by-id @!anchor-state {})
           scanned    (scan-mounted-candidates scroll-el dom-nodes)
           merged     (if force-rebaseline?
                        scanned
                        (mapv (fn [c]
                                (if-let [prev (get prev-by-id (:id c))]
                                  (let [prev-lt (:layout-top prev 0)
                                        curr-lt (:layout-top c 0)
                                        same-lt? (and (pos? prev-lt)
                                                      (pos? curr-lt)
                                                      (<= (js/Math.abs (- curr-lt prev-lt)) 0.5))]
                                    (if same-lt?
                                      (assoc c
                                             :c-offset   (:c-offset prev (:c-offset c))
                                             :layout-top prev-lt)
                                      c))
                                  c))
                              scanned))
           primary    (or (first (filter #(and (:valid? %) (:in-vp? %)) merged))
                          (first (filter :valid? merged))
                          (first merged))
           by-id      (reduce (fn [m c] (assoc m (:id c) c)) {} merged)]
       (reset! !anchor-state {:primary    primary
                              :candidates merged
                              :by-id      by-id})))))

(defn compensate-anchor! [scroll-el dom-nodes !anchor-state !scroll-top at-bottom? focus-mode? jumping?]
  (when (and scroll-el dom-nodes (not jumping?))
    (if (and at-bottom? (not focus-mode?))
      (do
        (when (> (js/Math.abs (.-scrollTop scroll-el)) 0.5)
          (set! (.-scrollTop scroll-el) 0)
          (when (pos? @!scroll-top)
            (reset! !scroll-top 0)))
        (refresh-anchors! scroll-el dom-nodes !anchor-state true))
      (let [candidates (:candidates @!anchor-state)
            resolve-el (fn [cand]
                         (let [el (.get ^js dom-nodes (:id cand))]
                           (when (and el (.-isConnected el))
                             (assoc cand :el el))))
            active     (or (some #(when (and (:valid? %) (:in-vp? %)) (resolve-el %)) candidates)
                           (some #(when (:valid? %) (resolve-el %)) candidates)
                           (some resolve-el candidates))]
        (when active
          (let [{:keys [c-offset]} (compute-c-offset scroll-el (:el active))
                delta-c            (- c-offset (:c-offset active))]
            (when (> (js/Math.abs delta-c) 0.25)
              (let [new-raw-st (min 0.0 (+ (.-scrollTop scroll-el) delta-c))
                    _          (set! (.-scrollTop scroll-el) new-raw-st)
                    actual-st  (js/Math.abs (.-scrollTop scroll-el))]
                (when (> (js/Math.abs (- actual-st @!scroll-top)) 1.0)
                  (reset! !scroll-top actual-st))))))
        (refresh-anchors! scroll-el dom-nodes !anchor-state true)))))

(defn center-target-element! [scroll-el dom-nodes target-id !anchor-state !scroll-top !at-bottom?]
  (when (and scroll-el dom-nodes target-id)
    (when-let [el (or (.get ^js dom-nodes target-id)
                      (.get ^js dom-nodes (str target-id)))]
      (when (.-isConnected el)
        (let [s-rect     (.getBoundingClientRect scroll-el)
              i-rect     (.getBoundingClientRect el)
              ch         (.-clientHeight scroll-el)
              y-rel      (- (.-top i-rect) (.-top s-rect))
              item-h     (.-height i-rect)
              target-y   (* 0.5 (- ch item-h))
              delta-y    (- y-rel target-y)
              new-raw-st (+ (.-scrollTop scroll-el) delta-y)
              clamped-st (min 0.0 new-raw-st)
              abs-st     (js/Math.abs clamped-st)]
          (set! (.-scrollTop scroll-el) clamped-st)
          (reset! !scroll-top abs-st)
          (reset! !at-bottom? (<= abs-st 2.0))
          (refresh-anchors! scroll-el dom-nodes !anchor-state)
          true)))))

(defn check-pagination!
  ([scroll-el props]
   (check-pagination! scroll-el props nil false nil))
  ([scroll-el props !pagination-state jumping? centered-jump]
   (let [items         (:items props [])
         cnt           (count items)
         raw-jump-id   (:jump-target-id props)
         jump-id       (if (map? raw-jump-id)
                         (or (:event-id raw-jump-id) (:id raw-jump-id))
                         raw-jump-id)
         pending-jump? (and (some? jump-id) (not= jump-id centered-jump))]
     (when (and scroll-el (pos? cnt) (not jumping?) (not pending-jump?))
       (let [st            (js/Math.abs (.-scrollTop scroll-el))
             ch            (.-clientHeight scroll-el)
             sh            (.-scrollHeight scroll-el)
             max-scroll    (max 0 (- sh ch))
             near-top?     (and (pos? sh) (>= (+ st 350) max-scroll))
             near-bottom?  (and (pos? sh) (<= st 350))
             edge-sig      [cnt (:id (first items)) (:id (last items))]
             now           (js/Date.now)
             p-state       (when !pagination-state @!pagination-state)
             _             (when (and !pagination-state p-state)
                             (when (and (not near-top?) (some? (:older-sig p-state)))
                               (swap! !pagination-state assoc :older-sig nil))
                             (when (and (not near-bottom?) (some? (:newer-sig p-state)))
                               (swap! !pagination-state assoc :newer-sig nil)))
             p-state       (when !pagination-state @!pagination-state)
             older-fresh?  (or (nil? p-state)
                               (and (not= edge-sig (:older-sig p-state))
                                    (> (- now (:older-ts p-state 0)) 50))
                               (> (- now (:older-ts p-state 0)) 1000))
             newer-fresh?  (or (nil? p-state)
                               (and (not= edge-sig (:newer-sig p-state))
                                    (> (- now (:newer-ts p-state 0)) 50)))
             can-load-old? (and older-fresh?
                                (not (:loading-older? props))
                                (not (:older-dead? props))
                                (fn? (:on-load-older props)))
             can-load-new? (and newer-fresh?
                                (:focus-mode? props)
                                (not (:loading-newer? props))
                                (not (:newer-dead? props))
                                (fn? (:on-load-newer props)))]
         (when (and near-top? can-load-old?)
           (when !pagination-state
             (swap! !pagination-state assoc :older-sig edge-sig :older-ts now))
           ((:on-load-older props)))
         (when (and near-bottom? can-load-new?)
           (when !pagination-state
             (swap! !pagination-state assoc :newer-sig edge-sig :newer-ts now))
           ((:on-load-newer props))))))))
