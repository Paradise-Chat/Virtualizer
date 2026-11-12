(ns ^:virtualizer/skip virtualizer.layout)

(def default-overscan 800)

(defn- valid-pos-num? [x]
  (and (number? x) (js/Number.isFinite x) (pos? x)))

(defn- valid-nonneg-num? [x]
  (and (number? x) (js/Number.isFinite x) (>= x 0)))

(defn- lookup-measured-h [measured-map id]
  (when (and (seq measured-map) id)
    (let [entry (or (get measured-map id)
                    (get measured-map (str id))
                    (when (keyword? id) (get measured-map (name id))))
          h     (if (map? entry) (:height entry) entry)]
      (when (valid-pos-num? h)
        h))))

(defn normalize-items-layout
  ([items]
   (normalize-items-layout items nil))
  ([items measured-map]
   (let [v   (vec items)
         cnt (count v)]
     (if (zero? cnt)
       []
       (let [seen (js/Set.)
             deduped (loop [i   0
                            acc (transient [])]
                       (if (< i cnt)
                         (let [it (nth v i)
                               id (:id it)
                               k  (str id)]
                           (if (and id (.has seen k))
                             (recur (inc i) acc)
                             (do
                               (when id (.add seen k))
                               (recur (inc i) (conj! acc it)))))
                         (persistent! acc)))
             dcnt    (count deduped)
             needs-rebuild?
             (loop [idx      (dec dcnt)
                    expected 0.0]
               (if (< idx 0)
                 false
                 (let [it     (nth deduped idx)
                       id     (:id it)
                       bot    (:bottom it)
                       h      (:height it)
                       meas-h (lookup-measured-h measured-map id)]
                   (if (or (not (valid-nonneg-num? bot))
                           (not (valid-pos-num? h))
                           (> (js/Math.abs (- bot expected)) 0.5)
                           (and meas-h (> (js/Math.abs (- meas-h h)) 0.75)))
                     true
                     (recur (dec idx) (+ expected h))))))]
         (if-not needs-rebuild?
           deduped
           (loop [idx   (dec dcnt)
                  total 0.0
                  acc   ()]
             (if (< idx 0)
               (vec acc)
               (let [it     (nth deduped idx)
                     id     (:id it)
                     raw-h  (:height it)
                     safe-h (if (valid-pos-num? raw-h) raw-h 56.0)
                     meas-h (lookup-measured-h measured-map id)
                     h      (if (and meas-h (> (js/Math.abs (- meas-h safe-h)) 0.75))
                              meas-h
                              safe-h)]
                 (recur (dec idx)
                        (+ total h)
                        (conj acc (assoc it :bottom total :height h))))))))))))

(defn total-height [items]
  (if (empty? items)
    0
    (let [first-it (first items)
          last-it  (last items)
          b1       (:bottom first-it 0)
          h1       (:height first-it 0)
          b2       (:bottom last-it 0)
          h2       (:height last-it 0)
          t1       (+ (if (valid-nonneg-num? b1) b1 0) (if (valid-pos-num? h1) h1 0))
          t2       (+ (if (valid-nonneg-num? b2) b2 0) (if (valid-pos-num? h2) h2 0))]
      (max t1 t2))))

(defn- item-at-asc [items n desc? idx]
  (if desc?
    (nth items (- (dec n) idx))
    (nth items idx)))

(defn slice-window [items scroll-top client-height overscan]
  (let [n (count items)]
    (if (zero? n)
      {:window [] :start-idx 0 :end-idx 0}
      (let [first-bot  (:bottom (nth items 0) 0)
            last-bot   (:bottom (nth items (dec n)) 0)
            desc?      (if (= n 1)
                         true
                         (>= (if (valid-nonneg-num? first-bot) first-bot 0)
                             (if (valid-nonneg-num? last-bot) last-bot 0)))
            tot-h      (total-height items)
            safe-ch    (max (if (valid-pos-num? client-height) client-height 600) 100)
            max-st     (max 0.0 (- tot-h (min safe-ch tot-h)))
            clamped-st (if (valid-nonneg-num? scroll-top)
                         (min (double scroll-top) max-st)
                         0.0)
            win-bottom (max 0.0 (- clamped-st overscan))
            win-top    (+ clamped-st (max safe-ch 600) overscan)
            start-idx  (loop [lo 0
                              hi (dec n)]
                         (if (<= lo hi)
                           (let [mid  (unsigned-bit-shift-right (+ lo hi) 1)
                                 item (item-at-asc items n desc? mid)
                                 top  (+ (:bottom item 0) (:height item 0))]
                             (if (< top win-bottom)
                               (recur (inc mid) hi)
                               (recur lo (dec mid))))
                           lo))
            end-idx    (loop [lo start-idx
                              hi (dec n)]
                         (if (<= lo hi)
                           (let [mid  (unsigned-bit-shift-right (+ lo hi) 1)
                                 item (item-at-asc items n desc? mid)
                                 bot  (:bottom item 0)]
                             (if (<= bot win-top)
                               (recur (inc mid) hi)
                               (recur lo (dec mid))))
                           lo))
            safe-start (min (max 0 start-idx) (max 0 (dec n)))
            safe-end   (min (max (inc safe-start) end-idx) n)
            seen       (js/Set.)
            window     (persistent!
                        (reduce
                         (fn [acc idx]
                           (let [it (item-at-asc items n desc? idx)
                                 k  (str (:id it idx))]
                             (if (.has seen k)
                               acc
                               (do
                                 (.add seen k)
                                 (conj! acc it)))))
                         (transient [])
                         (range safe-start safe-end)))]
        {:window    window
         :start-idx safe-start
         :end-idx   safe-end}))))

(defn get-visible-window
  ([items scroll-top client-height]
   (get-visible-window items scroll-top client-height default-overscan nil nil nil))
  ([items scroll-top client-height overscan]
   (get-visible-window items scroll-top client-height overscan nil nil nil))
  ([items scroll-top client-height overscan anchor-item anchor-vis-offset]
   (get-visible-window items scroll-top client-height overscan anchor-item anchor-vis-offset nil))
  ([items scroll-top client-height overscan anchor-item anchor-vis-offset anchor-layout-top]
   (let [safe-st      (if (valid-nonneg-num? scroll-top) scroll-top 0.0)
         effective-st (cond
                        (and anchor-item (valid-pos-num? anchor-layout-top))
                        (let [anchor-bot (:bottom anchor-item 0)
                              anchor-top (+ anchor-bot (:height anchor-item 0))
                              delta-top  (- anchor-top anchor-layout-top)]
                          (if (> (js/Math.abs delta-top) 0.5)
                            (max 0.0 (+ safe-st delta-top))
                            safe-st))

                        (and anchor-item (valid-nonneg-num? anchor-vis-offset))
                        (let [anchor-bot (:bottom anchor-item 0)
                              anchor-top (+ anchor-bot (:height anchor-item 0))]
                          (max 0.0 (- anchor-top anchor-vis-offset)))

                        :else safe-st)]
     (:window (slice-window items effective-st client-height overscan)))))
