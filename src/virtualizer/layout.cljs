(ns ^:virtualizer/skip virtualizer.layout)

(def default-overscan 800)

(defn total-height [items]
  (if (empty? items)
    0
    (let [first-it (first items)
          last-it  (last items)]
      (max (+ (:bottom first-it 0) (:height first-it 0))
           (+ (:bottom last-it 0) (:height last-it 0))))))

(defn- item-at-asc [items n desc? idx]
  (if desc?
    (nth items (- (dec n) idx))
    (nth items idx)))

(defn slice-window [items scroll-top client-height overscan]
  (let [n (count items)]
    (if (zero? n)
      {:window [] :start-idx 0 :end-idx 0}
      (let [desc?      (> (:bottom (nth items 0) 0)
                          (:bottom (nth items (dec n)) 0))
            win-bottom (max 0 (- scroll-top overscan))
            win-top    (+ scroll-top (max client-height 600) overscan)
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
            safe-start (min (max 0 start-idx) n)
            safe-end   (min (max safe-start end-idx) n)
            window     (persistent!
                        (reduce
                         (fn [acc idx]
                           (conj! acc (item-at-asc items n desc? idx)))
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
  ([items scroll-top client-height overscan anchor-item anchor-vis-offset anchor-c-offset]
   (let [effective-st (cond
                        (and anchor-item (some? anchor-c-offset))
                        (let [anchor-bot (:bottom anchor-item 0)
                              anchor-top (+ anchor-bot (:height anchor-item 0))]
                          (max 0 (+ scroll-top anchor-top anchor-c-offset)))

                        (and anchor-item (some? anchor-vis-offset))
                        (let [anchor-bot (:bottom anchor-item 0)
                              anchor-top (+ anchor-bot (:height anchor-item 0))]
                          (max 0 (- anchor-top anchor-vis-offset)))

                        :else scroll-top)]
     (:window (slice-window items effective-st client-height overscan)))))
