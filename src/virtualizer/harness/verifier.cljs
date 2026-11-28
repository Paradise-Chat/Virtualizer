(ns ^:virtualizer/skip virtualizer.harness.verifier
  (:require [cljs.core.async :refer [go <! timeout]]
            [reagent.core :as r]
            [virtualizer.harness.spec :as spec]))

(defonce !test-report
  (r/atom {:running?     false
           :completed?   false
           :current-step nil
           :results      []}))

(defn- scroll-container []
  (.querySelector js/document ".timeline-messages"))

(defn- mounted-item-els [container]
  (if container
    (vec (array-seq (.querySelectorAll container "[data-item-id]")))
    []))

(defn- pick-mid-viewport-item [container]
  (let [c-rect    (.getBoundingClientRect container)
        mid-y     (+ (.-top c-rect) (* 0.5 (.-height c-rect)))
        els       (mounted-item-els container)
        valid-els (or (seq (remove #(= (.getAttribute % "data-item-type") "virtual") els))
                      els)]
    (first
     (sort-by
      (fn [el]
        (let [r (.getBoundingClientRect el)]
          (js/Math.abs (- (+ (.-top r) (* 0.5 (.-height r))) mid-y))))
      valid-els))))

(defn- relative-top [container el]
  (when (and container el (.-isConnected el))
    (- (.-top (.getBoundingClientRect el))
       (.-top (.getBoundingClientRect container)))))

(defn- audit-contiguous-geometry [container]
  (let [els        (mounted-item-els container)
        rects      (mapv #(.getBoundingClientRect %) els)
        pair-count (max 0 (dec (count rects)))
        adj-errors (for [i (range pair-count)
                         :let [lower (nth rects i)
                               upper (nth rects (inc i))
                               gap   (js/Math.abs (- (.-top lower) (.-bottom upper)))]
                         :when (> gap 0.75)]
                     gap)
        max-gap    (if (seq adj-errors) (apply max adj-errors) 0.0)]
    {:pair-count pair-count
     :max-gap-px max-gap
     :pass?      (and (pos? pair-count) (<= max-gap 0.75))}))

(defn- audit-subpixel-heights [container]
  (let [els     (mounted-item-els container)
        deltas  (keep
                 (fn [el]
                   (let [id     (.getAttribute el "data-item-id")
                         calc-h (js/parseFloat (or (.getAttribute el "data-calc-height")
                                                   (.getAttribute el "data-layout-height")
                                                   "0"))
                         dom-h  (.-height (.getBoundingClientRect el))
                         err    (js/Math.abs (- dom-h calc-h))]
                     (when (pos? calc-h)
                       {:id id :dom dom-h :calc calc-h :err err})))
                 els)
        checked (count deltas)
        max-err (if (seq deltas) (apply max (map :err deltas)) 999.0)
        worst   (first (sort-by :err > deltas))]
    {:checked checked
     :max-err max-err
     :worst   worst
     :pass?   (and (pos? checked) (<= max-err 0.75))}))

#_(defn reset-corpus! []
  (let [fresh (spec/generate-synthetic-batch 100 100 1700000000000)]
    (reset! !raw-corpus fresh)
    (reset! !focus-mode? false)
    (reset! !jump-target-id nil)
    (reset! !width-override nil)
    (send-worker! {:op        :set-items
                   :stream-id "harness-room"
                   :items     fresh})))


(defn run-suite! [{:keys [reset-fn! !width-override !hydrated-items !mismeasured !focus-mode? !jump-target-id
                          !forward-load-count prepend-fn! append-fn! append-batch-fn!
                          toggle-defer-fn! inject-chaos-fn!
                          set-remote-deferred-fn! flush-remote-caches-fn! !remote-stats]}]
  (when-not (:running? @!test-report)
    (reset! !test-report {:running? true :completed? false :current-step "Booting suite..." :results []})
    (let [step!   (fn [label]
                    (swap! !test-report assoc :current-step label)
                    (js/console.info "[Verifier]" label))
          record! (fn [entry]
                    (swap! !test-report update :results conj entry))]
      (go
        (try
          (let [container (scroll-container)]
            (when container
              (step! "Resetting corpus")
              (when reset-fn!
                (reset-fn!))
              (set! (.-scrollTop container) 0)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 350))
              (step! "1. Multi-Width Subpixel Layout Parity")

            (let [widths      [420 640 880 nil]
                  width-stats (atom [])]
              (doseq [w widths]
                (reset! !width-override w)
                (<! (timeout 350))
                (let [h-audit (audit-subpixel-heights container)
                      mis-cnt (count @!mismeasured)]
                  (swap! width-stats conj {:width   (or w "flex-100%")
                                           :max-err (:max-err h-audit)
                                           :mis-cnt mis-cnt
                                           :worst   (:worst h-audit)})))
              (let [all-stats   @width-stats
                    worst-err   (apply max (map :max-err all-stats))
                    total-mis   (reduce + (map :mis-cnt all-stats))
                    width-pass? (and (<= worst-err 0.75) (zero? total-mis))]
                (record! {:name   "1. Multi-Width Subpixel Layout Parity (420px / 640px / 880px / Full)"
                          :pass?  width-pass?
                          :metric (str "max |DOM - Calc| = " (.toFixed (js/Number worst-err) 3) "px, worker-mismeasured = " total-mis)})))

            (set! (.-scrollTop container) -1200)
            (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
            (<! (timeout 250))

            (let [geo (audit-contiguous-geometry container)]
              (record! {:name   "2. Contiguous Tile Geometry (Zero Overlap / Zero Inter-Tile Gap)"
                        :pass?  (:pass? geo)
                        :metric (str "checked " (:pair-count geo) " adjacent boundaries, max gap = "
                                     (.toFixed (js/Number (:max-gap-px geo)) 3) "px")}))

            (let [anchor-el (pick-mid-viewport-item container)
                  anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                  before-y  (relative-top container anchor-el)]
              (prepend-fn!)
              (<! (timeout 350))
              (let [after-el (when anchor-id
                               (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                    after-y  (relative-top container after-el)
                    drift    (if (and (some? before-y) (some? after-y))
                               (js/Math.abs (- after-y before-y))
                               999.0)]
                (record! {:name   "3. Prepend 25 Items Anchor Stability"
                          :pass?  (<= drift 0.5)
                          :metric (str "anchor " anchor-id " viewport shift = " (.toFixed (js/Number drift) 3) "px")})))

            (let [anchor-el (pick-mid-viewport-item container)
                  anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                  before-y  (relative-top container anchor-el)]
              (append-fn!)
              (<! (timeout 300))
              (let [after-el (when anchor-id
                               (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                    after-y  (relative-top container after-el)
                    drift    (if (and (some? before-y) (some? after-y))
                               (js/Math.abs (- after-y before-y))
                               999.0)]
                (record! {:name   "4. Below-Viewport Live Append Anchor Stability"
                          :pass?  (<= drift 0.5)
                          :metric (str "anchor " anchor-id " viewport shift = " (.toFixed (js/Number drift) 3) "px")})))

            (set! (.-scrollTop container) 0)
            (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
            (<! (timeout 250))
            (toggle-defer-fn!)
            (<! (timeout 300))
            (toggle-defer-fn!)
            (<! (timeout 300))
            (let [st-after-defer (js/Math.abs (.-scrollTop container))]
              (record! {:name   "5. Bottom-Lock Preservation Across ^:defer Mutation"
                        :pass?  (<= st-after-defer 1.0)
                        :metric (str "scrollTop drift from bottom = " (.toFixed (js/Number st-after-defer) 2) "px")}))

            (let [start-count (count @!hydrated-items)
                  stalls      (atom 0)
                  hugged-top? (atom false)]
              (dotimes [_ 4]
                (let [before-cnt (count @!hydrated-items)
                      max-s      (- (.-scrollHeight container) (.-clientHeight container))
                      approach-s (max 0 (- max-s 280))]
                  (set! (.-scrollTop container) (- approach-s))
                  (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                  (<! (timeout 30))
                  (dotimes [_ 6]
                    (let [cur-st (.-scrollTop container)
                          lim-s  (- (.-scrollHeight container) (.-clientHeight container))]
                      (set! (.-scrollTop container) (max (- lim-s) (- cur-st 35)))
                      (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                      (<! (timeout 25))))
                  (<! (timeout 280))
                  (let [after-cnt (count @!hydrated-items)
                        new-max-s (- (.-scrollHeight container) (.-clientHeight container))
                        cur-abs-s (js/Math.abs (.-scrollTop container))]
                    (if (= after-cnt before-cnt)
                      (swap! stalls inc)
                      (when (< (- new-max-s cur-abs-s) 400)
                        (reset! hugged-top? true))))))
              (let [end-count   (count @!hydrated-items)
                    added-items (- end-count start-count)]
                (record! {:name   "6. Active-Scroll Top-Climb Pagination (Movable DateDivider & Top-Hug Immunity)"
                          :pass?  (and (zero? @stalls) (not @hugged-top?) (>= added-items 100))
                          :metric (str "paginated +" added-items " items across 4 active-scroll climbs, stalls = "
                                       @stalls ", hugged-top = " @hugged-top?)})))

            (reset! spec/!client-click-log [])
            (let [sender-btn (.querySelector container ".timeline-sender-name")
                  react-btn  (.querySelector container ".client-widget-badge")
                  pill-btn   (.querySelector container ".reaction-pill")
                  reply-btn  (.querySelector container ".timeline-reply-banner")]
              (when sender-btn (.click sender-btn))
              (when react-btn  (.click react-btn))
              (when pill-btn   (.click pill-btn))
              (when reply-btn  (.click reply-btn))
              (<! (timeout 100))
              (let [events     @spec/!client-click-log
                    types-seen (set (map :type events))
                    has-ids?   (every? #(or (string? (:id %)) (string? (:from %))) events)
                    pass?      (and (>= (count events) 2)
                                    (contains? types-seen :sender-click)
                                    (contains? types-seen :react-boundary)
                                    has-ids?)]
                (record! {:name   "7. Lifted $fn_ptr & ^:react Boundary Dispatch Integrity"
                          :pass?  pass?
                          :metric (str "captured " (count events) " hydrated events with valid lexical env: " (pr-str types-seen))})))
            (when inject-chaos-fn!
              (set! (.-scrollTop container) -2200)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 200))
              (inject-chaos-fn! 96)
              (loop [waited 0]
                (when (and (< waited 1500)
                           (nil? (.querySelector container ".unmeasured-media-box")))
                  (<! (timeout 25))
                  (recur (+ waited 25))))
              (<! (timeout 150))
              (let [max-jitter (atom 0.0)
                    frames     (atom 0)]
                (doseq [step (concat (repeat 30 -45) (repeat 50 45))]
                  (let [anchor-el (pick-mid-viewport-item container)
                        anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                        before-y  (relative-top container anchor-el)
                        before-st (.-scrollTop container)
                        _         (set! (.-scrollTop container) (+ before-st step))
                        _         (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                        _         (<! (timeout 24))
                        after-el  (when anchor-id
                                    (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                        after-y   (relative-top container after-el)]
                    (when (and (some? before-y) (some? after-y))
                      (let [expected-dy (- step)
                            actual-dy   (- after-y before-y)
                            jitter      (js/Math.abs (- actual-dy expected-dy))]
                        (swap! frames inc)
                        (when (> jitter @max-jitter)
                          (reset! max-jitter jitter))))))
                (inject-chaos-fn! 0)
                (loop [waited 0]
                  (when (and (< waited 1500)
                             (some? (.querySelector container ".unmeasured-media-box")))
                    (<! (timeout 25))
                    (recur (+ waited 25))))
                (<! (timeout 250))
                (let [lingering-mis (count @!mismeasured)]
                  (record! {:name   "8. Active Scroll-Through Unmeasured Media Jitter (80 Frames)"
                            :pass?  (and (pos? @frames) (<= @max-jitter 1.0) (zero? lingering-mis))
                            :metric (str "checked " @frames " active scroll frames, max jitter = "
                                         (.toFixed (js/Number @max-jitter) 3)
                                         "px, lingering-mismeasured = " lingering-mis)}))))

            (when (and !focus-mode? !jump-target-id append-batch-fn!)
              (when !forward-load-count (reset! !forward-load-count 0))
              (reset! !focus-mode? true)
              (reset! !jump-target-id {:event-id "$msg-140"})
              (<! (timeout 250))
              (let [target-el (.querySelector container "[data-item-id=\"$msg-140\"]")
                    target-y  (relative-top container target-el)
                    ch        (.-clientHeight container)
                    centered? (and (some? target-y)
                                   (> target-y (* 0.15 ch))
                                   (< target-y (* 0.85 ch)))]
                (reset! !jump-target-id nil)
                (when !forward-load-count (reset! !forward-load-count 0))
                (set! (.-scrollTop container) 0)
                (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                (<! (timeout 220))
                (let [fwd-loads (if !forward-load-count @!forward-load-count 1)
                      anchor-el (pick-mid-viewport-item container)
                      anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                      before-y  (relative-top container anchor-el)]
                  (append-batch-fn!)
                  (<! (timeout 300))
                  (let [after-el    (when anchor-id
                                      (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                        after-y     (relative-top container after-el)
                        drift       (if (and (some? before-y) (some? after-y))
                                      (js/Math.abs (- after-y before-y))
                                      999.0)
                        st-shifted  (js/Math.abs (.-scrollTop container))
                        jump-btn    (.querySelector js/document ".jump-to-bottom")
                        _           (when jump-btn (.click jump-btn))
                        _           (<! (timeout 150))
                        exited-foc? (not @!focus-mode?)
                        st-live     (js/Math.abs (.-scrollTop container))]
                    (record! {:name   "9. Bi-Directional Focus-Mode Jump, Forward-Paginate Guard & Return-to-Live"
                              :pass?  (and centered?
                                           (<= fwd-loads 1)
                                           (<= drift 0.5)
                                           (> st-shifted 500)
                                           exited-foc?
                                           (<= st-live 2.0))
                              :metric (str "jump centered = " (boolean centered?)
                                           ", fwd-loads = " fwd-loads
                                           ", +25 bottom-batch shift = " (.toFixed (js/Number drift) 3)
                                           "px, return-to-live = " exited-foc?)})))))

            (set! (.-scrollTop container) -1800)
            (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
            (<! (timeout 200))
            (let [step-pattern [-38 -64 -92 -48 -72 55 84 -68 -95 62 78 -52 68 90 -44 58]
                  total-steps  120
                  max-skip     (atom 0.0)
                  anchor-drops (atom 0)
                  checked-f    (atom 0)]
              (dotimes [f total-steps]
                (when (zero? (mod (inc f) 24))
                  (append-fn!))
                (when (and inject-chaos-fn! (= f 30))
                  (inject-chaos-fn! 72))
                (when (and inject-chaos-fn! (= f 75))
                  (inject-chaos-fn! 112))
                (let [raw-step  (nth step-pattern (mod f (count step-pattern)))
                      cur-st    (.-scrollTop container)
                      max-s     (max 0 (- (.-scrollHeight container) (.-clientHeight container)))
                      next-st   (min -180.0 (max (- (max 300.0 (- max-s 250.0))) (+ cur-st raw-step)))
                      act-step  (- next-st cur-st)
                      anchor-el (pick-mid-viewport-item container)
                      anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                      before-y  (relative-top container anchor-el)]
                  (set! (.-scrollTop container) next-st)
                  (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                  (<! (timeout 20))
                  (let [after-el (when anchor-id
                                   (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                        after-y  (relative-top container after-el)]
                    (if (and (some? before-y) (some? after-y))
                      (let [expected-dy (- act-step)
                            actual-dy   (- after-y before-y)
                            skip-err    (js/Math.abs (- actual-dy expected-dy))]
                        (swap! checked-f inc)
                        (when (> skip-err @max-skip)
                          (reset! max-skip skip-err)))
                      (when (some? before-y)
                        (swap! anchor-drops inc))))))
              (when inject-chaos-fn!
                (inject-chaos-fn! 0)
                (loop [waited 0]
                  (when (and (< waited 1500)
                             (some? (.querySelector container ".unmeasured-media-box")))
                    (<! (timeout 25))
                    (recur (+ waited 25)))))
              (<! (timeout 250))
              (record! {:name   "10. Prolonged Endurance Scroll + Concurrent Async Mutation Anchor Lock (120 Frames)"
                        :pass?  (and (>= @checked-f 100) (zero? @anchor-drops) (<= @max-skip 1.0))
                        :metric (str "checked " @checked-f " endurance frames with live appends & media resizes, max skip = "
                                     (.toFixed (js/Number @max-skip) 3) "px, anchor-drops = " @anchor-drops)}))

            ;; 11. Real js/fetch ^:defer Lifecycle (Skeleton -> Rich Card + ^:react <img> -> 404 Collapse)
            (when (and set-remote-deferred-fn! flush-remote-caches-fn! !remote-stats)
              (step! "11. Real js/fetch ^:defer Lifecycle")
              (set-remote-deferred-fn! false 70)
              (flush-remote-caches-fn!)
              (set! (.-scrollTop container) -1400)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 260))
              (js/console.info "[Verifier 11a] settled scroll at -1400, enabling remote fetches")
              (let [anchor-el (pick-mid-viewport-item container)
                    anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                    before-y  (relative-top container anchor-el)]
                (set-remote-deferred-fn! true 70)
                (loop [waited 0]
                  (let [st     @!remote-stats
                        imgs   (array-seq (.querySelectorAll container ".embed-thumbnail-img"))
                        skels  (.-length (.querySelectorAll container ".link-preview-container.is-loading"))
                        ready? (and (>= waited 250)
                                    (zero? (:loading st 0))
                                    (zero? (:replies-loading st 0))
                                    (zero? skels)
                                    (pos? (:success st 0))
                                    (every? #(and (.-complete %) (pos? (.-naturalWidth %))) imgs))]
                    (when (zero? (mod waited 400))
                      (js/console.info "[Verifier 11b] waited=" waited "stats=" (pr-str st) "skels=" skels "imgs=" (count imgs) "ready?=" ready?))
                    (when (and (< waited 3500) (not ready?))
                      (<! (timeout 40))
                      (recur (+ waited 40)))))
                (js/console.info "[Verifier 11c] poll finished, settling 250ms")
                (<! (timeout 250))
                (let [after-el    (when anchor-id
                                    (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                      after-y     (relative-top container after-el)
                      drift       (if (and (some? before-y) (some? after-y))
                                    (js/Math.abs (- after-y before-y))
                                    999.0)
                      cards-cnt   (.-length (.querySelectorAll container ".rich-embed-card"))
                      imgs        (array-seq (.querySelectorAll container ".embed-thumbnail-img"))
                      imgs-ok     (count (filter #(and (.-complete %) (pos? (.-naturalWidth %))) imgs))
                      skels-left  (.-length (.querySelectorAll container ".link-preview-container.is-loading"))
                      replies-ok  (.-length (.querySelectorAll container "[data-reply-state=\"resolved\"]"))
                      st          @!remote-stats
                      geo         (audit-contiguous-geometry container)]
                  (record! {:name   "11. Real js/fetch ^:defer Lifecycle (Skeleton -> Rich Card + ^:react <img> -> 404 Collapse)"
                            :pass?  (and (>= cards-cnt 1)
                                         (>= imgs-ok 1)
                                         (zero? skels-left)
                                         (<= drift 1.0)
                                         (:pass? geo))
                            :metric (str "cards = " cards-cnt
                                         ", loaded imgs = " imgs-ok
                                         ", 404-collapsed = " (:error st 0)
                                         ", async replies = " replies-ok
                                         ", stuck skeletons = " skels-left
                                         ", anchor shift = " (.toFixed (js/Number drift) 3) "px"
                                         ", max gap = " (.toFixed (js/Number (:max-gap-px geo)) 3) "px")})))

              ;; 12. Offscreen ^:defer Resolution & Lazy Viewport Re-Hydration (!dirty-offscreen-ids)
              (step! "12. Offscreen ^:defer Resolution & Lazy Re-Hydration")
              (set-remote-deferred-fn! false 260)
              (flush-remote-caches-fn!)
              (set! (.-scrollTop container) -1800)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 260))
              ;; Kick off slow remote fetches while at -1800, then immediately scroll away to bottom (0)
              (set-remote-deferred-fn! true 260)
              (<! (timeout 50))
              (set! (.-scrollTop container) 0)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              ;; Wait until in-flight offscreen fetches have all completed while we remain at bottom
              (loop [waited 0]
                (let [st @!remote-stats]
                  (when (and (< waited 2500)
                             (or (< waited 450)
                                 (pos? (:loading st 0))
                                 (pos? (:replies-loading st 0))))
                    (<! (timeout 40))
                    (recur (+ waited 40)))))
              ;; Now scroll back up to -1800 so !dirty-offscreen-ids flushes lazily via :set-viewport
              (set! (.-scrollTop container) -1800)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 350))
              (let [cards-cnt   (.-length (.querySelectorAll container ".rich-embed-card"))
                    skels-left  (.-length (.querySelectorAll container ".link-preview-container.is-loading"))
                    stale-rep   (.-length (.querySelectorAll container "[data-reply-state=\"loading\"]"))
                    geo         (audit-contiguous-geometry container)]
                (record! {:name   "12. Offscreen ^:defer Remote Resolution & Lazy Viewport Re-Hydration"
                          :pass?  (and (>= cards-cnt 1)
                                       (zero? skels-left)
                                       (zero? stale-rep)
                                       (:pass? geo))
                          :metric (str "re-hydrated cards = " cards-cnt
                                       ", stuck skeletons = " skels-left
                                       ", stale replies = " stale-rep
                                       ", max gap = " (.toFixed (js/Number (:max-gap-px geo)) 3) "px")}))

              ;; 13. Active Scroll During Live Remote ^:defer & ^:react Image Loads (Scroll-Pause Flush)
              (step! "13. Active Scroll During Live Remote ^:defer Loads")
              (set! (.-scrollTop container) -1600)
              (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
              (<! (timeout 260))
              (set-remote-deferred-fn! true 90)
              (flush-remote-caches-fn!)
              (let [steps        [-42 -58 -76 48 64 -54 -82 52 70 -46 -62 56]
                    max-jitter   (atom 0.0)
                    anchor-drops (atom 0)
                    checked-f    (atom 0)]
                (dotimes [f 60]
                  (let [raw-step  (nth steps (mod f (count steps)))
                        cur-st    (.-scrollTop container)
                        max-s     (max 0 (- (.-scrollHeight container) (.-clientHeight container)))
                        next-st   (min -200.0 (max (- (max 300.0 (- max-s 250.0))) (+ cur-st raw-step)))
                        act-step  (- next-st cur-st)
                        anchor-el (pick-mid-viewport-item container)
                        anchor-id (when anchor-el (.getAttribute anchor-el "data-item-id"))
                        before-y  (relative-top container anchor-el)]
                    (set! (.-scrollTop container) next-st)
                    (.dispatchEvent container (js/Event. "scroll" #js {:bubbles true}))
                    (<! (timeout 22))
                    (let [after-el (when anchor-id
                                     (.querySelector container (str "[data-item-id=\"" anchor-id "\"]")))
                          after-y  (relative-top container after-el)]
                      (if (and (some? before-y) (some? after-y))
                        (let [expected-dy (- act-step)
                              actual-dy   (- after-y before-y)
                              jitter      (js/Math.abs (- actual-dy expected-dy))]
                          (swap! checked-f inc)
                          (when (> jitter @max-jitter)
                            (reset! max-jitter jitter)))
                        (when (some? before-y)
                          (swap! anchor-drops inc))))))
                ;; Wait past the 150ms scroll-end debounce so !pending-defer-check? flushes cleanly
                (loop [waited 0]
                  (let [st    @!remote-stats
                        skels (.-length (.querySelectorAll container ".link-preview-container.is-loading"))]
                    (when (and (< waited 2500)
                               (or (< waited 400)
                                   (pos? (:loading st 0))
                                   (pos? skels)))
                      (<! (timeout 40))
                      (recur (+ waited 40)))))
                (<! (timeout 200))
                (let [cards-cnt  (.-length (.querySelectorAll container ".rich-embed-card"))
                      skels-left (.-length (.querySelectorAll container ".link-preview-container.is-loading"))
                      geo        (audit-contiguous-geometry container)]
                  (record! {:name   "13. Active Scroll During Live Remote ^:defer & ^:react Image Loads"
                            :pass?  (and (>= @checked-f 50)
                                         (zero? @anchor-drops)
                                         (<= @max-jitter 1.5)
                                         (>= cards-cnt 1)
                                         (zero? skels-left)
                                         (:pass? geo))
                            :metric (str "checked " @checked-f " frames, max jitter = "
                                         (.toFixed (js/Number @max-jitter) 3)
                                         "px, drops = " @anchor-drops
                                         ", settled cards = " cards-cnt
                                         ", stuck skeletons = " skels-left)})))
              (set-remote-deferred-fn! false 100)
              (flush-remote-caches-fn!))))
          (catch :default e
            (js/console.error "[Verifier] Suite crashed:" e)
            (record! {:name   (str "Suite Exception (" (:current-step @!test-report) ")")
                      :pass?  false
                      :metric (str e)}))
          (finally
            (let [final-results (:results @!test-report)
                  all-passed?   (and (seq final-results) (every? :pass? final-results))]
              (swap! !test-report assoc
                     :running?     false
                     :completed?   true
                     :current-step nil
                     :all-passed?  all-passed?)
              (set! js/window.__VIRTUALIZER_TEST_REPORT__ (clj->js @!test-report)))))))))
