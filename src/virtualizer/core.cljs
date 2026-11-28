(ns ^:virtualizer/skip virtualizer.core
  (:require ["react" :as react]
            [goog.object :as gobj]
            [reagent.core :as r]
            [virtualizer.layout :as layout]
            [virtualizer.metrics :as metrics]
            [virtualizer.scroll :as scroll]
            [virtualizer.spec :as vspec]))

(defn- normalize-jump-id [raw-id]
  (if (map? raw-id)
    (or (:event-id raw-id) (:id raw-id))
    raw-id))

(defn- trackable-baseline-item? [item]
  (let [id   (:id item)
        id-s (when (some? id) (str id))
        t    (:type item)
        t-s  (cond
               (keyword? t) (name t)
               (string? t)  t
               :else        nil)]
    (and (some? id-s)
         (not= t-s "virtual")
         (not= id-s "read-marker")
         (not (.startsWith id-s "virtual-"))
         (not (.startsWith id-s "virt-"))
         (not (.startsWith id-s "date-divider-")))))

(defn- default-count-new-item? [item]
  (and (trackable-baseline-item? item)
       (not (:is-local? item))
       (not (:is-own? item))))

(defn- build-seen-id-set [items]
  (let [s (js/Set.)]
    (doseq [it items]
      (when (trackable-baseline-item? it)
        (.add s (str (:id it)))))
    s))

(defn- count-new-tail-items [items seen-ids count-fn]
  (if (or (nil? seen-ids) (zero? (.-size seen-ids)))
    {:count 0 :reset? true}
    (loop [idx       (dec (count items))
           new-count 0]
      (if (< idx 0)
        {:count 0 :reset? true}
        (let [it (nth items idx)
              id (:id it)]
          (if (and (some? id) (.has seen-ids (str id)))
            {:count new-count :reset? false}
            (recur (dec idx)
                   (if (count-fn it) (inc new-count) new-count))))))))

(defn VirtualItemWrapper [^js props]
  (let [id              (.-id props)
        item            (.-item props)
        item-type       (.-itemType props)
        layout-bottom   (.-layoutBottom props)
        layout-height   (.-layoutHeight props)
        calc-height     (.-calcHeight props)
        layout-width    (.-layoutWidth props)
        ast-version     (.-astVersion props)
        jump-target-id  (.-jumpTargetId props)
        render-item     (.-renderItem props)
        item-resize-obs (.-itemResizeObs props)
        dom-nodes       (.-domNodes props)
        el-ref          (react/useRef nil)]

    (react/useLayoutEffect
     (fn []
       (let [el (.-current el-ref)]
         (when el
           (when dom-nodes (.set ^js dom-nodes id el))
           (metrics/observe! item-resize-obs el))
         (fn []
           (when dom-nodes (.delete ^js dom-nodes id))
           (when el (metrics/unobserve! item-resize-obs el)))))
     #js [id item-resize-obs dom-nodes])

    (react/useLayoutEffect
     (fn []
       (let [el       (.-current el-ref)
             check-fn (when item-resize-obs (:check-element-fn! item-resize-obs))]
         (when (and el check-fn)
           (check-fn el)))
       js/undefined)
     #js [id layout-height calc-height layout-width ast-version item-resize-obs])

    (react/createElement "div"
                         #js {"data-item-id"       id
                              "data-item-type"     (str (or item-type ""))
                              "data-layout-bottom" (str (or layout-bottom 0))
                              "data-layout-height" layout-height
                              "data-calc-height"   (if (some? calc-height) (str calc-height) "")
                              "data-layout-width"  layout-width
                              "data-ast-version"   (str (or ast-version ""))
                              "ref"                el-ref
                              "className"          (if (= id jump-target-id) "is-jump-target" "")
                              "style"              #js {"width"      "100%"
                                                        "flexShrink" 0}}
                         (render-item item))))

(def MemoVirtualItemWrapper
  (react/memo VirtualItemWrapper
              (fn [^js prev ^js next]
                (let [p-item        (.-item prev)
                      n-item        (.-item next)
                      same-content? (if (some? (:worker-data n-item))
                                      (identical? (:worker-data p-item) (:worker-data n-item))
                                      (identical? p-item n-item))]
                  (and same-content?
                       (= (.-astVersion prev) (.-astVersion next))
                       (= (.-layoutHeight prev) (.-layoutHeight next))
                       (= (.-calcHeight prev) (.-calcHeight next))
                       (= (.-layoutWidth prev) (.-layoutWidth next))
                       (= (.-jumpTargetId prev) (.-jumpTargetId next))
                       (= (:unread? p-item) (:unread? n-item)))))))

(defn VirtualItemsRenderer [^js props]
  (let [visible-window  (.-visibleWindow props)
        items-map       (.-itemsMap props)
        total-height    (.-totalHeight props)
        jump-target-id  (.-jumpTargetId props)
        render-item     (.-renderItem props)
        item-resize-obs (.-itemResizeObs props)
        dom-nodes       (.-domNodes props)
        on-layout-pass  (.-onLayoutPass props)
        first-vis       (first visible-window)
        last-vis        (last visible-window)
        bottom-gap      (if first-vis (:bottom first-vis 0) total-height)
        top-gap         (if last-vis (max 0 (- total-height (+ (:bottom last-vis 0) (:height last-vis 0)))) 0)
        seen-keys       (js/Set.)
        children        #js []]

    (react/useLayoutEffect
     (fn []
       (when dom-nodes
         (doseq [{:keys [id bottom height]} visible-window]
           (when-let [el (.get ^js dom-nodes id)]
             (.setAttribute el "data-layout-bottom" (str (or bottom 0)))
             (.setAttribute el "data-layout-height" (str (or height 0))))))
       (when on-layout-pass
         (on-layout-pass))
       js/undefined))

    (.push children
           (react/createElement "div"
                                #js {"key"   "bottom-gap"
                                     "style" #js {"height"         (str bottom-gap "px")
                                                  "overflowAnchor" "none"
                                                  "flexShrink"     0
                                                  "width"          "100%"}}))

    (doseq [{:keys [id bottom height calc-height layout-width ast-version] :as layout-item} visible-window]
      (let [key-str (str id)]
        (when (and (some? id) (not (.has seen-keys key-str)))
          (.add seen-keys key-str)
          (let [real-item (or (get items-map id) layout-item)
                wd        (:worker-data real-item)
                eff-ver   (or ast-version
                              (:ast-version real-item)
                              (when (and wd (object? wd))
                                (gobj/get wd "ast-version")))
                eff-calc  (or calc-height (:calc-height real-item))
                item-type (when-let [t (:type real-item)]
                            (cond
                              (string? t)  t
                              (keyword? t) (name t)
                              (object? t)  (.-name t)
                              :else        (str t)))]
            (.push children
                   (react/createElement MemoVirtualItemWrapper
                                        #js {"key"           key-str
                                             "id"            id
                                             "item"          real-item
                                             "itemType"      item-type
                                             "layoutBottom"  (or bottom (:bottom real-item) 0)
                                             "layoutHeight"  height
                                             "calcHeight"    eff-calc
                                             "layoutWidth"   (or layout-width (:layout-width real-item) 0)
                                             "astVersion"    eff-ver
                                             "jumpTargetId"  jump-target-id
                                             "renderItem"    render-item
                                             "itemResizeObs" item-resize-obs
                                             "domNodes"      dom-nodes}))))))

    (.push children
           (react/createElement "div"
                                #js {"key"   "top-gap"
                                     "style" #js {"height"         (str top-gap "px")
                                                  "overflowAnchor" "none"
                                                  "flexShrink"     0
                                                  "width"          "100%"}}))

    (react/createElement react/Fragment nil children)))

(defn virtualized-list [initial-props]
  (let [!scroll-el        (atom nil)
        !dom-nodes        (js/Map.)
        !anchor-state     (atom {:primary nil :candidates [] :by-id {}})
        !pagination-state (atom {:older-sig nil :older-ts 0 :newer-sig nil :newer-ts 0})
        !scroll-top        (r/atom 0)
        !at-bottom?        (r/atom true)
        !jumping?          (atom false)
        !returning-to-live? (atom false)
        !jump-timer        (atom nil)
        !momentum-timer    (atom nil)
        !settle-raf        (atom nil)
        !centered-jump     (atom nil)
        !scroll-timer     (atom nil)
        !latest-props     (atom initial-props)
        !latest-items     (atom (:items initial-props []))
        !measured         (r/atom {})
        !container-width  (r/atom 800)
        !client-height    (r/atom 600)
        !theme-metrics    (r/atom (or (:default-theme-metrics initial-props)
                                      {:font "400 15.2px Inter, sans-serif" :line-height 22.8}))
        !last-context     (atom {:width nil :theme nil :measured nil})
        !last-vis-ids     (atom nil)
        !seen-tail-ids    (atom nil)
        !seen-baseline    (atom nil)
        !norm-cache       (atom {:raw-items nil :measured nil :items [] :items-map {}})
        normalize-items!  (fn [raw-items raw-map measured]
                            (let [cached @!norm-cache]
                              (if (and (identical? raw-items (:raw-items cached))
                                       (identical? raw-map (:raw-map cached))
                                       (identical? measured (:measured cached)))
                                cached
                                (let [norm-items (layout/normalize-items-layout raw-items measured)
                                      base-map   (or raw-map {})
                                      norm-map   (reduce (fn [acc it]
                                                           (let [id   (:id it)
                                                                 orig (get base-map id)]
                                                             (assoc acc id (if orig (merge orig it) it))))
                                                         base-map
                                                         norm-items)
                                      entry      {:raw-items raw-items
                                                  :raw-map   raw-map
                                                  :measured  measured
                                                  :items     norm-items
                                                  :items-map norm-map}]
                                  (reset! !norm-cache entry)
                                  entry))))
        restore-overflow!  (fn []
                             (when-let [el @!scroll-el]
                               (set! (.. el -style -overflowY) "auto")
                               (try
                                 (set! (.. el -style -WebkitOverflowScrolling) "touch")
                                 (catch :default _ nil))))
        lock-overflow!     (fn [el]
                             (when el
                               (set! (.. el -style -overflowY) "hidden")
                               (try
                                 (set! (.. el -style -WebkitOverflowScrolling) "auto")
                                 (catch :default _ nil))))
        clear-jump-timers! (fn []
                             (when-let [t @!jump-timer]
                               (js/clearTimeout t)
                               (reset! !jump-timer nil))
                             (when-let [mt @!momentum-timer]
                               (js/clearTimeout mt)
                               (reset! !momentum-timer nil))
                             (when-let [raf @!settle-raf]
                               (js/cancelAnimationFrame raf)
                               (reset! !settle-raf nil))
                             (restore-overflow!))
        compensate-now!   (fn []
                            (when-let [el @!scroll-el]
                              (let [props   @!latest-props
                                    jump-id (normalize-jump-id (:jump-target-id props))]
                                (when (nil? jump-id)
                                  (reset! !centered-jump nil))
                                (cond
                                  @!returning-to-live?
                                  (when-not (:focus-mode? props)
                                    (when (> (js/Math.abs (.-scrollTop el)) 0.5)
                                      (set! (.-scrollTop el) 0))
                                    (when (pos? @!scroll-top)
                                      (reset! !scroll-top 0))
                                    (when-not @!at-bottom?
                                      (reset! !at-bottom? true))
                                    (when (seq (:items props))
                                      (scroll/refresh-anchors! el !dom-nodes !anchor-state true)
                                      (when-not @!settle-raf
                                        (reset! !settle-raf
                                                (js/requestAnimationFrame
                                                 (fn []
                                                   (reset! !settle-raf nil)
                                                   (clear-jump-timers!)
                                                   (when-let [cur-el @!scroll-el]
                                                     (set! (.-scrollTop cur-el) 0)
                                                     (scroll/refresh-anchors! cur-el !dom-nodes !anchor-state true))
                                                   (reset! !scroll-top 0)
                                                   (reset! !at-bottom? true)
                                                   (reset! !centered-jump nil)
                                                   (reset! !returning-to-live? false)
                                                   (reset! !jumping? false)))))))

                                  (and jump-id (not= jump-id @!centered-jump))
                                  (when (scroll/center-target-element! el !dom-nodes jump-id !anchor-state !scroll-top !at-bottom?)
                                    (reset! !centered-jump jump-id))

                                  :else
                                  (scroll/compensate-anchor! el
                                                             !dom-nodes
                                                             !anchor-state
                                                             !scroll-top
                                                             @!at-bottom?
                                                             (:focus-mode? props)
                                                             @!jumping?)))))
        item-resize-obs   (metrics/create-item-observer !latest-items !measured compensate-now!)
        theme-obs         (metrics/create-theme-observer !theme-metrics (:extract-metrics-fn initial-props))
        container-obs     (metrics/create-container-observer !container-width !client-height)
        ruler-ref-fn      (fn [el] (when el (metrics/observe! theme-obs el)))
        container-ref-fn  (fn [el]
                            (when el
                              (reset! !scroll-el el)
                              (let [cw (.-clientWidth el)
                                    ch (.-clientHeight el)]
                                (when (pos? cw) (reset! !container-width cw))
                                (when (pos? ch) (reset! !client-height ch)))
                              (metrics/observe! container-obs el)))
        do-jump-bottom!   (fn []
                            (let [props          @!latest-props
                                  return-live-fn (or (:on-return-to-live props) (:on-jump-live props))]
                              (clear-jump-timers!)
                              (reset! !pagination-state {:older-sig nil :older-ts 0 :newer-sig nil :newer-ts 0})
                              (reset! !anchor-state {:primary nil :candidates [] :by-id {}})
                              (if (and (:focus-mode? props) return-live-fn)
                                (do
                                  (reset! !jumping? true)
                                  (reset! !returning-to-live? true)
                                  (reset! !seen-tail-ids nil)
                                  (reset! !seen-baseline nil)
                                  (when-let [clear-fn (:clear-pending! item-resize-obs)]
                                    (clear-fn))
                                  (when (seq @!measured)
                                    (reset! !measured {}))
                                  (when-let [el @!scroll-el]
                                    (lock-overflow! el)
                                    (set! (.-scrollTop el) 0)
                                    (reset! !scroll-top 0)
                                    (reset! !at-bottom? true)
                                    (reset! !momentum-timer
                                            (js/setTimeout
                                             (fn []
                                               (reset! !momentum-timer nil)
                                               (restore-overflow!)
                                               (when-let [cur-el @!scroll-el]
                                                 (set! (.-scrollTop cur-el) 0)))
                                             90)))
                                  (reset! !jump-timer
                                          (js/setTimeout
                                           (fn []
                                             (reset! !jump-timer nil)
                                             (restore-overflow!)
                                             (when-let [cur-el @!scroll-el]
                                               (set! (.-scrollTop cur-el) 0)
                                               (scroll/refresh-anchors! cur-el !dom-nodes !anchor-state true))
                                             (reset! !scroll-top 0)
                                             (reset! !at-bottom? true)
                                             (reset! !returning-to-live? false)
                                             (reset! !jumping? false))
                                           4000))
                                  (return-live-fn))
                                (when-let [el @!scroll-el]
                                  (reset! !jumping? true)
                                  (reset! !returning-to-live? false)
                                  (lock-overflow! el)
                                  (set! (.-scrollTop el) 0)
                                  (reset! !scroll-top 0)
                                  (reset! !at-bottom? true)
                                  (r/flush)
                                  (set! (.-scrollTop el) 0)
                                  (scroll/refresh-anchors! el !dom-nodes !anchor-state true)
                                  (reset! !momentum-timer
                                          (js/setTimeout
                                           (fn []
                                             (reset! !momentum-timer nil)
                                             (restore-overflow!)
                                             (when-let [cur-el @!scroll-el]
                                               (set! (.-scrollTop cur-el) 0))
                                             (reset! !settle-raf
                                                     (js/requestAnimationFrame
                                                      (fn []
                                                        (reset! !settle-raf nil)
                                                        (when-let [cur-el @!scroll-el]
                                                          (set! (.-scrollTop cur-el) 0)
                                                          (scroll/refresh-anchors! cur-el !dom-nodes !anchor-state true))
                                                        (reset! !scroll-top 0)
                                                        (reset! !at-bottom? true)
                                                        (reset! !jumping? false)))))
                                           90))))))
        sync-context!     (fn [props]
                            (when-let [on-change (:on-layout-context-change props)]
                              (let [items         (:items props [])
                                    items-map     (or (:items-map props)
                                                      (reduce (fn [acc it] (assoc acc (:id it) it)) {} items))
                                    w             @!container-width
                                    t             @!theme-metrics
                                    ctx           @!last-context
                                    dims-changed? (or (not= w (:width ctx))
                                                      (not= t (:theme ctx)))
                                    _             (if dims-changed?
                                                    (do
                                                      (when-let [clear-fn (:clear-pending! item-resize-obs)]
                                                        (clear-fn))
                                                      (when (seq @!measured)
                                                        (reset! !measured {})))
                                                    (let [raw-m    @!measured
                                                          pruned-m (metrics/prune-stale-measurements raw-m items-map)]
                                                      (when (not= raw-m pruned-m)
                                                        (reset! !measured pruned-m))))
                                    m             (metrics/export-heights @!measured)]
                                (when (or dims-changed?
                                          (not= m (:measured ctx)))
                                  (reset! !last-context {:width w :theme t :measured m})
                                  (on-change w t m)))))]
    (r/create-class
     {:display-name "VirtualizedList"

      :component-did-mount
      (fn [this]
        (let [props (r/props this)]
          (when (vspec/validate-specs?)
            (let [{:keys [valid? explain]} (vspec/validate-list-props props)]
              (when-not valid?
                (js/console.warn "[Virtualizer Spec] Invalid virtualized-list props:" explain))))
          (reset! !latest-props props)
          (sync-context! props)))

      :component-did-update
      (fn [this _old-argv]
        (let [props (r/props this)]
          (reset! !latest-props props)
          (sync-context! props)
          (when-let [el @!scroll-el]
            (scroll/check-pagination! el
                                      props
                                      !pagination-state
                                      @!jumping?
                                      @!centered-jump))))

      :component-will-unmount
      (fn [_]
        (clear-jump-timers!)
        (when-let [t @!scroll-timer] (js/clearTimeout t))
        (metrics/disconnect-all! item-resize-obs)
        (metrics/disconnect-all! theme-obs)
        (metrics/disconnect-all! container-obs))

      :reagent-render
      (fn [props]
        (reset! !latest-props props)
        (let [raw-items              (:items props [])
              raw-map                (:items-map props)
              lookup-map             (or raw-map
                                         (reduce (fn [acc it] (assoc acc (:id it) it)) {} raw-items))
              measured               (metrics/prune-stale-measurements @!measured lookup-map)
              {:keys [items items-map]} (normalize-items! raw-items raw-map measured)
              _                      (reset! !latest-items items)
              _width                 @!container-width
              _theme                 @!theme-metrics
              client-h               @!client-height
              st                     @!scroll-top
              at-bottom?             @!at-bottom?
              focus-mode?            (boolean (:focus-mode? props))
              returning-live?        @!returning-to-live?
              stick-to-bottom?       (or returning-live? (and at-bottom? (not focus-mode?)))
              live-st                (if stick-to-bottom?
                                       0
                                       (if-let [el @!scroll-el]
                                         (js/Math.abs (.-scrollTop el))
                                         st))
              jump-target-id         (normalize-jump-id (:jump-target-id props))
              pending-jump-item      (when (and (not returning-live?)
                                                jump-target-id
                                                (not= jump-target-id @!centered-jump))
                                       (get items-map jump-target-id))
              total-height           (layout/total-height items)
              candidates             (:candidates @!anchor-state)
              active-anchor          (when-not stick-to-bottom?
                                       (or (some #(when (and (:valid? % true)
                                                             (:in-vp? % true)
                                                             (contains? items-map (:id %)))
                                                    %)
                                                 candidates)
                                           (let [p (:primary @!anchor-state)]
                                             (when (and p (:valid? p true) (contains? items-map (:id p)))
                                               p))))
              anchor-item            (cond
                                       pending-jump-item
                                       pending-jump-item

                                       active-anchor
                                       (get items-map (:id active-anchor))

                                       :else nil)
              anchor-vis-offset      (if pending-jump-item
                                       (* 0.5 (+ client-h (:height pending-jump-item 0)))
                                       (:vis-offset active-anchor))
              anchor-layout-top      (when (and (not pending-jump-item) active-anchor)
                                       (:layout-top active-anchor))
              visible-window         (layout/get-visible-window items
                                                                live-st
                                                                client-h
                                                                layout/default-overscan
                                                                anchor-item
                                                                anchor-vis-offset
                                                                anchor-layout-top)
              vis-ids                (mapv :id visible-window)
              _                      (when (and (:on-viewport-change props)
                                                (not= vis-ids @!last-vis-ids))
                                       (reset! !last-vis-ids vis-ids)
                                       ((:on-viewport-change props) vis-ids))
              wrapper-class          (:wrapper-class props "timeline-wrapper")
              scroll-container-class (:scroll-container-class props "timeline-messages")
              render-item            (:render-item props)
              render-sticks          (:render-measuring-sticks props)
              render-jump-btn        (:render-jump-button props)
              render-empty           (or (:render-empty props) (:render-empty-state props))
              render-loading         (:render-loading-overlay props)
              count-new-fn           (or (:count-new-item? props) default-count-new-item?)
              new-below-count        (cond
                                       (or focus-mode? (empty? items))
                                       (do
                                         (reset! !seen-tail-ids nil)
                                         (reset! !seen-baseline nil)
                                         0)

                                       at-bottom?
                                       (do
                                         (when-not (identical? items @!seen-baseline)
                                           (reset! !seen-tail-ids (build-seen-id-set items))
                                           (reset! !seen-baseline items))
                                         0)

                                       :else
                                       (let [{:keys [count reset?]}
                                             (count-new-tail-items items @!seen-tail-ids count-new-fn)]
                                         (when reset?
                                           (reset! !seen-tail-ids (build-seen-id-set items))
                                           (reset! !seen-baseline items))
                                         count))]
          [:div {:class wrapper-class
                 :style {:flex           1
                         :display        "flex"
                         :flex-direction "column"
                         :position       "relative"
                         :min-width      0
                         :min-height     0}}
           (when render-sticks
             (render-sticks ruler-ref-fn))

           (when (and (or (:loading-older? props) (:loading-newer? props)) render-loading)
             (render-loading))

           [:div {:class     (str scroll-container-class (when jump-target-id " jumping-animation"))
                  :ref       container-ref-fn
                  :style     {:display         "flex"
                              :flex-direction  "column-reverse"
                              :flex            1
                              :overflow-anchor "none"
                              :overflow-y      "auto"
                              :min-height      0}
                  :on-scroll (fn [e]
                               (let [el (.-currentTarget e)]
                                 (if @!jumping?
                                   (when (and (or @!returning-to-live? @!at-bottom?)
                                              (> (js/Math.abs (.-scrollTop el)) 0.5))
                                     (set! (.-scrollTop el) 0))
                                   (let [raw-st      (js/Math.abs (.-scrollTop el))
                                         now-bot?    (<= raw-st 2.0)
                                         prev-st     @!scroll-top
                                         bot-change? (not= now-bot? @!at-bottom?)
                                         st-change?  (> (js/Math.abs (- raw-st prev-st)) 8.0)]
                                     (when bot-change?
                                       (reset! !at-bottom? now-bot?))
                                     (scroll/refresh-anchors! el !dom-nodes !anchor-state false)
                                     (when (or st-change? bot-change?)
                                       (reset! !scroll-top raw-st)
                                       (r/flush)
                                       (scroll/refresh-anchors! el !dom-nodes !anchor-state false))
                                     (scroll/check-pagination! el
                                                               @!latest-props
                                                               !pagination-state
                                                               @!jumping?
                                                               @!centered-jump)
                                     (when-let [on-scroll-state (:on-scroll-state-change @!latest-props)]
                                       (when-not @!scroll-timer
                                         (on-scroll-state true))
                                       (when-let [t @!scroll-timer]
                                         (js/clearTimeout t))
                                       (reset! !scroll-timer
                                               (js/setTimeout
                                                (fn []
                                                  (reset! !scroll-timer nil)
                                                  (on-scroll-state false))
                                                150)))))))}
            (if (and (empty? items) render-empty)
              (render-empty)
              (react/createElement VirtualItemsRenderer
                                   #js {"visibleWindow" visible-window
                                        "itemsMap"      items-map
                                        "totalHeight"   total-height
                                        "jumpTargetId"  jump-target-id
                                        "renderItem"    render-item
                                        "itemResizeObs" item-resize-obs
                                        "domNodes"      !dom-nodes
                                        "onLayoutPass"  compensate-now!}))]

           (when (and (or (not at-bottom?) focus-mode?) render-jump-btn)
             (render-jump-btn do-jump-bottom! focus-mode? new-below-count))]))})))
