(ns virtualizer.harness.spec
  (:require [clojure.string :as str]
            [virtualizer.protocol :as proto]))

(defonce !worker-preview-state (atom {:enabled? false}))
(defonce !client-click-log (atom []))

(def code-block-style
  {:margin        0
   :padding       "14px 12px"
   :background    "#2d2d2d"
   :color         "#f8f8f2"
   :border-radius "6px"
   :font-weight   500
   :font-size     "13.68px"
   :font-family   "\"fira code\", monospace"
   :line-height   "20.52px"
   :white-space   "pre-wrap"
   :overflow-wrap "break-word"
   :word-break    "normal"
   :box-sizing    "border-box"})


(def code-inner-style
  {:font        "inherit"
   :line-height "inherit"
   :padding     0
   :background  "transparent"})


(defn ^:react client-badge-widget [{:keys [label item-id]}]
  [:span.client-widget-badge
   {:style    {:display       "inline-block"
               :background    "#5865f2"
               :color         "#ffffff"
               :padding       "0px 5px"
               :border-radius "4px"
               :font-size     "10px"
               :line-height   "14px"
               :margin-left   "6px"
               :cursor        "pointer"}
    :on-click (fn [e]
                (.stopPropagation e)
                (swap! !client-click-log conj {:type :react-boundary :id item-id :label label}))}
   (str "CLIENT:" label)])


(defn ^:defer deferred-status-banner [item-id has-url?]
  (let [{:keys [enabled?]} @!worker-preview-state]
    (if (and has-url? enabled?)
      [:div.deferred-banner
       {:style {:font-size "12px" :color "#58a6ff"}}
       (str "Deferred preview active for " item-id)]
      [:div {:style {:display "none"}}])))

(defn ^:ui reaction-pill [label count-num item-id]
  [:span.reaction-pill
   {:style    {:cursor "pointer" :user-select "none" :box-sizing "border-box"}
    :on-click (fn [e]
                (.preventDefault e)
                (.stopPropagation e)
                (swap! !client-click-log conj {:type :reaction :id item-id :label label}))}
   [:span.reaction-emoji {:style {:pointer-events "none"}} label]
   [:span.reaction-count {:style {:pointer-events "none"}} count-num]])

(defn ^:ui reaction-row [reactions item-id]
  [:div.reactions-row
   (for [[label cnt] reactions]
     ^{:key label}
     [reaction-pill label cnt item-id])])

(defn ^:ui reply-banner [reply-map item-id]
  [:div.timeline-reply-banner
   {:on-click (fn [e]
                (.preventDefault e)
                (.stopPropagation e)
                (swap! !client-click-log conj {:type :reply-jump :from item-id :to (:id reply-map)}))}
   [:div.reply-indicator "<-"]
   [:div.reply-content
    [:span.reply-sender (:sender reply-map)]
    [:span.reply-preview (:text reply-map)]]])

(defn ^:ui tile-header [sender ts item-id]
  [:div.timeline-header
   [:span.timeline-sender-name
    {:on-click (fn [e]
                 (.stopPropagation e)
                 (swap! !client-click-log conj {:type :sender-click :id item-id :sender sender}))}
    sender]
   [:span.timeline-timestamp (str ts)]
   [client-badge-widget {:label "LIVE" :item-id item-id}]])

(defn ^:ui tile-body [item]
  (let [{:keys [id body measure-str has-code-block? is-edited? in-reply-to has-url? unmeasured-extra-h]} item
        display-txt (or measure-str body)]
    [:div.timeline-body
     [:div.message-render-container
      (when in-reply-to
        [reply-banner in-reply-to id])
      (if has-code-block?
        [:pre {:style code-block-style}
         [:code {:style code-inner-style} display-txt]]
        [:span.body display-txt])
      (when is-edited?
        [:span.timeline-edited-label "(edited)"])
      (when (and unmeasured-extra-h (pos? unmeasured-extra-h))
        [:div.unmeasured-media-box
         {:style {:height        (str unmeasured-extra-h "px")
                  :background    "rgba(88, 101, 242, 0.15)"
                  :border        "1px dashed #5865f2"
                  :border-radius "4px"
                  :margin-top    "4px"
                  :box-sizing    "border-box"}}
         (str "Unmeasured Media +" unmeasured-extra-h "px")])
      [deferred-status-banner id has-url?]]]))


(defn ^:ui render-tile [item]
  (let [{:keys [id type sender ts merge-with-prev? reactions]} item]
    (cond
      (= type :virtual)
      [:div.timeline-item-virtual-wrapper
       [:div.timeline-date-separator {:style {:box-sizing "border-box" :height "49px"}}
        [:div.separator-line]
        [:span.separator-text (:label item)]
        [:div.separator-line]]]

      (= type :system)
      [:div.timeline-system-event
       [:span.system-text (:body item)]]

      :else
      [:div.timeline-message.is-message
       {:class (when merge-with-prev? "is-merged")}
       [:div.timeline-avatar-wrapper
        {:class (when merge-with-prev? "is-merged")}
        (when-not merge-with-prev?
          [:div {:style {:width "32px"
                         :height "32px"
                         :border-radius "50%"
                         :background "#383a40"}}])]
       [:div.timeline-content-wrapper
        (when-not merge-with-prev?
          [tile-header sender ts id])
        [tile-body item]
        (when (seq reactions)
          [reaction-row reactions id])]])))

(defn timeline-measuring-sticks [ruler-ref-fn]
  [:div#timeline-rulers
   {:style {:position "absolute" :visibility "hidden" :pointer-events "none" :z-index -1 :width "100%"}}
   [:div.swipe-foreground.timeline-message.is-message {:id "ruler-row" :ref ruler-ref-fn}
    [:div.timeline-avatar-wrapper {:id "ruler-avatar" :ref ruler-ref-fn}]
    [:div.timeline-content-wrapper {:id "ruler-content-wrapper" :ref ruler-ref-fn}
     [:div.timeline-header {:id "ruler-header" :ref ruler-ref-fn}
      [:span.timeline-sender-name "A"]
      [:span.timeline-timestamp "12:00 PM"]]
     [:div.timeline-reply-banner {:id "ruler-reply" :ref ruler-ref-fn} "Reply Text"]
     [:div.timeline-body {:id "ruler-text-plain" :ref ruler-ref-fn}
      [:div.message-render-container
       [:span.body "A"]]]
     [:div.timeline-body {:id "ruler-text-html" :ref ruler-ref-fn}
      [:div.message-render-container
       [:span.body.formatted [:p {:style {:margin 0}} "A"]]]]
     [:div.timeline-body
      [:pre {:id "ruler-code" :ref ruler-ref-fn :style code-block-style}
       [:code {:style code-inner-style} "A"]]]
     [:div {:style {:display "flex"}}
      [:span.timeline-edited-label {:id "ruler-edited" :ref ruler-ref-fn} "(edited)"]]
     [:div.reactions-row {:id "ruler-reaction" :ref ruler-ref-fn}
      [:span.reaction-pill {:style {:box-sizing "border-box"}} "[+1] 1"]]]]
   [:div.timeline-system-event {:id "ruler-system" :ref ruler-ref-fn} "System text"]
   [:div.timeline-item-virtual-wrapper {:id "ruler-divider" :ref ruler-ref-fn}
    [:div.timeline-date-separator {:style {:box-sizing "border-box" :height "49px"}}
     [:div.separator-line]
     [:span.separator-text "Today"]
     [:div.separator-line]]]])

(defn parse-px [val fallback]
  (let [v (js/parseFloat val)]
    (if (js/isNaN v) fallback v)))

(defn box-height [el style]
  (let [rect-h (.-height (.getBoundingClientRect el))
        mt     (parse-px (.getPropertyValue style "margin-top") 0)
        mb     (parse-px (.getPropertyValue style "margin-bottom") 0)]
    (+ rect-h mt mb)))

(defn extract-timeline-metrics [acc entry]
  (let [el    (.-target entry)
        id    (.-id el)
        rect  (.getBoundingClientRect el)
        style (js/window.getComputedStyle el)]
    (case id
      "ruler-text-html"
      (let [total-h (.-height rect)
            lh      (parse-px (.getPropertyValue style "line-height") (:line-height acc 22.8))]
        (assoc acc :html-vertical-tax (max 0 (- total-h lh))))

      "ruler-row"
      (assoc acc
             :row-w          (.-width rect)
             :seq-padding    (parse-px (.getPropertyValue style "--chat-seq-padding") 10)
             :merged-padding (parse-px (.getPropertyValue style "--chat-merged-padding") 5)
             :media-margin   (parse-px (.getPropertyValue style "--chat-media-margin") 0))

      "ruler-content-wrapper"
      (assoc acc :content-w (.-width rect))

      "ruler-reply"
      (assoc acc :reply-banner-h (box-height el style))

      "ruler-text-plain"
      (let [lh       (parse-px (.getPropertyValue style "line-height") 22.8)
            total-h  (.-height rect)
            fw       (.getPropertyValue style "font-weight")
            fs       (.getPropertyValue style "font-size")
            ff       (.getPropertyValue style "font-family")
            raw-font (str/trim (.getPropertyValue style "font"))
            font-str (if (empty? raw-font) (str fw " " fs " " ff) raw-font)]
        (assoc acc
               :line-height       lh
               :text-vertical-tax (max 0 (- total-h lh))
               :text-node-w       (.-width rect)
               :font              font-str))

      "ruler-code"
      (let [lh       (parse-px (.getPropertyValue style "line-height") 20.52)
            pt       (parse-px (.getPropertyValue style "padding-top") 14)
            pb       (parse-px (.getPropertyValue style "padding-bottom") 14)
            pl       (parse-px (.getPropertyValue style "padding-left") 12)
            pr       (parse-px (.getPropertyValue style "padding-right") 12)
            mt       (parse-px (.getPropertyValue style "margin-top") 0)
            mb       (parse-px (.getPropertyValue style "margin-bottom") 0)
            fw       (.getPropertyValue style "font-weight")
            fs       (.getPropertyValue style "font-size")
            ff       (.getPropertyValue style "font-family")
            raw-font (str/trim (.getPropertyValue style "font"))
            font-str (if (empty? raw-font) (str fw " " fs " " ff) raw-font)]
        (assoc acc
               :code-line-height lh
               :code-padding     (+ pt pb mt mb)
               :code-padding-x   (+ pl pr)
               :code-font        font-str))

      "ruler-avatar"   (assoc acc :avatar-h (.-height rect))
      "ruler-header"   (assoc acc :header-h (box-height el style))
      "ruler-edited"   (assoc acc :edited-label-h (.-height rect) :edited-label-w (.-width rect))
      "ruler-reaction" (let [h (box-height el style)]
                         (assoc acc :reaction-row-h h :reaction-pill-h (.-height rect)))
      "ruler-system"   (assoc acc :system-event-h (box-height el style))
      "ruler-divider"  (assoc acc :virtual-divider-h (box-height el style))
      acc)))

(defrecord HarnessTimelineSpec []
  proto/ILayoutSpec
  (extract-id [_ raw-item]
    (:id raw-item))

  (precompile-item [_ raw-item _stream-id pretext-api]
    (let [item-type       (keyword (or (:type raw-item) :message))
          body            (str (:body raw-item ""))
          has-url?        (boolean (re-find #"https?://[^\s]+" body))
          measure-str     (if has-url?
                            (str/replace body #"https?://[^\s]+"
                                         (fn [u]
                                           (let [s (if (coll? u) (first u) u)]
                                             (str/replace s #"([/=?&._:-])" "$1\u200B"))))
                            body)
          has-code-block? (boolean (:has-code-block? raw-item))
          font-str        (if has-code-block?
                            "500 13.68px \"fira code\", monospace"
                            "400 15.2px Inter, sans-serif")
          prep            (when (= item-type :message)
                            ((:prepare pretext-api) measure-str font-str {:whiteSpace "pre-wrap" :wordBreak "normal"}))]
      (assoc raw-item
             :type         item-type
             :measure-str  measure-str
             :has-url?     has-url?
             :pretext-prep prep)))

  (enrich-items [_ items]
    (loop [remaining items
           processed (transient [])
           last-msg  nil
           last-day  nil]
      (if (empty? remaining)
        (persistent! processed)
        (let [curr       (first remaining)
              day-bucket (when (:ts curr) (quot (:ts curr) 86400000))
              new-day?   (and day-bucket (not= day-bucket last-day))
              processed' (if new-day?
                           (conj! processed
                                  {:id    (str "virtual-divider-day-" day-bucket)
                                   :type  :virtual
                                   :tag   "DateDivider"
                                   :label (str "Date Divider #" day-bucket)
                                   :ts    (:ts curr)})
                           processed)
              is-msg?    (= (:type curr) :message)
              can-merge? (boolean (and is-msg?
                                       (not new-day?)
                                       last-msg
                                       (= (:sender curr) (:sender last-msg))
                                       (< (js/Math.abs (- (:ts curr) (:ts last-msg))) 300000)))
              enriched   (assoc curr :merge-with-prev? can-merge?)]
          (recur (rest remaining)
                 (conj! processed' enriched)
                 (if is-msg? enriched nil)
                 (or day-bucket last-day))))))

  (estimate-height [_ item width theme-metrics pretext-api]
    (case (keyword (:type item))
      :virtual (:virtual-divider-h theme-metrics 49)
      :system  (:system-event-h theme-metrics 42)
      (let [is-seq-start? (not (:merge-with-prev? item))
            avatar-h      (:avatar-h theme-metrics 32)
            row-w         (:row-w theme-metrics)
            text-node-w   (:text-node-w theme-metrics)
            horiz-chrome  (if (and row-w text-node-w (pos? row-w) (pos? text-node-w))
                            (- row-w text-node-w)
                            86)
            header-h      (:header-h theme-metrics 19)
            seq-padding   (:seq-padding theme-metrics 10)
            merged-pad    (:merged-padding theme-metrics 5)
            available-w   (max 0 (- width horiz-chrome))
            has-code?     (:has-code-block? item)
            code-pad-x    (if has-code? (:code-padding-x theme-metrics 24) 0)
            safe-w        (max 0 (- available-w code-pad-x))
            text-lh       (:line-height theme-metrics 22.8)
            base-lh       (if has-code?
                            (:code-line-height theme-metrics 20.52)
                            text-lh)
            code-pad      (if has-code? (:code-padding theme-metrics 28) 0)
            cache-key     (str (:id item) "-" safe-w "-" (boolean (:is-edited? item)))
            measured      ((:measure pretext-api) cache-key (:pretext-prep item) safe-w base-lh)
            edited-w      (:edited-label-w theme-metrics 43.5)
            edited-tax    (cond
                            (not (:is-edited? item)) 0
                            has-code?                text-lh
                            (> (+ (:last-line-width measured) edited-w) safe-w) base-lh
                            :else                    0)
            defer-h       (if (and (:has-url? item) (:enabled? @!worker-preview-state))
                            text-lh
                            0)
            v-tax         (:text-vertical-tax theme-metrics 0)
            body-h        (+ (:height measured) code-pad edited-tax defer-h v-tax)
            reply-h       (if (:in-reply-to item) (:reply-banner-h theme-metrics 32.4) 0)
            reaction-h    (if (seq (:reactions item)) (:reaction-row-h theme-metrics 24) 0)]
        (if is-seq-start?
          (+ (max avatar-h (+ header-h body-h reply-h)) seq-padding reaction-h)
          (+ body-h reply-h merged-pad reaction-h)))))

  (ast-cache-key [_ item revision]
    (hash [(:raw item) (:merge-with-prev? item) revision]))

  (render-item-hiccup [_ item]
    [render-tile item]))


(def sample-bodies
  ["Short single-line message."
   "A medium length message that wraps across two or three lines depending on the current viewport width so we can verify soft line wrapping against Pretext."
   "Multi-paragraph message with explicit line breaks:\nLine two of the message.\nLine three with trailing words that might wrap right near the edge of the container."
   "Check out this long URL https://example.org/api/v2/rooms/virtualizer/measurements/verify?filter=pretext&mode=offscreen-canvas&debug=true in the middle of a sentence."
   "(defn calculate-layout [items width]\n  (reduce (fn [acc item]\n            (+ acc (:height item)))\n          0\n          items))"
   "Another follow-up thought from the same sender to exercise merged sequence padding and zero-height avatar columns."])

(defn generate-synthetic-batch [start-idx count-items base-ts]
  (vec
   (map-indexed
    (fn [idx _]
      (let [n         (+ start-idx idx)
            id        (str "$msg-" n)
            ts        (+ base-ts (* idx 60000))
            boundary? (or (zero? idx) (= idx (dec count-items)))
            sender    (if boundary?
                        "alice"
                        (nth ["alice" "bob" "charlie" "alice"] (mod n 4)))
            body      (nth sample-bodies (mod n (count sample-bodies)))
            is-code   (= (mod n (count sample-bodies)) 4)]
        (cond
          (and (not boundary?) (zero? (mod n 25)))
          {:id    (str "virtual-divider-" n)
           :type  :virtual
           :label (str "Batch Divider #" (quot n 25))
           :ts    ts}

          (and (not boundary?) (= 12 (mod n 25)))
          {:id   (str "$sys-" n)
           :type :system
           :body (str sender " updated the room topic.")
           :ts   ts}

          :else
          {:id              id
           :type            :message
           :sender          sender
           :ts              ts
           :body            body
           :has-code-block? is-code
           :is-edited?      (zero? (mod n 7))
           :in-reply-to     (when (zero? (mod n 9))
                              {:id     (str "$msg-" (max 1 (dec n)))
                               :sender "bob"
                               :text   "Previous message preview text"})
           :reactions       (when (zero? (mod n 5))
                              [["[+1]" 3] ["[ACK]" 1]])})))
    (range count-items))))
