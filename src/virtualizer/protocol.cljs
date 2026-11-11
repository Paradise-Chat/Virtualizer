(ns ^:virtualizer/skip virtualizer.protocol)

(defprotocol ILayoutSpec
  (extract-id [this raw-item])
  (precompile-item [this raw-item stream-id pretext-api])
  (enrich-items [this prepared-items])
  (estimate-height [this item width theme-metrics pretext-api])
  (ast-cache-key [this item revision])
  (render-item-hiccup [this item]))
