(ns virtualizer.harness.css)

(def harness-css
  ":root {
    --chat-avatar-size: 32px;
    --chat-avatar-gap: 14px;
    --chat-avatar-col-w: calc(var(--chat-avatar-size) + var(--chat-avatar-gap));
    --chat-padding-x: 40px;
    --chat-seq-padding: 10px;
    --chat-merged-padding: 5px;
    --chat-header-h: 19px;
    --chat-system-event-h: 42px;
    --chat-virtual-divider-h: 49px;
    --chat-reaction-row-h: 24px;
    --chat-media-margin: 0px;
    --chat-edited-label-h: 16px;
    --chat-reply-banner-h: 32.4px;
    --chat-text-wrap-buffer: 8px;
    --chat-url-wrap-buffer: 40px;
    --chat-quote-wrap-buffer: 19px;
    --chat-code-font: 500 13.68px \"fira code\", monospace;
    --chat-code-font-weight: 500;
    --chat-code-line-height: 20.52px;
    --chat-code-padding: 28px;
    --chat-sender-font-size: 16px;
    --chat-sender-font-weight: 600;
    --chat-timestamp-font-size: 11.2px;
    --chat-timestamp-font-weight: 400;
    --chat-state-font: italic 400 13.6px sans-serif;
    --chat-body-font-weight: 400;
    --chat-body-font: 400 15.2px Inter, sans-serif;
    --chat-body-line-height: 22.8px;
    --chat-new-messages-font: 700 12px Inter, sans-serif;
  }
  .timeline-wrapper {
    flex: 1;
    position: relative;
    display: flex;
    flex-direction: column;
    min-width: 0;
    min-height: 0;
  }
  .timeline-messages {
    min-width: 0;
    min-height: 0;
    max-width: 100%;
    width: 100%;
    height: 100%;
    flex: 1;
    flex-direction: column-reverse;
    display: flex;
    position: relative;
    overflow-y: auto;
    overflow-anchor: none !important;
  }
  .timeline-message {
    min-width: 0;
    display: flex;
    position: relative;
    flex-direction: row;
    align-items: flex-start;
    gap: var(--chat-avatar-gap);
    padding-left: calc(var(--chat-padding-x) / 2);
    padding-right: calc(var(--chat-padding-x) / 2);
    padding-top: calc(var(--chat-seq-padding) / 2);
    padding-bottom: calc(var(--chat-seq-padding) / 2);
    box-sizing: border-box;
  }
  .timeline-message.is-merged {
    padding-top: 0;
    padding-bottom: var(--chat-merged-padding);
  }
  .timeline-avatar-wrapper {
    flex-shrink: 0;
    width: var(--chat-avatar-size);
    height: var(--chat-avatar-size);
  }
  .timeline-avatar-wrapper.is-merged {
    height: 0px;
  }
  .timeline-content-wrapper {
    flex: 1;
    min-width: 0;
    min-height: 0;
  }
  .timeline-header {
    display: flex;
    height: var(--chat-header-h);
    flex-wrap: nowrap;
    align-items: center;
    gap: 5px;
    box-sizing: border-box;
  }
  .timeline-sender-name {
    font-weight: var(--chat-sender-font-weight);
    font-size: var(--chat-sender-font-size);
    line-height: 19px;
    cursor: pointer;
    display: inline-block;
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .timeline-timestamp {
    font-size: var(--chat-timestamp-font-size);
    line-height: 19px;
    color: #888888;
    font-weight: var(--chat-timestamp-font-weight);
  }
  .timeline-body {
    min-width: 0;
    max-width: 100%;
    font: var(--chat-body-font);
    line-height: var(--chat-body-line-height);
    white-space: pre-wrap;
    overflow-wrap: break-word;
    word-break: normal;
  }
  .body {
    color: #dbdee1;
    white-space: pre-wrap;
    word-wrap: break-word;
    overflow-wrap: break-word;
    word-break: normal;
    display: inline;
    max-width: 100%;
  }
  .timeline-edited-label {
    font-size: 0.7rem;
    color: #888;
    line-height: 1;
    font-style: italic;
    padding-left: 5px;
    opacity: 0.6;
    user-select: none;
    white-space: nowrap;
  }
  .timeline-reply-banner {
    display: flex;
    align-items: center;
    gap: 8px;
    color: #aaa;
    background: rgba(255, 255, 255, 0.05);
    padding: 6px 10px;
    border-radius: 6px;
    border-left: 3px solid #555;
    cursor: pointer;
    max-width: 100%;
    font-size: 13.6px;
    height: var(--chat-reply-banner-h);
    box-sizing: border-box;
    margin: 0;
    overflow: hidden;
  }
  .reply-content {
    display: flex;
    gap: 6px;
    align-items: baseline;
    overflow: hidden;
    width: 100%;
  }
  .reply-sender {
    font-weight: 600;
    flex-shrink: 0;
  }
  .reply-preview {
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .reactions-row {
    display: flex;
    flex-wrap: wrap;
    gap: 4px;
  }
  .reaction-pill {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    height: var(--chat-reaction-row-h);
    padding: 0 8px;
    background: #2b2d31;
    border: 1px solid transparent;
    border-radius: 8px;
    box-sizing: border-box;
    cursor: pointer;
  }
  .reaction-count {
    font-size: 11px;
    font-weight: 700;
    color: #b5bac1;
    line-height: 1;
  }
  .timeline-system-event {
    display: flex;
    justify-content: center;
    align-items: center;
    padding: 0 12px;
    color: #888;
    font: var(--chat-state-font);
    width: 100%;
    height: var(--chat-system-event-h);
    box-sizing: border-box;
    margin: 0;
  }
  .timeline-item-virtual-wrapper {
    display: block;
    width: 100%;
    min-height: 0;
  }
  .timeline-date-separator {
    display: flex;
    align-items: center;
    justify-content: center;
    padding: 16px 0;
    height: var(--chat-virtual-divider-h);
    box-sizing: border-box;
    width: 100%;
  }
  .separator-line {
    flex: 1;
    height: 1px;
    background: #3f4147;
  }
  .separator-text {
    padding: 0 12px;
    font-size: 0.75rem;
    font-weight: 600;
    color: #949ba4;
    text-transform: uppercase;
  }
  .link-preview-container.is-loading {
    margin-top: 6px;
    height: 48px;
    border-radius: 6px;
    background: linear-gradient(90deg, #2b2d31 25%, #383a40 50%, #2b2d31 75%);
    border-left: 3px solid #5865f2;
    padding: 8px 12px;
    box-sizing: border-box;
    display: flex;
    align-items: center;
    color: #949ba4;
    font-size: 12px;
  }
  .rich-embed-card {
    margin-top: 6px;
    padding: 10px 12px;
    border-radius: 6px;
    background: #2b2d31;
    border-left: 3px solid #5865f2;
    box-sizing: border-box;
    display: flex;
    flex-direction: column;
    gap: 4px;
    max-width: 420px;
  }
  .embed-site {
    font-size: 11px;
    font-weight: 600;
    color: #949ba4;
    text-transform: uppercase;
    letter-spacing: 0.03em;
  }
  .embed-title {
    font-size: 14px;
    font-weight: 700;
    color: #00a8fc;
    line-height: 1.3;
  }
  .embed-description {
    font-size: 12.5px;
    color: #dbdee1;
    line-height: 1.35;
  }
  .embed-thumbnail-wrap {
    margin-top: 6px;
    border-radius: 6px;
    overflow: hidden;
    line-height: 0;
  }
  .embed-thumbnail-img {
    display: block;
    max-width: 100%;
    height: auto;
    border-radius: 6px;
    cursor: pointer;
  }")

(defn ensure-harness-styles! []
  (when-not (js/document.getElementById "virtualizer-harness-css")
    (let [style-el (js/document.createElement "style")]
      (set! (.-id style-el) "virtualizer-harness-css")
      (set! (.-textContent style-el) harness-css)
      (.appendChild js/document.head style-el))))
