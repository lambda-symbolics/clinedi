;;;; -- Package definition --

(defpackage #:clinedi
  (:use #:cl)
  (:export
   #:lisp-source-layout
   #:pasted-path
   #:pasted-path-token
   #:terminal-disable-input-echo
   #:terminal-read-concealed-line
   #:terminal-restore-input-echo
   #:input-pump
   #:input-pump-call-with-exclusive-input
   #:input-pump-call-with-input-paused
   #:input-pump-error
   #:input-pump-error-message
   #:input-pump-live-p
   #:input-pump-name
   #:input-pump-paused-p
   #:input-pump-reader-thread-p
   #:input-pump-start
   #:input-pump-stop
   #:input-pump-wake
   #:make-input-pump
   #:terminal
   #:stream-terminal
   #:posix-terminal
   #:win32-terminal
   #:host-terminal
   #:terminal-standard-input-file-descriptor
   #:stream-terminal-create
   #:terminal-rows
   #:terminal-columns
   #:terminal-interactive-p
   #:terminal-styled-p
   #:terminal-started-p
   #:terminal-set-dimensions
   #:terminal-start
   #:terminal-stop
   #:terminal-read-event
   #:terminal-try-read-event
   #:terminal-input-ready-p
   #:terminal-write
   #:terminal-write-text
   #:terminal-enter-alternate-screen
   #:terminal-leave-alternate-screen
   #:terminal-flush
   #:stream-terminal-input-stream
   #:stream-terminal-output-stream
   #:stream-terminal-input-file-descriptor
   #:stream-terminal-pending-input-stream
   #:stream-terminal-saved-terminal-mode
   #:terminal-capture-input-mode
   #:terminal-activate-input-mode
   #:terminal-restore-input-mode
   #:terminal-file-descriptor-size
   #:terminal-current-size
   #:terminal-error
   #:terminal-error-message
   #:terminal-error-operation
   #:terminal-error-cause
   #:read-paste-burst
   #:terminal-read-editing-event
   #:terminal-bracketed-paste-enable-sequence
   #:terminal-bracketed-paste-disable-sequence
   #:terminal-keyboard-enhancement-enable-sequence
   #:terminal-keyboard-enhancement-disable-sequence
   #:*terminal-default-rows*
   #:*terminal-default-columns*
   #:*terminal-escape-character*
   #:*terminal-escape-delay-seconds*
   #:*terminal-unbracketed-paste-coalesce-seconds*
   #:*terminal-unbracketed-paste-maximum-characters*

   #:line-editor-state #:line-editor-history-navigating-p
   #:line-editor-snapshot #:line-editor-restore #:line-editor-replace-history
   #:selection-session #:make-selection-session
   #:selection-session-selector #:selection-session-query
   #:selection-session-selected-id #:selection-session-select-id
   #:selection-session-replace-items #:selection-session-handle-event
   #:run-selection-session
   ;; Identity
   #:*clinedi-version*

   ;; Unicode text geometry
   #:grapheme-next-boundary
   #:grapheme-previous-boundary
   #:grapheme-boundary-at-or-after
   #:grapheme-cell-width
   #:text-cell-width
   #:text-cell-prefix
   #:text-cell-ellipsize
   #:text-cell-fit
   #:text-cell-window
   #:wrap-text
   #:sanitize-text
   #:text-range-error
   #:text-range-error-text
   #:text-range-error-start
   #:text-range-error-end

   #:progress-bar-spans

   ;; ANSI presentation
   #:*presentation-enabled*
   #:ansi-colorize
   #:ansi-reverse-video
   #:ansi-cursor-up
   #:ansi-cursor-down
   #:ansi-cursor-column
   #:ansi-cursor-hide
   #:ansi-cursor-show
   #:ansi-clear-below
   #:ansi-clear-line-right
   #:ansi-clear-screen
   #:semantic-prompt-marker-sequence
   #:semantic-prompt-redraw-error
   #:semantic-prompt-redraw-error-marker
   #:program-status-sequence
   #:program-status-error
   #:program-status-error-field
   #:program-status-error-value
   #:program-status-error-state
   #:program-status-identifier-p
   #:program-status-text
   #:program-status-records
   #:program-status-records-application
   #:program-status-records-current
   #:program-status-records-update
   #:program-status-records-replay
   #:program-status-records-reset
   #:*program-status-record-limit*
   #:*program-status-title-octets*
   #:*program-status-message-octets*
   #:window-title-sequence
   #:default-color-sequence
   #:default-color-error
   #:default-color-error-layer
   #:default-color-error-color
   #:default-color-reset-sequence
   #:alternate-screen-enter-sequence
   #:alternate-screen-leave-sequence
   #:mouse-reporting-enable-sequence
   #:mouse-reporting-disable-sequence
   ;; Terminal mode tracking
   #:mode-tracking-output-stream
   #:make-mode-tracking-output-stream
   #:mode-tracking-output-stream-output
   #:mode-tracking-output-stream-imposed-modes
   #:mode-tracking-output-stream-restore
   ;; Transcript viewport
   #:transcript-viewport
   #:make-transcript-viewport
   #:transcript-viewport-width
   #:transcript-viewport-top
   #:transcript-viewport-height
   #:transcript-viewport-maximum-top
   #:transcript-viewport-row-count
   #:transcript-viewport-row-display
   #:transcript-viewport-row-text
   #:transcript-viewport-chunk-count
   #:transcript-viewport-chunk-text
   #:transcript-viewport-chunk-tag
   #:transcript-viewport-character-limit
   #:transcript-viewport-evict-function
   #:transcript-viewport-evicted-count
   #:transcript-viewport-resident-characters
   #:transcript-viewport-last-tag
   #:transcript-viewport-following-p
   #:transcript-viewport-append
   #:transcript-viewport-prepend
   #:transcript-viewport-replace
   #:transcript-viewport-splice
   #:transcript-viewport-resize
   #:transcript-viewport-layout
   #:transcript-viewport-scroll
   #:transcript-viewport-scroll-to-top
   #:transcript-viewport-follow
   #:transcript-viewport-page-rows
   #:transcript-viewport-jump
   #:transcript-viewport-jump-tagged
   #:transcript-viewport-hit
   #:transcript-viewport-selection-start
   #:transcript-viewport-selection-extend
   #:transcript-viewport-selection-edge
   #:transcript-viewport-selection-autoscroll
   #:transcript-viewport-selection-clear
   #:transcript-viewport-selection-text
   #:transcript-viewport-checkpoint
   #:transcript-viewport-rollback
   ;; Fullscreen frame painting
   #:frame-snapshot
   #:make-frame-snapshot
   #:frame-snapshot-height
   #:frame-snapshot-width
   #:frame-snapshot-rows
   #:frame-snapshot-delta
   #:frame-snapshot-apply
   #:frame-painter
   #:make-frame-painter
   #:frame-painter-invalidate
   #:frame-painter-frame
   #:frame-painter-paint
   #:ansi-strip
   #:ansi-display-width
   #:styled-text-error
   #:styled-text-error-text
   #:styled-text-error-display
   #:wrap-styled-text
   #:wrap-styled-editor-text
   #:wrap-styled-editor-rows

   ;; Web URLs and hyperlinks
   #:*url-schemes*
   #:*url-trailing-punctuation*
   #:url-ranges
   #:url-at
   #:web-url-p
   #:ansi-hyperlink
   #:ansi-link-urls

   ;; Programmable keymaps
   #:keymap
   #:make-keymap
   #:copy-keymap
   #:keymap-parent
   #:keymap-bindings
   #:keymap-bind
   #:keymap-unbind
   #:keymap-lookup
   #:default-line-editor-keymap

   ;; Incremental editing
   #:line-editor
   #:make-line-editor
   #:line-editor-create
   #:line-editor-text
   #:*default-word-delimiters*
   #:line-editor-cursor
   #:line-editor-auto-pair-p
   #:line-editor-word-delimiter-mode-p
   #:line-editor-word-delimiters
   #:line-editor-toggle-word-delimiter-mode
   #:line-editor-history
   #:line-editor-history-limit
   #:line-editor-history-character-limit
   #:line-editor-history-older-function
   #:line-editor-history-newer-function
   #:line-editor-history-offset
   #:line-editor-history-match-function
   #:line-editor-keymap
   #:line-editor-set-text
   #:line-editor-clear
   #:line-editor-add-history
   #:line-editor-command-for-event
   #:line-editor-execute-command
   #:line-editor-handle-event
   #:line-editor-event-error
   #:line-editor-event-error-event
   #:line-editor-event-error-kind
   #:line-editor-move-vertical
   #:line-editor-move-row-boundary
   #:line-editor-render

   ;; Candidate selection
   #:selector
   #:make-selector
   #:selector-items
   #:selector-selection
   #:selector-visible-count
   #:selector-arrangement
   #:selector-column-count
   #:selector-set-items
   #:selector-selected-item
   #:selector-move
   #:selector-window
   #:selector-arrange
   #:selector-handle-event

   ;; Input and layout
   #:enable-keyboard-enhancement
   #:disable-keyboard-enhancement
   #:enable-bracketed-paste
   #:disable-bracketed-paste
   #:read-event
   #:screen-position
   #:screen-window
   #:write-display
   #:render-line
   #:print-candidates
   #:split-prompt

   ;; Scrollback-safe live application regions
   #:live-region
   #:make-live-region
   #:live-region-columns
   #:live-region-maximum-rows
   #:live-region-row-count
   #:live-region-cursor-row
   #:live-region-cursor-column
   #:live-region-cursor-visible-p
   #:live-region-set-cursor-visible
   #:live-region-visible-p
   #:live-region-present
   #:live-region-append-and-present
   #:live-region-append
   #:live-region-suspend
   #:live-region-resume
   #:live-region-dismiss
   #:live-region-resize
   #:live-region-text-error
   #:live-region-text-error-text
   #:call-with-live-region-suspended
   #:with-live-region-suspended

   ;; Blocking frontend
   #:edit-line)
  (:documentation
   "Portable editing state, Unicode terminal geometry and line input."))

(in-package #:clinedi)

(defparameter *clinedi-version* "0.1.0"
  "The version of the loaded Clinedi system.")
