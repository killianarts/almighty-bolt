(defpackage #:almighty-bolt
  (:use)
  (:import-from #:almighty-bolt/app
                #:run-app
                #:open-app
                #:close-app
                #:open-window
                #:close-window
                #:state
                #:reset-state)
  (:import-from #:almighty-bolt/internals
                #:session-let
                #:session-let*
                #:pack-color
                #:push-rect
                #:push-rounded-rect
                #:push-rounded-gradient
                #:+fill-patterns+
                #:push-pattern
                #:push-rounded-stroke
                #:nine-slice
                #:nine-slice-p
                #:make-nine-slice
                #:context-push-nine-slice
                #:push-shadow
                #:push-backdrop-blur
                #:push-clip
                #:push-unclip
                #:context-font
                #:context-measure
                #:context-break-lines
                #:context-push-text
                #:context-push-image
                #:context-width
                #:context-height
                #:context-scale
                #:context-clipboard-text
                #:context-set-clipboard-text
                #:+cursors+
                #:image-p
                #:make-image
                #:image-width
                #:image-height
                #:image-pixel-width
                #:image-pixel-height
                #:image-scale
                #:context-caret-x
                #:context-index-at-x
                #:context-caret-rect
                #:key-event-kind
                #:key-event-physical-key
                #:key-event-logical-key
                #:key-event-modifiers
                #:key-event-repeat-p
                #:modifier-down-p
                #:shortcut-modifiers-p
                #:command-modifiers-p
                #:+modifier-alt+
                #:+modifier-control+
                #:+modifier-shift+
                #:+modifier-super+
                #:+modifier-shortcut+
                #:+modifier-word+
                #:+key-delete-forward+
                #:+key-down+
                #:+key-end+
                #:+key-home+
                #:+key-left+
                #:+key-page-down+
                #:+key-page-up+
                #:+key-right+
                #:+key-up+
                #:+points-per-line+
                #:set-text-input-caret
                #:text-state
                #:make-text-state
                #:edit-text
                #:text-state-string
                #:text-state-caret
                #:text-state-anchor
                #:text-state-selection-p
                #:text-state-selection-start
                #:text-state-selection-end
                #:text-state-selected-string
                #:text-state=
                #:text-insert
                #:text-delete-backward
                #:text-delete-forward
                #:text-move
                #:text-select-all
                #:text-place-caret
                #:text-replace)
  (:import-from #:almighty-bolt/ui/ui
                #:duplicate-id
                #:duplicate-id-id
                #:duplicate-id-kinds
                #:duplicate-id-container)
  (:import-from #:almighty-bolt/ui/widgets
                #:safe-area
                #:missing-id
                #:missing-id-widget
                #:label
                #:paragraph
                #:button
                #:appearance
                #:slider
                #:choice
                #:checkbox
                #:switch
                #:tabs
                #:spinner
                #:shortcut
                #:spacer
                #:divider
                #:on-change
                #:sync
                #:press-modifiers
                #:build-again
                #:grid
                #:pressable
                #:app-menu
                #:list-box
                #:progress
                #:image
                #:canvas
                #:scrim
                #:column
                #:row
                #:stack
                #:padding
                #:sized
                #:panel
                #:center
                #:stage
                #:scroll
                #:lazy-list
                #:with-theme)
  (:import-from #:almighty-bolt/ui/text-widgets
                #:text-field
                #:text-area
                #:code-view)
  (:import-from #:almighty-bolt/ui/overlays
                #:missing-anchor
                #:missing-anchor-anchor
                #:combo-box
                #:dropdown
                #:menu-button
                #:context-menu
                #:popover
                #:dialog
                #:toast
                #:open-file-dialog
                #:save-file-dialog
                #:open-photo-dialog
                #:share-dialog
                #:alert-dialog
                #:date-dialog
                #:web-sign-in-dialog)
  (:import-from #:almighty-bolt/ui/drag
                #:drag-source
                #:drop-target
                #:dragging)
  (:import-from #:almighty-bolt/ui/split
                #:split)
  (:import-from #:almighty-bolt/ui/tree
                #:tree)
  (:import-from #:almighty-bolt/ui/dock
                #:dock
                #:dock-panes
                #:remove-pane
                #:show-pane
                #:place-pane
                #:pane-group)
  (:import-from #:almighty-bolt/ui/app-pane
                #:app-pane
                #:app-pane-frames
                #:app-pane-variables
                #:app-pane-last-press
                #:app-pane-events
                #:app-pane-changes
                #:app-pane-frame-number
                #:set-app-pane-variable
                #:pin-app-pane-variable)
  (:import-from #:almighty-bolt/ui/semantics
                #:semantic-tree
                #:node-id
                #:node-role
                #:node-name
                #:node-value
                #:node-state
                #:node-bounds
                #:node-children
                #:node-help
                #:node-property
                #:find-nodes
                #:walk-nodes)
  (:import-from #:almighty-bolt/ui/catalogue
                #:define-widget-entry)
  (:import-from #:almighty-bolt/ui/views
                #:define-view
                #:view)
  (:import-from #:almighty-bolt/ui/design-surface
                #:design-surface
                #:*mark-color*
                #:*tag-font*)
  (:import-from #:almighty-bolt/host
                #:load-font-file
                #:load-image)
  (:import-from #:almighty-bolt/identity
                #:app-name
                #:app-id)
  (:import-from #:almighty-bolt/resources
                #:resource
                #:resource-directory
                #:resources-from
                #:missing-resource
                #:missing-resource-path
                #:missing-resource-directory)
  (:import-from #:almighty-bolt/image
                #:image-too-large
                #:image-too-large-width
                #:image-too-large-height
                #:image-too-large-size)
  (:import-from #:almighty-bolt/ui/theme
                #:theme
                #:make-theme
                #:define-theme
                #:find-theme
                #:current-theme
                #:no-window-theme
                #:set-window-themes
                #:window-theme
                #:change-theme-setting
                #:theme-names
                #:theme-name
                #:theme-setting
                #:theme-style
                #:theme-color
                #:theme-extra
                #:theme-form
                #:spaced
                #:typeface
                #:+font-roles+
                #:+theme-settings+
                #:+theme-seeds+
                #:+theme-colors+
                #:+theme-sizes+
                #:+widget-styles+
                #:+shadow-styles+
                #:+focus-styles+
                #:+caret-styles+
                #:+surface-patterns+
                #:parse-color
                #:unpack-color
                #:color-hex
                #:mix-colors
                #:with-alpha
                #:contrast-ratio)
  (:import-from #:almighty-bolt/ui/style
                #:widget-style
                #:style-name
                #:define-style
                #:register-style
                #:unregister-style
                #:find-style
                #:style-names
                #:invalidate-styles
                #:style-metric
                #:style-text-shift
                #:style-scrollbar-inset
                #:style-scrollbar-track
                #:style-button-text
                #:style-pressable-text
                #:style-divider-color
                #:scrollbar-thumb
                #:+thumb-size+
                #:paint-box-shadows
                #:paint-box-border
                #:paint-background
                #:paint-focus
                #:paint-caret
                #:paint-button-chrome
                #:paint-field-chrome
                #:paint-gutter-chrome
                #:paint-slider
                #:paint-progress
                #:paint-checkbox-indicator
                #:paint-radio-indicator
                #:paint-switch-control
                #:paint-segments-chrome
                #:paint-tabs-chrome
                #:paint-dropdown-chrome
                #:paint-menu-chrome
                #:paint-menu-item-chrome
                #:paint-scrollbar
                #:paint-scroll-edges
                #:paint-overscroll
                #:paint-page
                #:paint-bar
                #:paint-tab-item
                #:style-tab-text
                #:paint-sheet
                #:paint-refresh
                #:paint-text-handle
                #:style-overlay-presentation
                #:paint-list-row-chrome
                #:paint-tooltip-chrome
                #:paint-toast-chrome
                #:paint-spinner
                #:paint-splitter
                #:paint-panel-chrome
                #:paint-pressable-chrome
                #:paint-popover-chrome
                #:paint-dialog-chrome
                #:paint-scrim
                #:paint-divider
                #:paint-tree-focus
                #:paint-tree-row)
  (:import-from #:almighty-bolt/ui/immediate
                #:now
                #:ask-for-frame
                #:current-context
                #:push-nine-slice
                #:this-window
                #:safe-area-insets
                #:keyboard-inset
                #:font-scale
                #:reduced-motion-p
                #:high-contrast-p
                #:haptic
                #:back-gesture
                #:back-pressed)
  (:import-from #:almighty-bolt/ui/navigation
                #:nav-stack
                #:tab-bar
                #:bottom-sheet)
  (:import-from #:almighty-bolt/ui/animate
                #:spring
                #:tween)
  (:export #:run-app #:open-app #:close-app #:open-window #:close-window #:state #:reset-state
           #:session-let #:session-let*
           #:missing-id #:missing-id-widget #:missing-anchor #:missing-anchor-anchor
           #:duplicate-id #:duplicate-id-id #:duplicate-id-kinds #:duplicate-id-container
           #:label #:paragraph #:button #:text-field #:text-area #:code-view #:appearance #:combo-box #:slider #:choice #:checkbox
           #:switch #:tabs #:spinner #:dropdown #:menu-button #:context-menu #:popover
           #:dialog #:toast #:shortcut #:spacer #:divider #:on-change #:sync #:press-modifiers
           #:build-again #:grid #:pressable #:open-file-dialog #:save-file-dialog #:list-box
           #:open-photo-dialog #:share-dialog #:alert-dialog #:date-dialog #:web-sign-in-dialog
           #:progress #:canvas #:scrim #:design-surface #:*mark-color* #:*tag-font* #:app-menu #:drag-source #:drop-target #:dragging
           #:split #:tree #:dock #:dock-panes #:remove-pane #:show-pane #:place-pane #:pane-group
           #:app-pane #:app-pane-frames #:app-pane-variables #:app-pane-last-press #:app-pane-events
           #:app-pane-changes #:app-pane-frame-number #:set-app-pane-variable #:pin-app-pane-variable
           #:semantic-tree #:node-id #:node-role #:node-name #:node-value #:node-state #:node-bounds
           #:node-children #:node-help #:node-property #:find-nodes #:walk-nodes
           #:define-view #:view #:define-widget-entry
           #:column #:row #:stack #:padding #:sized #:panel #:center #:stage #:scroll #:lazy-list
           #:typeface #:+font-roles+ #:load-font-file
           #:app-name #:app-id
           #:resource #:resource-directory #:resources-from
           #:missing-resource #:missing-resource-path #:missing-resource-directory
           #:image #:image-p #:make-image #:load-image #:image-width #:image-height
           #:image-pixel-width #:image-pixel-height #:image-scale
           #:nine-slice #:nine-slice-p #:make-nine-slice #:push-nine-slice #:context-push-nine-slice
           #:image-too-large #:image-too-large-width #:image-too-large-height #:image-too-large-size
           #:theme #:make-theme #:define-theme #:find-theme #:current-theme #:change-theme-setting
           #:no-window-theme #:set-window-themes #:window-theme #:with-theme #:theme-names #:theme-name #:theme-setting #:theme-style #:theme-color #:theme-extra
           #:theme-form #:spaced #:+theme-settings+ #:+theme-seeds+ #:+theme-colors+ #:+theme-sizes+ #:+widget-styles+
           #:+shadow-styles+ #:+focus-styles+ #:+caret-styles+ #:+surface-patterns+
           #:parse-color #:unpack-color #:color-hex #:mix-colors #:with-alpha #:contrast-ratio
           #:widget-style #:style-name
           #:define-style #:register-style #:unregister-style
           #:find-style #:style-names #:invalidate-styles #:style-metric #:style-text-shift #:style-scrollbar-inset
           #:style-scrollbar-track #:scrollbar-thumb #:+thumb-size+ #:style-button-text
           #:style-pressable-text #:style-divider-color
           #:paint-box-shadows #:paint-box-border
           #:paint-background #:paint-focus #:paint-caret
           #:paint-button-chrome #:paint-field-chrome #:paint-gutter-chrome
           #:paint-slider #:paint-progress
           #:paint-checkbox-indicator #:paint-radio-indicator #:paint-switch-control
           #:paint-segments-chrome #:paint-tabs-chrome #:paint-dropdown-chrome
           #:paint-menu-chrome #:paint-menu-item-chrome #:paint-scrollbar
           #:paint-scroll-edges
           #:paint-overscroll
           #:paint-page #:paint-bar #:paint-tab-item #:style-tab-text #:paint-sheet #:paint-refresh #:paint-text-handle
           #:style-overlay-presentation
           #:paint-list-row-chrome #:paint-tooltip-chrome #:paint-toast-chrome
           #:paint-spinner #:paint-splitter
           #:paint-panel-chrome #:paint-pressable-chrome
           #:paint-popover-chrome #:paint-dialog-chrome
           #:paint-scrim #:paint-divider #:paint-tree-focus #:paint-tree-row
           #:now #:ask-for-frame #:current-context #:this-window #:+cursors+
           ;; Phones and tablets.
           #:safe-area #:safe-area-insets #:keyboard-inset #:font-scale #:reduced-motion-p
           #:high-contrast-p #:haptic #:back-gesture #:back-pressed #:spring #:tween
           #:nav-stack #:tab-bar #:bottom-sheet
           #:pack-color #:push-rect #:push-rounded-rect #:push-rounded-gradient
           #:+fill-patterns+ #:push-pattern
           #:push-rounded-stroke #:push-shadow #:push-backdrop-blur
           #:push-clip #:push-unclip
           #:context-font #:context-measure #:context-break-lines #:context-push-text
           #:context-push-image #:context-caret-x #:context-index-at-x #:context-caret-rect
           #:context-width #:context-height #:context-scale
           #:context-clipboard-text #:context-set-clipboard-text
           #:key-event-kind #:key-event-physical-key #:key-event-logical-key #:key-event-modifiers
           #:key-event-repeat-p #:modifier-down-p #:shortcut-modifiers-p #:command-modifiers-p
           #:+modifier-alt+ #:+modifier-control+ #:+modifier-shift+ #:+modifier-super+
           #:+modifier-shortcut+ #:+modifier-word+
           #:+key-delete-forward+ #:+key-down+ #:+key-end+ #:+key-home+ #:+key-left+
           #:+key-page-down+ #:+key-page-up+ #:+key-right+ #:+key-up+
           #:+points-per-line+ #:set-text-input-caret
           #:text-state #:make-text-state #:edit-text #:text-state-string #:text-state-caret
           #:text-state-anchor #:text-state-selection-p #:text-state-selection-start
           #:text-state-selection-end #:text-state-selected-string #:text-state=
           #:text-insert #:text-delete-backward #:text-delete-forward #:text-move
           #:text-select-all #:text-place-caret #:text-replace))

;;; The public face of the library: what a program that uses almighty-bolt writes, and nothing
;;; else. It defines nothing; every symbol is one that a file under src/ defines, imported and
;;; exported again, so that the library's insides can be moved without anyone's program changing.
;;; The app contract, the host and the display list's internals are not here (they are in
;;; almighty-bolt/internals, for the apps' tests and the benchmarks, and are not promised).
