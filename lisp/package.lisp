(defpackage #:cadrlet
  (:use #:cl)
  (:import-from #:cl-side2
                #:side2-error
                #:side2-disconnected
                #:side2-auth-error
                #:side2-error-host
                #:side2-error-reason)
  (:export
   ;; Entrypoint & app state
   #:main
   #:*app*
   #:*hosts*
   #:*agents*
   #:*inbox*
   #:*current*
   #:*sy*
   #:*gx*
   #:*side2-default-protocol*
   #:store-client
   #:store-protocol
   #:handle-side2-raw-message
   #:handle-side2-binary-frame
   ;; Interactive Lisp API (usable directly from F4 Listener & bottom Interactor)
   #:blocked-agents
   #:unread-agents
   #:inbox
   #:hosts
   #:agents
   #:answer
   #:open-prompt
   #:cancel-prompt
   #:set-theme
   #:brightness
   #:power-profile
   #:tty-shell
   #:glish-available-p
   #:goto-room
   #:attach
   #:format-table
   #:new-agent
   #:reconnect
   #:rename-terminal
   #:rename-tab
   #:rename-space
   #:create-space
   #:create-tab
   #:add-shell
   #:select-shell
   #:close-terminal
   #:close-tab
   #:delete-space
   #:clear-bell
   ;; Switchyard API (fleet + direct Switchyard Notes)
   #:sy-refresh
   #:sy-hosts
   #:sy-workloads
   #:sy-locks
   #:sy-quota
   #:sy-table
   #:sy-notes
   #:sy-note-open
   #:sy-note-save
   #:sy-note-new
   ;; Remote Generix Lisp-to-Lisp API
   #:gx-call
   #:gx-eval
   #:gx-status
   #:gx-windows
   #:gx-list-windows-data
   #:gx-focus-window
   #:gx-switch-activity
   #:gx-launch-app
   #:gx-bus
   #:gx-merge
   #:gx-notify
   #:gx-tools
   ;; LILAC OS & Local Files API
   #:lilac-os-present-p
   #:read-lilac-snapshot
   #:set-hardware-volume
   #:toggle-hardware-mute
   #:open-local-file-into-app
   #:refresh-local-files!
   ;; Juice & Greeter API
   #:screensaver
   #:rgb-lerp
   #:sparkline-string
   #:greetd-encode-frame
   #:greetd-decode-length
   ;; Conditions & Restarts
   #:side2-error
   #:side2-disconnected
   #:side2-auth-error
   #:retry-connect
   #:work-offline
   ;; JSON & WS (tested directly by unit suite)
   #:parse-ws-url-list
   #:load-side2-conf
   #:resolve-default-token-file
   #:json-parse
   #:json-stringify
   #:sha1-octets
   #:base64-encode
   #:ws-encode-frame
   #:ws-decode-frame
   #:decode-key-bytes
   #:make-grid
   #:grid-put
   #:grid-diff-ansi))
