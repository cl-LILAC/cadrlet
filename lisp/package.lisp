(defpackage #:cadrlet
  (:use #:cl)
  (:export
   ;; Entrypoint & app state
   #:main
   #:*app*
   #:*hosts*
   #:*agents*
   #:*inbox*
   #:*current*
   ;; Interactive Lisp API (usable directly from F4 Listener & bottom Interactor)
   #:blocked-agents
   #:inbox
   #:hosts
   #:agents
   #:answer
   #:set-theme
   #:brightness
   #:goto-room
   #:attach
   #:format-table
   #:new-agent
   #:reconnect
   ;; Conditions & Restarts
   #:side2-error
   #:side2-disconnected
   #:side2-auth-error
   #:retry-connect
   #:work-offline
   ;; JSON & WS (tested directly by unit suite)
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
