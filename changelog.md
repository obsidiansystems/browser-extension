# Revision history for ext

## 0.1.0.0

* Simulate browser extension to support ghc-based development workflow
  * Define the public and private interfaces of a browser extension (see `Extension` and `Requests`)
  * Send messages between browser extension components (see `HasSendMessage` and `HasOnMessage`)
  * Use browser local storage in place of extension private storage (see `HasStorage`)
  * Log for debugging (see `HasLog`)

## 0.0.0.1

* Proof of concept
  * Popup that renders reflex-dom
  * Popup sends messages to background page
  * Background page can receive messages
  * Simple content script that just relays messages
  * Save to and load from extension local storage
