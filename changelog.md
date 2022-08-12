# Revision history for browser-extension

## Unreleased

* Add default, ReaderT, and PopupT instances for HasCreateWindow. The PopupT instance just opens a new tab (since it's running in the simulator, we don't have access to the same functionality as is available in BrowserT).

## 0.5.0.0

* Add instances for lifting HasPopupId, RequestPopup, HasStorage and HasExplicitStorage.
* Add support for the browser's `onInstalled` event.
* **Breaking Change**: The simulator `BackgroundT` transformer stack was updated to support triggering simulated `onInstalled` events.
* **Breaking Change**: The simulator `Caller` record has a new field for triggering simulated `onInstalled` events.
* **Breaking Change**: The simulator `switchboard` function for wiring `Caller`/`Responder` takes an additional argument to support triggering simulated `onInstalled` events.

## 0.4.2.0

* Prevent "unauthorised" private requests from being processed. Private requests are dropped, extension-side, if they do not come from an URL which is identifiably part of the URL. In particular, private requests sent by user tabs (e.g. from the JS console) are ignored.
* Add "clear" method to HasStorage

## 0.4.1.0

* Add a HasExplicitStorage class and Storage data type so that it's possible to get access to the low-level IO/JSM actions
  that are used by corresponding HasStorage instances.

## 0.4.0.0

* Add support for manifest v3.
  * Run background script using `runHeadlessApp` instead of `mainWidget` (avoiding document/window functions allows the background script to be used as a service worker more easily).
* Depend on reflex-dom-core 0.7

## 0.3.0.0

* Breaking Change: Replace `FreshId` with `PopupId` in places where it identifies a popup
* Breaking Change: Add sender information to requests in `HasPrivateHandler` and `HasPublicHandler`. The sender info is a javascript object that can be queried using the methods in `Web.Browser.Extension.Message`.

## 0.2.1.0

* Messaging: Add `crossoverMessageHandler` to support async responses to public api requests that require a popup to open.
* Example: extend example to use `crossoverMessageHandler`
* Simulator: Add CSS for popup opened by content script

## 0.2.0.0

* Simulator: Remove default extension height and width from simulator to better match what happens in the browser
* Simulator: Prefix css classes used for simulator UI to avoid conflicts
* JS: Fix implementation of Storage.get
* Example: add content security policy to manifest.json
* **Breaking Change**: `HasOnMessage` has been replaced with `HasPrivateHandler` and `HasPublicHandler`. The `onMessage*` handlers now take an `Event` of requests and are no longer confined to `JSM`. See `Web.Browser.Extension.Message`.
* Simulator: Add `HasPublicMessage` for sending public api calls from `PageT`

## 0.1.1.0

* Simulator: Use JSON.stringify/parse when using storage api in simulator

## 0.1.0.0

* Simulate browser extension to support ghc-based development workflow
* Define the public and private interfaces of a browser extension (see `Extension` and `Requests`)
  * Used in the simulator and in the actual extension. Note that the content script is not yet automatically generated.
* Send messages between browser extension components (see `HasSendMessage` and `HasOnMessage`)
  * In the simulator, we use `Requester` and `EventWriter`. In the actual browser, we use `onMessage` and `sendMessage`.
* Local storage support
  * Extensions use private storage. The simulator uses regular local storage.
* Log for debugging
  * Extensions will just use `console.log`. The simulator prints messages in the rightmost pane of the extension "development environment"
* Open popup windows (see `RequestPopup` and `HasPopupId`)
  * Extensions will use `HasCreateWindow` and the simulator just opens another widget.

## 0.0.0.1

* Proof of concept
  * Popup that renders reflex-dom
  * Popup sends messages to background page
  * Background page can receive messages
  * Simple content script that just relays messages
  * Save to and load from extension local storage
