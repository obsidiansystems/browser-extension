# browser-extension

Use reflex-dom and ghcjs to produce a browser extension

## Architecture

This library provides:

1. A way to define an extension's API (`Web.Browser.Extension.Interface`).  The API includes both a "public" part and an "internal" part.  The public part of the API is used for communication with the content script (the part of the extension that communicates directly with webpages), and the internal part is used for communications between the more secure parts of the extension (the "popup" that opens when a user clicks the extension icon, the "background script" that runs behind the scenes, and any additional popups opened by the background script).
2. Typeclasses that describe the capabilities of extension components, including:
  - `Web.Browser.Extension.Storage` corresponding to the [extension storage API](https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/storage)
  - `Web.Browser.Extension.Message` corresponding to the [extension message-passing interface](https://developer.chrome.com/docs/extensions/mv2/messaging/).
  - `Web.Browser.Extension.Popup` corresponding to the [window creation API](https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/API/windows/create)
  - `Web.Browser.Extension.Log` corresponding to `console.log`
3. A way to simulate a browser extension (see `Web.Browser.Extension.Simulator`) by mocking up extension-specific APIs using regular web APIs available to all webpages. This allows for rapid development of an extension in Obelisk.

This library currently does _not_ help much with writing an extension's content script. The content script, which communicates with webpages, is not currently generated from Haskell.  Instead, the repo includes a simple javascript content script that forwards messages from the webpage to the background script and forwards replies from the background script to the webpage.  See [assets/content.js](assets/content.js) for more information.

See MDN's [Anatomy of an Extension](https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/Anatomy_of_a_WebExtension) for more on these components.

For an example browser extension that uses [obelisk](https://github.com/obsidiansystems/obelisk) as a simulator and development environment, [obelisk-browser-extension-example](check out https://github.com/obsidiansystems/obelisk-browser-extension-example).

## Working on this library

```bash
nix-shell --run ./watch.sh
```

## Testing changes

Running `nix-build . -A extension` will produce an extension bundle. Load this as an unpacked extension in chromium or firefox.

### Testing in the browser

With the extension installed, you can open a browser console on any page an start sending messages to the extension.

Open an inspector for the browser extension itself by going to [chrome://extensions](chrome://extensions) and then clicking "Inspect views for service worker".

![Chromium extensions page](doc/chromium_extensions_page.png)

The bundled [content script](assets/content.js) just forwards everything received by the `message` event listener to the extension. You'll probably see a lot of messages like `[Debug] onMessage: private: parsing (a, b) failed, expected Array, but encountered String` in the service worker inspector, because other javascript (e.g., js running on webpages) may be sending messages using the same message-passing API. The extension rejects any messages it cannot parse.

Open a developer console on any webpage to communicate with the browser extension. Below, we send an arbitrary message to the extension, which it rejects:

![Malformed message sent to extension](doc/malformed_message.png)

The public api of the example extension is defined in [`Web.Browser.Extension.Example`](src/Web/Browser/Extension/Example.hs). The message we send to the extension should be a json-encoded public api request. For example the command `window.postMessage(["Pub_Test",[]])` should send a public request to the extension and cause it to open a popup.

![Public api opens a popup](doc/popup.png)

You'll notice that the extension inspector prints `[Debug] onMessage: private: Expected tag to be one of [Priv_Test] but got: Pub_Test` when you send the public request. This is because both the public and private request handlers are listening to the same message event, and both try parsing incoming messages.
