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

## Working on this library

```bash
nix-shell --run ./watch.sh
```

## Testing changes

Running `nix-build . -A extension` will produce an extension bundle. Load this as an unpacked extension in chromium or firefox.
