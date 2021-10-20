# browser-extension

Use reflex-dom and ghcjs to produce a browser extension

## Architecture

This repository includes a shared library (in `src`) and three executables (in `src-bin`). Each executable corresponds to one of the three parts of a manifest v2 web extension: the popup (which opens when you click the extension icon), the content script (which can communicate directly with open pages), and the background page/script.  See MDN's [Anatomy of an Extension](https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions/Anatomy_of_a_WebExtension) for more on these components.

## Working on an extension

`nix-shell --run ./watch.sh` will watch your checkout of this repository and rebuild when changes are detected.  It will symlink the resulting javascript applications (one each for popup, content, and background) into the "assets" folder.  To load the extension built in this way, go to `chrome://extensions/`, enter "Developer Mode", select "Load unpacked", and choose the "assets" folder.

Whenever you build a new version, go back to `chrome://extensions/` and click the reload button to load the latest extension files.

## Building the extension

`nix-build` will produce an unpacked extension.
