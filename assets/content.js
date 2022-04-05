// See ../doc/message-passing.rst for background info

window.addEventListener("message", (event) => {
  // Remove from production app, do not want other pages able to DDOS
  // with log spam.
  console.log(event)

  // Ignore events coming from other sources.
  if (event.source !== window) {
    return;
  }

  const d = event.data;

  // Ignore events with no data field.
  if (!d) {
    return;
  }

  // If the message we just received came from the extension (background
  // script), don't relay it.
  if (d._sourceIsExtension) {
    return;
  }

  // If the message didn't come from the extension (background script), relay
  // it there.
  chrome.runtime.sendMessage(d, function(response) {
    console.log(response);
    window.postMessage({
      _sourceIsExtension: true,
      response: response
    }, "*");
  });
})
