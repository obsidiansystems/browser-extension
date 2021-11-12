// This content script acts as a relay to send messages to and from the
// background script.  Webpage scripts can call `window.postMessage` to send a
// message to the content script which will be caught by this handler, which
// will then forward that message to the background script using inter-script
// message passing.
//
// When the content script receives a response from the background script, it
// will use the same `window.postMessage` api to send that message back to the
// client page (which should also have a message event listener that filters
// for events with the property `event.data.responseFromExtension == true`). 
//
// To ensure that the content script doesn't send its own message (intended for
// the webpage script) to the background script, it creates an envelope with
// two fields: `responseFromExtension` and `response`.  `responseFromExtension`
// will be set to true, indicating that this shouldn't be forwarded to the
// background script. The `response` field will contain whatever data the
// background script sent in response to the initial message.
window.addEventListener("message", function(event) {
  console.log(event)
  var d = event.data;
  if (event.source == window && d) { // Ignore events with no data field and coming from other sources
    if (d._sourceIsExtension) { // If the message we just received came from the extension, don't relay
    } else { // If the message didn't come from the extension, relay it to the background script
      chrome.runtime.sendMessage(d, function(response) {
        console.log(response);
        window.postMessage({_sourceIsExtension: true, response: response}, "*");
      });
    }
  }
})
