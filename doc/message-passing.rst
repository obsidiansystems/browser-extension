Message passing architecture
============================

Establishing communication at all
---------------------------------

Only the content script can access ``chrome.runtime`` to send messages with the background script, but only the injected script can access
``window`` to stick functions where the rest of the web page can easily access them.
We therefore have the webpage proper and the content script communicate via message passing in addition to the content script and the background script.
The content script thus acts as a relay ferrying messages along.

The flows in each direction:

Webpage -> background script direction

  Webpage scripts can call ``window.postMessage`` to send a message to the content script which will be caught by this handler, which will then forward that message to the background script using inter-script message passing.

Background script -> webpage direction

  When the content script receives a response from the background script, it will use the same ``window.postMessage`` API to send that message back to the webpage proper.

Ensuring the right recipient for window messages
------------------------------------------------

The content script and webpage both have message event listeners, and thus anything sent with ``window.postMessage`` by either will be received by *both*.
We therefore need to implement "addressing" so the right event listener acts on the message by other means.

The content script creates an envelope with two fields: ``_sourceIsExtension`` and ``response``.
``_sourceIsExtension`` will be set to true, indicating that this shouldn't be forwarded to the background script.
The ``response`` field will contain whatever data the background script sent in response to the initial message.

The content script drops any event where ``_sourceIsExtension`` is *true*, because it just sent it.
The webpage proper drops any message where ``_sourceIsExtension`` is *false*, because it just sent it.

Security
--------

The main line of defense is the sandboxing of the background script.
The browsers' documentation [content-sec]_ makes clear content scripts are poorly protected, and so one assume they are compromised and an adversary webpage has full control over `chrome.runtime.sendMessage`.
Nevertheless, we should practice defence in depth, and in fact must because of issues such as being able to security ascertain the send of `chrome.runtime` messages.

.. [content-sec] https://developer.chrome.com/docs/extensions/mv3/security/#content_scripts

Ignoring cross-window messaging
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Some amount of cross-origin / cross-window messaging is possible, see [window-message-sec]_.
The content script should ensure::

  event.source == window

on any message that it relays to the background script, or does anything else notable security-wise with.

.. [window-messsage-sec] https://developer.mozilla.org/en-US/docs/Web/API/Window/postMessage#secure_shared_memory_messaging

Only relay "public" requests
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The Haskell library supports a convention of public vs private request interfaces.
Only senders 100% controlled by the extension, like pop-ups, should send (originate, really) private requests.
The content script should ensure::

  event.data[0].startsWith("<PublicApiName>_")

where `<PublicApiName>` is filled in properly, on any message that it relays to the background script, since it is relaying from a completely untrusted source.
