// Adds a "copy to clipboard" button to every shinychat message bubble, and
// keeps the chat view pinned to the bottom while the user is already at the
// bottom (standard chat UX: scrolling up disengages the pin).
(function () {
  "use strict";

  var COPY_SVG =
    '<svg xmlns="http://www.w3.org/2000/svg" width="14" height="14" fill="currentColor" viewBox="0 0 16 16" aria-hidden="true">' +
    '<path d="M4 1.5H3a2 2 0 0 0-2 2V14a2 2 0 0 0 2 2h10a2 2 0 0 0 2-2V3.5a2 2 0 0 0-2-2h-1v1h1a1 1 0 0 1 1 1V14a1 1 0 0 1-1 1H3a1 1 0 0 1-1-1V3.5a1 1 0 0 1 1-1h1v-1z"/>' +
    '<path d="M9.5 1a.5.5 0 0 1 .5.5v1a.5.5 0 0 1-.5.5h-3a.5.5 0 0 1-.5-.5v-1a.5.5 0 0 1 .5-.5h3zm-3-1A1.5 1.5 0 0 0 5 1.5v1A1.5 1.5 0 0 0 6.5 4h3A1.5 1.5 0 0 0 11 2.5v-1A1.5 1.5 0 0 0 9.5 0h-3z"/></svg>';

  var CHECK_SVG =
    '<svg xmlns="http://www.w3.org/2000/svg" width="14" height="14" fill="currentColor" viewBox="0 0 16 16" aria-hidden="true">' +
    '<path d="M12.736 3.97a.733.733 0 0 1 1.047 0c.286.289.29.756.01 1.05L7.88 12.01a.733.733 0 0 1-1.065.02L4.324 8.382a.733.733 0 0 1 1.047-1.04l2.09 2.09 5.273-5.46z"/></svg>';

  var BUBBLE_SELECTOR = ".shiny-chat-message, .shiny-chat-user-message";

  function hasCopyBtn(bubble) {
    for (var c = bubble.firstElementChild; c; c = c.nextElementSibling) {
      if (c.classList.contains("chat-copy-btn")) return true;
    }
    return false;
  }

  function bubbleText(bubble) {
    var content = bubble.querySelector(".shiny-chat-message-content");
    if (!content) return "";
    return content.innerText || content.textContent || "";
  }

  function copyText(text) {
    if (navigator.clipboard && window.isSecureContext) {
      return navigator.clipboard.writeText(text);
    }
    return new Promise(function (resolve, reject) {
      var ta = document.createElement("textarea");
      ta.value = text;
      ta.setAttribute("readonly", "");
      ta.style.position = "fixed";
      ta.style.top = "-1000px";
      ta.style.opacity = "0";
      document.body.appendChild(ta);
      ta.select();
      var ok = false;
      try {
        ok = document.execCommand("copy");
      } catch (err) {
        ok = false;
      }
      document.body.removeChild(ta);
      if (ok) resolve();
      else reject(new Error("copy failed"));
    });
  }

  function filterAssistantImages(bubble) {
    if (!bubble.classList.contains("shiny-chat-message")) return;
    var content = bubble.querySelector(".shiny-chat-message-content");
    if (!content) return;
    var images = content.querySelectorAll("img");
    for (var i = 0; i < images.length; i++) {
      var img = images[i];
      if (img.closest("shiny-tool-result, .shiny-tool-result, .shiny-tool-result__result, .shiny-tool-card, .shiny-chat-tool-custom-display")) continue;
      if (img.closest(".shiny-chat-message-attachments")) continue;
      var parent = img.parentElement;
      img.parentNode.removeChild(img);
      while (parent && parent !== content) {
        var next = parent.parentElement;
        if (parent.textContent.trim() || parent.querySelector("img, shiny-tool-result, .shiny-tool-result, .shiny-tool-card, .shiny-chat-tool-custom-display")) break;
        parent.parentNode.removeChild(parent);
        parent = next;
      }
    }
  }

  function makeButton(bubble) {
    filterAssistantImages(bubble);
    if (hasCopyBtn(bubble)) return;

    var btn = document.createElement("button");
    btn.type = "button";
    btn.className = "chat-copy-btn";
    btn.title = "Copy to clipboard";
    btn.setAttribute("aria-label", "Copy message to clipboard");
    btn.innerHTML = COPY_SVG;

    btn.addEventListener("click", function (e) {
      e.stopPropagation();
      e.preventDefault();
      var text = bubbleText(bubble);
      if (!text.trim()) return;
      copyText(text).then(
        function () {
          btn.classList.add("chat-copy-btn--done");
          btn.innerHTML = CHECK_SVG;
          btn.title = "Copied!";
          setTimeout(function () {
            btn.classList.remove("chat-copy-btn--done");
            btn.innerHTML = COPY_SVG;
            btn.title = "Copy to clipboard";
          }, 1500);
        },
        function () {
          btn.title = "Copy failed";
          setTimeout(function () {
            btn.title = "Copy to clipboard";
          }, 1500);
        }
      );
    });

    bubble.appendChild(btn);
  }

  function scan(root) {
    if (!root || !root.querySelectorAll) return;
    var bubbles = root.querySelectorAll(BUBBLE_SELECTOR);
    for (var i = 0; i < bubbles.length; i++) makeButton(bubbles[i]);
  }

  var observer = new MutationObserver(function (mutations) {
    for (var i = 0; i < mutations.length; i++) {
      var added = mutations[i].addedNodes;
      for (var j = 0; j < added.length; j++) {
        var node = added[j];
        if (node.nodeType !== 1) continue;
        if (node.matches && node.matches(BUBBLE_SELECTOR)) {
          makeButton(node);
        } else if (node.querySelectorAll) {
          var parentBubble = node.closest ? node.closest(BUBBLE_SELECTOR) : null;
          if (parentBubble) makeButton(parentBubble);
          scan(node);
        }
      }
    }
  });

  function start() {
    scan(document);
    observer.observe(document.body, { childList: true, subtree: true });
    // React may drop our button on re-render; rescan periodically as a safety net.
    setInterval(function () {
      scan(document);
    }, 2000);
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", start);
  } else {
    start();
  }
})();

// Keeps the shinychat message list scrolled to the bottom while the user is
// already at the bottom (pin only when at bottom; scrolling up disengages).
(function () {
  "use strict";

  var TOLERANCE_PX = 24;

  function isAtBottom(el) {
    return el.scrollHeight - el.scrollTop - el.clientHeight <= TOLERANCE_PX;
  }

  function pinToBottom(el) {
    el.scrollTop = el.scrollHeight;
  }

  function wireContainer(el) {
    if (el.__chatPinned) return;
    el.__chatPinned = true;
    el.__chatWasAtBottom = true;

    el.addEventListener("scroll", function () {
      el.__chatWasAtBottom = isAtBottom(el);
    }, { passive: true });

    var observer = new MutationObserver(function () {
      if (el.__chatWasAtBottom) pinToBottom(el);
    });
    observer.observe(el, { childList: true, subtree: true, characterData: true });

    // ResizeObserver catches layout growth that does not fire childList
    // mutations (e.g. images loading after content is appended).
    if (typeof ResizeObserver !== "undefined") {
      var ro = new ResizeObserver(function () {
        if (el.__chatWasAtBottom) pinToBottom(el);
      });
      ro.observe(el);
    }

    // Periodic safety net, same pattern as the copy-button observer above.
    setInterval(function () {
      if (el.__chatWasAtBottom) pinToBottom(el);
    }, 1000);
  }

  function scanAndWire() {
    var containers = document.querySelectorAll("shiny-chat-container .shiny-chat-messages");
    for (var i = 0; i < containers.length; i++) wireContainer(containers[i]);
  }

  function start() {
    scanAndWire();
    var bodyObserver = new MutationObserver(scanAndWire);
    bodyObserver.observe(document.body, { childList: true, subtree: true });
    setInterval(scanAndWire, 2000);
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", start);
  } else {
    start();
  }
})();
