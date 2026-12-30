// Renders a "Sources" footer with verifiable Data Commons links under assistant
// messages that used data tools.
//
// The server (server/chat_undata.R, chat$on_request_end hook) collects variable
// and place DCIDs from the turn's tool results (fun/chat_sources.R, sources_message)
// and sends them as a custom message "undata_chat_sources" with a list of
// {dcid, label, url, places: [{dcid, label, url}], api_url}.
//
// The footer is a <details> block (always collapsed by default, like the
// thinking/tool blocks) with a summary showing the entry counts and up to three
// lines inside:
//   Variables:  <one link per variable DCID, explorer deep link>
//   Places:     <one link per place DCID, place explorer>
//   Exact data: <one raw-JSON API link per variable that has a known place>
// Each variable entry carries an exact-data link (api_url) when at least one
// place DCID was seen this turn; the API endpoint requires a non-empty entities
// param, so it is omitted otherwise (server falls back to the explorer link).
//
// Timing: on_request_end fires server-side before shinychat's React renders the
// assistant bubble (this ordering is assumed, but the binding logic below does
// not depend on it). The payload is buffered here and applied on the next DOM
// scan (MutationObserver + periodic rescan, same resilience pattern as
// chat_copy.js). The footer is appended as a SIBLING of
// .shiny-chat-message-content inside the bubble, so the copy button (which
// reads only the content node) never includes it.
//
// Binding is anchored to the number of assistant bubbles observed, not to
// message text: text is not a stable identity (it grows during streaming), and
// the handler's timing relative to React rendering is not guaranteed. When the
// bubble count grows, the pending sources are attached to the newest bubble;
// when it shrinks (Clear conversation), all state is reset.
//
// See TODO_chat_source_links.md for the full plan.

(function () {
  "use strict";

  // Number of .shiny-chat-message nodes as of the last scan where attachment
  // processing occurred. Binding uses this count, never message text.
  var attachedCount = 0;
  var lastSources = null;

  Shiny.addCustomMessageHandler("undata_chat_sources", function (msg) {
    lastSources = (msg && msg.sources) || null;
    applyPending();
  });

  function hasFooter(bubble) {
    return !!bubble.querySelector(":scope > .chat-source-footer");
  }

  // Signature of a source list, used to detect that React dropped our footer and
  // to avoid re-rendering an identical one. Covers variable DCIDs and the place
  // DCIDs of every entry, so a change in either line forces a rebuild.
  function signature(sources) {
    var parts = [];
    for (var i = 0; i < sources.length; i++) {
      var s = sources[i];
      parts.push(s.dcid);
      var places = s.places || [];
      for (var j = 0; j < places.length; j++) parts.push(places[j].dcid);
      if (s.api_url) parts.push(s.api_url);
    }
    return parts.join("|");
  }

  function link(entry) {
    var a = document.createElement("a");
    a.href = entry.url;
    a.target = "_blank";
    a.rel = "noopener noreferrer";
    a.textContent = entry.label && entry.label.length ? entry.label : entry.dcid;
    a.title = entry.dcid;
    return a;
  }

  // One muted line: a bold-ish label followed by comma-separated links.
  function line(labelText, entries) {
    var div = document.createElement("div");
    div.className = "chat-source-line";
    div.appendChild(document.createTextNode(labelText));
    for (var i = 0; i < entries.length; i++) {
      if (i > 0) div.appendChild(document.createTextNode(", "));
      div.appendChild(link(entries[i]));
    }
    return div;
  }

  function buildFooter(sources) {
    // Collapsible like the thinking/tool blocks: a <details> that is ALWAYS
    // collapsed by default, with the entry counts in the summary so users can
    // see what is inside without expanding.
    var details = document.createElement("details");
    details.className = "chat-source-footer";
    details.setAttribute("data-sig", signature(sources));
    details.style.cssText =
      "font-size:0.75rem;color:gray;font-style:italic;margin-top:4px;";

    var nVars = sources.length;
    var placeCount = 0;
    var seenSummary = {};
    for (var q = 0; q < sources.length; q++) {
      var ps = sources[q].places || [];
      for (var r = 0; r < ps.length; r++) {
        if (!Object.prototype.hasOwnProperty.call(seenSummary, ps[r].dcid)) {
          seenSummary[ps[r].dcid] = true;
          placeCount++;
        }
      }
    }
    var summaryText = "Sources: " + nVars + (nVars === 1 ? " variable" : " variables");
    if (placeCount) {
      summaryText += ", " + placeCount + (placeCount === 1 ? " place" : " places");
    }
    var summary = document.createElement("summary");
    summary.textContent = summaryText;
    summary.style.cursor = "pointer";
    details.appendChild(summary);

    // Variables line: one link per variable DCID (explorer deep link).
    var varEntries = [];
    for (var i = 0; i < sources.length; i++) {
      varEntries.push(sources[i]);
    }
    details.appendChild(line("Variables: ", varEntries));

    // Places line: union of every entry's place links, in first-seen order.
    var seen = {};
    var placeEntries = [];
    for (var k = 0; k < sources.length; k++) {
      var places = sources[k].places || [];
      for (var p = 0; p < places.length; p++) {
        var key = places[p].dcid;
        if (!Object.prototype.hasOwnProperty.call(seen, key)) {
          seen[key] = true;
          placeEntries.push(places[p]);
        }
      }
    }
    if (placeEntries.length) details.appendChild(line("Places: ", placeEntries));

    // Exact-data line: one link per variable that has a known place, labelled
    // with the variable's own name so the entries stay distinguishable.
    var apiEntries = [];
    for (var m = 0; m < sources.length; m++) {
      if (sources[m].api_url) apiEntries.push({
        dcid: sources[m].dcid,
        label: sources[m].label && sources[m].label.length
          ? sources[m].label
          : sources[m].dcid,
        url: sources[m].api_url
      });
    }
    if (apiEntries.length) details.appendChild(line("Exact data: ", apiEntries));

    return details;
  }

  function ensureFooter(bubble, sources) {
    if (!bubble || !sources || !sources.length) return;
    if (hasFooter(bubble)) {
      var existing = bubble.querySelector(":scope > .chat-source-footer");
      if (existing.getAttribute("data-sig") !== signature(sources)) {
        existing.parentNode.removeChild(existing);
        bubble.appendChild(buildFooter(sources));
      }
      return;
    }
    bubble.appendChild(buildFooter(sources));
  }

  function applyPending() {
    var bubbles = document.querySelectorAll(".shiny-chat-message");
    var count = bubbles.length;

    if (count < attachedCount) {
      // Conversation was cleared (or messages removed): reset state.
      attachedCount = 0;
      return;
    }

    if (count > attachedCount) {
      // New assistant bubble appeared: attach the pending sources to it.
      attachedCount = count;
      if (lastSources && lastSources.length) {
        ensureFooter(bubbles[count - 1], lastSources);
      }
      return;
    }

    // Same count: React may have dropped the footer on re-render; re-attach.
    if (count > 0 && lastSources && lastSources.length) {
      ensureFooter(bubbles[count - 1], lastSources);
    }
  }

  function start() {
    // React may drop our footer on re-render; rescan periodically and on
    // mutations, mirroring the copy-button script.
    var observer = new MutationObserver(applyPending);
    observer.observe(document.body, { childList: true, subtree: true });
    setInterval(applyPending, 2000);
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", start);
  } else {
    start();
  }
})();