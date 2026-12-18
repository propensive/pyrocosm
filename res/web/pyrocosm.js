// Pyrocosm's browser side: the only script any Pyrocosm application serves. It knows nothing
// about the application. It connects a WebSocket (to the page's own session, when the page names
// one), applies patches the server sends (replace an element's content, set a field's value,
// enable or check a control), and reports what the user does by the id of the element they did
// it to (or the action an activity's card names, whose id is its own). Everything else is server-rendered HTML, including a code field's decoration: its
// tokens, note and completions arrive as HTML, and the script paints the editor from them.
(function () {
  "use strict";

  // The code blocks' script (`pyrocosm-code.js`), which is served before this one in the same
  // file: this script wires each part of the page as it arrives, so it tells that one not to
  // wire the document itself.
  var codeBlocks = window.PyrocosmCode;
  codeBlocks.managed = true;

  var socket = null;
  var indicator = null;

  function status(online) {
    indicator = indicator || document.getElementById("pyro-connection");
    if (!indicator) return;
    indicator.textContent = phrase(online ? "connected" : "reconnecting");
    indicator.classList.toggle("pyro-online", online);
    indicator.classList.toggle("pyro-offline", !online);
  }

  function send(message) {
    if (socket && socket.readyState === WebSocket.OPEN) socket.send(JSON.stringify(message));
  }

  // The script's own words, which the page carries in the reader's language; a word the page
  // does not have is said as it is named.
  var phrases = null;

  function phrase(name) {
    if (!phrases) {
      var meta = document.querySelector('meta[name="pyro-phrases"]');
      try { phrases = meta ? JSON.parse(meta.content) : {}; } catch (error) { phrases = {}; }
    }
    return phrases[name] || name;
  }

  function sessionQuery() {
    var meta = document.querySelector('meta[name="pyro-session"]');
    return meta ? "?session=" + encodeURIComponent(meta.getAttribute("content")) : "";
  }

  // The path this application is served under ("/fume", say), empty at the origin's root. The
  // socket is opened under it, and a path is this application's own only if it is under it:
  // another path of the origin is another application's, and the browser goes there.
  function prefix() {
    var meta = document.querySelector('meta[name="pyro-prefix"]');
    return meta ? meta.getAttribute("content") : "";
  }

  // A path of this origin, as this application knows it: without the prefix, or null when it
  // is not under the prefix.
  function own(pathname) {
    var base = prefix();
    if (base === "") return pathname;
    if (pathname === base) return "/";
    return pathname.indexOf(base + "/") === 0 ? pathname.substring(base.length) : null;
  }

  // ── The pages and the browser's history ──────────────────────────────────────────────────
  // A local destination is a page of this application, and every one of them is a page the
  // server serves whole at its own address: that is what the browser's history is made of, and
  // what a reload, a new tab, and a link followed before this script runs all get. Following a
  // link within the page is an economy over that, never another route: the session is told
  // where the tab now is and changes the panels, and the address follows.
  //
  // The address is the truth. What the page shows is what the session was last told of
  // (`shown`); whenever the address comes to name another page — a link, or the browser's back
  // and forward — the session is told, and must say that it has heard (a `located` patch,
  // which follows the panels' own). Whatever the script cannot see through to that answer it
  // leaves to the browser: a link is followed as any link is while the socket is not open, and
  // an address whose page has not been confirmed in time is loaded afresh.
  //
  // The scroll position of each entry of the history is the script's to keep, since the
  // browser would restore it to a page whose content has yet to change: it is kept in the
  // entry's own state, and gone to once the page it belongs to has arrived.
  var shown = location.pathname;
  var awaited = null;
  var pending = null;
  var asked = 0;
  var PATIENCE = 10000;

  try { history.scrollRestoration = "manual"; } catch (error) {}

  function online() { return !!socket && socket.readyState === WebSocket.OPEN; }

  function keepScroll() {
    try {
      var state = Object.assign({}, history.state || {});
      state.pyroScroll = { x: window.scrollX, y: window.scrollY };
      history.replaceState(state, "");
    } catch (error) {}
  }

  var scrollTimer = null;

  // Not while a page is awaited: the window is then wherever the page before it left it.
  window.addEventListener("scroll", function () {
    clearTimeout(scrollTimer);
    if (!awaited) scrollTimer = setTimeout(keepScroll, 200);
  }, { passive: true });

  window.addEventListener("pagehide", keepScroll);

  // Where the window should be once a page is shown: where its reader left it, else at the
  // fragment the address names, else at its top. False while the fragment has yet to arrive.
  function place(want) {
    if (want.scroll) { window.scrollTo(want.scroll.x, want.scroll.y); return true; }
    if (!want.fragment) { window.scrollTo(0, 0); return true; }
    var target = document.getElementById(want.fragment);
    if (target) target.scrollIntoView();
    return !!target;
  }

  function wanted(scroll) {
    var fragment = "";
    try { fragment = decodeURIComponent(location.hash.substring(1)); } catch (error) { fragment = location.hash.substring(1); }
    return { scroll: scroll || null, fragment: fragment, heard: false };
  }

  // Tells the session which page the address names, and waits to hear that it has: the
  // address is loaded as any address is if it does not say so in time. Each asking is
  // numbered, and the answer carries the number, so that an answer to an earlier one is not
  // taken for this one's. With the socket closed it is asked when the socket next opens.
  function ask() {
    send({ kind: "locate", id: "", text: awaited.path, caret: 0, index: 0, version: awaited.serial });
  }

  function locate(path, want) {
    shown = location.pathname;
    pending = want;
    clearTimeout(scrollTimer);
    if (awaited) clearTimeout(awaited.timer);
    awaited = { path: path, serial: ++asked, timer: setTimeout(function () { location.reload(); }, PATIENCE) };
    ask();
  }

  // A click on a local link. False leaves it to the browser, which follows it as any link: so
  // it is while the socket is closed, and for another place on the page shown, which the
  // browser goes to itself wherever the link's address differs from the page's only in that.
  function follow(href) {
    var url;
    try { url = new URL(href, location.href); } catch (error) { return false; }
    if (url.origin !== location.origin) return false;
    var path = own(url.pathname);
    if (path === null || !online()) return false;
    var here = url.pathname === location.pathname && url.pathname === shown;
    keepScroll();
    if (here && url.search === location.search && url.hash) return false;
    var address = url.pathname + (url.search || location.search) + url.hash;
    if (address !== location.pathname + location.search + location.hash) {
      try { history.pushState({}, "", address); } catch (error) { return false; }
    }
    if (here) place(wanted(null)); else locate(path, wanted(null));
    return true;
  }

  // Once a patch has landed after a navigation, the window is placed, so that the new page is
  // not read from where the last was left; it is placed for good when the session has said the
  // page is shown, or when a fragment which arrives later does.
  function settle() {
    if (!pending) return;
    var placed = place(pending);
    if (placed && pending.heard) pending = null;
  }

  // The session says which page it now shows. It is the one this tab asked for, and the wait
  // is over; or another tab of the same session has moved it (an answer to no asking of this
  // tab's), and this tab's address follows, as a link followed here would have had it.
  function located(path, serial) {
    if (awaited) {
      if (serial !== awaited.serial) return;
      clearTimeout(awaited.timer);
      awaited = null;
      if (pending) { pending.heard = true; settle(); }
    } else if (serial === 0 && own(location.pathname) !== path) {
      keepScroll();
      try { history.pushState({}, "", prefix() + path + location.search); } catch (error) { return; }
      shown = location.pathname;
      window.scrollTo(0, 0);
    }
  }

  // Back and forward: the address has changed already. The same page at another place is only
  // scrolled to; another page is asked for.
  window.addEventListener("popstate", function (event) {
    var scroll = event.state && event.state.pyroScroll;
    var path = own(location.pathname);
    if (path === null) { location.reload(); return; }
    clearTimeout(scrollTimer);
    if (location.pathname === shown && !awaited) place(wanted(scroll)); else locate(path, wanted(scroll));
  });

  // The page as it was loaded: a reload, or a return from another site, is read from where it
  // was left.
  function resume() {
    var scroll = history.state && history.state.pyroScroll;
    if (scroll) window.scrollTo(scroll.x, scroll.y);
    else if (location.hash) place(wanted(null));
  }

  // The page's mode — light, dark or mixed — kept by the browser and cycled by the masthead's
  // button; the head applied the kept one before the first paint.
  // The button shows the mode's icon by the sheet, so the script names the mode in its label.
  var modes = ["light", "dark", "mixed"];

  function applyMode(mode) {
    document.documentElement.dataset.mode = mode;
    var button = document.getElementById("pyro-mode");
    if (!button) return;
    var label = phrase(mode);
    button.title = label;
    button.setAttribute("aria-label", label);
  }

  function wireMode() {
    var button = document.getElementById("pyro-mode");
    if (!button || button.dataset.pyroWired) return;
    button.dataset.pyroWired = "1";
    applyMode(document.documentElement.dataset.mode || "mixed");
    button.addEventListener("click", function () {
      var current = document.documentElement.dataset.mode || "mixed";
      var next = modes[(modes.indexOf(current) + 1) % modes.length];
      try { localStorage.setItem("pyro-mode", next); } catch (error) {}
      applyMode(next);
    });
  }

  // The reader's language, of those the application has its matter in: kept for a year, for
  // every tool of this origin, and the page asked for again, which opens it in the language.
  function wireLanguage() {
    var select = document.getElementById("pyro-language");
    if (!select || select.dataset.pyroWired) return;
    select.dataset.pyroWired = "1";
    select.addEventListener("change", function () {
      var kept = "; path=/; max-age=31536000; SameSite=Lax";
      document.cookie = "pyro-language=" + select.value + kept;
      location.reload();
    });
  }

  // A panel's drawings outlive its repaints: a figure keeps its holder current by its own
  // patches, so the holder the page already has is carried into the panel's new content in
  // place of the (identical or older) copy rendered there, and a transition under way is not
  // cut short.
  // A holder's scroll position is kept too: a detached element forgets where it was scrolled
  // to, so a wide chart being read at its right end would jump back to its left on every
  // repaint of its panel.
  function keepDrawings(root) {
    var kept = {};
    root.querySelectorAll(".pyro-drawing-holder").forEach(function (holder) {
      kept[holder.id] = { node: holder, left: holder.scrollLeft, top: holder.scrollTop };
    });
    return kept;
  }

  function restoreDrawings(root, kept) {
    root.querySelectorAll(".pyro-drawing-holder").forEach(function (holder) {
      var old = kept[holder.id];
      if (!old) return;
      holder.replaceWith(old.node);
      old.node.scrollLeft = old.left;
      old.node.scrollTop = old.top;
    });
  }

  // A panel's collapsible tree nodes keep the open state the reader gave them across its
  // repaints: each is named by its tree's ordinal within the panel and its path within the
  // tree (both stable, since a transcript only grows), and a node the page already showed
  // takes its recorded state in place of the server's default.
  function keepNodes(root) {
    var kept = {};
    root.querySelectorAll(".pyro-tree").forEach(function (tree, ordinal) {
      tree.querySelectorAll("details.pyro-node").forEach(function (node) {
        kept[ordinal + ":" + node.getAttribute("data-node")] = node.open;
      });
    });
    return kept;
  }

  function restoreNodes(root, kept) {
    root.querySelectorAll(".pyro-tree").forEach(function (tree, ordinal) {
      tree.querySelectorAll("details.pyro-node").forEach(function (node) {
        var key = ordinal + ":" + node.getAttribute("data-node");
        if (key in kept) node.open = kept[key];
      });
    });
  }

  // A tree's nodes shown again where they are (see `Graft`). A tree is one of those at the top
  // of its panel's content, by its place among them; a node is at a path within it, each step
  // the index of an item in the list beneath the last, which is the item's own or, where the
  // item is collapsible, its `<details>`'s.
  function childList(item) {
    for (var i = 0; i < item.children.length; i++) {
      var child = item.children[i];
      if (child.tagName === "UL") return child;
      if (child.tagName !== "DETAILS") continue;
      for (var j = 0; j < child.children.length; j++) if (child.children[j].tagName === "UL") return child.children[j];
    }
    return null;
  }

  function collapsible(item) {
    for (var i = 0; i < item.children.length; i++) if (item.children[i].tagName === "DETAILS") return item.children[i];
    return null;
  }

  function nodeAt(content, tree, path) {
    var trees = Array.prototype.filter.call(content.children, function (child) { return child.classList.contains("pyro-tree"); });
    var list = trees[tree];
    var item = null;
    var steps = path.split(".");
    for (var i = 0; i < steps.length; i++) {
      if (!list) return null;
      item = list.children[+steps[i]];
      if (!item) return null;
      list = childList(item);
    }
    return item;
  }

  // One node: the new one takes the place of the old. One which is not whole is the node
  // alone, and takes the children the old one has, as they are; it is open if the application
  // now says so, or if its reader had it so. False if the page has no such node.
  function graftNode(content, graft) {
    var item = nodeAt(content, graft.tree, graft.path);
    if (!item) return false;
    var scratch = document.createElement("ul");
    scratch.innerHTML = graft.html;
    var fresh = scratch.firstElementChild;
    if (!fresh) return false;
    wire(fresh);
    if (!graft.whole) {
      var kept = childList(item);
      var slot = childList(fresh);
      if (kept && slot) slot.replaceWith(kept);
      var was = collapsible(item);
      var now = collapsible(fresh);
      if (was && now && was.open) now.open = true;
    }
    item.replaceWith(fresh);
    return true;
  }

  // A change to a panel's content is a change from the content of one serial, which is the one
  // the page shows, or the page asks for the whole of what it should — once, until it has it.
  function graftContent(element, patch) {
    var grafts = null;
    try { grafts = JSON.parse(patch.html); } catch (error) { console.error(error); }
    var current = +(element.dataset.serial || 0) === patch.base;
    if (grafts && current && grafts.every(function (graft) { return graftNode(element, graft); })) {
      element.dataset.serial = patch.version;
      return;
    }
    if (element.dataset.pyroRepainting) return;
    element.dataset.pyroRepainting = "1";
    send({ kind: "repaint", id: element.id });
  }

  function parseSvg(html) {
    var scratch = document.createElementNS("http://www.w3.org/2000/svg", "svg");
    scratch.innerHTML = html;
    return scratch.firstElementChild;
  }

  function sameShape(a, b) {
    if (a.nodeType !== b.nodeType) return false;
    if (a.nodeType !== 1) return true;
    if (a.tagName !== b.tagName || a.childNodes.length !== b.childNodes.length) return false;
    for (var i = 0; i < a.childNodes.length; i++) if (!sameShape(a.childNodes[i], b.childNodes[i])) return false;
    return true;
  }

  function copyAttributes(target, source) {
    var names = {};
    for (var i = 0; i < source.attributes.length; i++) {
      var attribute = source.attributes[i];
      names[attribute.name] = true;
      if (target.getAttribute(attribute.name) !== attribute.value) target.setAttribute(attribute.name, attribute.value);
    }
    for (var j = target.attributes.length - 1; j >= 0; j--) {
      var name = target.attributes[j].name;
      if (!names[name]) target.removeAttribute(name);
    }
  }

  function copyInto(target, source) {
    if (target.nodeType !== 1) { if (target.nodeValue !== source.nodeValue) target.nodeValue = source.nodeValue; return; }
    copyAttributes(target, source);
    for (var k = 0; k < target.childNodes.length; k++) copyInto(target.childNodes[k], source.childNodes[k]);
  }

  function revisePart(element, html) {
    var fresh = parseSvg(html);
    if (fresh && sameShape(element, fresh)) copyInto(element, fresh);
    else element.outerHTML = html;
  }

  // A whole drawing redrawn, part by part: each identified part of the new drawing whose
  // shape the old one shares is kept and updated in place, so its geometry transitions even
  // when the axes around it are replaced — a chart whose bars are all in place from the start
  // grows each bar as its value arrives, whatever the scale does.
  function reviseDrawing(holder, html) {
    var fresh = parseSvg(html);
    var old = holder.firstElementChild;
    if (!fresh || !old || old.tagName !== fresh.tagName) { holder.innerHTML = html; return; }
    copyAttributes(old, fresh);
    var byId = {};
    Array.prototype.forEach.call(old.children, function (child) { if (child.id) byId[child.id] = child; });
    var next = [];
    Array.prototype.slice.call(fresh.childNodes).forEach(function (child) {
      var previous = child.nodeType === 1 && child.id ? byId[child.id] : null;
      if (previous && sameShape(previous, child)) { copyInto(previous, child); next.push(previous); }
      else next.push(child);
    });
    old.replaceChildren.apply(old, next);
  }

  function apply(patch) {
    if (patch.kind === "pong") return;
    if (patch.kind === "located") { located(patch.html, patch.version || 0); return; }
    // The reader's purview, kept for a year, so the next page asked for is rendered under it;
    // it is this application's, so it is kept for its paths alone.
    if (patch.kind === "cookie") { document.cookie = "pyro-purview=" + patch.html + "; path=" + prefix() + "/; max-age=31536000; SameSite=Lax"; return; }
    var element = document.getElementById(patch.id);
    if (!element) return;
    switch (patch.kind) {
      case "replace":
        if (element.classList.contains("pyro-drawing-holder")) { reviseDrawing(element, patch.html); break; }
        var follow = element.scrollHeight - element.scrollTop - element.clientHeight < 8;
        var drawings = keepDrawings(element);
        var nodes = keepNodes(element);
        element.innerHTML = patch.html;
        if (patch.version && element.classList.contains("pyro-panel-content")) { element.dataset.serial = patch.version; delete element.dataset.pyroRepainting; }
        restoreDrawings(element, drawings);
        restoreNodes(element, nodes);
        if (follow) element.scrollTop = element.scrollHeight;
        wire(element);
        settle();
        if (/-decoration$/.test(patch.id)) {
          var editor = document.getElementById(patch.id.replace(/-decoration$/, ""));
          if (editor && editor.classList.contains("pyro-editor")) decorate(editor, element);
        }
        break;
      case "graft": graftContent(element, patch); settle(); break;
      // Another tab's text, or the application's: adopted whole, with its version.
      case "value":
        if (element.classList.contains("pyro-editor")) {
          if (editorText(element) !== patch.html) { clearSuggestion(element); element.textContent = patch.html; trailingBreak(element); placeCaret(element, patch.html.length); emptiness(element); }
          adopt(element, patch.html, patch.version || 0);
        } else if (element.value !== patch.html) element.value = patch.html;
        break;
      // The application's proposed replacement of the text, taken only if the text is still
      // at the version it was based on; a keystroke since has overtaken it.
      case "revise":
        if (element.classList.contains("pyro-editor")) {
          try { var proposal = JSON.parse(patch.html); } catch (error) { console.error(error); break; }
          if (proposal.base === versionOf(element)) setText(element, proposal.text, proposal.caret);
        }
        break;
      // The server's answer to an Enter it was asked about.
      case "verdict":
        if (element.classList.contains("pyro-editor") && pendingEnter[element.id]) {
          try { var verdict = JSON.parse(patch.html); } catch (error) { console.error(error); break; }
          var trusted = verdict.version === versionOf(element) || verdict.version === 0;
          resolveEnter(element, trusted ? verdict.incomplete : looksIncomplete(editorText(element)));
        }
        break;
      // One part of a figure's drawing. When the new markup has the same shape as the old (the
      // same elements in the same order), the attributes are updated in place, so the elements
      // survive and their geometry transitions — a bar grows to its new height. Otherwise it is
      // replaced; an SVG element takes its namespace from its parent, so the markup is parsed
      // as SVG wherever the part sits in the drawing.
      case "part": revisePart(element, patch.html); break;
      case "class": element.classList.add(patch.html); break;
      case "unclass": element.classList.remove(patch.html); break;
      case "enable": element.disabled = false; break;
      case "disable": element.disabled = true; break;
      case "check": element.checked = true; break;
      case "uncheck": element.checked = false; break;
      case "select": element.value = patch.html; break;
      case "history":
        try { histories[patch.id] = JSON.parse(patch.html); recalls[patch.id] = histories[patch.id].length; } catch (error) { console.error(error); }
        break;
    }
  }

  // A socket refused before it ever opened is a session the server no longer knows (it has
  // restarted); after a few such refusals the page reloads to get a fresh one.
  var refusals = 0;

  function connect() {
    var protocol = location.protocol === "https:" ? "wss://" : "ws://";
    var opened = false;
    socket = new WebSocket(protocol + location.host + prefix() + "/socket" + sessionQuery());
    // A page asked for over a socket which then closed is asked for again over this one.
    socket.onopen = function () {
      opened = true; refusals = 0; status(true);
      if (awaited) ask();
    };
    socket.onclose = function () {
      status(false);
      if (!opened && sessionQuery() !== "" && ++refusals >= 5) { location.reload(); return; }
      setTimeout(connect, 1000);
    };
    socket.onmessage = function (event) {
      try { apply(JSON.parse(event.data)); } catch (error) { console.error(error); }
    };
  }

  // ── The versioned text ───────────────────────────────────────────────────────────────────
  // The editor owns its text and numbers its versions: every local edit — a keystroke, a paste,
  // a recall, a completion taken, the clearing on submit — advances the version, which goes to
  // the server with the edit. What comes back (tokens, the Enter verdict, completions) says
  // which version it describes. A decoration of the current version is painted as it is; one
  // of an older version has the edits made since replayed over its tokens (the rule the model
  // calls `Token.rebase`), so the line is never shown plain while highlighting is awaited, nor
  // with another text's colours; and a verdict is trusted only for the version it was given for.
  var versions = {}, lastTexts = {}, logs = {}, verdicts = {}, composing = {};
  var LOGGED = 64;

  function versionOf(editor) {
    if (!(editor.id in versions)) { versions[editor.id] = 0; lastTexts[editor.id] = editorText(editor); logs[editor.id] = []; }
    return versions[editor.id];
  }

  // The one edit turning `before` into `after`: the common prefix and suffix are kept, and
  // what lies between them is the splice.
  function spliceOf(before, after) {
    var shortest = Math.min(before.length, after.length), prefix = 0, suffix = 0;
    while (prefix < shortest && before.charAt(prefix) === after.charAt(prefix)) prefix++;
    while (suffix < shortest - prefix && before.charAt(before.length - 1 - suffix) === after.charAt(after.length - 1 - suffix)) suffix++;
    return { start: prefix, removed: before.length - prefix - suffix, inserted: after.slice(prefix, after.length - suffix) };
  }

  // The text has changed here: a new version, with the edit logged under it.
  function record(editor) {
    versionOf(editor);
    var id = editor.id, text = editorText(editor);
    var splice = spliceOf(lastTexts[id], text);
    versions[id]++;
    logs[id].push({ version: versions[id], splice: splice });
    if (logs[id].length > LOGGED) logs[id].shift();
    lastTexts[id] = text;
    return versions[id];
  }

  // A text adopted whole from elsewhere, with its version when it has one, so every tab
  // numbers the text alike.
  function adopt(editor, text, version) {
    versionOf(editor);
    lastTexts[editor.id] = text;
    if (version > 0) { versions[editor.id] = version; logs[editor.id] = []; }
  }

  function isWord(text) { return /^[A-Za-z0-9_]+$/.test(text); }

  // A token as the script holds it: its text, and the element it was rendered in, which
  // carries its accent class (none for plain text, such as the newline between lines).
  function accentOf(item) {
    var match = item.template && /pyro-accent-([a-z]+)/.exec(item.template.className);
    return match ? match[1] : "unparsed";
  }

  // Which tokens grow when identifier characters are typed inside or at the end of them, and
  // which take anything typed inside them at all: the inside of a string, and unparsed text.
  function extendable(accent) { return accent === "term" || accent === "typal" || accent === "number" || accent === "keyword" || accent === "unparsed"; }
  function absorbent(accent) { return accent === "string" || accent === "unparsed" || accent === "error"; }

  function itemsOf(tokens) {
    var items = [], walker = document.createTreeWalker(tokens, NodeFilter.SHOW_TEXT, null), node;
    while ((node = walker.nextNode())) {
      var parent = node.parentNode;
      var accented = parent && parent.classList && /pyro-accent-/.test(parent.className);
      items.push({ text: node.textContent, template: accented ? parent : null });
    }
    return items;
  }

  // The tokens as they stand after one edit: the removed range cut from the tokens it covers,
  // and the inserted text joining the token it lands in or ends, or standing as plain text of
  // its own until the highlighting of the edited text arrives.
  function rebaseItems(items, splice) {
    var start = splice.start, end = start + splice.removed, offset = 0, cut = [];
    items.forEach(function (item) {
      var a = offset, b = a + item.text.length;
      offset = b;
      if (b <= start || a >= end) { cut.push(item); return; }
      var kept = item.text.slice(0, Math.max(0, start - a)) + item.text.slice(Math.min(item.text.length, end - a));
      if (kept !== "") cut.push({ text: kept, template: item.template });
    });
    var inserted = splice.inserted;
    if (inserted === "") return cut;
    var word = isWord(inserted);
    function grows(item) { return word && extendable(accentOf(item)) && item.text !== "" && isWord(item.text.charAt(item.text.length - 1)); }
    function precedes(item) { return word && extendable(accentOf(item)) && item.text !== "" && isWord(item.text.charAt(0)); }
    function within(item) { return absorbent(accentOf(item)) || (word && extendable(accentOf(item))); }
    var plain = { text: inserted, template: null };
    var result = [], placed = false;
    offset = 0;
    for (var i = 0; i < cut.length; i++) {
      var item = cut[i], a = offset, b = a + item.text.length;
      offset = b;
      if (placed) { result.push(item); continue; }
      if (start === a) {
        var last = result.length ? result[result.length - 1] : null;
        if (last && grows(last)) { result[result.length - 1] = { text: last.text + inserted, template: last.template }; result.push(item); }
        else if (precedes(item)) result.push({ text: inserted + item.text, template: item.template });
        else { result.push(plain); result.push(item); }
        placed = true;
      } else if (start < b) {
        var head = item.text.slice(0, start - a), tail = item.text.slice(start - a);
        if (within(item)) result.push({ text: head + inserted + tail, template: item.template });
        else { result.push({ text: head, template: item.template }); result.push(plain); result.push({ text: tail, template: item.template }); }
        placed = true;
      } else result.push(item);
    }
    if (!placed) {
      var final = result.length ? result[result.length - 1] : null;
      if (final && grows(final)) result[result.length - 1] = { text: final.text + inserted, template: final.template };
      else result.push(plain);
    }
    return result;
  }

  // The items painted into the editor, as lines, in the markup the server's tokens use.
  function paintItems(editor, items) {
    editor.innerHTML = "";
    var line = document.createElement("span");
    line.className = "pyro-line";
    items.forEach(function (item) {
      item.text.split("\n").forEach(function (part, index) {
        if (index > 0) {
          line.appendChild(document.createTextNode("\n"));
          editor.appendChild(line);
          line = document.createElement("span");
          line.className = "pyro-line";
        }
        if (part === "") return;
        if (item.template) { var span = item.template.cloneNode(false); span.textContent = part; line.appendChild(span); }
        else line.appendChild(document.createTextNode(part));
      });
    });
    editor.appendChild(line);
  }

  // ── The code editor ──────────────────────────────────────────────────────────────────────
  // A contenteditable element painted with the server's tokens. The caret is kept as a text
  // offset across repaints; the suggestion, the remainder of the selected completion, is a
  // non-editable span at the end, never part of the text; the completions list beneath is
  // navigated with the arrows.

  function suggestionOf(editor) { return editor.querySelector(".pyro-suggestion"); }

  function editorText(editor) {
    var suggestion = suggestionOf(editor);
    return suggestion ? editor.textContent.slice(0, editor.textContent.length - suggestion.textContent.length) : editor.textContent;
  }

  function clearSuggestion(editor) { var suggestion = suggestionOf(editor); if (suggestion) suggestion.remove(); }

  function showSuggestion(editor, text) {
    clearSuggestion(editor);
    if (!text) return;
    var span = document.createElement("span");
    span.className = "pyro-suggestion";
    span.contentEditable = "false";
    span.textContent = text;
    editor.appendChild(span);
  }

  function hasSuggestion(editor) { return !!suggestionOf(editor); }

  function caretOf(editor) {
    var selection = window.getSelection();
    if (!selection.rangeCount) return 0;
    var range = selection.getRangeAt(0);
    if (!editor.contains(range.endContainer)) return editorText(editor).length;
    var before = range.cloneRange();
    before.selectNodeContents(editor);
    before.setEnd(range.endContainer, range.endOffset);
    return before.toString().length;
  }

  function placeCaret(editor, offset) {
    var walker = document.createTreeWalker(editor, NodeFilter.SHOW_TEXT, null);
    var node, remaining = offset, target = null, targetOffset = 0;
    while ((node = walker.nextNode())) {
      if (node.parentNode && node.parentNode.classList && node.parentNode.classList.contains("pyro-suggestion")) continue;
      var length = node.textContent.length;
      if (remaining <= length) { target = node; targetOffset = remaining; break; }
      remaining -= length;
    }
    var range = document.createRange();
    var trailing = editor.querySelector("br.pyro-break");
    // At the very end of a text that ends with a newline, the caret goes before the trailing
    // break, which has the line box the position after the newline lacks.
    if (trailing && offset >= editorText(editor).length) range.setStartBefore(trailing);
    else if (target) range.setStart(target, targetOffset);
    else { range.selectNodeContents(editor); range.collapse(false); }
    range.collapse(true);
    var selection = window.getSelection();
    selection.removeAllRanges();
    selection.addRange(range);
    // The block caret follows a caret moved by the script as it does one moved by the reader.
    drawCaret(editor);
  }

  // ── The block caret ──────────────────────────────────────────────────────────────────────
  // The browser's caret is hidden, and a block the width of one character is drawn over the
  // character at the caret, inverting it: a `span.pyro-caret` in the field group, positioned
  // from the selection's rectangle, and shown only while the editor has the focus and the
  // selection is collapsed (a range is shown by the browser's own highlight). It is redrawn on
  // every change of selection, and after a repaint moves the caret.

  var widths = {};

  // What decides a character's advance, copied to the probe one longhand at a time: the
  // computed `font` shorthand is the empty string whenever a longhand has a value it cannot
  // express, and a probe given that would measure in the font of the page's prose instead.
  var metrics = ["fontFamily", "fontSize", "fontWeight", "fontStyle", "fontStretch", "fontKerning",
                 "fontFeatureSettings", "fontVariationSettings", "fontVariantLigatures",
                 "fontVariantNumeric", "fontVariantCaps", "fontSizeAdjust", "letterSpacing"];

  function charWidth(editor) {
    if (!(editor.id in widths)) {
      var probe = document.createElement("span"), style = getComputedStyle(editor);
      probe.textContent = "M";
      probe.style.cssText = "position:absolute;visibility:hidden;white-space:pre;text-indent:0";
      metrics.forEach(function (name) { if (style[name]) probe.style[name] = style[name]; });
      editor.parentNode.appendChild(probe);
      widths[editor.id] = probe.getBoundingClientRect().width;
      probe.remove();
    }
    return widths[editor.id];
  }

  // The rectangle of the caret's position: the collapsed range's own, or, at a node boundary
  // where it has none, the node's (the trailing break's, or the editor's own content box).
  function caretRect(editor, range) {
    var rects = range.getClientRects();
    if (rects.length) return rects[0];
    var node = range.startContainer;
    if (node.nodeType === 1) {
      var child = node.childNodes[range.startOffset];
      if (child && child.getBoundingClientRect) return child.getBoundingClientRect();
    }
    var box = editor.getBoundingClientRect(), style = getComputedStyle(editor);
    // An empty editor's caret stands past the prompt, where its first character will.
    var left = box.left + parseFloat(style.paddingLeft) + (parseFloat(style.textIndent) || 0), top = box.top + parseFloat(style.paddingTop);
    return { left: left, top: top, height: parseFloat(style.lineHeight) || box.height };
  }

  function drawCaret(editor) {
    var group = editor.parentNode;
    if (!group || !group.classList.contains("pyro-field-group")) return;
    var box = group.querySelector(":scope > .pyro-caret");
    if (!box) { box = document.createElement("span"); box.className = "pyro-caret"; group.appendChild(box); }
    var selection = window.getSelection();
    var focused = document.activeElement === editor && selection.rangeCount > 0 && selection.isCollapsed;
    var range = focused ? selection.getRangeAt(0) : null;
    if (range && !editor.contains(range.startContainer)) focused = false;
    group.classList.toggle("pyro-focused", focused);
    if (!focused) return;
    var rect = caretRect(editor, range), origin = group.getBoundingClientRect();
    box.style.left = (rect.left - origin.left) + "px";
    box.style.top = (rect.top - origin.top) + "px";
    box.style.width = charWidth(editor) + "px";
    box.style.height = (rect.height || parseFloat(getComputedStyle(editor).lineHeight)) + "px";
    // A caret just moved is solid: the blink starts over.
    box.style.animation = "none";
    void box.offsetWidth;
    box.style.animation = "";
  }

  function drawCarets() {
    document.querySelectorAll(".pyro-editor").forEach(drawCaret);
  }

  document.addEventListener("selectionchange", drawCarets);
  window.addEventListener("resize", function () { widths = {}; drawCarets(); });
  // A width measured in the fallback font is measured again once the web font has loaded.
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { widths = {}; drawCarets(); });

  // A trailing line break, so that an empty last line — or one of indentation alone — has a
  // line box of its own: without one, the caret after a final newline is drawn, and text typed
  // there lands, at the end of the line before. It is never part of the text.
  function trailingBreak(editor) {
    var text = editorText(editor), last = text.lastIndexOf("\n");
    var wanted = last >= 0 && /^[ \t]*$/.test(text.slice(last + 1));
    var existing = editor.querySelector("br.pyro-break");
    if (wanted && !existing) { var br = document.createElement("br"); br.className = "pyro-break"; editor.appendChild(br); }
    else if (!wanted && existing) existing.remove();
  }

  // The prompt the decoration shows over the start of the field's first row: the text, and
  // the placeholder which stands for it, start past it by its width, measured since a prompt
  // is whatever the application made it.
  function indent(editor, decoration) {
    var group = editor.parentNode, prompt = decoration.querySelector(".pyro-prompt");
    if (!group || !group.classList.contains("pyro-field-group")) return;
    var width = prompt ? prompt.getBoundingClientRect().width : 0;
    if (width > 0) group.style.setProperty("--pyro-prompt-width", width + "px");
    else group.style.removeProperty("--pyro-prompt-width");
  }

  // Measured again when the type it is set in may have changed: a font which has just loaded,
  // or a window resized.
  function indents() {
    document.querySelectorAll(".pyro-editor").forEach(function (editor) {
      var decoration = document.getElementById(editor.id + "-decoration");
      if (decoration) { indent(editor, decoration); drawCaret(editor); }
    });
  }

  window.addEventListener("resize", indents);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(indents);

  function emptiness(editor) {
    var holder = editor.parentNode;
    if (holder && holder.classList.contains("pyro-field-group"))
      holder.classList.toggle("pyro-empty", editorText(editor) === "");
  }

  function isIdentifier(character) { return /[A-Za-z0-9_]/.test(character); }

  function stemOf(editor) {
    var text = editorText(editor), caret = caretOf(editor), start = caret;
    while (start > 0 && isIdentifier(text.charAt(start - 1))) start--;
    return text.slice(start, caret);
  }

  function completionsOf(editor) {
    var decoration = document.getElementById(editor.id + "-decoration");
    if (!decoration || dismissed[editor.id]) return [];
    return Array.prototype.slice.call(decoration.querySelectorAll(".pyro-completions li"));
  }

  // The candidates are shown as they arrive, but none is taken until the user picks one with
  // Tab or Down: only then does Enter accept it, and the suggestion preview it. Escape dismisses
  // them until the next edit.
  var dismissed = {};

  function selectedCompletion(editor) {
    var items = completionsOf(editor);
    for (var i = 0; i < items.length; i++) if (items[i].classList.contains("pyro-selected")) return items[i];
    return null;
  }

  function moveCompletion(editor, delta) {
    var items = completionsOf(editor);
    if (!items.length) return false;
    var index = -1;
    for (var i = 0; i < items.length; i++) if (items[i].classList.contains("pyro-selected")) index = i;
    if (index >= 0) items[index].classList.remove("pyro-selected");
    if (index < 0) index = delta > 0 ? 0 : -1;
    else index = Math.min(items.length - 1, index + delta);
    if (index >= 0) items[index].classList.add("pyro-selected");
    suggest(editor);
    return true;
  }

  function dismiss(editor) {
    dismissed[editor.id] = true;
    var decoration = document.getElementById(editor.id + "-decoration");
    var list = decoration && decoration.querySelector(".pyro-completions");
    if (list) list.hidden = true;
    clearSuggestion(editor);
  }

  function nameOf(item) { var code = item.querySelector("code"); return code ? code.textContent : item.textContent; }

  // What a candidate covers: the whole text when it says so, else the identifier before the caret.
  function coveredBy(editor, item) { return item.classList.contains("pyro-replacement") ? editorText(editor) : stemOf(editor); }

  // The suggestion: what the selected completion adds to the identifier before the caret, when
  // the caret ends the text.
  function suggest(editor) {
    var item = selectedCompletion(editor);
    var text = editorText(editor);
    if (!item || caretOf(editor) !== text.length) { clearSuggestion(editor); return; }
    var stem = coveredBy(editor, item), name = nameOf(item);
    if (name.length > stem.length && name.indexOf(stem) === 0) showSuggestion(editor, name.slice(stem.length));
    else clearSuggestion(editor);
  }

  // Paint the editor with the decoration's tokens: as they are when they are of the text as it
  // stands, rebased through the edits since when they are of an older version, and only if
  // they then spell out the text exactly. Its state gives the Enter verdict for that version,
  // which sets the field's class when the version is the current one. Nothing is repainted
  // in the middle of an IME composition, which a repaint would break off.
  function decorate(editor, decoration) {
    indent(editor, decoration);
    var state = decoration.querySelector(".pyro-state");
    var given = state ? parseInt(state.getAttribute("data-version"), 10) || 0 : 0;
    var current = versionOf(editor);
    var tokens = decoration.querySelector(".pyro-tokens");
    if (tokens && !composing[editor.id]) {
      var items = itemsOf(tokens);
      if (given > 0 && given < current) {
        var since = logs[editor.id].filter(function (entry) { return entry.version > given; });
        if (since.length !== current - given) items = null;
        else since.forEach(function (entry) { items = rebaseItems(items, entry.splice); });
      }
      if (items && items.map(function (item) { return item.text; }).join("") === editorText(editor)) {
        var caret = caretOf(editor);
        clearSuggestion(editor);
        paintItems(editor, items);
        trailingBreak(editor);
        placeCaret(editor, caret);
        drawCaret(editor);
      }
    }
    if (state) {
      var incomplete = state.getAttribute("data-incomplete") === "true";
      verdicts[editor.id] = { version: given, incomplete: incomplete };
      if (given === 0 || given === current) editor.classList.toggle("pyro-incomplete", incomplete);
    }
    var items = completionsOf(editor);
    items.forEach(function (item) {
      item.addEventListener("mousedown", function (event) { event.preventDefault(); accept(editor, item); });
    });
    suggest(editor);
    emptiness(editor);
  }

  function edited(editor) {
    dismissed[editor.id] = false;
    clearSuggestion(editor);
    trailingBreak(editor);
    emptiness(editor);
    var version = record(editor);
    send({ kind: "edit", id: editor.id, text: editorText(editor), caret: caretOf(editor), index: 0, version: version });
  }

  function setText(editor, text, caret) {
    clearSuggestion(editor);
    editor.textContent = text;
    trailingBreak(editor);
    placeCaret(editor, caret);
    edited(editor);
  }

  // Replace what the candidate covers (the whole text, or the identifier before the caret).
  function accept(editor, item, name) {
    name = name || nameOf(item);
    var text = editorText(editor), caret = caretOf(editor);
    if (item && item.classList.contains("pyro-replacement")) { setText(editor, name, name.length); return; }
    var start = caret;
    while (start > 0 && isIdentifier(text.charAt(start - 1))) start--;
    setText(editor, text.slice(0, start) + name + text.slice(caret), start + name.length);
  }

  function commonPrefix(names) {
    if (!names.length) return "";
    var prefix = names[0];
    for (var i = 1; i < names.length; i++) {
      var j = 0;
      while (j < prefix.length && j < names[i].length && prefix.charAt(j) === names[i].charAt(j)) j++;
      prefix = prefix.slice(0, j);
    }
    return prefix;
  }

  // Tab: a lone candidate is accepted; several first extend the text to their longest common
  // prefix, when longer than what they cover, and otherwise cycle the selection.
  function complete(editor) {
    var items = completionsOf(editor);
    // No candidates yet: the application hears the Tab and may supply some.
    if (!items.length) { send({ kind: "key", id: "", text: "[⇥]", caret: 0, index: 0 }); return; }
    if (items.length === 1) { accept(editor, items[0]); return; }
    var prefix = commonPrefix(items.map(nameOf)), covered = coveredBy(editor, items[0]);
    if (prefix.length > covered.length && prefix.indexOf(covered) === 0) accept(editor, items[0], prefix);
    else if (!selectedCompletion(editor)) moveCompletion(editor, 1);
    else {
      // Cycle: the last selected wraps to the first.
      var index = items.indexOf(selectedCompletion(editor));
      items[index].classList.remove("pyro-selected");
      items[(index + 1) % items.length].classList.add("pyro-selected");
      suggest(editor);
    }
  }

  // Enter: continue the line or submit it. The verdict is the server's, for the text as it
  // stands; when the latest edit's verdict has yet to arrive (a key pressed within a round
  // trip of the last), the server is asked, and keys pressed meanwhile wait their turn, so the
  // line is continued or submitted once, and never corrected afterwards.
  var pendingEnter = {}, queued = {};

  // For a verdict that never comes: open brackets, or a continued line whose last line is
  // not blank, read as unfinished.
  function looksIncomplete(text) {
    var depth = 0;
    for (var i = 0; i < text.length; i++) {
      var character = text.charAt(i);
      if ("([{".indexOf(character) >= 0) depth++; else if (")]}".indexOf(character) >= 0) depth--;
    }
    if (depth > 0) return true;
    var last = text.lastIndexOf("\n");
    return last >= 0 && text.slice(last + 1).trim() !== "";
  }

  function conclude(editor, incomplete) { if (incomplete) newline(editor); else submit(editor); }

  function enter(editor) {
    var current = versionOf(editor), verdict = verdicts[editor.id];
    if (verdict && verdict.version === current) { conclude(editor, verdict.incomplete); return; }
    queued[editor.id] = [];
    pendingEnter[editor.id] = setTimeout(function () { resolveEnter(editor, looksIncomplete(editorText(editor))); }, 500);
    send({ kind: "enter", id: editor.id, text: editorText(editor), caret: caretOf(editor), index: 0, version: current });
  }

  function resolveEnter(editor, incomplete) {
    if (!pendingEnter[editor.id]) return;
    clearTimeout(pendingEnter[editor.id]);
    delete pendingEnter[editor.id];
    conclude(editor, incomplete);
    var replay = queued[editor.id] || [];
    queued[editor.id] = [];
    replay.forEach(function (key) {
      var text = editorText(editor), caret = caretOf(editor);
      if (key.key.length === 1) setText(editor, text.slice(0, caret) + key.key + text.slice(caret), caret + 1);
      else if (key.key === "Backspace") { if (caret > 0) setText(editor, text.slice(0, caret - 1) + text.slice(caret), caret - 1); }
      else editorKey(editor, { key: key.key, shiftKey: key.shiftKey, ctrlKey: false, altKey: false, metaKey: false, preventDefault: function () {} });
    });
  }

  // A newline, indented as the line being left when the caret ends it.
  function newline(editor) {
    var text = editorText(editor), caret = caretOf(editor);
    var rest = text.slice(caret), indent = "";
    if (rest === "" || rest.charAt(0) === "\n") {
      var line = text.slice(0, caret); line = line.slice(line.lastIndexOf("\n") + 1);
      indent = (line.match(/^[ \t]*/) || [""])[0];
    }
    setText(editor, text.slice(0, caret) + "\n" + indent + rest, caret + 1 + indent.length);
  }

  // The field's history is the application's: seeded in the page, replaced by `history` patches
  // when the application appends to it. Recall past the end is the draft.
  var histories = {};
  var recalls = {};

  function historyOf(editor) {
    if (!histories[editor.id]) {
      var seed = editor.dataset.history;
      try { histories[editor.id] = seed ? JSON.parse(seed) : []; } catch (error) { histories[editor.id] = []; }
      recalls[editor.id] = histories[editor.id].length;
    }
    return histories[editor.id];
  }

  // The clearing is an edit, versioned like any other, so the submission says which version
  // the empty field is at, and anything still in flight for the text is overtaken.
  function submit(editor) {
    var text = editorText(editor);
    recalls[editor.id] = historyOf(editor).length + (text === "" ? 0 : 1);
    clearSuggestion(editor);
    editor.textContent = "";
    // The caret goes to the start of the blank field: the text it stood in has gone, and the
    // block drawn over it would otherwise stay where it was.
    placeCaret(editor, 0);
    emptiness(editor);
    var version = record(editor);
    send({ kind: "submit", id: editor.id, text: text, caret: 0, index: 0, version: version });
  }

  function editorKey(editor, event) {
    var items = completionsOf(editor);
    var multiline = editorText(editor).indexOf("\n") >= 0;

    // An Enter awaits its verdict: what is typed meanwhile is replayed after it.
    if (pendingEnter[editor.id]) {
      event.preventDefault();
      var plain = event.key.length === 1 && !event.ctrlKey && !event.altKey && !event.metaKey;
      if (plain || event.key === "Enter" || event.key === "Backspace" || event.key === "Tab") queued[editor.id].push({ key: event.key, shiftKey: event.shiftKey });
      return;
    }

    if (event.key === "Tab") {
      event.preventDefault();
      complete(editor);
    } else if (event.key === "Enter" && event.shiftKey) {
      event.preventDefault();
      newline(editor);
    } else if (event.key === "Enter") {
      event.preventDefault();
      if (selectedCompletion(editor) && hasSuggestion(editor)) accept(editor, selectedCompletion(editor));
      else enter(editor);
    } else if (event.key === "Escape" && items.length) {
      event.preventDefault(); dismiss(editor);
    } else if (event.key === "ArrowDown" && items.length) {
      event.preventDefault(); moveCompletion(editor, 1);
    } else if (event.key === "ArrowUp" && items.length && selectedCompletion(editor)) {
      event.preventDefault(); moveCompletion(editor, -1);
    } else if (event.key === "ArrowUp" && !multiline && recalls[editor.id] > 0) {
      event.preventDefault(); var history = historyOf(editor); recalls[editor.id]--;
      setText(editor, history[recalls[editor.id]], history[recalls[editor.id]].length);
    } else if (event.key === "ArrowDown" && !multiline && recalls[editor.id] < historyOf(editor).length) {
      event.preventDefault(); var history = historyOf(editor); recalls[editor.id]++;
      var recalled = recalls[editor.id] === history.length ? "" : history[recalls[editor.id]];
      setText(editor, recalled, recalled.length);
    } else if (event.key === "ArrowRight" && hasSuggestion(editor) && caretOf(editor) === editorText(editor).length) {
      event.preventDefault(); accept(editor, selectedCompletion(editor));
    }
  }

  // Actionable elements (rows, items, links, buttons) press their id, or the action they name;
  // fields edit and submit. A link to a tool of the server's machine names `localhost`, which
  // is right only when the page is viewed there: elsewhere it takes the page's own host.
  // A deck shows one slide at a time. Stepping forward steps the last animated block on the
  // slide through its frames, then moves to the next slide; stepping back does the reverse,
  // and a slide entered backwards shows its blocks' last frames. A slide changes by a fade:
  // the slide goes over SLIDE ms, nothing is shown for SLIDE ms, and the next comes over
  // SLIDE ms; the keys are ignored while it changes. A deck with a schedule — the time, in
  // seconds from its wiring, at which each of its steps should have landed — is conducted
  // to it: each step is started as long before its time as it will take (a step of an
  // animated block by the block's own measure, a change of slide its three SLIDEs), so that
  // the new code, or the new slide, is fully in at the time said. A step by hand halts the
  // conductor, and the deck is the reader's from then on.
  var SLIDE = 400;

  function after(ms) { return new Promise(function (resolve) { setTimeout(resolve, ms); }); }

  // A video played from its start: muted, so that a browser lets it play by itself.
  function replay(video) {
    video.muted = true;
    try { video.currentTime = 0; } catch (error) {}
    var played = video.play();
    if (played && played.catch) played.catch(function () {});
  }

  function wireDeck(deck) {
    var leaves = Array.prototype.slice.call(deck.querySelectorAll(":scope > .pyro-leaf"));
    var counter = deck.querySelector(":scope > .pyro-deck-controls .pyro-deck-counter");
    var index = 0;
    var changing = false;
    var reduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

    // The deck's pace: how fast its steps are played, where it says. A change of slide takes
    // its time divided by it, and so do the stylesheet's fades, through this property.
    var pace = parseFloat(deck.dataset.pace) || 1;
    var slide = SLIDE / pace;
    if (pace !== 1) deck.style.setProperty("--pyro-pace", String(pace));

    // The deck's shape, where it says one: its slides' width over their height, by which the
    // stylesheet shapes the stage.
    var aspect = parseFloat(deck.dataset.aspect);
    if (aspect > 0) deck.style.setProperty("--pyro-aspect", String(aspect));

    // A slide's videos are played from their start when it is shown, and stopped as it goes.
    function videos(leaf) {
      return Array.prototype.slice.call(leaf.querySelectorAll(".pyro-video video"));
    }

    function players(leaf) {
      return Array.prototype.slice.call(leaf.querySelectorAll(".pyro-animated"))
        .map(function (block) { return block.pyroPlayer; }).filter(Boolean);
    }

    // The last animated block of the slide shown, which the deck steps before it moves on.
    function stepper() {
      var animated = players(leaves[index]);
      return animated.length ? animated[animated.length - 1] : null;
    }

    function go(target, backward, animated) {
      if (changing || target < 0 || target >= leaves.length || target === index) return Promise.resolve();
      var from = leaves[index];
      index = target;
      var to = leaves[index];

      function enter() {
        from.classList.remove("pyro-current", "pyro-leaving");
        to.classList.add("pyro-current");
        videos(from).forEach(function (video) { video.pause(); });
        videos(to).forEach(replay);
        players(to).forEach(function (player) {
          player.stop();
          player.show(backward ? player.data.slides.length - 1 : 0, false);
        });
        if (counter) counter.textContent = (index + 1) + " / " + leaves.length;
      }

      if (!animated || reduced) { enter(); return Promise.resolve(); }
      changing = true;
      from.classList.add("pyro-leaving");
      return after(slide).then(function () {
        to.classList.add("pyro-arriving");
        enter();
        return after(slide);
      }).then(function () {
        void to.offsetHeight;
        to.classList.remove("pyro-arriving");
        return after(slide);
      }).then(function () { changing = false; });
    }

    // The deck's next step forward: the slide's animated block's next frame, or the next
    // slide; null at the end. Its `lead` is how long it takes to land, and `run` plays it.
    function upcoming() {
      var player = stepper();
      if (player && player.frame() < player.data.slides.length - 1) {
        var target = player.frame() + 1;
        return { lead: player.lead(target), run: function () { return player.show(target, true); } };
      }
      if (index < leaves.length - 1) {
        var next = index + 1;
        return { lead: reduced ? 0 : 3 * slide, run: function () { return go(next, false, true); } };
      }
      return null;
    }

    function advance(delta) {
      halt();
      if (changing) return;
      var player = stepper();
      if (player) {
        if (player.busy()) return;
        var frame = player.frame();
        if (delta > 0 && frame < player.data.slides.length - 1) { player.show(frame + 1, true); return; }
        if (delta < 0 && frame > 0) { player.show(frame - 1, true); return; }
      }
      go(index + delta, delta < 0, true);
    }

    // The conductor: each step of the schedule in turn, started at its time less its lead
    // (at once, when that has passed), the next scheduled when it has landed, so that its
    // lead is measured from where the deck then is.
    var conductor = null;

    function conduct(schedule) {
      var origin = performance.now();
      var step = 0;
      var timer = null;

      function next() {
        if (!conductor || step >= schedule.length) return;
        var action = upcoming();
        if (!action) return;
        var start = schedule[step] * 1000 - action.lead;
        var delay = Math.max(0, start - (performance.now() - origin));
        timer = setTimeout(function () {
          timer = null;
          step++;
          action.run().then(next);
        }, delay);
      }

      conductor = { stop: function () { if (timer) clearTimeout(timer); timer = null; } };
      next();
    }

    function halt() { if (conductor) { conductor.stop(); conductor = null; } }

    var prev = deck.querySelector(":scope > .pyro-deck-controls .pyro-deck-prev");
    var next = deck.querySelector(":scope > .pyro-deck-controls .pyro-deck-next");
    if (prev) prev.addEventListener("click", function () { advance(-1); });
    if (next) next.addEventListener("click", function () { advance(1); });
    deck.pyroDeck = {
      advance: advance,
      go: function (target) { halt(); go(target, false, true); },
      halt: halt,
      conducted: function () { return conductor !== null; },
      count: leaves.length
    };

    var schedule = null;
    if (deck.dataset.schedule) {
      try { schedule = JSON.parse(deck.dataset.schedule); } catch (error) { console.error(error); }
    }
    if (schedule && schedule.length) conduct(schedule);
  }

  // A drawing wider than its holder pans with the pointer: the holder is scrolled so that the
  // pointer's position across it is the same position across the drawing, so moving from one
  // edge to the other shows the whole of it at full size. A reader without a pointer scrolls it.
  function wirePanning(holder) {
    holder.addEventListener("mousemove", function (event) {
      var spare = holder.scrollWidth - holder.clientWidth;
      if (spare <= 0) return;
      var box = holder.getBoundingClientRect();
      var across = Math.min(Math.max((event.clientX - box.left) / box.width, 0), 1);
      holder.scrollLeft = across * spare;
    });
  }

  function wire(root) {
    codeBlocks.wireGroups(root);

    root.querySelectorAll(".pyro-drawing-holder").forEach(function (holder) {
      if (holder.dataset.pyroPanning) return;
      holder.dataset.pyroPanning = "1";
      wirePanning(holder);
    });

    root.querySelectorAll(".pyro-deck").forEach(function (deck) {
      if (deck.dataset.pyroWired) return;
      deck.dataset.pyroWired = "1";
      wireDeck(deck);
    });

    codeBlocks.wireAnimated(root);

    // A video is played when it first appears, unless it is on a slide which is not shown.
    root.querySelectorAll(".pyro-video video").forEach(function (video) {
      if (video.dataset.pyroWired) return;
      video.dataset.pyroWired = "1";
      var leaf = video.closest(".pyro-leaf");
      if (!leaf || leaf.classList.contains("pyro-current")) replay(video);
    });

    root.querySelectorAll("a[data-local='true']").forEach(function (link) {
      if (link.dataset.pyroWired) return;
      try {
        var url = new URL(link.getAttribute("href"), location.href);
        if (url.hostname === "localhost" && location.hostname !== "localhost") { url.hostname = location.hostname; link.setAttribute("href", url.toString()); }
      } catch (error) { console.error(error); }
    });

    // A plain left click goes through the session; any other (a middle click, a modifier) is
    // the browser's, from the anchor's real href.
    root.querySelectorAll("a.pyro-locate").forEach(function (link) {
      if (link.dataset.pyroWired) return;
      link.dataset.pyroWired = "1";
      link.addEventListener("click", function (event) {
        if (event.button !== 0 || event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
        if (follow(link.getAttribute("href"))) event.preventDefault();
      });
    });

    root.querySelectorAll(".pyro-action, button.pyro-button").forEach(function (element) {
      if (element.dataset.pyroWired) return;
      element.dataset.pyroWired = "1";
      element.addEventListener("click", function (event) {
        event.preventDefault();
        send({ kind: "press", id: element.dataset.action || element.id, text: "", caret: 0, index: 0 });
      });
    });

    // An import toggle or a bookmark button: the page's path and label go to the session, which
    // answers with the panels re-rendered under the new purview.
    root.querySelectorAll("button.pyro-import, button.pyro-bookmark").forEach(function (button) {
      if (button.dataset.pyroWired) return;
      button.dataset.pyroWired = "1";
      button.addEventListener("click", function (event) {
        event.preventDefault();
        var kind = button.classList.contains("pyro-import") ? "import" : "bookmark";
        var label = button.closest(".pyro-purview") ? (button.previousElementSibling ? button.previousElementSibling.textContent : "") : button.dataset.label;
        send({ kind: kind, id: "", text: button.dataset.path, caret: 0, index: 0, label: label });
      });
    });

    root.querySelectorAll(".pyro-editor").forEach(function (editor) {
      if (editor.dataset.pyroWired) return;
      editor.dataset.pyroWired = "1";
      emptiness(editor);
      verdicts[editor.id] = { version: 0, incomplete: editor.classList.contains("pyro-incomplete") };
      editor.addEventListener("input", function (event) { if (!event.isComposing) edited(editor); });
      editor.addEventListener("compositionstart", function () { composing[editor.id] = true; });
      editor.addEventListener("compositionend", function () { composing[editor.id] = false; edited(editor); });
      editor.addEventListener("keydown", function (event) { editorKey(editor, event); });
      editor.addEventListener("focus", function () { drawCaret(editor); });
      editor.addEventListener("blur", function () { drawCaret(editor); });
      editor.addEventListener("keyup", function (event) {
        if (event.key === "ArrowLeft" || event.key === "Home" || event.key === "End") suggest(editor);
      });
      var decoration = document.getElementById(editor.id + "-decoration");
      if (decoration) decorate(editor, decoration);
    });

    root.querySelectorAll("textarea.pyro-field").forEach(function (field) {
      if (field.dataset.pyroWired) return;
      field.dataset.pyroWired = "1";
      field.addEventListener("input", function () {
        send({ kind: "edit", id: field.id, text: field.value, caret: field.selectionStart || 0, index: 0 });
      });
      field.addEventListener("keydown", function (event) {
        if (event.key === "Enter" && !event.shiftKey) {
          if (!field.classList.contains("pyro-incomplete")) {
            event.preventDefault();
            send({ kind: "submit", id: field.id, text: field.value, caret: 0, index: 0 });
            field.value = "";
          }
        }
      });
    });

    root.querySelectorAll(".pyro-toggle").forEach(function (toggle) {
      if (toggle.dataset.pyroWired) return;
      toggle.dataset.pyroWired = "1";
      toggle.addEventListener("change", function () { send({ kind: "toggle", id: toggle.id, text: "", caret: 0, index: 0 }); });
    });

    root.querySelectorAll(".pyro-choice").forEach(function (choice) {
      if (choice.dataset.pyroWired) return;
      choice.dataset.pyroWired = "1";
      choice.addEventListener("change", function () {
        send({ kind: "choose", id: choice.id, text: "", caret: 0, index: parseInt(choice.value, 10) || 0 });
      });
    });
  }

  // Declared shortcuts arrive as keypresses in clavichord's rendering, e.g. "[⌃]+[L]"; only
  // chords with a modifier are reported, so ordinary typing is never intercepted.
  // The deck on the page, if there is one, takes the arrow, page and space keys, wherever the
  // focus is but in something which edits text.
  document.addEventListener("keydown", function (event) {
    var deck = document.querySelector(".pyro-deck");
    if (!deck || !deck.pyroDeck || event.ctrlKey || event.altKey || event.metaKey) return;
    if (event.target && event.target.closest && event.target.closest(".pyro-editor, input, textarea, select, [contenteditable]")) return;
    var forward = ["ArrowRight", "ArrowDown", "PageDown", " "];
    var backward = ["ArrowLeft", "ArrowUp", "PageUp"];
    if (forward.indexOf(event.key) >= 0) deck.pyroDeck.advance(1);
    else if (backward.indexOf(event.key) >= 0) deck.pyroDeck.advance(-1);
    else if (event.key === "f" && document.documentElement.requestFullscreen) {
      if (document.fullscreenElement) document.exitFullscreen(); else document.documentElement.requestFullscreen();
    }
    else if (event.key === "Home") deck.pyroDeck.go(0);
    else if (event.key === "End") deck.pyroDeck.go(deck.pyroDeck.count - 1);
    else return;
    event.preventDefault();
    event.stopImmediatePropagation();
  });

  document.addEventListener("keydown", codeBlocks.spaceKey);

  document.addEventListener("keydown", function (event) {
    if (!(event.ctrlKey || event.altKey || event.metaKey)) return;
    if (event.target && (event.target.tagName === "TEXTAREA" || event.target.tagName === "INPUT")) return;
    var pieces = [];
    if (event.metaKey) pieces.push("[⌘]");
    if (event.ctrlKey) pieces.push("[⌃]");
    if (event.altKey) pieces.push("[⌥]");
    if (event.shiftKey) pieces.push("[⇧]");
    var key = event.key.length === 1 ? "[" + event.key.toUpperCase() + "]" : null;
    if (!key) return;
    pieces.push(key);
    send({ kind: "key", id: "", text: pieces.join("+"), caret: 0, index: 0 });
  });

  wire(document);
  wireMode();
  wireLanguage();
  resume();
  var first = document.querySelector(".pyro-editor");
  if (first) first.focus({ preventScroll: true });
  connect();
  setInterval(function () { send({ kind: "ping", id: "", text: "", caret: 0, index: 0 }); }, 20000);
})();
