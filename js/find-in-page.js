(function () {
  if (window.__hsWebviewFindInPage) return;
  window.__hsWebviewFindInPage = true;

  var overlay, input, countLabel, matches = [], currentIndex = -1;

  function makeButton(label, onClick) {
    var btn = document.createElement('button');
    btn.textContent = label;
    btn.type = 'button';
    btn.style.cssText =
      'border:none;background:transparent;color:inherit;' +
      'cursor:pointer;font:inherit;padding:2px 6px;';
    btn.addEventListener('click', onClick);
    return btn;
  }

  function buildOverlay() {
    overlay = document.createElement('div');
    overlay.style.cssText =
      'position:fixed;top:12px;right:12px;z-index:2147483647;' +
      'display:none;align-items:center;gap:6px;' +
      'background:#2b2b2b;color:#fff;padding:6px 8px;border-radius:6px;' +
      'font:13px -apple-system,system-ui,sans-serif;' +
      'box-shadow:0 2px 8px rgba(0,0,0,.3);';

    input = document.createElement('input');
    input.type = 'text';
    input.placeholder = 'Find in page';
    input.style.cssText =
      'border:none;outline:none;padding:4px 6px;' +
      'border-radius:4px;width:160px;font:inherit;';

    countLabel = document.createElement('span');
    countLabel.style.cssText = 'min-width:50px;text-align:center;opacity:.8;';

    var prevBtn = makeButton('<', findPrev);
    var nextBtn = makeButton('>', findNext);
    var closeBtn = makeButton('x', closeOverlay);

    overlay.appendChild(input);
    overlay.appendChild(countLabel);
    overlay.appendChild(prevBtn);
    overlay.appendChild(nextBtn);
    overlay.appendChild(closeBtn);

    input.addEventListener('input', function () { runSearch(input.value); });
    input.addEventListener('keydown', function (event) {
      if (event.key === 'Enter') {
        event.preventDefault();
        if (event.shiftKey) { findPrev(); } else { findNext(); }
      } else if (event.key === 'Escape') {
        event.preventDefault();
        closeOverlay();
      }
    });

    function mount() {
      if (overlay.parentNode) return;
      document.body.appendChild(overlay);
    }
    if (document.body) { mount(); }
    else { document.addEventListener('DOMContentLoaded', mount); }
  }

  function clearMatches() {
    for (var i = 0; i < matches.length; i++) {
      var mark = matches[i];
      var parent = mark.parentNode;
      if (!parent) continue;
      parent.replaceChild(document.createTextNode(mark.textContent), mark);
      parent.normalize();
    }
    matches = [];
    currentIndex = -1;
  }

  function runSearch(term) {
    clearMatches();
    if (!term) { countLabel.textContent = ''; return; }
    var needle = term.toLowerCase();
    var walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT, {
      acceptNode: function (node) {
        var tag = node.parentNode && node.parentNode.nodeName;
        if (tag === 'SCRIPT' || tag === 'STYLE' || tag === 'MARK') return NodeFilter.FILTER_REJECT;
        if (node.parentNode === overlay || (node.parentNode && overlay.contains(node.parentNode))) return NodeFilter.FILTER_REJECT;
        return NodeFilter.FILTER_ACCEPT;
      }
    });
    var textNodes = [];
    var current;
    while ((current = walker.nextNode())) { textNodes.push(current); }

    textNodes.forEach(function (node) {
      var text = node.textContent;
      var lower = text.toLowerCase();
      var start = 0;
      var idx;
      var fragment = null;
      var lastEnd = 0;
      while ((idx = lower.indexOf(needle, start)) !== -1) {
        if (!fragment) fragment = document.createDocumentFragment();
        fragment.appendChild(document.createTextNode(text.slice(lastEnd, idx)));
        var mark = document.createElement('mark');
        mark.textContent = text.slice(idx, idx + needle.length);
        mark.style.cssText = 'background:#ffd54f;color:#000;';
        fragment.appendChild(mark);
        matches.push(mark);
        lastEnd = idx + needle.length;
        start = lastEnd;
      }
      if (fragment) {
        fragment.appendChild(document.createTextNode(text.slice(lastEnd)));
        node.parentNode.replaceChild(fragment, node);
      }
    });

    if (matches.length > 0) { currentIndex = 0; highlightCurrent(); }
    else { countLabel.textContent = '0/0'; }
  }

  function highlightCurrent() {
    matches.forEach(function (mark, i) {
      mark.style.background = i === currentIndex ? '#ff9800' : '#ffd54f';
    });
    var active = matches[currentIndex];
    if (active) { active.scrollIntoView({ block: 'center', inline: 'nearest' }); }
    countLabel.textContent = (currentIndex + 1) + '/' + matches.length;
  }

  function findNext() {
    if (matches.length === 0) return;
    currentIndex = (currentIndex + 1) % matches.length;
    highlightCurrent();
  }

  function findPrev() {
    if (matches.length === 0) return;
    currentIndex = (currentIndex - 1 + matches.length) % matches.length;
    highlightCurrent();
  }

  function openOverlay() {
    overlay.style.display = 'flex';
    input.focus();
    input.select();
  }

  function closeOverlay() {
    overlay.style.display = 'none';
    clearMatches();
    input.value = '';
    countLabel.textContent = '';
  }

  buildOverlay();

  window.addEventListener('keydown', function (event) {
    var isFind = (event.key === 'f' || event.key === 'F') &&
      (event.metaKey || event.ctrlKey);
    if (isFind) {
      event.preventDefault();
      openOverlay();
      return;
    }
    if (event.key === 'Escape' && overlay.style.display !== 'none') {
      closeOverlay();
    }
  }, true);
})();
