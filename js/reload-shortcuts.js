(function () {
  if (window.__hsWebviewReloadShortcuts) return;
  window.__hsWebviewReloadShortcuts = true;

  window.addEventListener('keydown', function (event) {
    var isReload = (event.key === 'r' || event.key === 'R') &&
      (event.metaKey || event.ctrlKey);
    var isF5 = event.key === 'F5';
    if (isReload || isF5) {
      event.preventDefault();
      window.location.reload();
    }
  }, true);
})();
