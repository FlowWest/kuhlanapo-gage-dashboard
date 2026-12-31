// The page: reads which panels this HTML file declares, loads the extracts, shows a
// short message if they cannot be shown, and otherwise announces that the data is
// ready for the map and plots (T14, T15). The logic worth testing is in data.js.
(function () {
  'use strict';

  var body = document.body;
  var status = document.getElementById('status');
  var dataPath = body.getAttribute('data-data-path') || 'data/';

  function setState(state) { body.setAttribute('data-state', state); }

  function showError(err) {
    if (window.console && console.error) console.error('data not shown:', err && err.kind, err && err.message);
    status.textContent = KN.errorMessage(err);
    status.setAttribute('role', 'alert');
    status.hidden = false;
    setState('error');
  }

  // fetch one file and hand its parsed JSON to the loader
  function fetchJson(file, callback) {
    fetch(dataPath + file).then(function (resp) {
      if (!resp.ok) throw new KN.DataError('network', 'HTTP ' + resp.status + ' for ' + file);
      return resp.json().catch(function () { throw new KN.DataError('format', file + ' is not JSON'); });
    }).then(function (json) {
      callback(null, json);
    }, function (err) {
      callback(err instanceof KN.DataError ? err : new KN.DataError('network', String(err && err.message || err)));
    });
  }

  var panels;
  try {
    panels = KN.parsePanels(body.getAttribute('data-panels'));
  } catch (e) {
    showError(e);
    return;
  }

  setState('loading');
  KN.loadData(KN.filesNeeded(panels), fetchJson, function (err, data) {
    if (err) { showError(err); return; }
    status.hidden = true;
    setState('ready');
    // the map and the plots hook in here
    document.dispatchEvent(new CustomEvent('kn:ready', { detail: { panels: panels, data: data } }));
  });
})();
