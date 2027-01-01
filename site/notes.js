// Puts the words on the page: under each plot's name, "Data through <date>" and, for the
// groundwater plot, the note on periodic field downloads when that data is well behind the
// streamgages, plus the plot's caption (from captions.html) when SHOW_CAPTIONS is on. What
// to say is decided in notedata.js, which is tested; this file is the page. A caption that
// cannot be loaded is left out and everything else is shown: the captions are not needed
// to read the plots.
(function () {
  'use strict';

  // The Land Trust has not reviewed the captions yet, so for the time being the pages show only
  // "Data through" and the dashboard link. Set this to true to bring captions.html back.
  var SHOW_CAPTIONS = false;

  function para(cls, text) {
    var p = document.createElement('p');
    p.className = cls;
    p.textContent = text;
    return p;
  }

  function fill(meta, captions) {
    var blocks = document.querySelectorAll('.note[data-for]');
    Array.prototype.forEach.call(blocks, function (el) {
      var kind = el.getAttribute('data-for');
      try {
        if (captions && captions[kind]) el.appendChild(para('note-caption', captions[kind]));
        el.appendChild(para('note-through', KN.dataThrough(meta, kind)));
        if (kind === 'groundwater') {
          var why = KN.downloadNote(meta);
          if (why) el.appendChild(para('note-download', why));
        }
      } catch (e) {
        if (window.console && console.error) console.error('note not shown:', kind, e && e.message);
      }
    });
  }

  function loadCaptions(done) {
    if (!window.fetch) { done(null); return; }
    window.fetch('captions.html', { cache: 'no-cache' })
      .then(function (r) { if (!r.ok) throw new Error('HTTP ' + r.status); return r.text(); })
      .then(function (t) { done(KN.parseCaptions(t)); })
      .catch(function (e) {
        if (window.console && console.error) console.error('captions not shown:', e && e.message);
        done(null);
      });
  }

  document.addEventListener('kn:ready', function (e) {
    var meta = e.detail.data.meta;
    if (!document.querySelector('.note[data-for]')) return;
    // "Data through" needs no file, so it is shown even if the captions never arrive
    if (!SHOW_CAPTIONS) { fill(meta, null); return; }
    loadCaptions(function (captions) { fill(meta, captions); });
  });
})();
