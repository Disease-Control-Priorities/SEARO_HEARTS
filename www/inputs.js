/* SEAHEARTS Inputs tab: send each custom-value change to the server and show
   the per-row state it returns (custom / warning / error, messages, implied
   coverage). The table itself is re-rendered only on country change or reset. */
(function () {
  function send(el) {
    var wrap = el.closest('[data-inputs-ns]');
    if (!wrap || !window.Shiny) return;
    Shiny.setInputValue(wrap.getAttribute('data-inputs-ns') + 'edit',
      { id: el.getAttribute('data-input-id'), value: el.value, nonce: Date.now() + Math.random() },
      { priority: 'event' });
  }
  document.addEventListener('change', function (ev) {
    var el = ev.target;
    if (el && el.classList && el.classList.contains('sh-input')) send(el);
  });
  document.addEventListener('keydown', function (ev) {
    var el = ev.target;
    if (ev.key === 'Enter' && el && el.classList && el.classList.contains('sh-input') && el.tagName === 'INPUT') {
      ev.preventDefault(); send(el);
    }
  });
  function apply(msg) {
    var wrap = document.querySelector('[data-inputs-ns="' + msg.ns + '"]');
    if (!wrap) return;
    (msg.rows || []).forEach(function (r) {
      var sel = 'tr[data-input-id="' + (window.CSS && CSS.escape ? CSS.escape(r.id) : r.id) + '"]';
      var tr = wrap.querySelector(sel);
      if (!tr) return;
      tr.classList.remove('is-custom', 'is-warning', 'is-error');
      if (r.cls) tr.classList.add(r.cls);
      var m = tr.querySelector('.inputs-msg'); if (m) m.textContent = r.msg || '';
      var i = tr.querySelector('.inputs-implied'); if (i) i.textContent = r.implied || '';
      var f = tr.querySelector('.sh-input');
      if (f) f.setAttribute('aria-invalid', r.cls === 'is-error' ? 'true' : 'false');
    });
  }
  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) { setTimeout(register, 50); return; }
    Shiny.addCustomMessageHandler('seahearts-inputs-state', apply);
  }
  register();
})();
