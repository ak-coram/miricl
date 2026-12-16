//~ The WebSocket handshake determines which tab owns the live image. Do
//~ nothing on a worker or in Node, where there is no document to annotate.
export function devStatusIndicator(mode = true) {
  if (!mode || typeof document === 'undefined') return;
  //~ Multiple images in one document share a single title and indicator.
  const key = Symbol.for('miricl.devStatus');
  if (document[key]) return document[key]();
  const sessions = new Map();
  Object.defineProperty(document, key, {configurable: true, value: attach});
  function attach() {
    const id = Symbol();
    let active = true;
    return state => {
      if (!active) return;
      active = state !== 'closed';
      if (active) sessions.set(id, state === 'connected');
      else sessions.delete(id);
      update(!sessions.size ? 'closed' : [...sessions.values()].some(Boolean) ? 'connected' : 'waiting');
    };
  }
  const label = mode !== 'title' && document.createElement('span');
  let prefix = '';
  function fade(event) {
    //~ The label never participates in hit testing, even when transparent.
    //~ Use a passive capture listener so controls below retain their events.
    if (event.type === 'pointerout' && event.relatedTarget) return;
    const near = event.type !== 'pointerout' && event.clientX < 44 &&
      event.clientY > innerHeight - 44;
    const opacity = near ? '0' : '1';
    if (label.style.opacity !== opacity) label.style.opacity = opacity;
  }
  if (label) {
    label.setAttribute('role', 'status');
    label.style.cssText = 'all:initial;position:fixed;left:10px;bottom:10px;z-index:2147483646;' +
      'width:18px;height:18px;border-radius:50%;text-align:center;font:14px/18px system-ui;' +
      'box-shadow:0 0 0 1px #17212b;pointer-events:none!important;user-select:none';
    if (!matchMedia('(prefers-reduced-motion: reduce)').matches)
      label.style.transition = 'opacity 100ms';
    (document.body || document.documentElement).append(label);
    for (const event of ['pointermove', 'pointerout'])
      window.addEventListener(event, fade, {capture: true, passive: true});
  }
  const title = () => {
    if (prefix && !document.title.startsWith(prefix)) document.title = prefix + ' ' + document.title;
  };
  const observer = new MutationObserver(title);
  if (document.head) observer.observe(document.head, {subtree: true, childList: true, characterData: true});
  function update(state) {
    const live = state === 'connected';
    const closed = state === 'closed';
    const next = closed ? '' : live ? '●' : '○';
    if (prefix === next && !closed) return;
    if (closed) {
      delete document[key];
      observer.disconnect();
      if (label) {
        label.remove();
        for (const event of ['pointermove', 'pointerout']) window.removeEventListener(event, fade, true);
      }
    } else if (label) {
      label.dataset.miriclStatus = live ? 'live' : 'waiting';
      label.setAttribute('aria-label', live ? 'Live Lisp REPL' : 'Waiting for Lisp REPL');
      label.style.color = live ? '#00ff00' : '#f1dda5';
      label.style.backgroundColor = live ? 'currentColor' : '#17212b';
      label.textContent = next;
    }
    const current = document.title;
    const rest = current.startsWith(prefix) ? current.slice(prefix.length).trimStart() : current;
    document.title = next && rest ? next + ' ' + rest : next || rest;
    prefix = next;
  }
  return attach();
}
