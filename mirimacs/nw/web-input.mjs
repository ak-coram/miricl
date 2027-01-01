import {browserKeys} from '../display.mjs';

// NW runs this script in an isolated world. A real key must be decided
// synchronously, before Chromium or the page handles its default action.
// Only the first stroke crosses to the editor. Its ordinary key reader
// owns the keyboard while reading prefixes, prompts and search strings.
function guestKeys(channel, {browserKey}) {
  const port = chrome.runtime.connect({name: channel});
  let bound = new Set(), quote, quoted = false, pending = false;

  function motion(unit, count) {
    const target = document.activeElement;
    const forward = count > 0;
    if (!count || !target) return;
    if (unit === 'page') return scrollBy(0, innerHeight * count);
    if (unit === 'scroll' || !(target.isContentEditable || target.matches('input, textarea'))) {
      const root = document.scrollingElement;
      if (!root || unit === 'delete') return;
      const style = getComputedStyle(target);
      if (unit === 'documentboundary') root.scrollTop = forward ? root.scrollHeight : 0;
      else if (unit === 'lineboundary') root.scrollLeft = forward ? root.scrollWidth : 0;
      else if (unit === 'character') scrollBy(parseFloat(style.fontSize) * count, 0);
      else scrollBy(0, (parseFloat(style.lineHeight) || parseFloat(style.fontSize)) * count);
      return;
    }

    // Let Chromium navigate wrapped lines and grapheme clusters. Its
    // native delete operation keeps the text control's undo history.
    const selection = getSelection();
    for (let i = 0; i < Math.abs(count) && document.activeElement === target; ++i) {
      if (unit === 'delete') {
        const length = (target.value ?? target.textContent).length;
        if (!document.execCommand(forward ? 'forwardDelete' : 'delete')) break;
        if ((target.value ?? target.textContent).length === length) break;
      } else {
        const node = selection.focusNode, offset = target.selectionStart ?? selection.focusOffset;
        selection.modify('move', forward ? 'forward' : 'backward', unit);
        if (selection.focusNode === node && offset === (target.selectionStart ?? selection.focusOffset)) break;
      }
    }
  }

  port.onMessage.addListener(state => {
    if (state.runtime) {
      // The loader and images arrive only on an explicit editor request.
      // Keep them in this document's isolated world, off the page global.
      if (state.loader) import(state.loader).then(module => module.attach(port, state))
        .catch(error => port.postMessage({id: state.id, error: String(error)}));
      return;
    }
    if (state.unit) return motion(state.unit, state.count);
    bound = new Set(state.keys);
    quote = state.quote;
    pending = false;
  });
  window.addEventListener('blur', () => {quoted = pending = false;});
  // Keep the ordinary left-click path in Chromium. A real middle click
  // can request another buffer without granting the page popup access.
  window.addEventListener('auxclick', event => {
    if (!event.isTrusted || event.button !== 1 || !event.cancelable) return;
    const link = event.composedPath().find(node => node.matches?.('a[href], area[href]'));
    if (!link || !['https:', 'http:'].includes(link.protocol)) return;
    event.preventDefault();
    port.postMessage({link: link.href});
  }, true);
  window.addEventListener('keydown', event => {
    if (!event.isTrusted || !event.cancelable || event.isComposing ||
        ['Control', 'Alt', 'Meta', 'Shift', 'AltGraph'].includes(event.key)) return;
    if (quoted) {
      quoted = false;
      return;
    }
    const key = browserKey(event);
    if (!key) return;
    const name = key === 'escape' ? 'ESC' : key === ' ' ? 'SPC' : key;
    if (!pending && !bound.has(name) && !bound.has('<' + name + '>')) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if (!pending && quote && key === 'C-q') quoted = true;
    else {
      // Capture fast follow-up strokes until focus reaches the editor.
      pending = true;
      port.postMessage(key);
    }
  }, true);
}

export function webInput(guest, handle, send, openLink, attach) {
  const input = guest.ownerDocument.getElementById('input');
  // The isolated script and the trusted window share this private port.
  // Each webview gets a different name even when two pages have one URL.
  const channel = crypto.randomUUID();
  let active = false, port, bindings, detach;

  function focus() {
    if (active && port && bindings) guest.focus();
    else if (guest.ownerDocument.activeElement === guest) input.focus({preventScroll: true});
  }

  function disconnect() {
    detach?.();
    detach = undefined;
    const previous = port;
    port = undefined;
    previous?.disconnect();
    focus();
  }

  function connect(candidate) {
    if (candidate.name !== channel || candidate.sender?.id !== chrome.runtime.id ||
        candidate.sender.frameId !== 0) return;
    disconnect();
    port = candidate;
    detach = attach?.(port);
    port.onDisconnect.addListener(() => {
      if (port === candidate) {
        disconnect();
      }
    });
    port.onMessage.addListener(key => {
      if (port !== candidate || !active) return;
      if (typeof key?.link === 'string') return openLink(key.link);
      if (typeof key !== 'string') return;
      input.focus({preventScroll: true});
      send('key', key);
    });
    if (bindings) port.postMessage(bindings);
    focus();
  }

  guest.addContentScripts([{
    name: 'mirimacs-keys', matches: ['http://*/*', 'https://*/*'], run_at: 'document_start',
    js: {code: '(' + guestKeys + ')(' + JSON.stringify(channel) + ',(' + browserKeys + ')())'},
  }]);
  chrome.runtime.onConnect.addListener(connect);
  handle.inputBindings = (keys, quote) => {
    bindings = {keys, quote};
    port?.postMessage(bindings);
  };
  handle.inputState = enabled => {
    active = enabled;
    focus();
  };
  handle.motion = (unit, count) => {
    if (!Number.isSafeInteger(count)) throw Error('Expected an exact integer motion count.');
    port?.postMessage({unit, count});
  };
  return () => {
    active = false;
    chrome.runtime.onConnect.removeListener(connect);
    disconnect();
  };
}
