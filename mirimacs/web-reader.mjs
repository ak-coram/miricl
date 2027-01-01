// The only web content passed to Lisp is text and a small set of SHR
// elements. Neither a source document nor one of its nodes enters the UI.
export function webURL(value) {
  if (typeof value !== 'string' || !/^https?:\/\/[^/?#@]/iu.test(value) ||
      /[\x00-\x20\x7f-\x9f\\]/u.test(value))
    throw TypeError('Expected an absolute HTTP or HTTPS URL.');
  const url = new URL(value);
  if (!['https:', 'http:'].includes(url.protocol) || url.username || url.password)
    throw TypeError('Expected an HTTP or HTTPS URL without credentials.');
  return url.href;
}

const skip = new Set(['base', 'link', 'meta', 'script', 'style', 'template', 'noscript',
  'form', 'button', 'input', 'textarea', 'select', 'option', 'datalist', 'output',
  'iframe', 'object', 'embed', 'frame', 'frameset', 'applet', 'canvas',
  'audio', 'video', 'source', 'picture', 'img', 'svg', 'math']);
const elements = new Set(['p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'blockquote', 'pre',
  'br', 'ul', 'ol', 'li', 'strong', 'b', 'em', 'i', 'code', 'a']);
const blocks = new Set(['div', 'main', 'section', 'header', 'footer', 'article', 'aside',
  'nav', 'tr', 'dt', 'dd', 'address', 'figure', 'figcaption']);

export function projectDocument(html, url) {
  const base = webURL(url);
  const template = document.createElement('template');
  template.innerHTML = html;
  const tree = ['body', false];
  let title = '';
  const pending = [[template.content.firstChild, tree]];
  while (pending.length) {
    const [node, parent] = pending.pop();
    if (!node) continue;
    if (node.nextSibling) pending.push([node.nextSibling, parent]);
    if (node.nodeType === 3) {
      parent.push(node.data);
      continue;
    }
    if (node.nodeType !== 1 || node.namespaceURI !== 'http://www.w3.org/1999/xhtml' ||
        node.hasAttribute('hidden')) continue;
    const tag = node.localName;
    if (skip.has(tag)) continue;
    if (tag === 'title') {
      title ||= node.textContent.replace(/\s+/gu, ' ').trim();
      continue;
    }
    let href = false;
    if (tag === 'a' && node.hasAttribute('href')) {
      try {href = webURL(new URL(node.getAttribute('href'), base).href);}
      catch { /* Keep the label as text. */ }
    }
    let children = parent;
    if (elements.has(tag) && (tag !== 'a' || href)) {
      children = [tag, href];
      parent.push(children);
    } else if (blocks.has(tag)) {
      // Preserve divisions between adjacent unstyled blocks.
      if (parent.length > 2) parent.push(['br', false]);
    }
    if (node.firstChild) pending.push([node.firstChild, children]);
  }
  return {tree, title};
}

async function readPage(address, project, signal) {
  const request = webURL(address);
  const response = await fetch(request, {
    credentials: 'omit', referrerPolicy: 'no-referrer', redirect: 'error', signal,
  });
  const type = response.headers.get('content-type')?.split(';')[0].trim().toLowerCase();
  if (!response.ok || !['text/html', 'text/plain'].includes(type)) {
    await response.body?.cancel();
    throw Error(!response.ok ? 'HTTP ' + response.status : 'Expected HTML or plain text.');
  }
  const url = webURL(response.url || request);
  const text = await response.text();
  signal.throwIfAborted();
  const {title, tree} = type === 'text/plain' ?
    {title: '', tree: ['body', false, ['pre', false, text]]} : await project(text, url, signal);
  return [url, title, tree, false];
}

// A callback may enter the VM only after the current command has returned.
export function webReader({project, external, enqueue}) {
  const requests = new Set();
  return {
    load(address, done) {
      const controller = new AbortController();
      requests.add(controller);
      const {signal} = controller;
      readPage(address, project, signal).catch(error =>
        [address, '', false, String(error.message ?? error)]).then(result => {
        if (!signal.aborted) enqueue(async () => {
          requests.delete(controller);
          if (!signal.aborted) await done(...result);
        });
      });
      return () => {
        requests.delete(controller);
        controller.abort();
      };
    },
    external(address) {external(webURL(address));},
    close() {
      for (const request of requests) request.abort();
      requests.clear();
    },
  };
}
