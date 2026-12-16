import {config, examples} from './examples.mjs';
import {createReplDebugger} from './repl-debugger.mjs';
import {diagnosticUI} from './repl-diagnostics.mjs';

const namespace = document.getElementById('namespace');
config.diagnosticUI = diagnosticUI;
config.createDebugger = options => createReplDebugger({...options, preferredLanguage: 'clojure',
  onFrame(frame) {
    const clojure = !frame || frame.language === 'clojure';
    document.querySelector('label[for="debug-expression"]').textContent =
      `${clojure ? 'Clojure' : 'Common Lisp'} expression in the selected frame`;
    document.querySelector('label[for="debug-arguments"]').textContent = clojure
      ? 'Restart arguments (optional Clojure vector)' : 'Restart arguments (optional Common Lisp list expression)';
    document.getElementById('debug-arguments').placeholder = clojure ? '[replacement-value]' : '(list replacement-value)';
  },
});
document.getElementById('debug-expression').onkeydown = event => {
  if (!event.isComposing && event.key === 'Enter' && (event.ctrlKey || event.metaKey)) {
    event.preventDefault();
    document.getElementById('debug-evaluate').click();
  }
};
config.createWorker = () => {
  namespace.textContent = '…';
  const worker = new Worker(new URL('./worker.mjs', import.meta.url), {type: 'module'});
  worker.addEventListener('message', ({data}) => {
    if (data.namespace !== undefined) namespace.textContent = data.namespace;
  });
  const post = worker.postMessage.bind(worker);
  worker.postMessage = data => {
    if (data.type === 'start') {
      const port = new URLSearchParams(location.search).get('dev');
      if (port !== null && ['localhost', '127.0.0.1', '[::1]'].includes(location.hostname)) {
        const websocketPort = port || '4006';
        if (!/^\d{1,5}$/u.test(websocketPort) || Number(websocketPort) < 1 || Number(websocketPort) > 65535)
          throw new Error('Expected a local WebSocket port for dev.');
        return post({...data, development: {url: `ws://127.0.0.1:${websocketPort}/repl`}});
      }
    }
    // Recorded evaluations take precedence over a requested session mode.
    const mode = new URLSearchParams(location.search).get('mode');
    post(data.type === 'evaluate' && !data.mode && config.modes.includes(mode) ? {...data, mode} : data);
  };
  return worker;
};

const loaded = await Promise.allSettled(examples.map(async example => {
  const url = new URL(example.file, import.meta.url);
  url.search = new URL(import.meta.url).search;
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Could not load ${example.file} (HTTP ${response.status}).`);
  return {...example, code: await response.text()};
}));
examples.length = 0;
for (const result of loaded) {
  if (result.status === 'fulfilled') examples.push(result.value);
  else {
    const message = document.createElement('p');
    message.textContent = result.reason.message;
    document.getElementById('examples').append(message);
  }
}
await import('./app.mjs');
