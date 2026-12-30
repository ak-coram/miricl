import {createReplDebugger} from './repl-debugger.mjs';
import {diagnosticUI} from './repl-diagnostics.mjs';
import {worksheetDevelopment} from './repl-development.mjs';
import {installEditor} from './editor.mjs';

const payload = name => document.getElementById('miricl-' + name).textContent;
const blob = name => new Blob([Uint8Array.fromBase64(payload(name))]);

export function setup(config, examples, syntax, {inspector, debuggerOptions} = {}) {
  const sources = JSON.parse(payload('examples'));
  for (const example of examples) example.code = sources[example.file];
  const language = config.language ?? (syntax.name === 'clojure' ? 'clojure' : 'common-lisp');
  const namespace = document.getElementById('namespace');
  const source = installEditor(config, syntax, language);
  config.freshStart = true;
  config.shareInput = true;
  config.createDebugger = options => createReplDebugger({...options, ...debuggerOptions});
  config.diagnosticUI = diagnosticUI;
  config.createWorker = () => {
    const url = URL.createObjectURL(new Blob([payload('worker')], {type: 'text/javascript'}));
    // A standalone file has an opaque origin. The bundled worker has no
    // static imports and can run as a classic worker even under file:.
    const worker = new Worker(url);
    const development = worksheetDevelopment(worker);
    const closeInspector = inspector?.(worker);
    const release = () => URL.revokeObjectURL(url);
    const terminate = worker.terminate.bind(worker);
    worker.terminate = () => {
      source.disconnect();
      closeInspector?.();
      release();
      terminate();
    };
    if (language === 'clojure') namespace.textContent = '…';
    worker.addEventListener('message', ({data}) => {
      if (data.namespace !== undefined) namespace.textContent = data.namespace;
      if (data.type === 'ready') {
        release();
        if (data.lsp) source.connect(worker, data.projectUri);
      }
      if (data.type === 'lsp-error' || data.quit) source.disconnect(data.message);
    });
    const wasm = payload('wasm');
    const image = wasm.startsWith('./') ? new URL(wasm, location.href).href : blob('wasm');
    worker.start = () => worker.postMessage({type: 'start', image, language, development,
      library: blob('lsp'), chess: payload('chess') && blob('chess'), connect: payload('connect')});
    return worker;
  };
}
