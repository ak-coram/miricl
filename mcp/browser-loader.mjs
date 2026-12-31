// Served only by an MCP development server. Keep the application's loader,
// image, callbacks and ordinary terminal.
import {loadMiricl as load, readMiriclFile} from './miricl-original-loader.mjs';
export * from './miricl-original-loader.mjs';
import {connect, browserEvaluation} from '/miricl-mcp-client.mjs';
import {guestOptions} from '/miricl-mcp-language.mjs';

// Leave page identity and reload tokens in the tab. The application queues
// each request alongside ordinary input in the Worker that owns its VM.
export function connectWorker(image, language, send) {
  function request(command) {
    return new Promise(resolve => {
      const {port1, port2} = new MessageChannel();
      port1.onmessage = ({data}) => {port1.close(); resolve(data);};
      send({...command, port: port2});
    });
  }
  return connect({image, language,
    versionOf: versionSource => request({versionSource}),
    evaluate: (source, file, requestId) => request({source, file, requestId})});
}

export async function evaluateWorker(vm, {port, versionSource, source, file, requestId}, evaluate) {
  const result = await browserEvaluation(vm, () => versionSource === undefined
    ? evaluate(source, {file, requestId}) : vm.evaluateAsync(versionSource, {eof: true}));
  port.postMessage(result);
  port.close();
}

export async function loadMiricl(source, options = {}) {
  if (!options.dev) return load(source, options);
  const image = await readMiriclFile(source);
  const dev = options.dev === true ? {} : options.dev;
  let vm, status, connection, generation = 0;
  async function attach() {
    const current = ++generation;
    connection?.close();
    connection = undefined;
    if (status !== 'connected' || !vm) return;
    const {evaluate = (source, file) => vm.evaluateAsync(source, {source: file && '/' + file, eof: true}),
      ...metadata} = guestOptions(vm);
    const client = await connect({image, ...metadata,
      versionOf: source => vm.evaluateAsync(source, {eof: true}),
      evaluate: (...args) => browserEvaluation(vm, () => evaluate(...args))});
    if (current === generation) connection = client;
    else client?.close();
  }
  vm = await load(image, {...options, dev: {...dev, onStatus(state) {
    status = state;
    dev.onStatus?.(state);
    if (vm) attach().catch(console.error);
  }}});
  attach().catch(console.error);
  return vm;
}
