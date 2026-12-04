import {createSession} from './session.mjs';

let session, busy = false;
const stops = new Map();
async function readAsset(name) {
  const url = new URL(name, import.meta.url);
  if (!url.search) url.search = new URL(import.meta.url).search;
  const response = await fetch(url);
  if (!response.ok) throw new Error(`Could not load ${name} (HTTP ${response.status}).`);
  return new Uint8Array(await response.arrayBuffer());
}
function onDebugger(event) {
  if (event.type === 'stopped') {
    stops.set(event.stop.sessionId, event.stop);
    postMessage({type: 'debugger', event: {...event, stop: event.stop.snapshot}});
  } else {
    stops.delete(event.sessionId);
    postMessage({type: 'debugger', event});
  }
}
onmessage = async ({data}) => {
  if (data.type === 'debug-command') {
    try {
      const stop = stops.get(data.sessionId);
      if (!stop || stop.stopId !== data.stopId) throw new Error('This debugger stop has expired.');
      const {op, frame, source, frameId} = data.command;
      if (op === 'restart') await stop.invokeRestart(frame, {argumentsSource: source, frameId});
      else if (op === 'eval') await stop.evaluate(frame, source);
      else if (op === 'abort') await stop.abort();
      else if (op === 'resume') await stop.resume();
      else await stop.step(op);
    } catch (error) {
      postMessage({type: 'debug-command-error', sessionId: data.sessionId, stopId: data.stopId, message: error.message});
    }
    return;
  }
  if (busy) return;
  busy = true;
  try {
    if (data.type === 'start') {
      session = await createSession(readAsset, {onDebugger, development: data.development,
        onNamespace: namespace => postMessage({type: 'namespace', namespace}),
        progress: message => postMessage({type: 'status', message}),
        onOutput: output => postMessage({type: 'output', output})});
      postMessage({type: 'ready', namespace: session.namespace});
    } else if (data.type === 'evaluate') {
      if (!session) throw new Error('miriclj has not finished loading.');
      const start = performance.now();
      const {value, output, namespace, aborted} = await session.evaluate(data.source, {file: data.file, mode: data.mode});
      postMessage({type: 'result', output, namespace, milliseconds: Math.round(performance.now() - start),
        ...(aborted ? {failed: true, errorMessage: 'Evaluation aborted.'} : {results: [{text: value}]})});
    }
  } catch (error) {
    postMessage({type: 'error', message: error.message, namespace: session?.namespace,
      output: error.output, backtrace: error.backtrace});
  } finally {busy = false;}
};
