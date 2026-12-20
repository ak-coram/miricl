import {loadMiricl} from './miricl-loader.mjs';
import {loadChessExample} from './repl-modules.mjs';

let session, busy = false;
const stops = new Map();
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
      postMessage({type: 'status', message: 'Loading miriclj'});
      session = await loadMiricl(new URL('miriclj-image.wasm.gz', import.meta.url), {onDebugger,
        dev: data.development && {...data.development,
          onStatus: state => postMessage({type: 'development', state})},
        onNamespace: namespace => postMessage({type: 'namespace', namespace}),
        onThreadError: ({message, output, diagnostic, warnings, backtrace}) =>
          postMessage({type: 'thread-error', message, output, diagnostic, warnings, backtrace}),
        onOutput: output => postMessage({type: 'output', output})});
      await loadChessExample(session, async () => {
        const chess = await fetch(new URL('examples/chess.mjs', import.meta.url));
        if (!chess.ok) throw new Error('Loading chess.js failed with HTTP ' + chess.status);
        return chess.arrayBuffer();
      });
      postMessage({type: 'ready', namespace: session.clojureNamespace});
    } else if (data.type === 'evaluate') {
      if (!session) throw new Error('miriclj has not finished loading.');
      const start = performance.now();
      const {value, output, namespace, aborted, quit, diagnostic, warnings, backtrace, requestId} =
        await session.evaluateClojure(data.source, {file: data.file, mode: data.mode, revision: data.revision,
          start: data.start, line: data.line, column: data.column});
      if (quit) session.close();
      postMessage({type: 'result', output, namespace, requestId, diagnostic, warnings, backtrace, quit,
        milliseconds: Math.round(performance.now() - start),
        ...(quit ? {status: 'Session ended', notice: 'Session ended. Press Restart to start again.'}
          : aborted ? {failed: true, errorMessage: 'Evaluation aborted.'} : {results: [{text: value}]})});
    }
  } catch (error) {
    postMessage({type: 'error', message: error.message, namespace: session?.clojureNamespace,
      output: error.output, backtrace: error.backtrace, diagnostic: error.diagnostic,
      warnings: error.warnings, requestId: error.requestId});
  } finally {busy = false;}
};
