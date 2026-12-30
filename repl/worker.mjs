import {loadMiricl, readMiriclFile} from './miricl-loader.mjs';
import {loadChessExample} from './repl-modules.mjs';
import {onInspect, inspectCommand} from './miricl/inspect.mjs';
import {browserProject} from './project.mjs';

let session, receive, project;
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

function reportFields(error) {
  // Host exceptions can contain unclonable Wasm objects.
  let cause;
  try {
    const {name, message} = error.cause ?? {};
    if (typeof message === 'string') cause = {
      name: typeof name === 'string' ? name.slice(0, 128) : 'Error', message: message.slice(0, 2048)};
  } catch {}
  return {message: error.message, code: error.code, diagnostic: error.diagnostic, requestId: error.requestId,
    warnings: error.warnings, output: error.output ?? '', backtrace: error.backtrace ?? '', cause};
}

async function start({image, development, chess, library, connect, language}) {
  const worksheet = {
    listen(handler) {receive = handler;},
    send(message) {postMessage({type: 'lsp', message});},
  };
  session = await loadMiricl(image, {
    imports: {miriclLsp: {project: () => project}},
    modules: {worksheet}, onDebugger, onInspect: language === 'common-lisp' ? onInspect : undefined,
    dev: development && {...development, onStatus: state => postMessage({type: 'development', state})},
    onOutput: output => postMessage({type: 'output', output}),
    onNamespace: namespace => postMessage({type: 'namespace', namespace}),
    onThreadError: error => postMessage({type: 'thread-error', ...reportFields(error)}),
  });
  const projectUri = development && 'file:///project/';
  if (projectUri)
    project = browserProject(session, projectUri,
      language === 'clojure' ? ['.clj', '.cljc', '.cljs'] : language === 'elisp' ? ['.el'] :
        ['.lisp', '.lsp', '.cl', '.asd']);
  if (chess) await loadChessExample(session, () => readMiriclFile(chess));
  session.mountFile('/worksheet-lsp.wasm', await readMiriclFile(library));
  await session.evaluateAsync(connect, {source: '/connect.lisp', eof: true});
  postMessage({type: 'ready', namespace: session.clojureNamespace, lsp: true, projectUri});
}

async function evaluate({source, file, mode, revision, line, column, start, lexical, step}) {
  const location = {revision, line, column, start};
  const evaluateGuest = session.evaluateElisp ?? session.evaluateClojure;
  if (evaluateGuest) {
    const {value, output, namespace, aborted, quit, diagnostic, warnings, backtrace, requestId} =
      await evaluateGuest.call(session, source, {...location, file, mode, step, lexical});
    return {output, namespace, requestId, diagnostic, warnings, backtrace, quit,
      ...(!quit && (aborted ? {failed: true, errorMessage: 'Evaluation aborted.'} : {results: [{text: value}]}))};
  }
  const result = await session.evaluateAsync(source, {...location, source: file});
  if (result.incomplete) return {...result, failed: true, status: 'Waiting for complete input',
    errorMessage: 'Incomplete input. Finish the form in the editor and evaluate it again.'};
  return result;
}

self.onmessage = async ({data}) => {
  try {
    if (data.type === 'start') await start(data);
    else if (data.type === 'lsp') receive(data.message);
    else if (data.type === 'project-read' && project) {
      const {id, uri, type} = data;
      try {postMessage({type, id, uri, text: await project.read(uri)});}
      catch (error) {postMessage({type, id, uri, error: error.message});}
    }
    else if (data.type === 'inspect-command') inspectCommand(data);
    else if (data.type === 'debug-command') {
      const stop = stops.get(data.sessionId);
      if (!stop || stop.stopId !== data.stopId) throw new Error('This debugger stop has expired.');
      await session.debugCommand(stop, data.command);
    } else if (data.type === 'evaluate') {
      const start = performance.now();
      const result = await evaluate(data);
      if (result.quit) session.close();
      postMessage({type: 'result', ...result, milliseconds: Math.round(performance.now() - start),
        ...(result.quit ? {status: 'Session ended', notice: 'Session ended. Press Restart to start again.'} : {})});
    }
  } catch (error) {
    const type = data.type === 'debug-command' ? 'debug-command-error' : data.type === 'lsp' ? 'lsp-error' : 'error';
    postMessage({type, sessionId: data.sessionId, stopId: data.stopId, fatal: data.type === 'start',
      namespace: session?.clojureNamespace, ...reportFields(error)});
  }
};
