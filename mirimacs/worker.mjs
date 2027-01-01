import {openEditor} from './host.mjs';
import {linePatch} from './display.mjs';
import * as loader from './miricl-loader.mjs';

let editor, pending = Promise.resolve(), sent, revision = 0;
function display(kind, frame, columns, rows) {
  // Only the viewport changes cross the Worker boundary. Resizing and
  // switching buffers can shrink the line vector, even to a single row.
  const {lines, faces, hover, ...status} = frame;
  postMessage({kind, frame: status, revision: ++revision, ...linePatch(frame, sent), columns, rows});
  sent = {lines, faces, hover, top: frame.top};
}

async function dispatch({kind, value, columns, rows, primary}) {
  if (kind === 'help-echo') {
    // Queued commands can have replaced the window or its contents.
    // Never call a help function at coordinates from an older display.
    const {id, location} = value;
    if (value.revision !== revision) return postMessage({kind, id, stale: true});
    const title = await editor.dispatch(kind, location, columns, rows);
    return postMessage({kind, id, title});
  }
  let frame;
  if (editor) editor.onRedisplay = view => display('redisplay', view, columns, rows);
  if (kind === 'start') {
    const url = new URL('./mirimacs-browser.wasm', import.meta.url);
    // Only the MCP development server provides the Worker bridge. Give the
    // tab the exact bytes loaded here for the session's image identity.
    const image = loader.connectWorker ? await loader.readMiriclFile(url) : url;
    editor = await openEditor({target: 'browser', image, columns, rows});
    frame = editor.frame;
    frame.colors = editor.vm.elispFunction('mirimacs--display-colors')();
    if (loader.connectWorker) postMessage({kind: 'mcp', image}, [image.buffer]);
  } else if (kind === 'mcp' && loader.evaluateWorker) {
    await loader.evaluateWorker(editor.vm, value, editor.vm.evaluateElisp);
    if (value.versionSource !== undefined) return;
    // Evaluation may have edited the buffer even when it signaled an error.
    kind = 'resize';
    frame = await editor.dispatch(kind, '', columns, rows);
  } else if (kind === 'import') {
    const bytes = await value.arrayBuffer();
    let text;
    try {text = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true}).decode(bytes);}
    catch {throw Error('Invalid UTF-8 data in ' + value.name);}
    frame = await editor.dispatch(kind, text, columns, rows, value.name);
  } else {
    frame = await editor.dispatch(kind, value, columns, rows, primary);
  }
  display(kind, frame, columns, rows);
  if (frame.quit) {
    await editor.close();
    self.close();
  }
}

// Only an accepted quit bypasses the queue. At a key prompt C-g is
// ordinary input and must still follow the preceding keys.
self.onmessage = ({data}) => {
  if (data.kind === 'key' && data.value === 'C-g' && editor?.interrupt()) return;
  pending = pending.then(() => dispatch(data)).catch(error => {
    postMessage({error: String(error.message ?? error), fatal: !editor});
  });
};
