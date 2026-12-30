import {openEditor} from './host.mjs';
import {linePatch} from './display.mjs';

let editor, pending = Promise.resolve(), sent;
function display(kind, frame, columns, rows) {
  // Only the viewport changes cross the Worker boundary. Resizing and
  // switching buffers can shrink the line vector, even to a single row.
  const {lines, faces, ...status} = frame;
  postMessage({kind, frame: status, ...linePatch(frame, sent), columns, rows});
  sent = {lines, faces, top: frame.top};
}

async function dispatch({kind, value, columns, rows, primary}) {
  let frame;
  if (editor) editor.onRedisplay = view => display('redisplay', view, columns, rows);
  if (kind === 'start') {
    const image = new URL('./mirimacs-browser.wasm', import.meta.url);
    editor = await openEditor({target: 'browser', image, columns, rows});
    frame = editor.frame;
    frame.colors = editor.vm.elispFunction('mirimacs--display-colors')();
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

// Keep input ordered even when startup or a file operation yields.
self.onmessage = ({data}) => {
  pending = pending.then(() => dispatch(data)).catch(error => {
    postMessage({error: String(error.message ?? error), fatal: !editor});
  });
};
