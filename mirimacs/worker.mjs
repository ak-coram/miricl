import {openEditor} from './host.mjs';
import {linePatch} from './display.mjs';
import {graphicalSession} from './graphical.mjs';
import * as loader from './miricl-loader.mjs';

let sent, sequence = 0;
const documents = new Map();

const send = graphicalSession({
  async open({columns, rows}) {
    // Let the loader stream the compressed site image. The MCP development
    // server uses the local Wasm file and needs its bytes for image identity.
    const image = loader.connectWorker
      ? await loader.readMiriclFile(new URL('./mirimacs-browser.wasm', import.meta.url))
      : new URL('./mirimacs-browser.wasm.gz', import.meta.url);
    const editor = await openEditor({target: 'browser', image, columns, rows});
    if (loader.connectWorker) postMessage({kind: 'mcp', image}, [image.buffer]);
    return editor;
  },
  async prepare(editor, {kind, value}) {
    if (kind === 'mcp') {
      await loader.evaluateWorker(editor.vm, value, editor.vm.evaluateElisp);
      // Evaluation may have edited the buffer even when it signaled an error.
      if (value.versionSource === undefined) return {kind: 'resize'};
      return;
    }
    const bytes = await value.arrayBuffer();
    let text;
    try {text = new TextDecoder('utf-8', {fatal: true, ignoreBOM: true}).decode(bytes);}
    catch {throw Error('Invalid UTF-8 data in ' + value.name);}
    return {kind, value: text, primary: value.name};
  },
  async project(html, url, signal) {
    // Only the window has a DOM. Keep its reply out of the editor queue
    // until the associated fetch has finished and is still current.
    const id = ++sequence;
    const reply = Promise.withResolvers();
    const abort = () => reply.reject(signal.reason);
    documents.set(id, reply);
    signal.addEventListener('abort', abort);
    try {
      postMessage({kind: 'web-read', id, html, url});
      return await reply.promise;
    } finally {
      documents.delete(id);
      signal.removeEventListener('abort', abort);
    }
  },
  external(url) {postMessage({kind: 'web-external', url});},
  receive({frame, ...data}) {
    if (!frame) return postMessage(data);
    // Resizing and switching buffers can shrink the line vector.
    const {lines, faces, hover, ...status} = frame;
    postMessage({...data, frame: status, ...linePatch(frame, sent)});
    sent = {lines, faces, hover, top: frame.top};
    if (frame.quit) self.close();
  },
});

self.onmessage = ({data}) => {
  if (data.kind !== 'web-document') return send(data);
  const reply = documents.get(data.id);
  if (data.error) reply?.reject(Error(data.error));
  else reply?.resolve(data);
};
