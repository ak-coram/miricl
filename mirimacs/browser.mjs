import {applyPatch, browserKey} from './display.mjs';
import {startSurface} from './surface.mjs';
import {projectDocument, webURL} from './web-reader.mjs';

const byId = id => document.getElementById(id);
const input = byId('input'), file = byId('file'), open = byId('open'), download = byId('download');
const external = byId('external'), externalLink = byId('external-link');
const worker = new Worker(new URL('./worker.mjs', import.meta.url), {type: 'module'});
const lines = [], hover = [];
let faces, control;

document.querySelector('header').hidden = false;

const surface = startSurface({
  dispatch(data) {
    worker.postMessage(data, data.kind === 'mcp' ? [data.value.port] : []);
  },
  close() {
    open.disabled = download.disabled = true;
    if (external.open) external.close();
    control?.then(client => client?.close());
    worker.terminate();
  }
});

worker.onerror = event => surface.stop(event.message || 'Unable to start the editor worker.', 'failed');
worker.onmessage = ({data}) => {
  const {kind, frame} = data;
  if (kind === 'mcp') {
    control = import('./miricl-loader.mjs').then(({connectWorker}) =>
      connectWorker(data.image, 'elisp', request => surface.send('mcp', request))).catch(console.error);
    return;
  }
  if (kind === 'web-read') {
    const {id, html, url} = data;
    try {worker.postMessage({kind: 'web-document', id, ...projectDocument(html, url)});}
    catch (error) {worker.postMessage({kind: 'web-document', id, error: String(error.message ?? error)});}
    return;
  }
  if (kind === 'web-external') return showExternal(data.url);
  if (frame && !frame.quit) {
    // The surface can skip intermediate paints, but every Worker patch
    // must reach the backing vectors before the next one is applied.
    faces = applyPatch(lines, data, faces, hover);
    Object.assign(frame, {lines, faces, hover});
    if (kind === 'start') open.disabled = download.disabled = false;
  }
  surface.receive(data);
  if (kind === 'export' && typeof frame?.text === 'string') {
    const link = document.createElement('a');
    link.href = URL.createObjectURL(new Blob([frame.text], {type: 'text/plain;charset=utf-8'}));
    link.download = frame.name?.split('/').pop() || 'scratch.txt';
    link.click();
    delete frame.text;
    setTimeout(() => URL.revokeObjectURL(link.href));
  }
};

function showExternal(value) {
  let url;
  try {url = webURL(value);}
  catch (error) {return surface.receive({error: String(error.message ?? error)});}
  // The initiating click or key can still be active when the Worker
  // replies. Open an empty tab so a blocked popup is distinguishable
  // from a successful noopener navigation, which also returns null.
  if (navigator.userActivation?.isActive) {
    const tab = window.open('about:blank', '_blank');
    if (tab) {
      tab.opener = null;
      const link = tab.document.createElement('a');
      link.href = url;
      link.rel = 'noreferrer';
      link.click();
      return;
    }
  }
  // A slow command or popup blocker needs another user gesture.
  externalLink.href = externalLink.textContent = url;
  external.showModal();
}
external.onkeydown = event => {
  if (!['q', 'C-g'].includes(browserKey(event))) return;
  event.preventDefault();
  external.close();
};
externalLink.onclick = byId('cancel-external').onclick = () => external.close();
external.onclose = () => input.focus();

function importFiles(files) {
  if (open.disabled) return;
  for (const item of files) surface.send('import', item);
  input.focus();
}
open.onclick = () => file.click();
file.oncancel = () => input.focus();
file.onchange = () => {
  importFiles(file.files);
  file.value = '';
};
// Leave ordinary text drags and clipboard selections to the browser.
byId('editor').ondragover = event => {
  if (!event.dataTransfer?.types.includes('Files')) return;
  event.preventDefault();
  event.dataTransfer.dropEffect = open.disabled ? 'none' : 'copy';
};
byId('editor').ondrop = event => {
  if (!event.dataTransfer?.files.length) return;
  event.preventDefault();
  importFiles(event.dataTransfer.files);
};
download.onclick = () => {surface.send('export'); input.focus();};
// Show the URL for this deployment. Omit query parameters and fragments.
byId('app-command').textContent =
  "google-chrome --app='" + (location.origin + location.pathname).replaceAll("'", '%27') + "'";
