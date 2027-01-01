import {startSurface} from '../surface.mjs';
import {webViews} from './webview.mjs';
import {webInput} from './web-input.mjs';

const win = nw.Window.get();
const block = (_frame, _url, policy) => policy.ignore();
win.on('navigation', block);
win.on('new-win-policy', block);

let surface;
win.on('close', () => {
  if (document.body.dataset.state === 'failed') win.close(true);
  else surface?.send('close');
});

try {
  const attach = await nw.global.mirimacs;
  const {webHost, draw} = webViews(document, webInput, (kind, value) => surface.send(kind, value));
  let send;
  surface = startSurface({
    desktop: true, draw,
    dispatch(data, receive) {
      send ??= attach({receive, webHost, clipboard: nw.Clipboard.get(), external: url => nw.Shell.openExternal(url)});
      send(data);
    },
    close() {
      if (document.body.dataset.state === 'closed') win.close(true);
    },
  });
} catch (error) {
  document.body.dataset.state = 'failed';
  document.getElementById('echo').textContent = String(error.message ?? error);
}
