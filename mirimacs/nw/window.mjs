import {startSurface} from '../surface.mjs';
import {projectDocument} from '../web-reader.mjs';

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
  let send;
  surface = startSurface({
    desktop: true,
    dispatch(data, receive) {
      send ??= attach({receive, project: projectDocument, external: url => nw.Shell.openExternal(url)});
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
