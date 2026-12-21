import {devStatusIndicator} from './dev-status.mjs';

// Only an explicitly opted-in local worksheet may connect to the bridge.
export function worksheetDevelopment(worker) {
  const query = new URLSearchParams(location.search), port = query.get('dev');
  if (port === null || !['localhost', '127.0.0.1', '[::1]'].includes(location.hostname)) return;
  const websocketPort = port || '4006';
  if (!/^\d{1,5}$/u.test(websocketPort) || Number(websocketPort) < 1 || Number(websocketPort) > 65535)
    throw new Error('Expected a local WebSocket port for dev.');
  // The Common Lisp worksheet runs in a blob worker. Resolve the project
  // before crossing that boundary, while we still have the page's origin.
  const options = {url: 'ws://127.0.0.1:' + websocketPort + '/repl',
    filesystem: location.origin + '/', jsBundle: true};
  const indicator = query.get('indicator');
  if (indicator === 'off') return options;
  const update = devStatusIndicator(indicator === 'title' ? 'title' : true);
  const close = () => update('closed');
  worker.addEventListener('message', ({data}) => {
    if (data.type === 'development') update(data.state);
  });
  worker.addEventListener('error', close);
  const terminate = worker.terminate.bind(worker);
  worker.terminate = () => {close(); terminate();};
  update('connecting');
  return options;
}
