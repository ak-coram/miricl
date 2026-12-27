// One live page per development session. The terminal WebSocket has its
// own connection and never carries browser control messages.
import {randomBytes} from 'node:crypto';
import {once} from 'node:events';
import {createServer} from 'node:http';
import {browserResult} from './browser-client.mjs';

const token = () => randomBytes(16).toString('hex');
const loopback = '127.0.0.1';

export async function openControl({origin, onBrowser}) {
  if (!/^http:\/\/127\.0\.0\.1:[0-9]+$/.test(origin))
    throw Error('Expected the loopback HTTP origin of the development page.');
  origin = new URL(origin).origin;
  const path = '/' + token();
  let host, browser, pending, draining = false;

  function finish(reply) {
    const request = pending;
    pending = undefined;
    request.resolve(reply);
  }
  function interrupted(reason) {
    finish({browserId: pending.browserId,
      error: `${reason} during ${pending.type}. Outcome unknown. Do not retry automatically.`});
  }
  function disconnect(id) {
    if (browser?.id !== id) return;
    browser = undefined;
    // Reload deliberately outlives the old stream. Only the replacement
    // page that returns its tab's token can confirm completion.
    if (pending?.type === 'evaluate') interrupted('Browser disconnected');
    onBrowser({state: 'waiting'});
  }
  function connect(message, response) {
    const reloading = pending?.type === 'reload';
    if (reloading ? message.token !== pending.token : browser || message.token)
      return response.writeHead(409).end();
    const {language, title, path} = message;
    if (typeof language !== 'string' || !language || typeof title !== 'string' ||
        typeof path !== 'string' || !path.startsWith('/')) throw Error('Invalid browser identification');
    const id = token(), status = {state: 'connected', id, language, title, path};
    if (message.version === null) status.version = null;
    for (const field of ['namespace', 'mode', 'version', 'clojureVersion', 'imageId']) {
      if (field === 'version' && message.version === null) continue;
      if (message[field] === undefined) continue;
      if (typeof message[field] !== 'string') throw Error('Invalid browser metadata');
      status[field] = message[field];
    }
    const previous = browser;
    browser = {id, response, status};
    previous?.response.end();
    response.once('close', () => disconnect(id));
    response.writeHead(200, {
      'Content-Type': 'application/x-ndjson; charset=utf-8',
      'Access-Control-Expose-Headers': 'X-Miricl-Browser',
      'X-Miricl-Browser': id,
    });
    response.flushHeaders();
    onBrowser(status);
    if (reloading) finish({reloaded: true, previousBrowserId: pending.browserId, browserId: id});
  }
  async function handle(request, response) {
    if (request.method !== 'POST' || request.url !== path ||
        request.headers.host !== host || request.headers.origin !== origin ||
        request.headersDistinct.host?.length !== 1 || request.headersDistinct.origin?.length !== 1)
      return response.writeHead(403).end();
    response.setHeader('Access-Control-Allow-Origin', origin);
    response.setHeader('Cache-Control', 'no-store');
    response.setHeader('X-Content-Type-Options', 'nosniff');
    if (request.headers['content-type']?.split(';')[0].trim() !== 'text/plain')
      return response.writeHead(415).end();
    const decoder = new TextDecoder('utf-8', {fatal: true});
    let text = '';
    for await (const chunk of request) text += decoder.decode(chunk, {stream: true});
    const message = JSON.parse(text + decoder.decode());
    if (draining || response.destroyed) return response.writeHead(410).end();
    if (message?.type === 'connect') return connect(message, response);
    if (message?.type !== 'result' || !pending || message.id !== pending.id ||
        message.browserId !== pending.browserId || message.browserId !== browser?.id)
      return response.writeHead(409).end();
    const result = browserResult(message.result);
    if (pending.type === 'reload' && !result.error) return response.writeHead(409).end();
    result.browserId = browser.id;
    if (result.namespace !== undefined && result.namespace !== browser.status.namespace) {
      browser.status = {...browser.status, namespace: result.namespace};
      onBrowser(browser.status);
    }
    finish(result);
    response.writeHead(204).end();
  }

  const server = createServer((request, response) => {
    response.on('error', () => response.destroy());
    handle(request, response).catch(() => {
      if (response.headersSent) response.destroy();
      else response.writeHead(400).end();
    });
  });
  onBrowser({state: 'waiting'});
  server.listen(0, loopback);
  await once(server, 'listening');
  host = loopback + ':' + server.address().port;

  async function send(command) {
    const {browserId} = command;
    if (draining) return {browserId, error: 'Browser control is stopping.'};
    if (!browser || browser.id !== browserId) return {browserId, error: 'Browser disconnected or changed.'};
    if (pending) return {browserId, error: 'Browser is busy.'};
    if (typeof command.id !== 'string' || !command.id) return {browserId, error: 'Missing request id.'};
    const line = JSON.stringify(command) + '\n';
    return new Promise(resolve => {
      pending = {type: command.type, id: command.id, browserId, token: command.token, resolve};
      browser.response.write(line);
    });
  }
  function drain() {
    if (draining) return;
    draining = true;
    if (pending) interrupted('Session stopped');
    browser?.response.end();
  }
  return {
    endpoint: 'http://' + host + path,
    evaluate: (source, file, id, browserId) => send({type: 'evaluate', source, file, id, browserId}),
    reload: (id, browserId) => send({type: 'reload', token: token(), id, browserId}),
    drain,
    async close() {
      drain();
      const closed = new Promise(resolve => server.close(resolve));
      server.closeAllConnections();
      await closed;
    },
  };
}
