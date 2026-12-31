// One Chromium process and multiple isolated targets for live-bridge checks.
import {spawn} from 'node:child_process';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {StringDecoder} from 'node:string_decoder';
import {setTimeout as delay} from 'node:timers/promises';

export async function openBrowser() {
  const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-editor-browser-'));
  const child = spawn(process.env.CHROMIUM || 'chromium', [
    '--headless', '--no-sandbox', '--disable-gpu', '--no-first-run', '--no-default-browser-check',
    '--disable-background-networking', '--no-startup-window', '--remote-debugging-pipe',
    '--disable-background-timer-throttling', '--disable-renderer-backgrounding',
    '--user-data-dir=' + profile,
  ], {stdio: ['ignore', 'ignore', 'pipe', 'pipe', 'pipe']});
  let id = 0, input = '', diagnostics = '', failed;
  const requests = new Map(), errors = [], decoder = new StringDecoder('utf8');
  const downloads = new Map();
  const note = data => { diagnostics = (diagnostics + data).slice(-2000); };
  child.stderr.on('data', note);
  function stop(error) {
    failed = error;
    for (const {reject, timer} of requests.values()) {
      clearTimeout(timer);
      reject(error);
    }
    requests.clear();
  }
  child.on('error', stop);
  const closed = new Promise(resolve => child.on('close', code => {
    stop(new Error('Chromium exited (' + code + ') ' + diagnostics));
    resolve();
  }));
  for (const pipe of [child.stdio[3], child.stdio[4]]) pipe.on('error', stop);
  child.stdio[4].on('data', chunk => {
    input += decoder.write(chunk);
    let at;
    while ((at = input.indexOf('\0')) >= 0) {
      const packet = JSON.parse(input.slice(0, at));
      input = input.slice(at + 1);
      if (packet.method === 'Browser.downloadProgress' && packet.params.state !== 'inProgress')
        downloads.set(packet.sessionId, packet.params);
      if (packet.method === 'Runtime.exceptionThrown') errors.push(packet.params.exceptionDetails);
      if (packet.method === 'Runtime.consoleAPICalled' && packet.params.type === 'warning' &&
          packet.params.args[0]?.value === 'Editor WebSocket closed')
        note(packet.params.args.map(arg => arg.value).join(' ') + '\n');
      if (packet.method === 'Target.targetCrashed') {
        const {status, errorCode} = packet.params;
        note(`Chromium renderer crashed (${status}, ${errorCode})\n`);
      }
      const request = requests.get(packet.id);
      if (!request) continue;
      requests.delete(packet.id);
      clearTimeout(request.timer);
      if (packet.error) request.reject(new Error(packet.error.message));
      else request.resolve(packet.result);
    }
  });
  const send = (method, params = {}, sessionId) => new Promise((resolve, reject) => {
    if (failed) throw failed;
    const token = ++id;
    const timer = setTimeout(() => {
      requests.delete(token);
      reject(new Error('Chromium timeout in ' + method + ' ' + diagnostics));
    }, 60000);
    requests.set(token, {resolve, reject, timer});
    child.stdio[3].write(JSON.stringify({id: token, method, params, sessionId}) + '\0');
  });
  return {errors,
    get diagnostics() { return diagnostics; },
    async open(url) {
      await send('Target.setDiscoverTargets', {discover: true});
      const {targetId} = await send('Target.createTarget', {url: 'about:blank'});
      const {sessionId} = await send('Target.attachToTarget', {targetId, flatten: true});
      const command = (method, params) => send(method, params, sessionId);
      const evaluate = async expression => {
        const {result, exceptionDetails} = await command('Runtime.evaluate',
          {expression, awaitPromise: true, returnByValue: true});
        if (exceptionDetails) throw new Error(exceptionDetails.exception?.description || exceptionDetails.text);
        return result.value;
      };
      const wait = async (test, timeout = 30000) => {
        const end = Date.now() + timeout;
        do {
          if (errors.length) throw new Error(JSON.stringify(errors));
          if (await evaluate(test)) return;
          await delay(50);
        } while (Date.now() < end);
        throw new Error('Page timed out waiting for ' + test + ' ' + diagnostics);
      };
      await command('Runtime.enable');
      await command('Page.enable');
      await command('Page.navigate', {url});
      return {command, evaluate, wait,
        get lastDownload() { return downloads.get(sessionId); },
        close: () => {
          downloads.delete(sessionId);
          return send('Target.closeTarget', {targetId});
        },
        reload: async () => {
          const time = await evaluate('performance.timeOrigin');
          await command('Page.reload', {ignoreCache: true});
          await wait('performance.timeOrigin !== ' + time + ' && document.readyState === "complete"');
        }};
    },
    async close() {
      if (!failed) await send('Browser.close').catch(() => {});
      const timer = setTimeout(() => child.kill('SIGKILL'), 3000);
      await closed;
      clearTimeout(timer);
      await fs.rm(profile, {recursive: true, force: true});
    }};
}
