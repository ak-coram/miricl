// Attach to the VM as its normal development WebSocket connects.
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {renameSync, writeFileSync} from 'node:fs';
import fs from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {serve} from '../scripts/kernel-queue.mjs';
import {startReplBridge} from '../scripts/repl-bridge.mjs';
import {checkPorts} from '../scripts/host-loopback.mjs';
import {openControl} from './browser-control.mjs';

export async function developmentOptions(root, {name, directory, page, httpPort = 8000, websocketPort = 4006,
  browser = 'manual', waitMs}) {
  checkPorts([], [httpPort, websocketPort]);
  if (!directory || path.isAbsolute(directory)) throw Error('Expected a project-relative directory.');
  const project = await fs.realpath(directory);
  if (!(project === root || project.startsWith(root + path.sep)) || !(await fs.stat(project)).isDirectory())
    throw Error('Expected a directory inside the project.');
  if (page === undefined) {
    const entries = await fs.readdir(project);
    page = ['dev.html', 'index.html'].find(file => entries.includes(file));
    if (!page && browser === 'headless') throw Error('Specify the application page for headless mode.');
  }
  if (page !== undefined) {
    if (!page || path.isAbsolute(page)) throw Error('Use a page path relative to the served directory.');
    const file = await fs.realpath(path.join(project, page));
    if (!file.startsWith(project + path.sep) || !(await fs.stat(file)).isFile())
      throw Error('Expected a page inside the served directory.');
    page = path.relative(project, file);
  }
  name ??= path.basename(project).toLowerCase().replace(/[^a-z0-9-]+/g, '-');
  return {name, kind: 'browser', project, page, httpPort, websocketPort, browser, waitMs};
}

async function chromium(url, directory, onExit) {
  const profile = await fs.mkdtemp(path.join(tmpdir(), 'miricl-mcp-'));
  const log = await fs.open(path.join(directory, 'chromium.log'), 'w', 0o600);
  try {
    const child = spawn(process.env.CHROMIUM || 'chromium', [
      '--headless', '--no-first-run', '--no-default-browser-check', '--disable-background-networking',
      '--user-data-dir=' + profile, url,
    ], {stdio: ['ignore', 'ignore', log.fd]});
    const closed = new Promise(resolve => child.once('close', resolve));
    await once(child, 'spawn');
    let closing = false;
    closed.then(code => {
      if (!closing) onExit({state: 'closed', error: 'Chromium exited (' + code + '), see chromium.log.'});
    });
    return async () => {
      closing = true;
      child.kill();
      await closed;
      await fs.rm(profile, {recursive: true, force: true, maxRetries: 3});
    };
  } catch (error) {
    await fs.rm(profile, {recursive: true, force: true});
    throw error;
  } finally {await log.close();}
}

async function development({directory, project, page, httpPort, websocketPort, browser, asset}) {
  const origin = 'http://127.0.0.1:' + httpPort;
  const url = new URL('/' + (page ?? '').split(path.sep).map(encodeURIComponent).join('/'), origin);
  if (websocketPort !== 4006) url.searchParams.set('ws', websocketPort);
  if (page === 'index.html') url.searchParams.set('dev', '1');
  const state = path.join(directory, 'browser.json');
  const info = {implementation: 'browser', project, url: url.href, httpPort, websocketPort, headless: browser === 'headless'};
  const onBrowser = current => {
    info.browser = current;
    writeFileSync(state + '.tmp', JSON.stringify(current), {mode: 0o600});
    renameSync(state + '.tmp', state);
  };
  const control = await openControl({origin, onBrowser});
  let bridge, closeBrowser;
  const close = async () => {
    bridge?.close();
    await control.close();
    await closeBrowser?.();
  };
  try {
    const read = (key, file) => asset ? asset(key) : fs.readFile(new URL(file, import.meta.url));
    const versionSource = (await read('mcpVersion', '../scripts/kernel-version.lisp')).toString();
    const files = new Map([
      ['miricl-mcp-session.json', Buffer.from(JSON.stringify({endpoint: control.endpoint, versionSource}))],
      ['miricl-mcp-client.mjs', await read('mcpClient', 'browser-client.mjs')],
      ['miricl-mcp-language.mjs', asset ? asset('mcpLanguage') : Buffer.from(
        'import {guestOptions as elisp} from "./miriel-mcp.mjs";\n' +
        'import {guestOptions as clojure} from "./miriclj-mcp.mjs";\n' +
        'export const guestOptions = vm => vm.evaluateElisp ? elisp(vm) : clojure(vm);')],
    ]);
    if (!asset) {
      for (const guest of ['miriel', 'miriclj'])
        files.set(guest + '-mcp.mjs', await read(null, '../' + guest + '/browser-mcp.mjs'));
    }
    const loader = await read('mcpLoader', 'browser-loader.mjs');
    const developmentFiles = relative => {
      if (path.basename(relative) === 'miricl-loader.mjs') return loader;
      if (path.basename(relative) === 'miricl-original-loader.mjs')
        return path.join(path.dirname(relative), 'miricl-loader.mjs');
      return files.get(relative);
    };
    const component = asset ? asset('bridge') : path.resolve(process.env.MIRICL_BUILD_DIR ?? '.', 'miricl-repl.wasm');
    bridge = await startReplBridge(component, {
      devServer: true, directory: project, httpPort, websocketPort, developmentFiles,
      privateDirectory: path.resolve(directory, '../..'),
    });
    if (info.headless) closeBrowser = await chromium(url.href, directory, onBrowser);
    return {info, evaluate: control.evaluate, reload: control.reload, drain: control.drain, close};
  } catch (error) {await close(); throw error;}
}

export const startDevelopment = (options, ready) => serve(options, development, ready);
