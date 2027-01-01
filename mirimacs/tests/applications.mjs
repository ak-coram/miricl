// Test the saved applications without a preliminary require or any init file.
import assert from 'node:assert/strict';
import {mkdir, mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {openBrowser} from '../../tests/editor-browser.mjs';
import {serve} from '../serve.mjs';
import {reportHistory} from './history.mjs';
import {runWorker} from './worker.mjs';

async function exerciseApps({base, target, directory, historySource, nativeSource, hostSource, orgSource, inputs}) {
  const {openEditor} = await import(new URL('host.mjs', base));
  const image = new URL('mirimacs-' + target + '.wasm', base);
  const started = performance.now();
  const app = await openEditor({target, image, directory, rows: 30, columns: 100});
  const times = {startup: Math.round(performance.now() - started)};
  let frame = app.frame;
  const check = (ok, action) => {
    if (!ok) throw Error(action + ' ' + JSON.stringify([frame.mode, frame.echo, frame.lines.slice(-5)]));
  };
  async function submit(text) {
    await app.dispatch('text', text);
    frame = await app.dispatch('key', 'RET');
  }
  async function run(name) {
    const start = performance.now();
    await app.dispatch('key', 'M-x');
    await submit(name);
    times[name] = Math.round(performance.now() - start);
  }
  try {
    const sources = new Set();
    app.vm.javascript.imports.mirimacs.source = async name => {
      sources.add(name);
      throw Error('Unexpected library source read ' + name);
    };
    const {output: history} = await app.vm.evaluateAsync(historySource, {source: '/tests/history.lisp', eof: true});
    await app.vm.evaluateAsync(nativeSource, {source: '/tests/native.lisp', eof: true});
    const {value} = await app.vm.evaluateElisp(hostSource, {file: '/tests/host.el', mode: 'native'});
    check(value === ':' + target, 'Unexpected target ' + value);
    await run('ielm');
    const prompt = () => frame.lines.at(-1) === 'ELISP> ';
    check(!frame.echo && frame.mode.includes('*ielm*') && prompt(), 'Start IELM');
    const [sum, previous, failure, recovery, gitVersion] = inputs;
    await submit(sum);
    check(frame.lines.includes('5') && prompt(), 'Evaluate in IELM');
    await submit(previous);
    check(frame.lines.includes('9') && prompt(), 'Previous value in IELM');
    await submit(failure);
    check(frame.lines.some(line => line.includes('test failure') && !line.includes('(error')) && prompt(),
      'Report error in IELM');
    await submit(recovery);
    check(frame.lines.includes('42') && prompt(), 'Recover in IELM');
    await run('dunnet');
    const atPrompt = () => frame.row === frame.lines.length - 1 &&
      frame.lines[frame.row] === '>' && frame.column === 1;
    check(!frame.echo && frame.mode.includes('*dungeon*') && atPrompt(), 'Start Dunnet at the prompt');
    const before = frame.lines.length, command = frame.lines.at(-1);
    await submit('look');
    check(!frame.echo && frame.lines.length > before + 1 && frame.lines.at(-1) === command && atPrompt(),
      'Dunnet input');
    await run('eshell');
    check(frame.mode.includes('*eshell*') && !/error|void-/iu.test(frame.echo), 'Start Eshell');
    await submit('echo mirimacs');
    check(frame.lines.includes('mirimacs'), 'Echo in Eshell');
    await submit('echo ' + recovery);
    check(frame.lines.includes('42'), 'Evaluate in Eshell');
    await submit('echo $HOME');
    check(frame.lines.at(-2) === '/', 'Eshell home in an isolated editor');
    if (target === 'node') {
      await submit('echo ' + gitVersion);
      check(frame.lines.at(-2)?.startsWith('git version '), 'Synchronous process output in Eshell');
      await submit('git --version');
      check(frame.lines.at(-2)?.startsWith('git version '), 'External command in Eshell');
      await submit('echo $?');
      check(frame.lines.at(-2) === '0', 'Successful external command status');
    }
    await submit('mirimacs-nonexistent-program');
    check(/not found/iu.test(frame.lines.at(-2)), 'Missing command in Eshell');
    await submit('echo $?');
    check(frame.lines.at(-2) === '1', 'Missing command status and recovery');
    const orgStart = performance.now();
    await app.dispatch('key', 'C-x');
    await app.dispatch('key', 'C-f');
    await submit('/notes.org');
    check(frame.mode.includes('notes.org') && frame.mode.includes('(Org)'), 'Visit an Org file');
    times['org-mode'] = Math.round(performance.now() - orgStart);
    frame = await app.dispatch('text', '* TODO First\n** Second');
    const color = (row, column) => {
      const runs = frame.faces?.[row] ?? [];
      for (let i = 0; i < runs.length; i += 3)
        if (runs[i] <= column && column < runs[i + 1]) return runs[i + 2];
    };
    const level = color(0, 7), todo = color(0, 2), sublevel = color(1, 3);
    check([level, todo, sublevel].every(value => value !== undefined) &&
      level !== sublevel && level !== todo, 'Org heading levels and TODO Font Lock');
    await app.dispatch('key', 'C-a');
    frame = await app.dispatch('key', 'C-d');
    check(frame.lines[1] === '* Second' && color(1, 2) === level, 'Refontify an edited Org heading');
    await app.vm.evaluateAsync(orgSource, {source: '/tests/org-commands.lisp', eof: true});
    check(!sources.size, 'Unexpected source reads ' + [...sources].join(', '));
    return {target, history, times};
  } catch (error) {
    throw Error((error.output?.slice(-500) ?? '') + (error.diagnostic?.text ?? error.message));
  } finally {app.close();}
}

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const read = file => readFile(new URL(file, import.meta.url), 'utf8');
const sources = {historySource: await read('history.lisp'), hostSource: await read('host.el'),
  inputs: (await read('applications.el')).trimEnd().split(/\r?\n/u),
  orgSource: await read('org-commands.lisp'),
  nativeSource: await read('native-entry.lisp') + await read('applications.lisp')};
for (const target of process.argv[3] ? [process.argv[3]] : ['node', 'browser']) {
  let result;
  if (target === 'node') {
    const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-apps-'));
    try {
      await mkdir(path.join(directory, 'tmp'));
      result = await exerciseApps({base: pathToFileURL(site + path.sep), target, directory, ...sources});
    } finally {await rm(directory, {recursive: true, force: true});}
  } else {
    assert.equal(target, 'browser');
    const server = await serve(site);
    let browser;
    try {
      browser = await openBrowser();
      const page = await browser.open('http://127.0.0.1:' + server.address().port + '/style.css');
      await page.wait('document.readyState === "complete" && location.protocol === "http:"');
      result = await runWorker(page, exerciseApps, {target, ...sources});
      assert.ifError(result.error);
      assert.deepEqual(browser.errors, []);
    } finally {
      server.close();
      await browser?.close();
    }
  }
  assert.equal(result.target, target);
  console.log(target, 'restored applications passed. Times (ms)', result.times);
  reportHistory(target, result.history);
}
