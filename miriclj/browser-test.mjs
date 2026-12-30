// Exercise the packaged UI under its Pages subpath, or pass a deployed URL.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {spawn} from 'node:child_process';
import http from 'node:http';
import path from 'node:path';
import os from 'node:os';
import {StringDecoder} from 'node:string_decoder';
import {connectTerminal, startHost, testPorts, waitFor} from '../tests/repl-bridge-fixture.mjs';
import {examples} from '../repl/miriclj/examples.mjs';
import {readForms} from './tests/nrepl/wire.mjs';
import {checkOrangutan} from '../tests/helpers/chess-example.mjs';
import {checkProjectWorksheet} from '../tests/helpers/worksheet-project.mjs';

const target = process.argv[2] ?? 'build/miriclj/site';
const library = process.argv[3];
const editor = library ? await import('./tests/nrepl/application.mjs') : null;
const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'miriclj-chromium-'));
const prefix = '/miricl/miriclj/', failedAssets = [], exceptions = [];
let server, url = target;
if (!/^https?:\/\//u.test(target)) {
  const site = path.resolve(target);
  const manifest = JSON.parse(await fs.readFile(path.join(site, 'build.json'), 'utf8'));
  const assets = new Set([...manifest.assets, 'build.json', 'miriclj-repl.wasm']);
  server = http.createServer(async (request, response) => {
    const pathname = new URL(request.url, 'http://localhost').pathname;
    const name = pathname.slice(prefix.length) || 'index.html';
    if (!pathname.startsWith(prefix) || !assets.has(name)) {
      failedAssets.push(pathname); response.writeHead(404).end(); return;
    }
    try {
      const content = await fs.readFile(path.join(site, name));
      response.setHeader('content-type', name.endsWith('.mjs') ? 'text/javascript' :
        name.endsWith('.html') ? 'text/html' : name.endsWith('.css') ? 'text/css' : 'application/octet-stream');
      response.end(content);
    } catch (error) {failedAssets.push(error.message); response.writeHead(500).end();}
  });
  await new Promise((resolve, reject) => server.once('error', reject).listen(0, '127.0.0.1', resolve));
  url = `http://127.0.0.1:${server.address().port}${prefix}`;
}
const chromium = spawn(process.env.CHROMIUM || 'chromium', [
  '--headless', '--no-sandbox', '--disable-gpu', '--no-first-run', '--no-default-browser-check',
  '--disable-background-networking', '--no-startup-window', '--remote-debugging-pipe', '--user-data-dir=' + profile,
], {stdio: ['ignore', 'ignore', 'pipe', 'pipe', 'pipe']});
const stopped = new Promise(resolve => {chromium.once('exit', resolve); chromium.once('error', resolve);});
let diagnostics = '', received = '', nextId = 0;
const pending = new Map(), decoder = new StringDecoder();
function fail(error) {
  for (const {reject, timer} of pending.values()) {clearTimeout(timer); reject(error);}
  pending.clear();
}
chromium.stderr.on('data', data => {diagnostics = (diagnostics + data).slice(-2000);});
chromium.on('error', fail);
chromium.on('exit', code => fail(new Error(`Chromium exited (${code}): ${diagnostics}`)));
chromium.stdio[3].on('error', fail);
chromium.stdio[4].on('error', fail);
chromium.stdio[4].on('data', bytes => {
  received += decoder.write(bytes);
  let end;
  while ((end = received.indexOf('\0')) !== -1) {
    const msg = JSON.parse(received.slice(0, end)); received = received.slice(end + 1);
    if (msg.method === 'Runtime.exceptionThrown') exceptions.push(msg.params.exceptionDetails.text);
    if (msg.method === 'Network.responseReceived' && msg.params.response.status >= 400)
      failedAssets.push(msg.params.response.url);
    const request = pending.get(msg.id);
    if (!request) continue;
    pending.delete(msg.id); clearTimeout(request.timer);
    if (msg.error) request.reject(new Error(JSON.stringify(msg.error)));
    else request.resolve(msg.result);
  }
});
function send(method, params = {}, sessionId) {
  return new Promise((resolve, reject) => {
    const id = ++nextId;
    const startup = method === 'Browser.getVersion' || method === 'Target.createTarget';
    const timer = setTimeout(() => {
      pending.delete(id);
      reject(new Error(`Timed out: ${method}\n${diagnostics}`));
    }, startup ? 45000 : 15000);
    pending.set(id, {resolve, reject, timer});
    chromium.stdio[3].write(JSON.stringify({id, method, params, sessionId}) + '\0');
  });
}
try {
  const {product} = await send('Browser.getVersion');
  const {targetId} = await send('Target.createTarget', {url: 'about:blank'});
  const {sessionId} = await send('Target.attachToTarget', {targetId, flatten: true});
  const run = (method, params) => send(method, params, sessionId);
  async function js(expression) {
    const {result, exceptionDetails} = await run('Runtime.evaluate', {expression, awaitPromise: true, returnByValue: true});
    if (exceptionDetails) throw new Error(exceptionDetails.exception?.description ?? exceptionDetails.text);
    return result.value;
  }
  async function until(expression, allowStop = false) {
    const deadline = Date.now() + 180000;
    while (!await js(expression)) {
      if (failedAssets.length || exceptions.length) throw new Error([...failedAssets, ...exceptions].join('\n'));
      const failure = await js(`document.querySelector('#startup-panel[data-state=error] #startup-output')?.textContent ||
        (!${allowStop} && document.querySelector('#debugger[open] #debug-condition')?.textContent)`);
      if (failure || Date.now() > deadline) throw new Error(`${expression}\n${failure || ''}\n${await js('document.body.innerText')}`);
      await new Promise(resolve => setTimeout(resolve, 80));
    }
  }
  const byId = id => `document.getElementById(${JSON.stringify(id)})`;
  const content = id => js(byId(id) + '.textContent');
  const click = id => js(byId(id) + '.click()');
  const lastEntry = selector => js(`document.querySelector('#history li:last-child ${selector}')?.textContent`);
  const selectExample = async id => {
    const group = await js(`(() => {
      document.querySelector('[popovertarget="shelf"]').click();
      const button = document.querySelector('[data-example="${id}"]');
      const section = button.closest('details'), summary = section.querySelector('summary');
      if (!section.open) summary.click();
      if (!button.getClientRects().length) throw new Error('Example is still hidden');
      button.click();
      return summary.firstChild.textContent;
    })()`);
    assert.equal(group, examples.find(example => example.id === id).group);
  };
  async function setSource(source) {
    await js(`${byId('source')}.value = ${JSON.stringify(source)}; ${byId('source')}.dispatchEvent(new Event('input'))`);
  }
  async function submit(source) {
    if (source !== undefined) await setSource(source);
    await click('evaluate'); await until('!document.querySelector("#evaluate").disabled');
    const error = await lastEntry('.error');
    if (error) throw new Error(error);
    return lastEntry('.result');
  }
  async function abortToRepl() {
    const report = await content('debug-condition');
    await js(`[...document.querySelectorAll('#debug-restarts button')].find(x => x.textContent.includes('Return to the Clojure REPL')).click()`);
    await until(`!${byId('debugger')}.open && !${byId('evaluate')}.disabled`, true);
    assert.equal(await lastEntry('.error.diagnostic'), report);
  }
  await run('Page.enable'); await run('Network.enable'); await run('Runtime.enable');
  const start = performance.now();
  await run('Page.navigate', {url});
  await until('document.querySelector("#evaluate")?.disabled === false');
  const startupMilliseconds = Math.round(performance.now() - start);
  if (server) assert.equal(await js('document.querySelector("[data-miricl-status]") === null'), true);
  assert.equal(await js("document.querySelector('header .intro').textContent"), 'Miss learning how to think today!');
  const download = await js("document.querySelector('header a[download]').href");
  assert.equal(new URL(download).pathname, new URL('miriclj-repl.wasm', url).pathname);
  assert.equal((await fetch(download, {method: 'HEAD'})).status, 200);
  console.log(`${product}, miriclj startup ${startupMilliseconds} ms`);
  assert.equal(await js(byId('source') + '.value'), '');
  assert.equal(await js("document.querySelector('#mode') === null"), true, 'Clojure uses a single evaluation action');
  assert.deepEqual(new Set(await js("Array.from(document.querySelectorAll('[data-example]'), b => b.dataset.example)")),
    new Set(examples.map(example => example.id)));
  assert.equal(await js(`[...document.querySelectorAll('#examples details')].some(s => !s.open)`), true);
  await selectExample('ledger');
  const ledger = await js(byId('source') + '.value');
  assert.equal(await submit(), '[[100 72 27 37] [100 100 100 100]]');
  assert.equal(await submit(ledger.replace(':hotel :cash 10', ':hotel :cash 16')), '[[100 72 27 43] [100 100 100 100]]');
  await submit('(defn refund [] (post-transfer {:cash 0 :hotel 8} [:hotel :cash 3]))');
  assert.equal(await submit('(refund)'), '{:cash 3 :hotel 5}');
  await submit('(defn post-transfer [books _] (assoc books :audit :frozen))');
  assert.equal(await submit('(refund)'), '{:cash 0 :hotel 8 :audit :frozen}');
  assert.equal(await submit('(try (throw (ex-info "Caught" {:count 4})) (catch Exception e (get (ex-data e) :count)))'), '4');
  const pprint = await readForms('../pprint.clj');
  const previous = await submit(pprint.previous);
  assert.equal(await submit(pprint.pp), 'nil');
  assert.ok((await js("document.querySelector('#history li:last-child').textContent")).includes(previous));
  const promises = await readForms('../js-modules.clj');
  assert.equal(await submit(promises.host), '[:browser false true false]');
  await submit(promises['async-definitions']);
  assert.equal(await submit(promises['promise-chain']), '[43 true]');
  assert.equal(await submit(promises['async-errors']), '[42 [true "clean"] true 43]');
  const expected = {
    dispatch: '[[:night "N7" ["Bath" "Cardiff" 2] ["Asha" ["Ren" "Sol"]]] [:shuttle "standby" ["York" "Leeds" 1] ["Kit" []]]]',
    edges: '[[10 12 11] 22]',
    transfer: '[{:moved 4 :waiting 0} {:moved 3 :waiting 2} [3 12]]',
    collision: '[:raise-shields :sample-dust :coast]',
    probe: '{:price 14 :stock 2 :steps [[(swap! stock dec) 2] [(* left 7) 14]]}',
    interval: '[8 [8 12 15]]',
    greenhouse: '{:low 15 :high 22 :swing 7}',
    query: '[["ice" "night sky"] "/track" "?tag=ice&tag=night+sky&count=2" "#north"]',
  };
  for (const [id, value] of Object.entries(expected)) {
    await selectExample(id);
    // The worksheet pretty-printer wraps long collections at element boundaries.
    assert.equal((await submit()).replace(/\n +/gu, ' '), value, id);
  }
  await selectExample('inspection');
  assert.equal(await submit(), 'true');
  const board = await js(`Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),
    entry => entry.textContent).join('\\n')`);
  assert.match(board, /First destination\s+\("Cegléd" \.\.\.\)/u);
  assert.match(board, /Cached view\s+\{:board #object\[js\/Object\]\s+:destinations \("Cegléd" #<lazy>\)\}/u);
  assert.match(board, /Full view\s+\{:board #js \{.*Kőbánya-Kispest.*#(\d+)=#js .*Cegléd.*Szolnok.*"next" #\1#/su);
  assert.match(board, /:destinations \("Cegléd" "Szolnok"\)/u);
  assert.match(board, /Later departures.*\.\.\..*Szolnok/su);
  assert.doesNotMatch(board.split('Later departures').at(-1), /Cegléd/u);
  await selectExample('chess');
  const opening = await js(byId('source') + '.value');
  for (const move of ['Nf6', 'Nc6']) {
    await submit(opening.replace('"Nf6"', JSON.stringify(move)));
    checkOrangutan(await js(`Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),
      node => node.textContent).join('\\n')`), move);
  }
  await selectExample('braking');
  const braking = await js(byId('source') + '.value');
  assert.equal(await submit(), '[65.0 65.0]');
  const brakingOutput = await js("document.querySelector('#history li:last-child').textContent");
  assert.match(brakingOutput, /HIR function/i);
  assert.match(brakingOutput, /Wasm instructions/i);
  assert.equal(await submit(braking.replace(':speed 20', ':speed 30')), '[127.5 127.5]');
  for (const mode of ['native', 'hir']) {
    await js(`window.history.replaceState(null, '', '?mode=${mode}')`);
    await selectExample('diagnostics');
    const order = await js(byId('source') + '.value');
    await click('evaluate');
    await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('quntity')`, true);
    const report = await content('debug-condition');
    assert.match(report, /examples\/diagnostics\.clj:3:6/u);
    assert.match(report, /compile-syntax-check.*\buser\b/u);
    assert.match(report, /local quantity/u);
    assert.equal(await js("document.querySelector('#debug-condition mark').textContent"), 'quntity');
    await js("document.querySelector('#debug-condition button.diagnostic-link').click()");
    const first = order.indexOf('quntity');
    assert.deepEqual(await js(`[${byId('source')}.selectionStart, ${byId('source')}.selectionEnd]`),
      [first, first + 'quntity'.length]);
    await abortToRepl();
    assert.equal(await lastEntry('.diagnostic mark'), 'quntity');
    const savedReports = await js(`(() => {
      const saved = JSON.parse(localStorage.getItem('miricl.miriclj.sessions.v1'));
      return saved.sessions.find(s => s.id === saved.active).entries.at(-1).outputs
        .filter(output => output.className.includes('diagnostic')).map(output => output.text).join('\\n');
    })()`);
    assert.match(savedReports, /examples\/diagnostics\.clj:3:6/u);
    assert.doesNotMatch(savedReports, /\(\* quntity bottles-per-box\)/u);
    await setSource(order.replace('quntity', 'quantity'));
    assert.equal(await lastEntry('.diagnostic button.diagnostic-link'), undefined);
    assert.equal(await submit(), '42', mode);
    for (const [id, phase, mark, details, from, to, result] of [
      ['delimiters', 'read-source', ')', /opener/u, 'rolls 6)', 'rolls 6]', '24'],
      ['gate', 'compile-syntax-check', '(scan true)', /scan → check-pass[\s\S]*produced \(if true\)[\s\S]*invalid-result/u,
        'valid?))', 'valid? :enter :wait))', ':enter'],
      ['crossing', 'execution', '(throw (ex-info "Delivery delayed" {:parcel parcel} cause))',
        /:parcel 104[\s\S]*caused by.*Bridge closed[\s\S]*:until "17:00"[\s\S]*user\/cross/u,
        '104 :east', '104 :west', ':delivered'],
      ['forecast', 'execution', '(js/JSON.parse feed)', /javascript[\s\S]*user\/forecast/iu,
        '3.5 EUR', '3.5', '28.0'],
    ]) {
      await selectExample(id);
      const source = await js(byId('source') + '.value');
      await click('evaluate');
      await until(`${byId('debugger')}.open || !${byId('evaluate')}.disabled`, true);
      const stopped = await js(byId('debugger') + '.open');
      const target = stopped ? '#debug-condition' : '#history li:last-child .error.diagnostic';
      const problem = await js(`(() => {
        const report = document.querySelector('${target}');
        const stack = document.querySelector('${stopped ? '#debug-stack' : '#history li:last-child .diagnostic-details'}');
        if (stack) stack.closest('details').open = true;
        const input = document.querySelector('#source');
        const selections = Array.from(report.querySelectorAll('.diagnostic-link'), link => {
          link.click();
          return input.value.slice(input.selectionStart, input.selectionEnd);
        });
        return {text: report.textContent, details: stack?.textContent,
          mark: report.querySelector('mark')?.textContent, selections};
      })()`);
      assert.ok(problem.text.includes('examples/' + id + '.clj:') && problem.text.includes(phase), problem.text);
      assert.equal(problem.mark, mark, problem.text);
      assert.equal(problem.selections[0], mark, problem.text);
      if (id === 'delimiters') assert.ok(problem.selections.includes('['));
      assert.match(problem.text + '\n' + problem.details, details);
      if (stopped) await abortToRepl();
      await setSource(source.replace(from, to));
      assert.equal(await lastEntry('.diagnostic button.diagnostic-link'), undefined);
      assert.equal(await submit(), result, id + ' in ' + mode);
    }
  }
  await js("window.history.replaceState(null, '', location.pathname)");
  const jsPrint = await readForms('../js-print.clj');
  await setSource(jsPrint.debug);
  await click('evaluate');
  await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Stopped to inspect a JS local')`, true);
  assert.match(await content('debug-locals'), /obj = #object\[js\/Object\]/u);
  assert.doesNotMatch(await content('debug-locals'), /visible-on-demand/u);
  async function frameResult(source) {
    await js(`${byId('debug-expression')}.value = ${JSON.stringify(source)}`);
    await click('debug-evaluate');
    await until(`!${byId('debug-evaluate')}.disabled`, true);
    return js("document.querySelector('#debug-result .debug-evaluation:last-child pre:last-child').textContent");
  }
  assert.equal(await frameResult(jsPrint.bare), '#object[js/Object]');
  assert.match(await frameResult(jsPrint.details), /visible-on-demand[\s\S]*nil/u);
  assert.equal(await frameResult(jsPrint.converted), '"visible-on-demand"');
  await abortToRepl();
  await selectExample('invoice');
  await click('evaluate');
  await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Missing unit price')`, true);
  assert.match(await js(`${byId('debug-frame')}.selectedOptions[0].textContent`), /user\/price-line/u);
  assert.match(await content('debug-locals'), /sku = :cable/u);
  assert.match(await content('debug-stack'), /user\/subtotal/u);
  assert.match(await content('debug-all-frames'), /user\/price-line/u);
  await js("document.querySelector('#debug-stack-details summary').click()");
  await js("document.querySelector('#debug-all-frames summary').click()");
  for (const [name, local] of [['price-line', /quantity.* = 3/iu], ['subtotal', /paid.* = 36/iu], ['invoice', /order/iu]]) {
    await js(`{
      const select = document.getElementById('debug-frame');
      select.value = [...select.options].find(o => o.textContent.includes(${JSON.stringify(name)})).value;
      select.dispatchEvent(new Event('change'));
    }`);
    assert.match(await content('debug-form'), /examples\/invoice\.clj:\d+:\d+/u);
    assert.match(await content('debug-locals'), local);
    if (name === 'price-line') {
      await js(`${byId('debug-expression')}.value = '[sku (get prices sku)]'`);
      await click('debug-evaluate');
      await until(`${byId('debug-result')}.textContent.includes('[:cable nil]')`, true);
    }
  }
  await abortToRepl();
  await submit('(def cleanup-count 0)');
  await setSource('(try (invoice {:id 1 :lines [[:cable 3]]} {}) (finally (def cleanup-count (inc cleanup-count))))');
  await click('evaluate');
  await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Missing unit price')`, true);
  await abortToRepl();
  assert.equal(await submit('cleanup-count'), '1');
  assert.equal(await submit('(refund)'), '{:cash 0 :hotel 8 :audit :frozen}');
  // Replay an older worksheet transcript containing explicit backend choices and labeled results.
  const {identifier} = await run('Page.addScriptToEvaluateOnNewDocument', {source: `(() => {
    const key = 'miricl.miriclj.sessions.v1';
    const saved = JSON.parse(localStorage.getItem(key));
    const session = saved.sessions.find(item => item.id === saved.active);
    session.entries.find(entry => entry.source.includes('(defn refund')).mode = 'hir';
    const result = session.entries.at(-1).outputs.find(output => output.className === 'result');
    session.entries.at(-1).mode = 'native';
    result.text = '(value) ' + result.text;
    localStorage.setItem(key, JSON.stringify(saved));
  })()`});
  const beforeReload = await js('performance.timeOrigin');
  await run('Page.reload', {ignoreCache: true});
  await until(`performance.timeOrigin !== ${beforeReload} && document.querySelector('#evaluate')?.disabled === false`);
  assert.equal(await content('history'), '');
  assert.equal(await js(byId('source') + '.value'), '');
  await click('saved-button');
  await js("document.querySelector('#sessions .session-open').click()");
  await until("document.querySelector('#resume-bar')?.hidden === false && !document.querySelector('#resume').disabled");
  await run('Page.removeScriptToEvaluateOnNewDocument', {identifier});
  assert.match(await content('history'), /refund/u);
  assert.equal(await lastEntry('.result'), '{:cash 0 :hotel 8 :audit :frozen}');
  await click('resume');
  await until("document.querySelector('#evaluate')?.disabled === false");
  assert.equal(await submit('(refund)'), '{:cash 0 :hotel 8 :audit :frozen}');
  await run('Emulation.setDeviceMetricsOverride', {width: 390, height: 844, mobile: true, deviceScaleFactor: 1});
  assert.equal(await submit('(.get (.-searchParams (js/URL. "https://example.test/?fruit=pear")) "fruit")'), '"pear"');
  assert.equal(await js('document.documentElement.scrollWidth <= document.documentElement.clientWidth'), true);
  await selectExample('restarts');
  const sale = await js(byId('source') + '.value');
  const trySale = sale.replace(/\(sale-with-conditions\)\s*$/u, '(sale-with-try)');
  assert.notEqual(trySale, sale, 'The last form selects the recovery approach');
  for (const source of [sale, trySale]) {
    for (const [restart, args, expectedTotal] of [['use-price', '[4]', '32'], ['waive-charge', '[]', '20']]) {
      await setSource(source);
      await click('evaluate');
      await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Missing unit price')`, true);
      assert.match(await content('debug-locals'), /sku = :cable/u);
      await js(`${byId('debug-arguments')}.value = ${JSON.stringify(args)}`);
      await js(`[...document.querySelectorAll('#debug-restarts button')].find(button => button.textContent.toLowerCase().includes(${JSON.stringify(restart)})).click()`);
      await until(`!${byId('debugger')}.open && !${byId('evaluate')}.disabled`, true);
      assert.equal(await lastEntry('.result'), expectedTotal, restart);
    }
    assert.equal(await submit(source.replace('{:bulb 2}', '{:bulb 2 :cable 4}')), '32');
  }
  const quit = await readForms('../quit.clj');
  await setSource(quit.finish);
  await click('evaluate');
  await until('document.querySelector("#history li:last-child .notice") !== null');
  assert.equal(await js(byId('evaluate') + '.disabled'), true);
  assert.match(await lastEntry('.notice'), /restart/iu);
  assert.equal((await lastEntry('pre:not(.input)')).trim(), ':cleanup');
  await click('restart');
  await until('!document.querySelector("#evaluate").disabled');
  assert.equal(await submit(quit.keyword), ':quit');
  // Run the self-contained portable fixtures in the restarted worksheet.
  // Each changes the active namespace. Collections exercises chunked
  // sequences and seque on the browser's green-thread scheduler.
  for (const name of ['stream', 'format', 'collections', 'info', 'bindings', 'structs', 'printers', 'protocols', 'vectors']) {
    const file = 'core-' + name + '.clj';
    const source = await fs.readFile(new URL('tests/' + file, import.meta.url), 'utf8');
    assert.equal(await submit(source), ':' + name + '-passed', file);
  }
  const bindings = await fs.readFile(new URL('tests/repl-bindings.clj', import.meta.url), 'utf8');
  assert.equal(await submit(bindings), ':repl-bindings-passed');
  if (server) for (const runtime of ['wasmtime', 'node']) {
    // Separate origins keep one worksheet's saved session out of the other.
    const http = testPorts.http + (runtime === 'node' ? 1 : 0);
    const root = editor ? await editor.editorDirectory(library, target) : path.resolve(target);
    let terminal, host;
    try {
      host = await startHost(runtime, path.resolve(root, 'miriclj-repl.wasm'), 'dev-server+repl-bridge',
        root, editor ? {http, editor: [editor.editorPort]} : {http});
      const worksheet = `http://127.0.0.1:${http}/index.html?dev=${testPorts.websocket}`;
      // Only the editor setup has a disposable project directory.
      if (editor && runtime === 'node') {
        await checkProjectWorksheet({command: run, evaluate: js}, root, worksheet,
          '(miriclj/js-export "chess.js" "projectAnswer")');
      } else await run('Page.navigate', {url: worksheet});
      await until('document.querySelector("#evaluate")?.disabled === false');
      await until('document.querySelector("[data-miricl-status=live]") && document.title.startsWith("●")');
      terminal = await connectTerminal();
      await waitFor(() => terminal.output.endsWith('user=> '), 'Clojure bridge prompt');
      assert.match(await terminal.send('(def n (atom 0)) (swap! n inc) (mapv', '... '), /1\r?\n/u);
      assert.match(await terminal.send(' inc [8 9])', 'user=> '), /\[9 10\]/u);
      assert.equal(await submit('@n'), '1');
      const issue = await terminal.send('(missing-bridge-var)', 'user=> ');
      assert.match(issue, /error \[resolution\].*missing-bridge-var/iu);
      assert.match(issue, /<stdin>:\d+:2/u);
      await terminal.send('(ns bridge-demo)', 'bridge-demo=> ');
      await until('document.querySelector("#namespace").textContent === "bridge-demo"');
      await submit('(def labels ["ice" "fog"])');
      assert.match(await terminal.send('{:labels labels}', 'bridge-demo=> '), /\{:labels \["ice" "fog"\]\}/u);
      console.log(runtime + ' Clojure bridge passed shared Vars, namespace, multiline forms, printing and recovery.');
      if (editor) {
        async function reload() {
          const before = terminal.output.length;
          await run('Page.reload', {ignoreCache: true});
          await waitFor(() => terminal.output.length > before && terminal.output.endsWith('user=> '),
            'fresh worksheet prompt on the same plain socket', 60000);
          await until('document.querySelector("#evaluate")?.disabled === false');
          assert.equal(await content('history'), '');
          await until('document.querySelector("[data-miricl-status=live]")');
        }
        await editor.exercise({runtime: runtime + ' browser relay', host, plain: terminal, submit, reload});
      }
      terminal.socket.write(quit.status + '\n');
      await host.waitForExit();
    } catch (error) {
      if (host) console.error(runtime, host.output.slice(-1500), host.diagnostics.slice(-1500));
      if (terminal) console.error(terminal.output.slice(-1500));
      throw error;
    } finally {
      terminal?.socket.destroy();
      await host?.close();
      if (editor) await fs.rm(root, {recursive: true, force: true});
    }
  }
  assert.deepEqual(failedAssets, []); assert.deepEqual(exceptions, []);
  console.log('Native worksheet, editable examples, live Vars, debugger recovery, session replay and mobile layout passed.');
} finally {
  fail(new Error('Test finished.'));
  if (chromium.exitCode === null && chromium.signalCode === null) chromium.kill('SIGTERM');
  await stopped;
  if (server) {server.closeAllConnections(); await new Promise(resolve => server.close(resolve));}
  await fs.rm(profile, {recursive: true, force: true, maxRetries: 10, retryDelay: 100});
}
