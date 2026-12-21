// Local-only measurements of shipped pages, using their actual example buttons and matching assets.
// node scripts/benchmark-browser-applications.mjs SITE OUTPUT.json [--app NAME] [--samples 3]
// Timings describe first use after a cached reload, including lazy compilation.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import http from 'node:http';
import os from 'node:os';
import path from 'node:path';
import {spawn, execFileSync} from 'node:child_process';
import {StringDecoder} from 'node:string_decoder';
import {createHash} from 'node:crypto';
import {examples as maximaExamples} from '../maxima/examples.mjs';
import {examples as fricasExamples} from '../fricas/examples.mjs';
import {examples as acl2Examples} from '../acl2/examples.mjs';
import {examples as coaltonExamples} from '../coalton/examples.mjs';
import {examples as lispExamples} from '../repl/miricl/examples.mjs';
import {checkOrangutan} from '../tests/helpers/chess-example.mjs';

const [site, output, ...options] = process.argv.slice(2);
if (!site || !output) throw new Error('Expected SITE OUTPUT.json [--app NAME] [--timeout MILLISECONDS].');
const root = path.resolve(site), selected = [], all = ['repl', 'todo', 'game-of-life', 'maxima', 'fricas', 'acl2', 'coalton', 'mcclim'];
for (const example of lispExamples) {
  if (example.file) example.code = await fs.readFile(new URL('../repl/miricl/' + example.file, import.meta.url), 'utf8');
}
let timeout = 300000, samples = 3, sourceCommit, baseline = false;
const selectedExamples = [];
for (let i = 0; i < options.length; i++) {
  if (options[i] === '--timeout') timeout = Number(options[++i]);
  else if (options[i] === '--samples') samples = Number(options[++i]);
  else if (options[i] === '--commit') sourceCommit = options[++i];
  else if (options[i] === '--baseline') baseline = true;
  else if (options[i] === '--example') selectedExamples.push(options[++i]);
  else selected.push(options[i] === '--app' ? options[++i] : options[i]);
}
assert.ok(Number.isFinite(timeout) && timeout > 0, 'Invalid timeout.');
assert.ok(Number.isInteger(samples) && samples > 0, 'Invalid sample count.');
for (const name of selected) assert.ok(all.includes(name), `Unknown application: ${name}`);
const manifests = {repl: lispExamples, maxima: maximaExamples, fricas: fricasExamples, acl2: acl2Examples, coalton: coaltonExamples};
const quote = value => JSON.stringify(value);
const pause = milliseconds => new Promise(resolve => setTimeout(resolve, milliseconds));
const report = {schemaVersion: 1, generatedAt: new Date().toISOString(), node: process.version, samples,
  baseline, ...(selectedExamples.length ? {selectedExamples} : {}),
  scope: 'Sequential fresh Chromium profiles; cold and cached Ready. Each self-contained worker example starts a fresh session before timing dispatch through worker result delivery, including lazy compilation; UI rendering follows delivery. Canvas/DOM operations include two animation frames. Repeatable examples warm twice before the measured replay; stateful examples explicitly omit replay.',
  environment: {node: process.version, platform: process.platform, arch: process.arch,
    osRelease: os.release(), cpuModel: os.cpus()[0]?.model, cpuCount: os.cpus().length, totalMemoryBytes: os.totalmem()},
  commit: sourceCommit ?? execFileSync('git', ['rev-parse', 'HEAD'], {encoding: 'utf8'}).trim(), passed: false, applications: []};
const server = http.createServer(async (request, response) => {
  try {
    let pathname = decodeURIComponent(new URL(request.url, 'http://localhost').pathname);
    if (pathname.endsWith('/')) pathname += 'index.html';
    const file = path.resolve(root, '.' + pathname);
    if (!file.startsWith(root + path.sep)) {response.writeHead(403).end(); return;}
    const bytes = await fs.readFile(file);
    response.writeHead(200, {'Content-Type': /\.m?js$/.test(file) ? 'text/javascript' :
      file.endsWith('.html') ? 'text/html' : file.endsWith('.wasm') ? 'application/wasm' : 'application/octet-stream',
    'Cache-Control': 'public, max-age=3600'});
    response.end(bytes);
  } catch {response.writeHead(404).end();}
});

async function browserSession() {
  const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-application-performance-'));
  const child = spawn(process.env.CHROMIUM ?? 'chromium', [
    '--headless', '--no-sandbox', '--disable-gpu', '--no-first-run', '--no-default-browser-check',
    '--disable-background-networking', '--js-flags=--max-old-space-size=1024',
    `--user-data-dir=${profile}`, '--no-startup-window', '--remote-debugging-pipe',
  ], {stdio: ['ignore', 'ignore', 'pipe', 'pipe', 'pipe']});
  const stopped = new Promise(resolve => {child.once('exit', resolve); child.once('error', resolve);});
  let received = '', diagnostics = '', next = 0, closed = false, lastCommand = '';
  const decoder = new StringDecoder('utf8');
  const pending = new Map();
  function fail(error) {
    for (const entry of pending.values()) {clearTimeout(entry.timer); entry.reject(error);}
    pending.clear();
  }
  child.on('error', fail);
  child.stdio[3].on('error', fail);
  child.stdio[4].on('error', fail);
  child.on('exit', (code,signal) => fail(new Error(`Chromium exited (${code ?? signal}) during ${lastCommand}: ${diagnostics}`)));
  child.stderr.on('data', chunk => {diagnostics = (diagnostics + chunk).slice(-6000);});
  child.stdio[4].on('data', chunk => {
    received += decoder.write(chunk);
    let end;
    while ((end = received.indexOf('\0')) !== -1) {
      const message = JSON.parse(received.slice(0, end)); received = received.slice(end + 1);
      const entry = pending.get(message.id);
      if (!entry) continue;
      pending.delete(message.id); clearTimeout(entry.timer);
      if (message.error) entry.reject(new Error(JSON.stringify(message.error)));
      else entry.resolve(message.result);
    }
  });
  function send(method, params = {}, sessionId) {
    return new Promise((resolve, reject) => {
      const id = ++next;
      const label=method+(method==='Runtime.evaluate' ? ': '+params.expression.slice(0,240) : '');
      lastCommand=label;
      const timer = setTimeout(() => {pending.delete(id); reject(new Error(`Timed out: ${label}. ${diagnostics}`));}, timeout);
      pending.set(id, {resolve, reject, timer});
      child.stdio[3].write(JSON.stringify({id, method, params, sessionId}) + '\0');
    });
  }
  try {
    const version = await send('Browser.getVersion');
    report.browser = report.environment.browser = version.product;
    report.environment.javascript = version.jsVersion;
    const {targetId} = await send('Target.createTarget', {url: 'about:blank'});
    const {sessionId} = await send('Target.attachToTarget', {targetId, flatten: true});
    const command = (method, params) => send(method, params, sessionId);
    const js = async expression => {
      const result = await command('Runtime.evaluate', {expression, awaitPromise: true, returnByValue: true});
      if (result.exceptionDetails) throw new Error(result.exceptionDetails.exception?.description ?? result.exceptionDetails.text);
      return result.result.value;
    };
    const wait = async (expression, label = expression) => {
      const deadline = Date.now() + timeout;
      while (!await js(expression)) {
        const error = await js('globalThis.performanceFailure || globalThis.performanceWorkerError || document.querySelector("#status.error")?.textContent');
        if (error) throw new Error(String(error));
        if (Date.now() >= deadline) throw new Error(`Timed out: ${label}\n${await js('document.body.innerText')}`);
        await pause(25);
      }
    };
    await command('Page.enable');
    await command('Emulation.setDeviceMetricsOverride', {width: 1200, height: 900, deviceScaleFactor: 1, mobile: false});
    await command('Page.addScriptToEvaluateOnNewDocument', {source: `
      try {localStorage.clear();} catch {}
      globalThis.performanceResults = [];
      globalThis.performanceWorkerError = null;
      globalThis.performanceFailures = [];
      addEventListener('error', event => {globalThis.performanceFailure = event.error?.stack || event.message;});
      addEventListener('unhandledrejection', event => {globalThis.performanceFailure = String(event.reason?.stack || event.reason);});
      const originalError = console.error;
      console.error = (...args) => {performanceFailures.push(args.map(String).join(' ')); originalError(...args);};
      const OriginalWorker = Worker;
      globalThis.Worker = class extends OriginalWorker {
        constructor(...args) {super(...args); globalThis.performanceWorker=this; this.addEventListener('message', ({data}) => {
          if(globalThis.performanceWorker!==this) return;
          if (data.type === 'result' || data.type === 'error') performanceResults.push({...data,benchmarkAt:performance.now()});
          if (data.type === 'debugger' && data.event.type === 'stopped') globalThis.lastDebuggerStop = data.event.stop;
          if (data.type === 'error' && !globalThis.expectDiagnostic) performanceWorkerError = [data.message,data.output,data.backtrace].filter(Boolean).join('\\n');
        }); this.addEventListener('error', event => {if(globalThis.performanceWorker===this) performanceWorkerError = event.message;});}
      };
    `});
    return {command, js, wait, async close() {
      if (closed) return;
      closed = true;
      fail(new Error('Benchmark finished.'));
      if (child.exitCode === null && child.signalCode === null) child.kill('SIGTERM');
      await stopped;
      await fs.rm(profile, {recursive: true, force: true, maxRetries: 10, retryDelay: 100});
    }};
  } catch (error) {
    if (child.exitCode === null && child.signalCode === null) child.kill('SIGTERM');
    await stopped;
    await fs.rm(profile, {recursive: true, force: true, maxRetries: 10, retryDelay: 100});
    throw error;
  }
}

async function measureExample(application, example, run, repeatable = false) {
  const result = {id: example.id, title: example.title ?? example.id, passed: false};
  application.examples.push(result);
  const started = performance.now();
  try {
    Object.assign(result, await run());
    result.milliseconds ??= performance.now() - started;
    assert.ok(Number.isFinite(result.milliseconds) && result.milliseconds >= 0, 'Invalid first-use measurement.');
    if (repeatable) {
      await run(); await run();
      const warmStarted = performance.now(), warm = await run();
      result.warmMilliseconds = warm?.milliseconds ?? performance.now() - warmStarted;
      assert.ok(Number.isFinite(result.warmMilliseconds) && result.warmMilliseconds >= 0, 'Invalid warmed measurement.');
    } else result.warmUnsupported ??= 'Creates or changes application state; replay would measure a different workload.';
    result.passed = true;
  }
  catch (error) {result.error = error.stack ?? String(error); console.error(`${application.id}/${example.id}: ${error.message}`);}
  result.milliseconds ??= performance.now() - started;
  console.log(`${application.id}/${example.id}: ${result.passed ? 'PASS' : 'FAIL'} ${Math.round(result.milliseconds)} ms`);
}

async function recoverOrder({js, wait}, inspect) {
  await wait('document.querySelector("#debugger").open || performanceResults.length > performanceResultCount', 'Macroexpansion stop');
  const observation = await js(`(() => {
    const dialog = document.querySelector('#debugger');
    const frame = document.querySelector('#debug-frame');
    const condition = document.querySelector('#debug-condition');
    const source = document.querySelector('#source');
    const stack = document.querySelector('#debug-stack-details');
    if (!dialog.open) return {open:false};
    stack.open = true;
    for (const option of frame.options) {
      frame.value = option.value;
      frame.dispatchEvent(new Event('change'));
      const locals = document.querySelector('#debug-locals').textContent;
      if (locals.includes('QUANTITY') && locals.includes('FORM')) break;
    }
    const diagnostic = lastDebuggerStop.diagnostic, site = diagnostic?.primary;
    condition.querySelector('button')?.click();
    return {open:true, message:condition.textContent, marked:condition.querySelector('mark')?.textContent,
      selected:source.value.slice(source.selectionStart, source.selectionEnd), phase:diagnostic?.phase,
      file:site?.source, locals:document.querySelector('#debug-locals').textContent,
      details:document.querySelector('#debug-stack').textContent};
  })()`);
  assert.equal(observation.open, true, 'Expected a live expander error.');
  assert.equal(observation.phase, 'expand');
  assert.equal(observation.marked, '(order-soda "7")', observation.message);
  assert.equal(observation.selected, observation.marked, 'The stop links to exactly the written form.');
  assert.match(observation.message, /ORDER-SODA.*→.*BOTTLES-IN/u);
  assert.match(observation.message, /\([^()]*BOTTLES-IN "7"\)/u);
  assert.match(observation.details, /BOTTLES-IN/u);
  if (inspect) {
    assert.equal(observation.file, 'examples/diagnostics.lisp');
    assert.match(observation.locals, /QUANTITY\s*=\s*"7"/u);
    assert.match(observation.locals, /FORM\s*=\s*\([^()]*BOTTLES-IN "7"\)/u);
  }
  assert.equal(await js(`(() => {
    const button = [...document.querySelectorAll('#debug-restarts button')].find(item => item.textContent.includes('STORE-VALUE'));
    if (!button || button.disabled) return false;
    document.querySelector('#debug-arguments').value = '(list 7)';
    button.click(); return true;
  })()`), true, 'The paused expander must offer STORE-VALUE.');
  await wait(`performanceResults.length > performanceResultCount || document.querySelector('#debug-command-error:not([hidden])')`,
    'STORE-VALUE result');
  assert.equal(await js('document.querySelector("#debug-command-error").textContent'), '');
  assert.match(await js('performanceResults.at(-1).output'), /(?:^|\n)42\s*$/u);
}

async function checkOrderCorrection({js, wait}, example) {
  const run = (text, prefix = '') => js(`(() => {
    const input = document.querySelector('#source');
    input.value = ${quote(prefix + text)}; input.dispatchEvent(new Event('input'));
    input.setSelectionRange(${prefix.length}, input.value.length);
    globalThis.expectDiagnostic = ${!!prefix};
    globalThis.lastDebuggerStop = undefined;
    globalThis.performanceResultCount = performanceResults.length;
    document.querySelector('#form').requestSubmit();
  })()`);
  await run(example.code.replace('(order-soda "7")', '(order-soda 7)'));
  await wait('lastDebuggerStop || performanceResults.length > performanceResultCount', 'Corrected order');
  assert.equal(await js('!!lastDebuggerStop'), false, 'The corrected call must not enter the debugger.');
  assert.match(await js('performanceResults.at(-1).output'), /(?:^|\n)42\s*$/u);
  // The range and generated call also belong to ordinary default-policy
  // macroexpansion, even if the expander frame has no inspectable locals.
  const prefix = '; 🙂\n\t';
  const ordinary = example.code.replace('(declare (optimize (debug 3)))', '');
  await run(ordinary, prefix);
  await wait('lastDebuggerStop || performanceResults.length > performanceResultCount', 'Default-level expansion error');
  await js('globalThis.expectDiagnostic = false');
  if (await js('!!lastDebuggerStop')) return recoverOrder({js, wait}, false);
  const record = await js('performanceResults.at(-1).diagnostic');
  assert.equal(record?.phase, 'expand', JSON.stringify(record));
  assert.equal([...prefix + ordinary].slice(record.primary.start, record.primary.end).join(''), '(order-soda "7")');
  assert.equal(record.actual, '"7"');
  const rendered = await js(`(() => {
    const report = document.querySelector('#history li:last-child .diagnostic');
    const input = document.querySelector('#source');
    report.querySelector('button').click();
    const selected = input.value.slice(input.selectionStart, input.selectionEnd);
    input.value = input.value.slice(0, input.selectionStart) + '(order-soda 7)' + input.value.slice(input.selectionEnd);
    input.dispatchEvent(new Event('input'));
    return {selected, linked:!!report.querySelector('button'), text:report.textContent,
      marked:report.querySelector('mark').textContent};
  })()`);
  assert.equal(rendered.selected, '(order-soda "7")');
  assert.equal(rendered.marked, rendered.selected);
  assert.equal(rendered.linked, false, 'Editing must disable stale selections.');
  assert.match(rendered.text, /ORDER-SODA.*→.*BOTTLES-IN/u);
  assert.match(rendered.text, /\([^()]*BOTTLES-IN "7"\)/u);
}

async function checkInvoice({js, wait}, example, listing) {
  // The listing and later failure should agree on the written macro call.
  // No instruction names, byte offsets or implementation frame IDs assumed.
  assert.match(listing, /examples\/cost\.lisp:4:7[^\n]*DOUBLE-COUNT/iu);
  assert.match(listing, /(?:^|\n)11\s*$/u);
  const evaluate = async (target, failure, edit = false) => {
    await js(`(() => {
      const input = document.querySelector('#source');
      if (${edit}) {
        input.value = input.value.replace('double-count qty', 'other-symbol qty');
        input.dispatchEvent(new Event('input'));
      }
      const from = input.value.indexOf(${quote(target)});
      if (from < 0) throw new Error('Example no longer contains the requested call.');
      input.setSelectionRange(from, from + ${target.length});
      globalThis.expectDiagnostic = ${failure};
      globalThis.lastDebuggerStop = undefined;
      globalThis.performanceResultCount = performanceResults.length;
      document.querySelector('#form').requestSubmit();
    })()`);
    await wait('lastDebuggerStop || performanceResults.length > performanceResultCount', 'Later invoice call');
    await js('globalThis.expectDiagnostic = false');
    assert.equal(await js('!!lastDebuggerStop'), false, 'DEBUG 2 reports the error without stopping for locals.');
    const result = await js('performanceResults.at(-1)');
    assert.equal(result.type, failure ? 'error' : 'result', result.message);
    return result;
  };
  const target = '(invoice "five")';
  const {diagnostic} = await evaluate(target, true);
  const site = diagnostic?.frames?.find(frame => frame.name?.includes('INVOICE'))?.site;
  assert.equal(site?.source, example.file, JSON.stringify(diagnostic));
  assert.equal(site.line, 4);
  assert.equal(site.column, 7);
  assert.equal(example.code.slice(site.start, site.end), '(double-count qty)');
  const read = () => js(`(() => {
    const row = document.querySelector('#history li:last-child'), input = document.querySelector('#source');
    const head = row.querySelector('.diagnostic'), stack = row.querySelector('.diagnostic-details');
    const link = [...row.querySelectorAll('button.diagnostic-link')].find(item => item.textContent.endsWith('cost.lisp:4:7'));
    link?.click();
    return {linked:!!link, selected:input.value.slice(input.selectionStart, input.selectionEnd),
      message:head?.textContent, marked:head?.querySelector('mark')?.textContent, trace:stack?.textContent};
  })()`);
  const live = await read();
  assert.match(live.trace, /INVOICE[^\n]*cost\.lisp:4:7/iu);
  assert.match(live.message, /DOUBLE-COUNT/iu);
  assert.equal(live.marked, '(double-count qty)', live.message);
  assert.equal(live.linked, true);
  assert.equal(live.selected, live.marked);
  // The definition has not been re-evaluated. Keep reporting its saved
  // coordinates without consulting the edited source at those offsets.
  await evaluate(target, true, true);
  const stale = await read();
  assert.equal(stale.linked, false);
  assert.match(stale.message, /cost\.lisp:4:7.*historical/iu);
  assert.doesNotMatch(stale.message, /other-symbol/iu);
  assert.match((await evaluate('(invoice 5)', false)).output, /(?:^|\n)11\s*$/u);
}

// Run the actual broken source first. A successful correction must also
// invalidate the old links and leave the same session ready for more input.
const exercises = {
  receipt: {kind: 'type-error', marked: '"12"', message: /argument 3/iu,
    edit: ['5 "12"', '5 12'], result: '42'},
  bindings: {kind: 'compiler-input-error', marked: 'width', message: /first binding/iu,
    edit: ['width 5', 'height 5'], result: '40'},
  timetable: {kind: 'macro-error', marked: '(trip-minutes (1 20) (15))', message: /argument 2/iu,
    edit: ['(15)', '(0 15)'], result: '95'},
  seats: {kind: 'type-error', marked: '(aref seats 1 3)', message: /below 3 for axis 1/iu,
    edit: ['seats 1 3', 'seats 1 2'], result: ':B3'},
  stock: {warning: true, kind: 'warning', marked: '(reserve 10 8)', message: /Only 2 left/iu,
    edit: ['10 8', '10 6'], result: '4'},
  'compiler-notes': {edit: ['wieght', 'weight'], result: '(T NIL NIL)'},
};

async function checkExercise({js, wait}, example, exercise, measured) {
  const {kind, marked, message, warning, edit, result} = exercise;
  if (kind) {
    const report = await js(`(() => {
      const event = performanceResults.at(-1), input = document.querySelector('#source');
      const record = ${warning ? 'event.warnings?.[0]' : 'event.diagnostic'};
      const view = document.querySelector('#history li:last-child .${warning ? 'diagnostic-warning' : 'error.diagnostic'}');
      if (view?.closest('details')) view.closest('details').open = true;
      const selections = Array.from(view?.querySelectorAll('button.diagnostic-link') ?? [], link => {
        link.click();
        return input.selectionStart;
      });
      return {kind: record?.kind, source: record?.primary?.source, start: record?.primary?.start,
        message: view?.textContent, marked: view?.querySelector('mark')?.textContent, selections};
    })()`);
    assert.equal(report.kind, kind, measured.output);
    assert.equal(report.source, example.file);
    assert.equal(report.marked, marked, report.message);
    assert.equal(report.selections[0], report.start);
    assert.match(report.message, message);
    if (example.id === 'receipt') {
      assert.equal(report.start, example.code.lastIndexOf(marked));
      assert.match(measured.output, /Parcel 12/u);
    }
    if (example.id === 'bindings') {
      assert.equal(report.start, example.code.indexOf('width 5'));
      assert.ok(report.selections.includes(example.code.indexOf('width 8')));
    }
    if (warning) assert.match(measured.output, /(?:^|\n)2\s*(?:\n|$)/u);
  } else {
    assert.match(measured.output, /unresolved-reference[\s\S]*Did you mean WEIGHT/u);
    assert.match(measured.output, /unused-variable/u);
    assert.ok(measured.output.trimEnd().endsWith(result));
  }
  const corrected = example.code.replace(...edit);
  assert.notEqual(corrected, example.code);
  assert.equal(await js(`(() => {
    const input = document.querySelector('#source');
    input.value = ${quote(corrected)}; input.dispatchEvent(new Event('input'));
    const stale = document.querySelector('#history li:last-child button.diagnostic-link');
    globalThis.performanceResultCount = performanceResults.length;
    globalThis.lastDebuggerStop = undefined;
    document.querySelector('#form').requestSubmit();
    return !!stale;
  })()`), false, 'Editing must disable stale selections.');
  await wait('lastDebuggerStop || performanceResults.length > performanceResultCount', example.id + ' correction');
  assert.equal(await js('!!lastDebuggerStop'), false);
  const correctedEvent = await js('performanceResults.at(-1)');
  assert.equal(correctedEvent.type, 'result');
  assert.ok(correctedEvent.output.trimEnd().endsWith(result), correctedEvent.output);
  assert.ok(!correctedEvent.warnings?.length && !correctedEvent.diagnostic);
  assert.doesNotMatch(correctedEvent.output, /note \[/u);
}

async function workerExamples(application, {js, wait}) {
  const buttons = await js('Array.from(document.querySelectorAll("[data-example]"), b => ({id:b.dataset.example,title:b.textContent.trim()}))');
  if (!baseline) assert.deepEqual(new Set(buttons.map(button => button.id)), new Set(manifests[application.id].map(example => example.id)), 'Every provided example must be covered.');
  if (!baseline && application.id === 'repl')
    assert.ok(await js(`document.querySelector('#examples details:not([open])') !== null`));
  // Reference assets execute only in the browser sandbox. Their own manifest
  // supplies expectations when an example retains its ID but changes source.
  const expectations = baseline && application.id !== 'repl'
    ? await js(`import(new URL('./examples.mjs', location.href).href).then(module => module.examples.map(
        ({id,title,code,expected,checks,pattern,mode}) => ({id,title,code,expected,checks,pattern,mode})))`)
    : manifests[application.id];
  assert.ok(Array.isArray(expectations), 'Expected the application example manifest.');
  for (const button of buttons) {
    if (selectedExamples.length && !selectedExamples.includes(button.id)) continue;
    const example = expectations.find(example => example.id === button.id) ?? button;
    if (application.id !== 'repl' || !baseline)
      assert.equal(typeof example.code, 'string', `Missing manifest source for ${button.id}.`);
    // Every provided worker example is self-contained. A new logical world
    // prevents earlier examples from hiding lazy-load and compilation costs.
    await js('performanceWorkerError=null; document.querySelector("#restart").click()');
    await wait('!document.querySelector("#evaluate").disabled', `Fresh session for ${example.id}`);
    // The standalone REPL embeds its manifest. An older example with different
    // source cannot inherit today's expected result. Its historical debugger
    // protocol still needs automation before a result can be delivered.
    const embeddedSourceMatches = !baseline || application.id !== 'repl' ||
      await js(`document.querySelector('[data-example="${example.id}"]').click(); document.querySelector('#source').value`) === example.code;
    const debuggerExample = application.id === 'repl' && example.id === 'debugger';
    const orderExample = application.id === 'repl' && example.id === 'diagnostics' && embeddedSourceMatches;
    const exercise = application.id === 'repl' && embeddedSourceMatches && exercises[example.id];
    const expectError = !!exercise?.kind && !exercise.warning;
    const timerExample = embeddedSourceMatches && application.id === 'repl' && example.id === 'timeout';
    await measureExample(application, example, async () => {
      const workload = await js(`(() => {performanceWorkerError=null;
        document.querySelector('[popovertarget="shelf"]')?.click();
        const button = document.querySelector('[data-example="${example.id}"]');
        const section = button.closest('details');
        if (section && !section.open) section.querySelector('summary').click();
        if (!button.getClientRects().length) throw new Error('Example is hidden');
        button.click();
        globalThis.expectDiagnostic = ${expectError};
        globalThis.lastDebuggerStop = undefined;
        const input={source:document.querySelector('#source').value,mode:document.querySelector('#mode')?.value ?? 'default'};
        globalThis.performanceExampleStart=performance.now();
        globalThis.performanceResultCount=performanceResults.length;
        document.querySelector('#form').requestSubmit();
        return input;})()`);
      if (!baseline) assert.equal(workload.source, example.code, `${example.id}: source differs from the current manifest.`);
      if (orderExample) await recoverOrder({js, wait}, true);
      if (application.id === 'repl' && example.id === 'inspection') {
        await wait('document.querySelector("#inspector[open]:not([aria-busy])")', 'Live inspector');
        assert.match(await js('document.querySelector("#inspect-rows").textContent'), /departures/u);
        await js('document.querySelector("#inspect-quit").click()');
      }
      if (expectError) {
        await wait('lastDebuggerStop || performanceResults.length > performanceResultCount', example.id + ' diagnostic');
        await js('if (lastDebuggerStop) document.querySelector("#debug-abort").click()');
      }
      if (debuggerExample) {
        await wait('document.querySelector("#debugger").open', 'Debugger pause');
        // Both thread stops may arrive in either order. Resume every visible
        // CONTINUE/USE-DISCOUNT restart through the same controls a user uses.
        await wait(`(() => {
          for(const tab of document.querySelectorAll('#debug-threads button')) {
            tab.click();
            const restart=Array.from(document.querySelectorAll('#debug-restarts button')).find(b=>/USE-DISCOUNT|CONTINUE/.test(b.textContent));
            if(restart && !restart.disabled) {
              document.querySelector('#debug-arguments').value=/USE-DISCOUNT/.test(restart.textContent)?'(list 10)':'';
              restart.click(); return false;
            }
          }
          return performanceResults.length>performanceResultCount && !document.querySelector('#debugger').open;
        })()`, 'Resume both debugger threads');
      }
      await wait('performanceResults.length>performanceResultCount && !document.querySelector("#evaluate").disabled', `${example.id} result`);
      await js('globalThis.expectDiagnostic = false');
      if (timerExample)
        await wait('Array.from(document.querySelectorAll("#history li:last-child pre:not(.input)"),n=>n.textContent).join("\\n").includes("Hello from a Lisp callback!")', 'Timer callback output');
      const measured = await js(`({milliseconds:${timerExample ? 'performance.now()' : 'performanceResults.at(-1).benchmarkAt'}-performanceExampleStart,
        executionMilliseconds:performanceResults.at(-1).milliseconds,
        output:Array.from(document.querySelectorAll('#history li:last-child pre:not(.input)'),n=>n.textContent).join('\\n'),
        error:document.querySelector('#history li:last-child .error')?.textContent})`);
      if (!expectError) assert.ok(!measured.error, measured.error);
      if (exercise) await checkExercise({js, wait}, example, exercise, measured);
      const checkedExample = embeddedSourceMatches ? example : {};
      const expected = checkedExample.expected ?? (application.id === 'repl' && embeddedSourceMatches ? {arithmetic: '1267650600228229401496703205376',
        function: '265252859812191058636308480000000', compilation: '144', debugger: 'Recovered total: 162/5',
        loop: '(1 4 9 16 25)', environment: 'hardwareConcurrency', timeout: 'Hello from a Lisp callback!'}[example.id] : undefined);
      if (expected) assert.ok(measured.output.includes(expected), `${example.id}: missing ${expected}\n${measured.output}`);
      for (const check of checkedExample.checks ?? []) assert.ok(measured.output.includes(check), `${example.id}: missing ${check}\n${measured.output}`);
      if (checkedExample.pattern) assert.match(measured.output, new RegExp(checkedExample.pattern));
      assert.doesNotMatch(measured.output, /System error|Internal Error|ACL2 Error|HARD ACL2 ERROR/i);
      if (application.id === 'repl' && example.id === 'compilation' && embeddedSourceMatches)
        assert.match(measured.output, /(?:^|\n)144\s+25\s*$/u, 'Both recompiled functions should run.');
      if (application.id === 'repl' && example.id === 'chess' && embeddedSourceMatches)
        checkOrangutan(measured.output);
      if (orderExample) await checkOrderCorrection({js, wait}, example);
      if (application.id === 'repl' && example.id === 'cost' && embeddedSourceMatches)
        await checkInvoice({js, wait}, example, measured.output);
      return {milliseconds: measured.milliseconds, executionMilliseconds: measured.executionMilliseconds, output: measured.output,
        expectationSource:!embeddedSourceMatches ? 'Changed embedded reference source: worker and error checks only.'
          : baseline && application.id !== 'repl' ? 'Reference application manifest.' : 'Current application manifest.',
        ...(!embeddedSourceMatches ? {warmUnsupported:'Changed embedded reference source has no repeatability contract.'} : {}),
        timingBoundary:timerExample ? 'Input dispatch through timer callback output, including its intentional one-second delay.'
          : 'Input dispatch to worker result delivery; automatic debugger interaction is included where applicable.',
        workloadSha256: createHash('sha256').update(JSON.stringify(workload)).digest('hex')};
    }, embeddedSourceMatches && (application.id === 'maxima' || application.id === 'fricas'
      || application.id === 'coalton' && example.mode === 'expression'
      || application.id === 'acl2' && ['arithmetic','inspect'].includes(example.id)
      || application.id === 'repl' && ['arithmetic','loop','environment','chess'].includes(example.id)));
  }
}

async function lifeExamples(application, {js}) {
  const patterns = await js('Array.from(document.querySelectorAll("[data-pattern]"),b=>({id:b.dataset.pattern,title:b.textContent}))');
  assert.ok(patterns.length, 'No Life presets discovered.');
  for (const pattern of patterns.filter(pattern=>!selectedExamples.length || selectedExamples.includes(pattern.id))) await measureExample(application, pattern, async () => {
    const measured = await js(`(async () => {
      const started=performance.now();
      document.querySelector('[data-pattern="${pattern.id}"]').click();
      const steps=${pattern.id === 'glider' ? 4 : 10};
      for(let i=0;i<steps;i++) document.querySelector('#step').click();
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      return {milliseconds:performance.now()-started,generation:Number(document.querySelector('#generation').textContent),
        population:Number(document.querySelector('#population').textContent),
        output:miriclInterpreter.evaluate('(life:ascii-grid)',{eof:true}).output};
    })()`);
    assert.equal(measured.generation, pattern.id === 'glider' ? 4 : 10);
    assert.equal(measured.population, pattern.id === 'glider' ? 5 : 11);
    return measured;
  }, true);
}

async function todoExamples(application, {js}) {
  const add = text => `document.querySelector('#new-todo').value=${quote(text)};document.querySelector('#new-todo-form').requestSubmit();`;
  const operations = [
    ['add', `${add('Read a book λ 🙂')}${add('Write some Lisp')}`, `Array.from(document.querySelectorAll('.todo-title'),n=>n.textContent)`, ['Read a book λ 🙂','Write some Lisp']],
    ['toggle', `document.querySelector('.todo .toggle').click()`, `document.querySelectorAll('.todo.completed').length`, 1],
    ['filter-active', `document.querySelector('#filter-active').click()`, `Array.from(document.querySelectorAll('.todo-title'),n=>n.textContent)`, ['Write some Lisp']],
    ['filter-completed', `document.querySelector('#filter-completed').click()`, `Array.from(document.querySelectorAll('.todo-title'),n=>n.textContent)`, ['Read a book λ 🙂']],
    ['edit', `document.querySelector('#filter-all').click();document.querySelector('.todo-title').dispatchEvent(new MouseEvent('dblclick',{bubbles:true}));const editor=document.querySelector('.editing .edit');editor.value='Read more Lisp';editor.dispatchEvent(new KeyboardEvent('keydown',{key:'Enter',bubbles:true}))`, `document.querySelector('.todo-title').textContent`, 'Read more Lisp'],
    ['toggle-all', `document.querySelector('#toggle-all').click()`, `document.querySelectorAll('.todo.completed').length`, 2],
    ['clear-completed', `document.querySelector('#clear-completed').click()`, `document.querySelectorAll('.todo').length`, 0],
    ['delete', `${add('Delete this task')}document.querySelector('.todo .delete').click()`, `document.querySelectorAll('.todo').length`, 0],
  ];
  for (const [id, action, query, expected] of operations) await measureExample(application, {id}, async () => {
    const measured = await js(`(async()=>{const started=performance.now();${action};await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));return {milliseconds:performance.now()-started,value:(${query}),status:document.querySelector('#status').textContent};})()`);
    assert.doesNotMatch(measured.status, /^Error:/);
    assert.deepEqual(measured.value, expected);
    return {milliseconds: measured.milliseconds, output: JSON.stringify(measured.value)};
  });
}

async function mcclimExamples(application, initialBrowser) {
  // Discover the live launcher rather than maintaining a second demo inventory.
  const discover = async js => {await js(`mcclim.evaluate(${quote(`
    (defparameter cl-user::*performance-demo-buttons*
      (labels ((walk (sheet)
        (append (when (typep sheet 'clim:push-button) (list sheet))
          (mapcan #'walk (clim:sheet-children sheet)))))
        (walk (clim:frame-panes mcclim-browser::*demo-frame*))))
    (setf (js:property (js:global "globalThis") "performanceDemoLabels")
      (apply #'js:array (mapcar #'clim:gadget-label cl-user::*performance-demo-buttons*)))
    (values)`)},{eof:true})`); return js('performanceDemoLabels');};
  const labels = await discover(initialBrowser.js);
  assert.ok(labels.length, 'No McCLIM launcher demos discovered.');
  const url = await initialBrowser.js('location.href');
  await initialBrowser.close();
  for (let index = 0; index < labels.length; index++) {
    if (selectedExamples.length && !selectedExamples.includes(labels[index])) continue;
    // Animation and concurrent-drawing demos create background Lisp threads.
    // A fresh browser disposes their threads, timers and retained Wasm heaps.
    // No demo startup overlaps another browser or enters the measured interval.
    let browser, stage='browser startup';
    try {
    browser = await browserSession();
    const {command,js,wait}=browser;
    stage='launcher navigation';
    await command('Page.navigate', {url});
    stage='launcher Ready';
    await wait('document.querySelector("#status")?.textContent==="Ready" && document.querySelector("canvas")', 'Fresh McCLIM launcher');
    stage='launcher discovery';
    const currentLabels = await discover(js);
    const buttonIndex = currentLabels.indexOf(labels[index]);
    assert.ok(buttonIndex >= 0, `Missing launcher button ${labels[index]}`);
    await measureExample(application, {id: labels[index], title: labels[index]}, async () => {
      try {
      stage='callback dispatch';
      await js(`performanceFailures.length=0;globalThis.performanceDemoError=null;
        globalThis.performanceDemoWindows=new Set(document.querySelectorAll('.mcclim-window'));
        mcclim.evaluateAsync(${quote(`
          (defparameter cl-user::*performance-demo-thread*
            (clim-sys:make-process
              (lambda ()
                (handler-case
                    (let ((button (nth ${buttonIndex} cl-user::*performance-demo-buttons*)))
                      (clim:activate-callback button (clim:gadget-client button) (clim:gadget-id button)))
                  (error (condition)
                    (setf (js:property (js:global "globalThis") "performanceDemoError")
                      (princ-to-string condition)))))
              :name "Application performance demo")) (values)`)},{eof:true})`);
      stage='first demo window';
      await wait('performanceDemoError || performanceFailures.length || Array.from(document.querySelectorAll(".mcclim-window")).some(w=>!performanceDemoWindows.has(w)&&w.querySelector("canvas"))', labels[index]);
      assert.equal(await js('performanceDemoError'), null);
      assert.deepEqual(await js('performanceFailures'), []);
      stage='settled paint';
      await js('new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)))');
      stage='output collection';
      return {output: await js('Array.from(document.querySelectorAll(".mcclim-window")).filter(w=>!performanceDemoWindows.has(w)).map(w=>w.querySelector(".mcclim-titlebar")?.textContent).join("; ")')};
      } catch(error) {throw new Error(`McCLIM ${labels[index]} (${stage}): ${error.stack??error}`);}
    });
    } catch(error) {
      application.examples.push({id:labels[index],title:labels[index],passed:false,error:`${stage}: ${error.stack??String(error)}`});
      console.error(`${application.id}/${labels[index]}: ${error.message}`);
    } finally {await browser?.close();}
  }
}

await new Promise((resolve, reject) => {server.once('error', reject); server.listen(0, '127.0.0.1', resolve);});
const median = values => {
  const sorted = values.toSorted((a,b)=>a-b), middle = Math.floor(sorted.length/2);
  return sorted.length%2 ? sorted[middle] : (sorted[middle-1]+sorted[middle])/2;
};
function mergeSample(application, sample) {
  for (const phase of ['cold','warm']) {
    const values = application.startup[phase + 'SamplesMs'] ??= [];
    if (Number.isFinite(sample.startup[phase + 'Ms'])) values.push(sample.startup[phase + 'Ms']);
    if (values.length) application.startup[phase + 'Ms'] = median(values);
  }
  for (const result of sample.examples) {
    let example = application.examples.find(example=>example.id===result.id);
    if (!example) {
      example = {id:result.id,title:result.title,passed:true,firstSamplesMs:[],warmSamplesMs:[]};
      application.examples.push(example);
    }
    if (result.passed) {
      if (example.workloadSha256 && example.workloadSha256!==result.workloadSha256) {
        example.passed=false;
        example.error=`Example ${result.id} changed workloads between samples.`;
        result.passed=false;
        result.error=example.error;
        sample.passed=false;
        continue;
      }
      example.firstSamplesMs.push(result.milliseconds);
      if (Number.isFinite(result.warmMilliseconds)) example.warmSamplesMs.push(result.warmMilliseconds);
      example.output = result.output;
      if (result.timingBoundary) example.timingBoundary=result.timingBoundary;
      if (result.expectationSource) example.expectationSource=result.expectationSource;
      if (result.workloadSha256) example.workloadSha256=result.workloadSha256;
      example.milliseconds = median(example.firstSamplesMs);
      if (example.warmSamplesMs.length) example.warmMilliseconds = median(example.warmSamplesMs);
    } else {example.passed=false; (example.errors ??= []).push(result.error); example.error=result.error;}
    if (result.warmUnsupported) example.warmUnsupported=result.warmUnsupported;
  }
  if (sample.error) {(application.errors ??= []).push(sample.error); application.error=sample.error;}
  application.samples.push(sample);
  application.passed = application.samples.length===samples && application.samples.every(sample=>sample.passed);
}
try {
  for (const id of selected.length ? [...new Set(selected)] : all) {
    const aggregate = {id, timingBoundary:manifests[id] ? 'Input dispatch to worker result delivery; UI rendering follows delivery.'
      : 'Input dispatch through two animation frames after the visible result.', startup:{},examples:[],samples:[],passed:false};
    report.applications.push(aggregate);
    for (let sample = 0; sample < samples; sample++) {
    const application = {id, sample:sample+1,startup:{},examples:[],passed:false};
    let browser;
    try {
      browser = await browserSession();
      const {command, js, wait} = browser;
      const pathname = id === 'repl' ? '/index.html' : id === 'todo' ? '/todo.html' : `/${id}/`;
      const ready = id === 'todo' ? 'document.querySelector("#add-todo")?.disabled===false'
        : id === 'game-of-life' ? 'globalThis.lifeReady===true'
        : id === 'mcclim' ? 'document.querySelector("#status")?.textContent==="Ready" && document.querySelector("canvas")'
        : 'document.querySelector("#evaluate")?.disabled===false';
      for (const cache of ['cold', 'warm']) {
        await command('Page.navigate', {url: 'about:blank'});
        await command('Page.navigate', {url: `http://127.0.0.1:${server.address().port}${pathname}`});
        await wait(ready, `${id} ${cache} Ready`);
        application.startup[cache + 'Ms'] = await js('performance.now()');
        console.log(`${id}: ${cache} Ready ${Math.round(application.startup[cache + 'Ms'])} ms`);
      }
      if (manifests[id]) await workerExamples(application, browser);
      else if (id === 'todo') await todoExamples(application, browser);
      else if (id === 'game-of-life') await lifeExamples(application, browser);
      else await mcclimExamples(application, browser);
      application.passed = application.examples.length > 0 && application.examples.every(example => example.passed);
    } catch (error) {application.error = error.stack ?? String(error); console.error(`${id}: ${error.message}`);}
    finally {await browser?.close();}
    mergeSample(aggregate,application);
    await fs.mkdir(path.dirname(path.resolve(output)), {recursive: true});
    await fs.writeFile(output, JSON.stringify(report, null, 2) + '\n');
    }
  }
  report.passed = report.applications.length > 0 && report.applications.every(application => application.passed);
} finally {
  server.closeAllConnections(); await new Promise(resolve => server.close(resolve));
  await fs.mkdir(path.dirname(path.resolve(output)), {recursive: true});
  await fs.writeFile(output, JSON.stringify(report, null, 2) + '\n');
}
if (!report.passed) process.exitCode = 1;
