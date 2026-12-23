import assert from 'node:assert/strict';
import {fork, execFile} from 'node:child_process';
import {createHash} from 'node:crypto';
import {promisify} from 'node:util';
import fs from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import path from 'node:path';
import {discoverSuite, namespaceInventory, referenceProjection} from './suite-inventory.mjs';
import {asyncRoot, coreAsyncTests} from './core-async.mjs';

const upstream = new URL('../upstream/', import.meta.url);
const portability = 'clojure.core-test.portability';

const siteKey = ({line, column, name}) => `${line}:${column} ${name}`;
const timeoutMs = Number(process.env.MIRICLJ_SUITE_TIMEOUT_MS ?? 60000);

async function startGuest(site, mode, harness) {
  const child = fork(new URL('suite-worker.mjs', import.meta.url), [site, mode], {stdio: ['ignore', 'inherit', 'inherit', 'ipc']});
  try {
    await new Promise((resolve, reject) => {
      const startup = setTimeout(() => reject(new Error('Suite guest startup timed out')), 120000);
      child.once('error', reject);
      child.once('exit', () => {clearTimeout(startup); reject(new Error('Suite guest exited before startup'));});
      child.once('message', message => {
        clearTimeout(startup);
        if (message.ready && Array.isArray(message.portabilityDefinitions)) {
          child.portabilityDefinitions = new Set(message.portabilityDefinitions);
          resolve();
        } else reject(new Error('Unexpected suite startup response'));
      });
      child.send(harness, error => {if (error) reject(error);});
    });
    return child;
  } catch (error) {child.kill('SIGKILL'); throw error;}
}

function observeFile(child, entry, dependencies, definitions, referenceSites) {
  const {file, hostClassAssertions} = entry;
  return new Promise(resolve => {
    const events = [];
    // Large suites can take several minutes while steadily completing assertions.
    // Keep a separate total bound for guests that continuously send events.
    const idle = setTimeout(() => finish(`No suite progress for ${timeoutMs} ms`), timeoutMs);
    const limit = setTimeout(() => finish(`Namespace exceeded ${timeoutMs * 10} ms`), timeoutMs * 10);
    function finish(reason) {
      clearTimeout(idle);
      clearTimeout(limit);
      child.off('message', receive);
      child.off('exit', exited);
      child.off('error', failed);
      if (reason) {events.push(['worker-error', reason]); child.kill('SIGKILL');}
      resolve({events, restart: Boolean(reason)});
    }
    function receive(message) {
      if (message.event) {
        events.push(message.event);
        if (['pass', 'failure', 'assertion-error', 'completed'].includes(message.event[0])) idle.refresh();
      }
      else if (message.done) finish();
      else finish(message.error ?? 'Invalid suite worker event');
    }
    const exited = (code, signal) => finish(`Suite worker exited with ${signal ?? code}`);
    const failed = error => finish(error.message);
    child.on('message', receive).once('exit', exited).once('error', failed);
    child.send({file, dependencies, definitions, hostClassAssertions, referenceSites}, error => {if (error) failed(error);});
  });
}

function portabilityReport(entry, exercised) {
  const definitions = entry.definitions.map(def => exercised.has(def.name)
    ? {...def, status: 'adapted'} : {...def, status: 'deferred', blocker: 'Dialect adapter coverage is missing.'});
  return {file: entry.file, namespace: entry.namespace, definitions,
    status: definitions.every(d => d.status === 'adapted') ? 'verified-adapter' : 'partial-adapter'};
}

export function account(entry, events, referenceSites = []) {
  const problems = [], diagnostics = [], dependencyEvents = [], platformAssertions = [];
  const guards = entry.guards.map(g => ({...g, status: g.active ? 'unobserved' : 'inactive-branch'}));
  const tests = entry.tests.map(t => ({...t, registered: 0, executions: 0, completions: 0,
    assertions: 0, failures: 0, errors: 0, pending: []}));
  const definitions = entry.kind === 'helper' ? entry.definitions.map(d => ({...d, status: 'unobserved'})) : [];
  const selections = [];
  let loaded = false;
  for (const [type, ...args] of events) {
    if (type === 'loaded') {loaded = true; continue;}
    if (type === 'reference-site') {
      const [line, column, file, name] = args;
      const site = referenceSites.find(s => s.line === line && s.column === column && s.feature === ':' + name);
      if (file !== '/' + entry.file || !site || selections.includes(site)) problems.push({type: 'unexpected-reference-site', file, line, column, name});
      else selections.push(site);
      continue;
    }
    if (type === 'dependency') {dependencyEvents.push(args); continue;}
    if (type === 'definition') {
      const [name, status] = args;
      const def = definitions.find(d => d.name === name);
      if (def) def.status = status; else problems.push({type: 'unexpected-definition', name});
      continue;
    }
    if (['load-error', 'worker-error', 'dependency-error', 'fixture-error', 'recovery-error'].includes(type)) {
      if (type === 'load-error') problems.push({type, detail: args[0], ...(args[1] && {category: args[1]})});
      else problems.push({type, detail: args.join(' ')});
      continue;
    }
    const [line, column, name, value, detail, category] = args;
    const loc = {line, column, name};
    if (type === 'host-class') {
      const evidence = entry.hostClassAssertions.find(x => x.line === line && x.column === column);
      if (evidence && evidence.name === name && value === '/' + entry.file &&
          tests.some(t => t.active && t.name === name && t.executions && !t.completions) &&
          !platformAssertions.some(a => a.line === line && a.column === column))
        platformAssertions.push({file: value, ...loc, classes: evidence.classes});
      else problems.push({type: 'unverified-platform-assertion', ...loc});
      continue;
    }
    if (['asserting', 'pass', 'failure', 'assertion-error'].includes(type)) {
      const test = tests.find(t => t.active && t.executions && !t.completions && t.name === name);
      if (!test) {problems.push({type: 'assertion-outside-test', ...loc}); continue;}
      const at = {file: value, line, column};
      if (type === 'asserting') {test.pending.push(at); continue;}
      const started = test.pending.pop();
      if (!started || started.file !== value || started.line !== line || started.column !== column)
        problems.push({type: 'assertion-accounting', ...at, name});
      test.assertions++;
      if (type !== 'pass') {
        if (type === 'failure') test.failures++; else test.errors++;
        diagnostics.push({type, ...at, name, detail, ...(category && {category})});
      }
      continue;
    }
    const search = type === 'guard' ? guards : tests;
    const site = search.find(x => x.active && siteKey(x) === siteKey(loc));
    if (!site) {problems.push({type: 'unexpected-' + type, ...loc}); continue;}
    if (type === 'guard') {
      if (site.status === 'supported' && detail === 'missing')
        problems.push({type: 'guard-changed', ...loc});
      site.resolved = value; site.status = detail;
    } else if (type === 'registered') site.registered++;
    else if (type === 'executed') site.executions++;
    else if (type === 'completed') site.completions++;
    else if (type === 'test-error') problems.push({type, ...loc, detail: value, ...(detail && {category: detail})});
    else problems.push({type: 'unexpected-' + type, ...loc});
  }
  for (const def of definitions) if (def.status !== 'bound')
    problems.push({type: 'helper-definition', name: def.name, line: def.line, status: def.status});
  const skippedParent = site => site.guards.map(i => guards[i]).find(g => g.status === 'missing');
  for (const site of entry.hostClassAssertions) {
    if (tests.some(t => t.name === site.name && t.executions) && !skippedParent(site) &&
        !platformAssertions.some(a => a.line === site.line && a.column === site.column))
      problems.push({type: 'unobserved-platform-assertion', line: site.line, column: site.column});
  }
  for (const site of referenceSites) if (!selections.includes(site))
    problems.push({type: 'unobserved-reference-site', line: site.line, column: site.column, feature: site.feature});
  if (entry.assertionSites) problems.push(...assertionCoverage(entry, events, entry.assertionSites));
  const skips = [];
  for (const guard of guards) {
    if (!guard.active) continue;
    const parent = skippedParent(guard);
    if (parent && guard.status === 'unobserved') {guard.status = 'enclosing-guard'; continue;}
    if (guard.status === 'missing') {
      skips.push(siteKey(guard));
      problems.push({type: 'missing-var', ...guard});
    } else if (guard.status !== 'supported') problems.push({type: 'unobserved-guard', ...guard});
  }
  for (const test of tests) {
    if (!test.active) {test.status = 'inactive-branch'; continue;}
    const blocked = skippedParent(test);
    if (blocked && !test.registered && !test.executions) {
      test.status = 'missing-var'; test.blocker = siteKey(blocked);
      problems.push({type: 'unregistered-guarded-test', name: test.name, line: test.line, detail: test.blocker});
    } else if (test.registered !== 1 || test.executions !== 1 || test.completions !== 1 || test.pending.length) {
      test.status = 'incomplete'; problems.push({type: 'test-accounting', name: test.name, line: test.line,
        registered: test.registered, executions: test.executions, completed: test.completions});
    } else if (!test.assertions) {
      test.status = 'zero-assertions'; problems.push({type: test.status, name: test.name, line: test.line});
    } else test.status = test.failures || test.errors || problems.some(p => p.type === 'test-error' && p.name === test.name) ? 'failed' : 'passed';
  }
  if (!loaded && !problems.some(p => ['load-error', 'worker-error'].includes(p.type))) problems.push({type: 'missing-load-completion'});
  const status = problems.length || diagnostics.length || tests.some(t => t.status === 'failed') ? 'deferred'
    : entry.kind === 'helper' ? 'loaded-helper' : !tests.some(t => t.active) ? 'inactive-platform'
    : platformAssertions.length ? 'passed-with-platform-exclusions' : 'passed';
  return {file: entry.file, namespace: entry.namespace, loaded, status, tests, guards, definitions,
    dependencyEvents, skips, platformAssertions, problems, diagnostics, ...(referenceSites.length && {selections})};
}

function summary(results) {
  const value = {namespaces: results.length, statuses: {}, registered: 0, executed: 0,
    assertions: 0, failures: 0, assertionErrors: 0, testErrors: 0, loadErrors: 0, missingGuards: 0, platformAssertions: 0,
    referenceNamespaces: 0, referenceAssertions: 0, referenceVerified: 0, resolvedBySourceReference: 0, unresolved: 0};
  for (const r of results) {
    value.statuses[r.status] = (value.statuses[r.status] ?? 0) + 1;
    for (const t of r.tests ?? []) {
      value.registered += t.registered; value.executed += t.executions; value.assertions += t.assertions;
      value.failures += t.failures; value.assertionErrors += t.errors;
    }
    value.testErrors += (r.problems ?? []).filter(p => p.type === 'test-error' || p.type === 'fixture-error').length;
    value.loadErrors += (r.problems ?? []).filter(p => p.type === 'load-error').length;
    value.missingGuards += (r.skips ?? []).length;
    value.platformAssertions += (r.platformAssertions ?? []).length;
    if (r.sourceReference) {
      value.referenceNamespaces++;
      value.referenceAssertions += r.sourceReference.tests.reduce((sum, t) => sum + t.assertions, 0);
      if (r.sourceReference.status === 'verified-reference') value.referenceVerified++;
    }
    if (r.status === 'deferred') {
      if (r.sourceReference?.status === 'verified-reference') value.resolvedBySourceReference++;
      else value.unresolved++;
    }
  }
  return value;
}

// Keep the raw primary failure as a failure. A source-selected comparison
// has a separate gate and totals. Check what the ordinary run actually
// reached, even when its first missing catch type prevents registration.
const closeError = {category: 'TYPE', reason: /no close method/iu};
const repeatCountError = {category: 'TYPE', reason: /expected a number/iu};
const ordinaryOutcomes = {
  'clojure/core_test/char.cljc': {returnsNormally: ['19:8']},
  'clojure/core_test/inc.cljc': {returnsNormally: ['32:19']},
  'clojure/core_test/dec.cljc': {returnsNormally: ['30:19']},
  'clojure/core_test/plus.cljc': {returnsNormally: ['94:17', '95:17']},
  'clojure/core_test/minus.cljc': {returnsNormally: ['115:12', '116:12']},
  'clojure/core_test/star.cljc': {returnsNormally: ['106:12', '107:12', '108:12', '109:12']},
  'clojure/core_test/repeat.cljc': {errors: {'40:11': repeatCountError, '42:11': repeatCountError}},
  'clojure/core_test/ex_info.cljc': {missingCatch: ['60:18']},
  'clojure/core_test/add_watch.cljc': {missingCatch: ['25:45', '97:50', '176:30']},
  'clojure/core_test/with_open.cljc': {
    // The nil helper first raises during unguarded resource cleanup in the
    // initializer at line 46. Earlier IS expressions still execute.
    stopBefore: 46,
    errors: {'28:7': closeError, '29:7': closeError, '31:7': closeError, '37:9': closeError},
    failures: ['40:9'],
  },
};

function assertionCoverage(entry, events, expected) {
  const seen = events.filter(([type]) => ['pass', 'failure', 'assertion-error'].includes(type))
    .map(([, line, column, name, file]) => `${file}:${line}:${column} ${name}`).sort();
  const required = expected.map(({line, column, name}) => `/${entry.file}:${line}:${column} ${name}`).sort();
  return JSON.stringify(seen) === JSON.stringify(required) ? [] : [{type: 'assertion-site-coverage', required, seen}];
}

export function primaryReferenceProblems(entry, events, result) {
  const {errors = {}, failures = [], returnsNormally = [], missingCatch, stopBefore} = ordinaryOutcomes[entry.file];
  const remaining = new Set(returnsNormally);
  const catchError = result.problems.find(p => p.type === 'load-error' && p.category === 'COMPILE' &&
    missingCatch?.some(site => p.detail.startsWith(`/${entry.file}:${site}:`)) &&
    /unqualified binding name/iu.test(p.detail));
  const cleanup = stopBefore && result.problems.find(p => p.type === 'test-error' &&
    p.category === closeError.category && closeError.reason.test(p.detail));
  const expected = catchError ? [] : entry.assertionSites.filter(s => !cleanup || s.line < stopBefore);
  const problems = assertionCoverage(entry, events, expected);
  if (!result.loaded && !catchError) problems.push({type: 'unexpected-primary-load'});
  for (const p of result.problems) {
    if (p === catchError || p === cleanup) continue;
    if (catchError && p.type === 'test-accounting' && !p.registered && !p.executions && !p.completed) continue;
    problems.push({type: 'unexpected-primary-execution', observed: p});
  }
  for (const d of result.diagnostics) {
    const site = `${d.line}:${d.column}`;
    // At these sites (p/thrown? ...) must finish normally with false.
    // A passing assertion would mean the operation threw an exception.
    if (d.type === 'failure' && d.detail === 'false' && remaining.delete(site)) continue;
    const error = errors[site];
    if (d.type === 'assertion-error' && error && error.category === d.category && error.reason.test(d.detail)) continue;
    if (d.type === 'failure' && failures.includes(site)) continue;
    problems.push({type: 'unexpected-primary-diagnostic', observed: d});
  }
  for (const site of remaining) problems.push({type: 'missing-expected-failure', site});
  return problems;
}

function dependencyFiles(entry, byName) {
  const files = new Set(), visiting = new Set();
  function visit(current) {
    if (visiting.has(current)) throw new Error('Circular suite dependency in ' + current.file);
    visiting.add(current);
    for (const name of current.requires) {
      const dependency = byName.get(name);
      if (!dependency || name === portability || files.has(dependency.file)) continue;
      visit(dependency);
      files.add(dependency.file);
    }
    visiting.delete(current);
  }
  visit(entry);
  return [...files];
}

export async function runUpstream(site, selected = []) {
  assert.ok(Number.isSafeInteger(timeoutMs) && timeoutMs > 0, 'Invalid suite timeout');
  async function testRevision(cwd, path) {
    const git = args => promisify(execFile)('git', args, {cwd, encoding: 'utf8'});
    const changes = (await git(['status', '--porcelain', '--untracked-files=all', '--', path])).stdout;
    assert.equal(changes.trim(), '', 'The pinned test sources must be unchanged');
    return (await git(['rev-parse', 'HEAD'])).stdout.trim();
  }
  const revision = await testRevision(upstream, 'test');
  const coreAsyncRevision = await testRevision(asyncRoot, 'src/test/clojure');
  const inventory = await discoverSuite(new URL('test/', upstream));
  const asyncSources = Object.fromEntries(await coreAsyncTests());
  for (const [file, text] of Object.entries(asyncSources)) inventory.push(namespaceInventory(text, file));
  const byName = new Map(inventory.map(x => [x.namespace, x]));
  for (const name of selected) assert.ok(byName.has(name), 'Missing suite namespace ' + name);
  const files = selected.length ? inventory.filter(x => selected.includes(x.namespace)) : inventory;
  const references = new Map();
  for (const entry of files.filter(e => Object.hasOwn(ordinaryOutcomes, e.file))) {
    const source = await fs.readFile(new URL('test/' + entry.file, upstream), 'utf8');
    const projection = referenceProjection(source, entry.file);
    references.set(entry.file, {...projection, primary: namespaceInventory(source, entry.file, true)});
  }
  const reportPath = path.resolve(process.env.MIRICLJ_SUITE_REPORT ?? fileURLToPath(new URL(
    '../../build/miriclj/' + (selected.length ? 'suite-focused' : 'suite-report') + '.json', import.meta.url)));
  await fs.mkdir(path.dirname(reportPath), {recursive: true});
  const journal = reportPath + 'l';
  await fs.writeFile(journal, '');
  // Every worker restart in this run must load the same guest definitions,
  // even when a developer is editing the next iteration in the working tree.
  const [suite, fixture] = await Promise.all(['suite.lisp', 'suite-soundness.clj'].map(name =>
    fs.readFile(new URL(name, import.meta.url), 'utf8')));
  const image = await fs.readFile(new URL('miriclj-image.wasm.gz', site));
  const assetVersion = createHash('sha256').update(image).digest('hex').slice(0, 16);
  const report = {revision, coreAsyncRevision, assetVersion, features: [':miriclj', ':default'],
    conditionalSelection: 'Expected selection from source, including sites the guest never reached.',
    inventory, modes: {}};
  const regressions = [];
  console.log(`Upstream ${revision}, ${inventory.length} source files. Results stream to ${journal}`);
  for (const mode of ['hir', 'native']) {
    let child;
    const results = [];
    try {
      for (const entry of files) {
        let result;
        child ??= await startGuest(fileURLToPath(site), mode, {suite, fixture, asyncSources});
        if (entry.namespace === portability) result = portabilityReport(entry, child.portabilityDefinitions);
        else {
          const dependencies = dependencyFiles(entry, byName);
          const definitions = entry.kind === 'helper' ? entry.definitions.map(d => d.name) : [];
          const observed = await observeFile(child, entry, dependencies, definitions);
          if (observed.restart) child = undefined;
          result = account(entry, observed.events);
          const reference = references.get(entry.file);
          if (reference) {
            child ??= await startGuest(fileURLToPath(site), mode, {suite, fixture, asyncSources});
            const comparison = await observeFile(child, reference.inventory, dependencies, definitions, reference.sites);
            if (comparison.restart) child = undefined;
            const compared = account(reference.inventory, comparison.events, reference.sites);
            const checks = primaryReferenceProblems(reference.primary, observed.events, result);
            result.sourceReference = {sites: reference.sites, selections: compared.selections, tests: compared.tests, guards: compared.guards,
              diagnostics: compared.diagnostics, problems: [...compared.problems, ...checks],
              status: compared.status === 'passed' && !checks.length ? 'verified-reference' : 'deferred-reference'};
            if (result.sourceReference.status !== 'verified-reference') regressions.push(mode + ' source reference ' + entry.namespace);
          }
        }
        results.push(result);
        await fs.appendFile(journal, JSON.stringify({mode, ...result}) + '\n');
        console.log(mode, entry.namespace, result.status,
          summary([result]).assertions, 'assertions', result.skips ?? [], result.problems?.[0] ?? '');
        const acceptable = entry.namespace === portability ? ['verified-adapter'] :
          entry.kind === 'helper' ? ['loaded-helper'] : ['passed', 'passed-with-platform-exclusions'];
        if (!acceptable.includes(result.status) && result.sourceReference?.status !== 'verified-reference')
          regressions.push(mode + ' ' + entry.namespace);
        if (result.problems?.some(p => p.type === 'recovery-error')) regressions.push(mode + ' recovery ' + entry.namespace);
      }
    } finally {child?.disconnect();}
    report.modes[mode] = {summary: summary(results), results};
    console.log(mode, JSON.stringify(report.modes[mode].summary));
  }
  await fs.writeFile(reportPath, JSON.stringify(report, null, 2) + '\n');
  console.log('Upstream report', reportPath);
  assert.deepEqual(regressions, [], 'Clojure upstream regressions (see comprehensive report)');
}
