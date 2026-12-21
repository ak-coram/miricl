import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {diagnosticUI} from '../../repl/repl-diagnostics.mjs';

const read = file => readFile(new URL(file, import.meta.url), 'utf8');
const selected = (text, site, base = 0) => [...text].slice(site.start - base, site.end - base).join('');

export async function checkDiagnostics(session, mode) {
  const namespace = 'diagnostics.' + mode;
  const file = 'source.clj';
  const options = {mode, file};
  const run = (source, extra) => session.evaluate(source, {...options, ...extra});
  async function reject(source, phase, kind, extra) {
    const failure = await run(source, extra).then(() => assert.fail('Expected a failure for ' + source), e => e);
    assert.ok(failure instanceof Error && failure.message, source);
    assert.ok(failure.requestId !== undefined);
    const record = failure.diagnostic;
    assert.equal(record?.language, 'clojure', source + '\n' + failure.message);
    assert.equal(record.severity, 'error');
    assert.equal(record.phase, phase, source + '\n' + diagnosticUI.format(record));
    if (kind) assert.equal(record.kind, kind, source);
    assert.ok(record.message);
    return failure;
  }
  async function located(source, spelling, phase, kind, extra) {
    const {diagnostic} = await reject(source, phase, kind, extra);
    assert.equal(diagnostic.primary?.source, extra?.file ?? file, source);
    assert.equal(selected(source, diagnostic.primary, extra?.start), spelling, source);
    return diagnostic;
  }

  await run('(ns ' + namespace + ')');
  for (const extra of [{start: -1}, {column: 0}, {line: 1.5}, {revision: 'x'.repeat(129)}])
    await assert.rejects(run('(inc 0)', extra), TypeError);
  const example = await read('../../repl/miriclj/examples/diagnostics.clj');
  const misspelled = '; 😀\r\n\t' + example.replaceAll('\n', '\r\n');
  const region = {file: 'examples/diagnostics.clj', start: 17, line: 8, column: 9, revision: 'v4', requestId: 'a'};
  const issue = await reject(misspelled, 'compile-syntax-check', 'resolution', region);
  assert.doesNotMatch(diagnosticUI.format(issue.diagnostic), /SUBMIT-REPL-SOURCE|session\.lisp/u);
  assert.equal(issue.namespace, namespace);
  assert.equal(issue.requestId, region.requestId);
  const {primary, related, help} = issue.diagnostic;
  assert.equal(issue.diagnostic.namespace, namespace);
  assert.equal(primary.revision, region.revision);
  assert.equal(primary.source, region.file);
  assert.equal(selected(misspelled, primary, region.start), 'quntity');
  assert.equal(primary.line, region.line + misspelled.slice(0, misspelled.indexOf('quntity')).split('\n').length - 1);
  assert.equal(primary.column, 6);
  assert.match(help.join(' '), /\blocal quantity\b/u);
  assert.ok(related.some(site => selected(misspelled, site, region.start) === 'quantity'));
  assert.equal((await run(example.replace('quntity', 'quantity'))).value, '42');
  for (const binding of ['[quantity] [7]', '{:keys [quantity]} {:quantity 7}']) {
    const source = '(let [' + binding + '] quntity)';
    const problem = await located(source, 'quntity', 'compile-syntax-check', 'resolution');
    assert.match(problem.help.join(' '), /local quantity/u);
    assert.equal(selected(source, problem.related[0]), 'quantity');
  }
  const repeated = await located("['quntity \"😀\" quntity]", 'quntity', 'compile-syntax-check', 'resolution', region);
  assert.equal(repeated.primary.start, region.start + [..."['quntity \"😀\" "].length);
  assert.equal(repeated.primary.column, region.column + [..."['quntity \"😀\" "].length);
  for (const source of ['(do (let [quantity 1] quantity) quntity)', '(let [x quntity quantity 2] x)']) {
    const problem = await located(source, 'quntity', 'compile-syntax-check', 'resolution');
    assert.ok(!problem.help?.some(note => note.includes('quantity')), 'Do not suggest a hidden local');
  }
  const ambiguous = await located('(let [quantitx 1 quantitj 2] quantity)', 'quantity',
    'compile-syntax-check', 'resolution');
  assert.equal(ambiguous.help, undefined, 'Two one-edit matches should not select an arbitrary binding');
  const mismatch = await located('(let [x 1) x)', ')', 'read-source', 'delimiter');
  assert.equal(selected('(let [x 1) x)', mismatch.related[0]), '[');
  for (const [source, spelling] of [
    ['42\n  (let [x 1]\n x', '('], ['[:x "unfinished', '"'], ['{:a 1 :last}', ':last'],
    ['#unknown/tag 1', '#unknown/tag'], ['#=', '#='], ['::missing/key', '::missing/key'],
  ]) await located(source, spelling, 'read-source');
  const edn = await reject('(clojure.edn/read-string "#unknown/tag {}")', 'read-source');
  assert.equal(edn.diagnostic.primary.source, '<edn>');
  assert.equal(selected('#unknown/tag {}', edn.diagnostic.primary), '#unknown/tag');
  const end = (await reject('(clojure.edn/read-string {} "")', 'read-source', 'incomplete')).diagnostic;
  assert.equal(end.primary.source, '<edn>');
  assert.equal(end.primary.start, 0);
  assert.equal(end.primary.end, 0);
  assert.ok(end.related.some(site => site.source === file));
  await run('(def reads (atom 0))');
  await reject('(clojure.edn/read-string {:readers {\'seen (fn [x] (swap! reads inc) x)}} "[#seen 3 #bad 4]")',
    'read-source');
  assert.equal((await run('@reads')).value, '1');
  for (const [source, spelling] of [
    ['(let [x] 4)', '[x]'], ['(let [[x & &] []] x)', '[x & &]'],
    ['(loop [x 7] (recur))', '(recur)'], ['(loop [x 7] (inc (recur x)))', '(recur x)'],
    ['(fn ([x] x) ([y] y))', '([y] y)'], ['(defprotocol P (operation []))', '[]'],
    ['(deftype T [x x])', 'x'],
  ]) await located(source, spelling, 'compile-syntax-check');
  await run('(def ^:private secret 7)');
  await run('(ns ' + namespace + '.other (:require [' + namespace + ' :as own]))');
  await located('own/secret', 'own/secret', 'compile-syntax-check', 'private-var');
  await located('absent/secret', 'absent/secret', 'compile-syntax-check', 'namespace-alias');
  await run('(ns ' + namespace + ')');

  const defs = await read('diagnostics.clj');
  const definitions = {file: 'definitions.clj', revision: 12};
  await run(defs, definitions);
  const metadata = "((juxt :file :line :column :miriclj/revision :arglists) (meta #'faulty-worker))";
  const line = defs.slice(0, defs.indexOf('(defn faulty-worker')).split('\n').length;
  assert.equal((await run(metadata)).value, '["definitions.clj" ' + line + ' 1 12 ([x] [x y] [x y z & remaining])]');
  assert.equal((await run("(:file (meta #'clojure.set/difference))")).value, '"/core.clj"');
  for (const [name, prefix] of [['Diagnose', '(defprotocol Diagnose'], ['diagnose', '(diagnose [this]'],
    ['Broken', '(deftype Broken'], ['->Broken', '(deftype Broken']]) {
    const query = "((juxt :file :miriclj/start) (meta #'" + name + '))';
    assert.equal((await run(query)).value, '["definitions.clj" ' + defs.indexOf(prefix) + ']', name);
  }
  assert.equal((await run("(:arglists (meta #'diagnose))")).value, '([this])');
  const method = await reject('(diagnose (->Broken))', 'execution', 'ex-info');
  assert.equal(selected(defs, method.diagnostic.primary), '(throw original)');
  assert.equal(method.diagnostic.primary.name, namespace + '/Broken.diagnose');
  const callback = await reject('(old-callback)', 'execution', 'ex-info');
  assert.ok(callback.diagnostic.frames.some(frame => frame.name?.includes('nested') && frame.language === 'clojure'));
  const exposed = session.vm.clojureFunction(namespace + '/faulty-worker');
  await assert.rejects(async () => exposed(17), error => {
    const report = error.diagnostic;
    assert.equal(report?.operation, 'callback', error.message);
    assert.equal(report.language, 'clojure');
    assert.equal(report.primary.name, namespace + '/faulty-worker');
    assert.equal(report.primary.source, definitions.file);
    assert.equal(report.primary.excerpt, undefined);
    assert.match(report.data, /:x 17/u);
    return true;
  });
  for (const [source, arity, problem] of [['(old-worker 4)', '1', 'Single'], ['(old-worker 4 2)', '2', 'Double'],
    ['(old-worker 4 2 3 1)', '3+', 'Many']]) {
    const error = await reject(source, 'execution', 'ex-info');
    assert.equal(error.diagnostic.primary.source, definitions.file);
    assert.equal(error.diagnostic.primary.revision, definitions.revision);
    assert.equal(error.diagnostic.primary.arity, arity);
    assert.ok(selected(defs, error.diagnostic.primary).includes(problem));
  }
  const recursion = await reject('(descend 3)', 'execution', 'ex-info');
  const calls = recursion.diagnostic.frames.filter(frame => frame.name === namespace + '/descend');
  assert.equal(calls.length, 4);
  assert.equal(selected(defs, calls[0].site), '(throw original)');
  for (const caller of calls.slice(1)) assert.equal(selected(defs, caller.site), '(descend (dec n))');
  const stack = recursion.backtrace.split('\n');
  const definitionLine = defs.slice(0, defs.indexOf('(defn descend')).split('\n').length;
  for (const [index, {id}] of calls.entries()) {
    const position = index ? (definitionLine + 3) + ':6' : (definitionLine + 2) + ':5';
    assert.ok(stack[id + 1].endsWith(definitions.file + ':' + position), recursion.backtrace);
  }
  const escaped = await reject('(throw original)', 'execution', 'ex-info', {file: 'sample\nfile.clj'});
  assert.match(escaped.backtrace, /sample\\u000afile\.clj:1:1/iu);
  const forced = await reject('(first pending)', 'execution', 'ex-info');
  assert.equal(forced.diagnostic.primary.source, definitions.file);
  assert.equal(selected(defs, forced.diagnostic.primary), '(throw original)');
  assert.ok(forced.diagnostic.frames.some(frame => frame.site?.source === options.file &&
    selected('(first pending)', frame.site) === '(first pending)'));

  // Distinguish the old installed entry from both its replacement and
  // a direct caller holding that original definition.
  await run('(ns ^:miriclj/direct-linking ' + namespace + ') (defn linked [] [(faulty-worker 1)])');
  await run('(ns ^{:miriclj/direct-linking false} ' + namespace + ') (defn live [] [(faulty-worker 1)])');
  await run('(defn faulty-worker [x] (throw (ex-info "Replacement" {})))', {file: 'new.clj'});
  assert.equal((await run(metadata)).value, '["new.clj" 1 1 nil ([x])]');
  for (const call of ['(linked)', '(old-worker 1)']) {
    const error = await reject(call, 'execution', 'ex-info');
    assert.equal(error.diagnostic.primary.source, definitions.file);
    assert.equal(error.diagnostic.message, 'Single');
  }
  const live = await reject('(live)', 'execution', 'ex-info');
  assert.equal(live.diagnostic.primary.source, 'new.clj');
  assert.equal(live.diagnostic.message, 'Replacement');

  await run('(def watched 0) (add-watch #\'watched :update (fn [_ _ _ x] (when (= x 1) (def watched 2))))',
    {file: 'watcher.clj'});
  await run('(def watched 1)', {file: 'outer.clj'});
  assert.equal((await run("[watched (:file (meta #'watched))]")).value, '[2 "watcher.clj"]');

  const reused = {file: 'reused.clj', revision: 'same'};
  await run('(defn before [] (throw original))', reused);
  const earlier = await reject('(before) ; contents of a later submission', 'execution', 'ex-info', reused);
  assert.equal(earlier.diagnostic.primary.name, namespace + '/before');
  assert.equal(earlier.diagnostic.primary.excerpt, undefined);
  const expanded = await located('(let [arg 3] (failing-outer arg))', '(failing-outer arg)', 'macro-syntax-check', 'ex-info');
  assert.deepEqual(expanded.expansion.slice(-2).map(step => step.operator), ['failing-outer', 'failing-inner']);
  assert.equal(expanded.expansion.at(-1).status, 'failed');
  assert.equal(expanded.causes[0].message, 'Original problem');
  assert.match(expanded.causes[0].data, /:cable/u);
  assert.equal((await run('@observations')).value, '[[:outer failing-outer true] [:inner arg]]');
  await located('(failing-outer)', '(failing-outer)', 'macro-syntax-check', 'macro-arguments');
  const invalid = await located('(missing-branch qty)', '(missing-branch qty)', 'compile-syntax-check');
  assert.equal(invalid.expansion.at(-1).output, '(if qty)');
  assert.equal(invalid.expansion.at(-1).status, 'invalid-result');
  await located('(forward (+ 1 missing-input))', 'missing-input', 'compile-syntax-check', 'resolution');
  const codeValue = await reject("(macroexpand '(failing-outer qty))", 'macro-syntax-check', 'ex-info');
  assert.deepEqual(codeValue.diagnostic.expansion.slice(-2).map(step => step.operator), ['failing-outer', 'failing-inner']);
  const limit = await located('(recursive-expansion)', '(recursive-expansion)', 'macroexpansion', 'macro-limit');
  assert.ok(limit.truncated);
  const deferred = await located('(deferred-problem)', '(deferred-problem)', 'execution', 'ex-info');
  assert.equal(deferred.expansion.at(-1).operator, 'deferred-problem');

  for (const [source, kind] of [
    ['(missing-var)', 'unbound-var'], ['(faulty-worker)', 'arity'], ['(+ 7 :cable)', 'type'],
    ['(/ 1 0)', 'arithmetic'], ['(nth [1] 3)', 'bounds'], ['(diagnose 4)', 'protocol'],
    ['(assert false)', 'assertion'], ['(slurp "/missing-diagnostic-file")', 'io'],
    ['(js/JSON.parse "{")', 'javascript'],
  ]) await located(source, source, 'execution', kind);

  const transient = '(let [items (transient [1])] (persistent! items) (conj! items 2))';
  await located(transient, '(conj! items 2)', 'execution', 'transient-access');
  const partial = await reject('(println "already printed") (throw original)', 'execution', 'ex-info');
  assert.match(partial.output, /already printed/u);
  const rethrow = '(try (throw original) (catch Exception e (throw e)))';
  const rethrown = await located(rethrow, '(throw e)', 'execution', 'ex-info');
  assert.ok(rethrown.related?.some(site => selected(rethrow, site) === '(throw original)'));
  const wrapped = '(try (throw original) (catch Exception e (throw (ex-info "Wrapper" {} e))))';
  const wrapper = await located(wrapped, '(throw (ex-info "Wrapper" {} e))', 'execution', 'ex-info');
  assert.equal(selected(wrapped, wrapper.causes[0].frames[0].site), '(throw original)');
  const repeat = await reject('(try (throw original) (catch Exception e nil)) (throw original)', 'execution');
  assert.ok(!repeat.diagnostic.related?.some(site => site.role === 'original-throw'));
  const delay = '(force (delay (throw original)))';
  const delayed = await reject(delay, 'execution', 'ex-info');
  assert.ok(delayed.diagnostic.related?.some(site => selected(delay, site) === '(throw original)'));
  const future = '(deref (future (throw original)))';
  const asynchronous = await reject(future, 'execution', 'execution');
  assert.equal(selected(future, asynchronous.diagnostic.causes[0].frames[0].site), '(throw original)');
  const caught = await run('(try (throw original) (catch Exception e (identical? e original)))');
  assert.equal(caught.value, 'true');
  assert.equal(caught.diagnostic, undefined);
  const count = (await run('(count @observations)')).value;
  await reject('(throw (ex-info "lazy data" {:rows (lazy-seq (swap! observations conj :forced))}))',
    'execution', 'ex-info');
  assert.equal((await run('(count @observations)')).value, count, 'Explaining an exception forced lazy data');
  await reject('(lazy-seq (throw original))', 'print-eval-result', 'ex-info');

  const saved = '(defn ^:miriclj/debug earlier [] (throw original))';
  await run(saved, {file: 'retained.clj'});
  // Fill the bounded one-shot table. A callback compiled before the
  // redefinition still has its original site and invokes the live worker.
  await run('(fn [value] (inc value))\n'.repeat(600), {mode: 'hir', file: 'later.clj'});
  const old = await reject('(old-callback)', 'execution', 'ex-info');
  assert.ok(old.diagnostic.frames.some(frame => frame.name?.includes(namespace + '/nested') &&
    frame.site?.source === definitions.file && frame.site.revision === definitions.revision &&
    selected(defs, frame.site) === '(faulty-worker arg)'));
  assert.equal(old.diagnostic.primary.source, 'new.clj');
  assert.equal(old.diagnostic.primary.excerpt, undefined);
  assert.ok(old.diagnostic.frames.some(frame => frame.site?.source === options.file &&
    selected('(old-callback)', frame.site) === '(old-callback)'));
  const savedWorker = await reject('(old-worker 4)', 'execution', 'ex-info');
  assert.equal(savedWorker.diagnostic.primary.source, definitions.file);
  assert.equal(savedWorker.diagnostic.primary.revision, definitions.revision);
  const retained = await reject('(earlier)', 'execution', 'ex-info');
  assert.equal(retained.diagnostic.primary.source, 'retained.clj');
  assert.equal(retained.diagnostic.primary.excerpt, '(throw original)');
  // Only nested closures can retain excerpts. The one-shot expression
  // constructing each closure gets its text from the active input instead.
  const many = '^:miriclj/debug (do\n' + (' (fn [] (count "' + 'x'.repeat(156) + '"))\n').repeat(160) +
    ' (throw original))';
  const limited = await located(many, '(throw original)', 'execution', 'ex-info', {mode: 'hir'});
  assert.ok(limited.truncated, 'Each top-level child shares the request excerpt budget');

  const invoice = await read('../../repl/miriclj/examples/invoice.clj');
  for (const source of [invoice, invoice.replaceAll('^:miriclj/debug ', '')]) {
    const file = 'examples/invoice.clj';
    const error = await reject(source, 'execution', 'ex-info', {file});
    const {diagnostic} = error;
    assert.equal(diagnostic.primary.source, file);
    assert.match(selected(source, diagnostic.primary), /^\(throw \(ex-info "Missing unit price"/u);
    const calls = diagnostic.frames.filter(frame => frame.language === 'clojure');
    assert.ok(calls.some(frame => frame.name === namespace + '/price-line'));
    const caller = calls.find(frame => frame.name === namespace + '/subtotal');
    assert.ok(caller, diagnosticUI.format(diagnostic, 'all'));
    assert.equal(selected(source, caller.site), '(price-line sku quantity prices)');
    const later = await reject('(invoice {:id 1 :lines [[:cable 3]]} {})', 'execution', 'ex-info');
    assert.equal(later.diagnostic.primary.source, file);
    if (source.includes('^:miriclj/debug'))
      assert.match(later.diagnostic.primary.excerpt, /^\(throw \(ex-info "Missing unit price"/u);
    else assert.equal(later.diagnostic.primary.excerpt, undefined);
    assert.ok(later.diagnostic.frames.some(frame => frame.role === 'toplevel' && frame.site.source === options.file));
    const details = diagnosticUI.format(diagnostic, true);
    const raw = diagnosticUI.format(diagnostic, 'all');
    assert.match(details, /price-line/u);
    assert.ok(diagnostic.frames.some(frame => frame.role === 'helper'));
    for (const {id, name, role} of diagnostic.frames) {
      if (!Number.isInteger(id)) continue;
      const line = '\n  ' + String(id).padStart(2) + ': ' + name;
      assert.ok(raw.includes(line), line);
      assert.equal(details.includes(line), role !== 'helper', line);
    }
  }
  await run('41 ; ordinary-history-marker');
  await reject('(throw original) ; failed-history-marker', 'execution', 'ex-info');
  const history = await session.vm.evaluateAsync('(list + ++ +++)');
  assert.doesNotMatch(history.output, /-history-marker/u);
  assert.equal((await run('(inc 41)')).value, '42');
  await run('(ns user)');
  console.log(mode + ' Clojure source diagnostics, macro effects, traces, printing and recovery passed.');
}
