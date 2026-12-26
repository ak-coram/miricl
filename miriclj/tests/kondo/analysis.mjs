export async function testAnalysis(change, files, encoding) {
  const missing = await change(9, files.undefinedCalls);
  const sourceLines = files.undefinedCalls.split(/\r?\n/);
  function token({range: {start, end}}) {
    if (start.line !== end.line) return '';
    const line = sourceLines[start.line];
    if (encoding === 'utf-8')
      return new TextDecoder().decode(new TextEncoder().encode(line).slice(start.character, end.character));
    if (encoding === 'utf-32') return [...line].slice(start.character, end.character).join('');
    return line.slice(start.character, end.character);
  }
  for (const [code, severity, names] of [
    ['unresolved-symbol', 1, ['missing-top', 'missing-nested', 'missing-callback', 'in-progress',
      'inside', 'too-late', 'select-keys', 'repeated', 'asdasda', 'sdasdasds', 'missing-number',
      'unknown-head', 'unknown-inner', 'missing-inner-value', 'missing-standalone', 'missing-argument',
      'after', 'only-here', 'later-value', 'missing-vector', 'missing-map', 'missing-set',
      'missing-js-value', 'missing-js-argument', 'missing-anon-argument', 'missing-referred-argument',
      'missing-method-argument', 'missing-receiver', 'missing-dot-argument', 'missing-list-argument',
      'missing-message', 'missing-constructor-argument']],
    ['unresolved-var', 2, ['p/missing', 'absent-ref', 'live/not-installed', 'core/missing',
      'probe.undefined/missing', 'p/missing-value', 'absent-value', 'live/absent-value',
      'core/absent-value', 'probe.undefined/missing-value']],
  ]) {
    for (const name of names) {
      if (!missing.some(x => x.source === 'clj-kondo' && x.code === code && x.severity === severity
        && token(x) === name && x.message.includes(name)))
        throw Error(`Missing ${code} for ${name}: ${JSON.stringify(missing)}`);
    }
  }
  const duplicates = missing.filter(x => token(x) === 'repeated');
  if (duplicates.length !== 1 || !sourceLines[duplicates[0].range.start.line].includes('1'))
    throw Error('Expected the first unsuppressed occurrence ' + JSON.stringify(duplicates));
  if (missing.some(x => x.code === 'invalid-arity' || token(x) === 'x'
    || (['inside', 'only-here'].includes(token(x))
      && x.range.start.character !== sourceLines[x.range.start.line].lastIndexOf(token(x)))
    || (token(x) === 'after' && x.range.start.character !== sourceLines[x.range.start.line].indexOf('after'))))
    throw Error('Wrong binding or excluded core function ' + JSON.stringify(missing));
  const defined = await change(10, files.definedCalls);
  if (defined.length) throw Error('False findings for resolved calls ' + JSON.stringify(defined));
  const diagnostics = await change(11, files.analysis);
  const lines = files.analysis.split(/\r?\n/);
  function expect(code, severity, text) {
    const found = diagnostics.some(({source, code: kind, range: {start, end}, severity: level}) =>
      source === 'clj-kondo' && kind === code && severity === level && start.line === end.line
        && lines[start.line].slice(start.character, end.character) === text);
    if (!found) throw Error(`Missing ${code} for ${text}: ${JSON.stringify(diagnostics)}`);
  }
  expect('unused-namespace', 2, 'clojure.string');
  expect('duplicate-require', 2, 'sample.first');
  expect('duplicate-refer', 2, 'union');
  expect('conflicting-alias', 1, 'conflict');
  expect('unused-referred-var', 2, 'intersection');
  expect('unused-import', 2, 'Date');
  expect('unused-import', 2, 'Timestamp');
  expect('unused-private-var', 2, 'uncalled');
  expect('unused-binding', 2, 'lost');
  expect('unused-binding', 2, 'unused');
  expect('missing-else-branch', 2, '(if-let [x (first seen)] x)');
  expect('single-logical-operand', 2, '(and seen)');
  expect('single-operand-comparison', 2, '(= :x)');
  for (const call of ['(f)', '(dispatch)', '(pick 1 2)', '(select-keys m)', '(probe/also)',
    '(fn [x y] [x y])', '#(vector %2)', 'combine', '(fn [] 0)', '((fn [z] z))',
    '(:lookup)', '([:value] 1 2)', '(#{42})', '({:a 1})'])
    expect('invalid-arity', 1, call);
  expect('not-a-function', 1, 'true');
  expect('syntax', 1, '(x 1)');
  expect('syntax', 1, '[a 1 dangling]');
  expect('conflicting-fn-arity', 1, '[b]');
  expect('shadowed-fn-param', 2, 'p');
  expect('case-duplicate-test', 1, ':b');
  expect('case-quoted-test', 2, "'quoted");
  expect('syntax', 1, '(if :test)');
  expect('missing-body-in-when', 2, '(when :condition)');
  expect('missing-clause-in-try', 2, '(try :missing)');
  expect('redundant-let', 2, '(let [] 42)');
  expect('redundant-do', 2, '(do 42)');
  expect('unused-value', 2, '[:unused]');
  expect('invalid-arity', 1, '(recur a a)');
  expect('unexpected-recur', 1, '(recur (inc a))');
  expect('unexpected-recur', 1, '(recur)');
  const clear = await change(12, files.analysisClear);
  if (clear.length) throw Error('Unexpected diagnostics after fixes ' + JSON.stringify(clear));
}
