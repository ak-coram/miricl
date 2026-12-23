// Inventory source forms independently of the guest. Keep the unselected branches
// so a reader failure, skipped guard or partial load cannot erase an expected test.
import fs from 'node:fs/promises';

const delimiters = /[\s,()[\]{}";@`^~\\]/u;
const closers = {'(': ')', '[': ']', '{': '}'};

function sourceForms(source, file) {
  let index = 0, line = 1, column = 1;
  const peek = () => source[index];
  function take() {
    const c = source[index++];
    if (c === '\n') {line++; column = 1;}
    else if (!/[\uDC00-\uDFFF]/u.test(c)) column++;
    return c;
  }
  function issue(reason) {throw new Error(`${file}:${line}:${column}: ${reason}`);}
  function space() {
    while (index < source.length) {
      if (/[\s,]/u.test(peek())) take();
      else if (peek() === ';' || source.startsWith('#!', index)) {
        while (index < source.length && take() !== '\n') {}
      } else break;
    }
  }
  function children(end) {
    const items = [];
    while (true) {
      space();
      if (index === source.length) {
        if (end) issue(`Expected ${end}`);
        break;
      }
      if (peek() === end) {take(); break;}
      const item = node();
      if (item) items.push(item);
    }
    return items;
  }
  function operand() {
    for (;;) {
      space();
      if (index >= source.length) issue('Missing reader operand');
      const value = node();
      if (value) return value;
    }
  }
  function node() {
    const start = index;
    const result = readNode();
    if (result) Object.assign(result, {start, end: index});
    return result;
  }
  function readNode() {
    const loc = {line, column};
    const c = take();
    if (closers[c]) return {...loc, kind: c, items: children(closers[c])};
    if (')]}'.includes(c)) issue(`Unexpected ${c}`);
    if (c === '"' || (c === '#' && peek() === '"')) {
      if (c === '#') take();
      while (index < source.length) {
        const part = take();
        if (part === '"') return {...loc, kind: 'literal'};
        if (part === '\\' && index < source.length) take();
      }
      issue('Unclosed string or regex');
    }
    if (c === '\\') {
      if (index === source.length) issue('Missing character');
      if (!delimiters.test(take())) while (peek() && !delimiters.test(peek())) take();
      return {...loc, kind: 'literal'};
    }
    if (c === '^') {operand(); return operand();}
    if (c === '#' && peek() === '_') {take(); operand(); return null;}
    if (c === '#' && peek() === '?') {
      take();
      const splice = peek() === '@';
      if (splice) take();
      const pairs = operand();
      if (pairs.kind !== '(' || pairs.items.length % 2) issue('Malformed conditional');
      const branches = [];
      for (let i = 0; i < pairs.items.length; i += 2) {
        const [feature, body] = pairs.items.slice(i, i + 2);
        branches.push({feature: feature.value ?? null, line: feature.line, column: feature.column, body});
      }
      const selected = branches.findIndex(x => [':miriclj', ':default'].includes(x.feature));
      return {...loc, kind: 'conditional', splice, branches, selected};
    }
    if (c === '#' && (peek() === '{' || peek() === '(')) {
      const open = take();
      return {...loc, kind: '#' + open, items: children(closers[open])};
    }
    if ("'`~@".includes(c) || (c === '#' && peek() === "'")) {
      if ((c === '~' && peek() === '@') || c === '#') take();
      return {...loc, kind: 'prefix', value: c, items: [operand()]};
    }
    let value = c;
    while (peek() && !delimiters.test(peek())) value += take();
    if (c === '#' && !value.startsWith('##')) return {...loc, kind: 'tag', value, items: [operand()]};
    return {...loc, kind: 'atom', value};
  }
  return children();
}

function selectedItems(items) {
  return items.flatMap(node => {
    if (node.kind !== 'conditional') return [node];
    if (node.selected < 0) return [];
    const body = node.branches[node.selected].body;
    return selectedItems(node.splice ? body.items : [body]);
  });
}

export function namespaceInventory(source, file, auditAssertions = false) {
  return inventoryForms(sourceForms(source, file), file, auditAssertions);
}

function inventoryForms(roots, file, auditAssertions) {
  const namespace = selectedItems(roots).find(n => n.kind === '(' && n.items[0]?.value === 'ns');
  if (!namespace) throw new Error(`${file} has no namespace`);
  const name = namespace.items[1].value;
  const names = new Map(), requires = [];
  for (const clause of selectedItems(namespace.items.slice(2))) {
    if (clause.items?.[0]?.value !== ':require') continue;
    for (const spec of selectedItems(clause.items.slice(1))) {
      if (spec.kind !== '[') continue;
      const [owner, ...options] = selectedItems(spec.items);
      requires.push(owner.value);
      for (let i = 0; i < options.length; i += 2) {
        if (options[i].value === ':as') names.set(options[i + 1].value, owner.value);
        if (options[i].value === ':refer' && options[i + 1].value === ':all' && owner.value === 'clojure.test')
          for (const op of ['deftest', 'is', 'are']) names.set(op, owner.value + '/' + op);
        else if (options[i].value === ':refer')
          for (const ref of options[i + 1].items ?? []) names.set(ref.value, owner.value + '/' + ref.value);
      }
    }
  }
  function qualified(op) {
    const slash = op?.indexOf('/') ?? -1;
    return slash < 0 ? (names.get(op) ?? op) : (names.get(op.slice(0, slash)) ?? op.slice(0, slash)) + op.slice(slash);
  }
  const tests = [], guards = [], conditionals = [], definitions = [], hostClassAssertions = [];
  const assertionSites = [];
  function walk(node, branches, enclosingGuards, active, code, testName) {
    const {line, column} = node;
    if (node.kind === 'conditional') {
      const site = conditionals.length;
      conditionals.push({line, column, splice: node.splice, active, ancestry: branches,
        selected: node.selected < 0 ? null : node.branches[node.selected].feature,
        branches: node.branches.map(({body, ...feature}) => feature)});
      for (const [i, branch] of node.branches.entries())
        walk(branch.body, [...branches, {site, feature: branch.feature}], enclosingGuards, active && i === node.selected, code, testName);
      return;
    }
    const items = node.items ?? [];
    const op = node.kind === '(' ? items[0]?.value : undefined;
    const at = {line, column, active, branches, guards: enclosingGuards};
    // A few dialects expose boxed JVM/CLR numeric classes. A reader conditional
    // with no miriclj branch removes the class operand from an instance? probe.
    // Keep an explicit source witness so an ordinary arity error still fails.
    if (active && code && qualified(op) === 'clojure.test/is') {
      const call = items[1], operands = call?.items, type = operands?.[1];
      if (call?.kind === '(' && operands.length === 3 && operands[0].value === 'instance?' &&
          type?.kind === 'conditional' && !type.splice && type.selected < 0 && type.branches.length &&
          type.branches.every(({feature, body}) => body.kind === 'atom' &&
            ((feature === ':cljr' && body.value === 'System.Int16') ||
             (feature === ':clj' && body.value === 'java.lang.Short'))))
        hostClassAssertions.push({line, column, name: testName, guards: enclosingGuards,
          classes: type.branches.map(({feature, body}) => [feature, body.value])});
    }
    if (code && qualified(op) === 'clojure.core-test.portability/when-var-exists') {
      const name = items[1].value;
      const site = guards.length;
      guards.push({...at, name});
      enclosingGuards = [...enclosingGuards, site];
    } else if (code && qualified(op) === 'clojure.test/deftest') {
      testName = items[1].value;
      tests.push({...at, name: testName});
    } else if (code && active && ['def', 'defn', 'defmacro', 'defmethod'].includes(op)) {
      definitions.push({line, column, kind: op, name: items[1].value});
    }
    // The audited reference files consist of straight-line assertions. ARE
    // attaches the source location of each row's first input to the generated IS.
    if (auditAssertions && active && code && testName) {
      if (qualified(op) === 'clojure.test/is') assertionSites.push({name: testName, line, column});
      if (qualified(op) === 'clojure.test/are') {
        const [, bindings, , ...rows] = selectedItems(items);
        const arity = bindings.items.length;
        if (!arity || rows.length % arity) throw new Error(`${file}:${line} malformed are`);
        for (let i = 0; i < rows.length; i += arity)
          assertionSites.push({name: testName, line: rows[i].line, column: rows[i].column});
      }
    }
    // Namespace clauses contain data, including :refer (deftest is are).
    const executable = code && node !== namespace && !['quote', 'comment', 'clojure.core/comment'].includes(op) &&
      node.kind !== 'tag' && !(node.kind === 'prefix' && ["'", '`', '#'].includes(node.value));
    for (const child of items) walk(child, branches, enclosingGuards, active, executable, testName);
  }
  for (const root of roots) walk(root, [], [], true, true);
  return {file, namespace: name, kind: tests.length ? 'tests' : 'helper', requires, tests, guards,
    conditionals, definitions, hostClassAssertions, ...(auditAssertions && {assertionSites})};
}

// Each entry names one conditional in the pinned file and the exact operand
// already supplied by its author. The ordinary reader and primary run always
// use :miriclj / :default. Only a separate comparison reads this source view.
const referenceCases = {
  'clojure/core_test/char.cljc': [
    [19, 12, ':default', ':jank', '(= (first "𐅧") (char 65895))', 'Characters include supplementary Unicode scalars.'],
  ],
  'clojure/core_test/inc.cljc': [
    [28, 7, ':default', ':phel', '(is (not (= (inc max-int) (+ 2 max-int))))', 'Promote the maximum integer on increment.'],
  ],
  'clojure/core_test/dec.cljc': [
    [27, 7, ':default', ':phel', '(is (= (dec min-int) (dec min-int)))', 'Promote the minimum integer on decrement.'],
  ],
  'clojure/core_test/plus.cljc': [
    [92, 12, ':default', ':lpy', '[]', 'Unbounded integer addition omits the two expected overflow exceptions.'],
  ],
  'clojure/core_test/minus.cljc': [
    [82, 7, ':default', ':lpy',
      '[(is (p/thrown? (- nil 1))) (is (p/thrown? (- 1 nil))) (is (p/thrown? (- nil 1N))) (is (p/thrown? (- 1N nil))) ' +
      '(is (p/thrown? (- nil 1.0))) (is (p/thrown? (- 1.0 nil))) (is (p/thrown? (- nil 1.0M))) (is (p/thrown? (- 1.0M nil))) ' +
      '(is (- r/min-int 1)) (is (- r/max-int -1))]', 'Reject nonnumbers and allow unbounded integer subtraction.'],
  ],
  'clojure/core_test/star.cljc': [
    [81, 7, ':default', ':lpy',
      '[(is (big-int? (* 0 1N))) (is (big-int? (* 0N 1))) (is (big-int? (* 0N 1N))) (is (big-int? (* 1N 1))) ' +
      '(is (big-int? (* 1 1N))) (is (big-int? (* 1N 1N))) (is (big-int? (* 1 5N))) (is (big-int? (* 1N 5))) ' +
      '(is (big-int? (* 1N 5N)))]', 'Retain the BigInt product assertions and omit the four expected overflow exceptions.'],
  ],
  'clojure/core_test/repeat.cljc': [
    [40, 15, ':default', ':clj', '(p/thrown? (repeat true :a))', 'Boolean repetition counts are rejected.'],
    [42, 15, ':default', ':clj', '(p/thrown? (repeat false :a))', 'Boolean repetition counts are rejected.'],
  ],
  'clojure/core_test/add_watch.cljc': [
    [20, 50, null, ':clj', 'clojure.lang.ExceptionInfo', 'Catch type for the atom watch.'],
    [93, 55, null, ':clj', 'clojure.lang.ExceptionInfo', 'Catch type for the Var watch.'],
    [173, 35, null, ':clj', 'clojure.lang.ExceptionInfo', 'Catch type for the Ref watch.'],
  ],
  'clojure/core_test/ex_info.cljc': [
    [56, 23, null, ':clj', 'Exception', 'Catch type for the thrown ExceptionInfo.'],
  ],
  'clojure/core_test/with_open.cljc': [
    [21, 5, null, ':clj', '(reify java.io.Closeable (close [_] (swap! log conj id)))', 'The resource helper has only CLR and JVM implementations.'],
  ],
};

export function referenceProjection(source, file) {
  const cases = referenceCases[file];
  if (!cases) return null;
  const sites = [];
  const roots = sourceForms(source, file);
  function visit(node) {
    if (node.kind === 'conditional') {
      const rule = cases.find(([line, column]) => node.line === line && node.column === column);
      if (rule) {
        const [line, column, selected, feature, expected, reason] = rule;
        const ordinary = node.branches[node.selected];
        const branch = node.branches.find(b => b.feature === feature);
        const raw = branch && source.slice(branch.body.start, branch.body.end);
        if ((ordinary?.feature ?? null) !== selected || raw?.replace(/\s+/gu, ' ') !== expected)
          throw new Error(`${file}:${line}:${column} changed reference branch`);
        sites.push({line, column, selected, ordinary: ordinary ? source.slice(ordinary.body.start, ordinary.body.end) : null,
          feature: branch.feature, expression: raw, reason});
        node.selected = node.branches.indexOf(branch);
      }
      if (node.selected >= 0) visit(node.branches[node.selected].body);
    } else for (const child of node.items ?? []) visit(child);
  }
  for (const root of roots) visit(root);
  if (sites.length !== cases.length) throw new Error(`${file} missing active reference site`);
  return {sites, inventory: inventoryForms(roots, file, true)};
}

export async function discoverSuite(directory) {
  async function files(base, relative = '') {
    const found = [];
    for (const entry of await fs.readdir(base, {withFileTypes: true})) {
      const file = relative + entry.name;
      if (entry.isDirectory()) found.push(...await files(new URL(entry.name + '/', base), file + '/'));
      else if (file.endsWith('.cljc')) found.push(file);
    }
    return found;
  }
  const result = [];
  for (const file of (await files(directory)).sort()) {
    // ABS exercises promotion in its ordinary branch too, including the
    // signed minimum row. Require its full straight-line assertion inventory.
    const auditAssertions = file === 'clojure/core_test/abs.cljc';
    result.push(namespaceInventory(await fs.readFile(new URL(file, directory), 'utf8'), file, auditAssertions));
  }
  if (!result.length || new Set(result.map(x => x.namespace)).size !== result.length)
    throw new Error('Empty test discovery or duplicate suite namespace');
  return result;
}
