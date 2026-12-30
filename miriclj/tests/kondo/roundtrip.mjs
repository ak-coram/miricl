// The same in-process transport and JSON messages in Node and Chromium.
export async function roundtrip(loadMiricl, image, library, files, pull, encoding, testAnalysis, testReferences) {
  function check(condition, detail) {
    if (!condition) throw Error('Unexpected LSP response ' + JSON.stringify(detail));
  }
  let handle, deliver;
  const replies = [], errors = [];
  const worksheet = {
    listen(fn) {handle = fn;},
    send(text) {
      const msg = JSON.parse(text);
      if (deliver) deliver(msg);
      else replies.push(msg);
    },
  };
  let probes = 0;
  const ui = new Proxy({
    render() {}, renderPane() {}, default: {}, 'bad/name': 1, 'bad name': 2,
    get accessor() { ++probes; throw Error('export getter'); },
  }, {
    ownKeys(target) { ++probes; return Reflect.ownKeys(target); },
    getOwnPropertyDescriptor(target, key) { ++probes; return Reflect.getOwnPropertyDescriptor(target, key); },
  });
  const modules = {worksheet, 'app/ui': ui, empty: {}, 'clojure.core': {map() {}}};
  const vm = await loadMiricl(image, {modules, onThreadError: e => errors.push(e.message)});
  const registered = probes;
  try {
    vm.mountFile('/worksheet-lsp.wasm', library);
    for (const name of ['loaded', 'recorded', 'unreadable', 'other'])
      vm.mountFile('/' + name + '.clj', files[name]);
    vm.mountFile('/provider.clj', files.saved);
    vm.mountFile('/recorded.cljc', files.savedNs);
    await vm.evaluateAsync(files.connect, {source: '/connect.lisp', eof: true});
    const uri = 'file:///probe.clj';
    const send = (method, params, id) => handle(JSON.stringify({jsonrpc: '2.0', method, params, id}));
    async function receive() {
      if (replies.length) return replies.shift();
      return new Promise((resolve, reject) => {
        const timer = setTimeout(() => reject(Error('LSP timeout ' + JSON.stringify(errors))), 10000);
        deliver = msg => {deliver = null; clearTimeout(timer); resolve(msg);};
      });
    }
    const textDocument = pull ? {diagnostic: {}} : {publishDiagnostics: {versionSupport: true}};
    send('initialize', {capabilities: {general: {positionEncodings: [encoding]}, textDocument}}, 1);
    const init = await receive();
    check(init.result?.capabilities.positionEncoding === encoding, init);
    if (pull) check(init.result.capabilities.diagnosticProvider.interFileDependencies === true, init);
    send('initialized', {});
    async function diagnostics(version, target = uri) {
      if (pull) send('textDocument/diagnostic', {textDocument: {uri: target}}, 50 + version);
      const msg = await receive();
      check(!msg.error && (pull ? msg.id === 50 + version : msg.method === 'textDocument/publishDiagnostics'
        && msg.params.uri === target && msg.params.version === version), msg);
      return pull ? msg.result.items : msg.params.diagnostics;
    }
    async function change(version, text, range) {
      send('textDocument/didChange', {textDocument: {uri, version}, contentChanges: [{text, range}]});
      return diagnostics(version);
    }
    // Installing a definition in the live REPL changes the result even
    // when the document and its cached regions have not changed.
    send('textDocument/didOpen', {textDocument: {uri, version: 1, languageId: 'clojure', text: files.pending}});
    const pending = await diagnostics(1);
    for (const name of ['by-value', 'installed-value', 'waiting-macro', 'hidden-operand'])
      check(pending.some(x => x.code === 'unresolved-symbol' && x.message.includes(name)), pending);
    await vm.evaluateAsync(files.setup, {source: '/setup.lisp', eof: true});
    if (!pull) send('textDocument/didSave', {textDocument: {uri}});
    const installed = await diagnostics(1);
    check(!installed.length, installed);
    // The source is unavailable. Completion must read the live Var's :arglists.
    const liveItems = await complete('by-value', 'by-', files.pending);
    check(liveItems['by-value']?.detail?.includes('[x & args]'), liveItems);
    await close(uri);
    send('textDocument/didOpen', {textDocument: {uri, version: 1, languageId: 'clojure', text: files.lint}});
    const first = await diagnostics(1);
    const at = first.find(x => x.range.start.line === 5 && x.code === 'duplicate-map-key');
    const column = {'utf-16': 12, 'utf-8': 14, 'utf-32': 11}[encoding];
    check(at?.range.start.character === column && at.range.end.character === column + 2
      && at.severity === 1 && at.source === 'clj-kondo', first);
    for (const code of ['duplicate-set-key', 'cond-else', 'constant-condition', 'invalid-arity'])
      check(first.some(x => x.code === code && x.source === 'clj-kondo'), first);
    check(first.some(x => x.code === 'missing-else-branch' && x.severity === 2)
      && !first.some(x => x.range.start.line === 6), first);
    check(first.some(x => x.code === 'duplicate-map-key' && x.range.start.line === 8
      && x.message.includes(":owner/id'")), first);
    check(first.some(x => x.code === 'duplicate-set-key' && x.range.start.line === 9), first);
    for (const [line, code] of [[10, 'invalid-arity'], [11, 'unused-binding'], [12, 'duplicate-map-key']]) {
      const actual = first.filter(x => x.range.start.line === line);
      check(actual.length === 1 && actual[0].code === code, actual);
    }
    if (pull) check(JSON.stringify(await diagnostics(1)) === JSON.stringify(first), 'repeated pull');
    send('textDocument/documentSymbol', {textDocument: {uri}}, 2);
    const symbols = await receive();
    check(symbols.result?.some(s => s.name === 'a'), symbols);
    const second = await change(2, ':fixed', at.range);
    check(!second.some(x => x.range.start.line === 5) && second.some(x => x.code === 'duplicate-set-key'), second);
    const broken = await change(3, files.incomplete);
    check(broken.some(x => x.source === 'miriclj') && !broken.some(x => x.source === 'clj-kondo'), broken);
    const malformed = await change(4, files.readerError);
    check(!malformed.some(x => x.source === 'clj-kondo'), malformed);
    const body = files.region.repeat(50);
    const large = await change(5, body + files.lint);
    check(large.some(x => x.code === 'duplicate-map-key' && x.range.start.line === 155), large);
    const again = await change(6, files.lint);
    check(JSON.stringify(again) === JSON.stringify(first), again);
    const clear = await change(7, files.clear);
    check(clear.length === 0, clear);
    const oddMap = await change(8, files.oddMap);
    check(oddMap.some(x => x.source === 'miriclj') && !oddMap.some(x => x.source === 'clj-kondo'), oddMap);
    await testAnalysis(change, files, encoding);
    const lines = (first, last) => ({
      start: {line: first, character: 0}, end: {line: last, character: 0},
    });
    const source = files.head + body + files.tail;
    const codes = findings => findings.map(x => x.code).join(' ');
    const original = await change(13, source);
    check(codes(original) === 'invalid-arity invalid-arity duplicate-map-key', original);
    // Move an intact suffix, then change the signature that its call reads.
    const moved = await change(14, '\r\n', lines(4, 4));
    check(moved[2]?.range.start.line === 155 && codes(moved) === codes(original), moved);
    const changed = await change(15, files.identity, lines(1, 2));
    check(codes(changed) === 'invalid-arity duplicate-map-key', changed);
    // Removing the last use changes a warning at the beginning. A late
    // definition can also shadow a core call in an otherwise intact prefix.
    const shadowed = await change(16, files.shadow, lines(154, 155));
    check(codes(shadowed) === 'unused-private-var duplicate-map-key', shadowed);
    const updated = source.split('\r\n');
    updated.splice(4, 0, '');
    updated[1] = files.identity.trimEnd();
    updated[154] = files.shadow.trimEnd();
    const fresh = await change(17, updated.join('\r\n'));
    check(JSON.stringify(fresh) === JSON.stringify(shadowed), fresh);
    const many = await change(18, files.duplicate.repeat(70));
    check(many.length === 70 && many[69].range.start.line === 69, many.length);
    // Queue several versions before the next diagnostic. Interactive
    // queries must see the latest text, and push must skip stale versions.
    function queue(version, text) {
      send('textDocument/didChange', {textDocument: {uri, version}, contentChanges: [{text}]});
    }
    queue(19, files.duplicate);
    queue(20, files.incomplete);
    queue(21, files.head + files.repaired);
    send('textDocument/documentSymbol', {textDocument: {uri}}, 44);
    const current = await receive();
    check(current.id === 44 && current.result?.some(s => s.name === 'helper'), current);
    const latest = await diagnostics(21);
    check(codes(latest) === 'unused-private-var invalid-arity', latest);
    queue(22, files.duplicate);
    send('textDocument/didClose', {textDocument: {uri}});
    if (!pull) check((await receive()).params.diagnostics.length === 0, 'close');
    async function open(uri, text) {
      send('textDocument/didOpen', {textDocument: {uri, version: 1, languageId: 'clojure', text}});
      return diagnostics(1, uri);
    }
    async function close(uri) {
      send('textDocument/didClose', {textDocument: {uri}});
      if (!pull) {
        const msg = await receive();
        check(msg.params?.uri === uri && !msg.params.diagnostics.length, msg);
      }
    }
    // Complete inside an existing token. The edit replaces the entire
    // token, including the qualifier and the untyped suffix.
    async function complete(token, prefix, source = files.completion) {
      const start = source.indexOf(token);
      check(start >= 0 && token.startsWith(prefix), token);
      const lines = source.slice(0, start).split('\r\n'), line = lines.length - 1;
      const column = suffix => {
        const s = lines[line] + suffix;
        return encoding === 'utf-8' ? new TextEncoder().encode(s).length
          : encoding === 'utf-32' ? [...s].length : s.length;
      };
      send('textDocument/completion', {textDocument: {uri}, position: {line, character: column(prefix)}}, 45);
      const msg = await receive(), items = msg.result?.items;
      check(msg.id === 45 && Array.isArray(items), msg);
      for (const {label, textEdit} of items) {
        const range = textEdit?.range;
        check(label.startsWith(prefix) && textEdit?.newText === label
          && range.start.line === line && range.end.line === line
          && range.start.character === column('') && range.end.character === column(token),
          {token, label, textEdit});
      }
      return Object.fromEntries(items.map(item => [item.label, item]));
    }
    // The host captured the keys at registration. No require has run in
    // the guest. Accessors and even descriptor lookups must stay inert.
    const jsFindings = await open(uri, files.modules);
    const expected = ['ui/nestedMissing', 'ui/renDer', 'missingRender', 'blank/absent',
      'ui/missingCallback', 'mock/first', 'ui/missingValue'];
    const unbound = ['renderChoice', 'ViewChoice', 'missing-default-argument'];
    check(jsFindings.length === expected.length + unbound.length, jsFindings);
    for (const name of [...expected, ...unbound]) {
      const code = unbound.includes(name) ? 'unresolved-symbol' : 'unresolved-var';
      const line = files.modules.split('\r\n').findLastIndex(text => text.includes(name));
      check(jsFindings.some(x => x.code === code && x.message.includes(name)
        && x.range.start.line === line), jsFindings);
    }
    // Saving unchanged dependencies queues no new push. A fresh pull
    // must return the same findings from the cached document.
    if (pull) check(JSON.stringify(await diagnostics(1)) === JSON.stringify(jsFindings), 'module dependencies');
    else send('textDocument/didSave', {textDocument: {uri}});
    const moduleItems = (token, prefix) => complete(token, prefix, files.modules);
    check((await moduleItems('app/ui', 'app/'))['app/ui'], 'module path');
    check((await moduleItems('worksheet', 'work')).worksheet, 'quoted require');
    check((await moduleItems('listen', ''))?.send, 'quoted refer');
    check((await moduleItems('render', 'ren')).renderPane, 'module refer');
    const exports = await moduleItems('ui/renDer', 'ui/');
    check(exports['ui/render']?.detail === 'app/ui/render' && exports['ui/accessor']
      && !exports['ui/bad/name'] && !exports['ui/bad name'], exports);
    check((await moduleItems('renderChoice', 'render')).render?.detail === 'app/ui/render', 'referred export');
    check((await moduleItems('ViewChoice', 'View')).View?.detail === 'app/ui/default', 'default import');
    check(!Object.keys(await moduleItems('absent/unchecked', 'absent/')).length, 'absent module');
    check(probes === registered, {probes, registered});
    await close(uri);
    const work = 'file:///work.clj';
    await open(work, files.completionProvider);
    // This buffer has an unfinished final form. No diagnostics walk can
    // supply the locals or namespace facts needed by these requests.
    await open(uri, files.completion);
    check((await complete('sample.work', 'sample.w'))['sample.work'], 'namespace');
    check((await complete(':as', ':a'))[':as'], 'require option');
    const refers = await complete('probe-one', 'probe-');
    check(refers['probe-pair'] && !refers['probe-private'] && !refers['probe-hidden'], refers);
    const selected = await complete('probe-selected', 'probe-');
    check(selected['probe-one']?.documentation?.includes('source definition') && !selected['probe-pair'], selected);
    check((await complete('deferred-edit', 'deferred-'))['deferred-var'], 'unloaded refer');
    const call = await complete('w/probe-call', 'w/probe-');
    check(call['w/probe-one']?.sortText < call['w/probe-pair']?.sortText
      && !call['w/probe-private'] && !call['w/probe-hidden'], call);
    const mapper = await complete('w/probe-map', 'w/probe-');
    const reducer = await complete('w/probe-reduce', 'w/probe-');
    check(mapper['w/probe-one']?.sortText < mapper['w/probe-pair']?.sortText
      && reducer['w/probe-pair']?.sortText < reducer['w/probe-one']?.sortText
      && reducer['w/probe-many']?.sortText < reducer['w/probe-one']?.sortText
      && !mapper['w/probe-form'], {mapper, reducer});
    check((await complete('w/probe-shadow', 'w/probe-'))['w/probe-form'], 'shadowed map');
    const local = await complete('probe-edit', 'probe-');
    check(local['probe-one']?.detail?.includes('[x y]') && !local['probe-one'].documentation
      && !local['probe-not-yet'], local);
    check((await complete('probe-destructured', 'probe-'))['probe-option'], 'destructuring');
    check((await complete('probe-inside', 'probe-'))['probe-then']
      && !(await complete('probe-outside', 'probe-'))['probe-then'], 'if-let scope');
    check((await complete(':keys', ':k'))[':keys'] && (await complete(':when', ':w'))[':while'], 'binding options');
    check(!(await complete('select-edit', 'select-'))['select-keys']
      && (await complete('clojure.core/select-edit', 'clojure.core/select-'))['clojure.core/select-keys'],
      'core exclusion');
    check((await complete('probe-incomplete', 'probe-'))['probe-early'], 'unfinished let');
    await close(uri);
    await close(work);
    // Both clients use only standard sync and diagnostic messages. The
    // caller does not change while its providers open, change and close.
    const provider = 'file:///provider.clj', other = 'file:///other.clj';
    const caller = await open(uri, files.caller);
    const affected = reports => reports.map(x => x.range.start.line).join(',');
    check(affected(caller) === '5,6,7,9,11' && caller[2].code === 'private-call'
      && caller[0].message.includes('sample.provider/fetch'), caller);
    const providerNames = () => complete('p/fetch', 'p/', files.caller);
    const fromSource = await providerNames();
    check(fromSource['p/must-not-run'] && !fromSource['p/hidden']
      && fromSource['p/fetch']?.detail?.includes('2'), fromSource);
    check(!(await open(provider, files.alternate)).length, 'provider');
    const live = await diagnostics(1);
    check(affected(live) === '9,11', live);
    const fromOpen = await providerNames();
    check(fromOpen['p/hidden'] && !fromOpen['p/must-not-run']
      && fromOpen['p/fetch']?.detail?.includes('1'), fromOpen);
    send('textDocument/didChange', {textDocument: {uri: provider, version: 2},
      contentChanges: [{text: files.saved}]});
    await diagnostics(2, provider);
    const restored = await diagnostics(1);
    check(JSON.stringify(restored) === JSON.stringify(caller), restored);
    check(!(await providerNames())['p/hidden'], 'private after editing provider');
    // An unregistered namespace must not be discovered by guessing a
    // filename. Only a complete provider can establish a missing Var.
    await open(other, files.missingInOther);
    const missing = await diagnostics(1);
    check(missing.some(x => x.code === 'unresolved-var' && x.message.includes('other/later')), missing);
    send('textDocument/didChange', {textDocument: {uri: other, version: 2},
      contentChanges: [{text: files.other}]});
    const cyclic = await diagnostics(2, other);
    check(cyclic.some(x => x.code === 'unresolved-var' && x.message.includes('caller/unknown')), cyclic);
    const added = await diagnostics(1);
    check(affected(added) === '5,6,7,9,11,12' && added.some(x => x.range.start.line === 12
      && x.code === 'invalid-arity'), added);
    await close(other);
    const removed = await diagnostics(1);
    check(JSON.stringify(removed) === JSON.stringify(caller), removed);
    // Hide the live namespace while its open source is incomplete.
    send('textDocument/didChange', {textDocument: {uri: provider, version: 3},
      contentChanges: [{text: files.saved + files.incomplete}]});
    const brokenProvider = await diagnostics(3, provider);
    check(brokenProvider.some(x => x.source === 'miriclj'), brokenProvider);
    const partial = await diagnostics(1);
    check(affected(partial) === '9,11', partial);
    check(!(await providerNames())['p/fetch'], 'incomplete provider hid the live definition');
    await close(provider);
    const disk = await diagnostics(1);
    check(JSON.stringify(disk) === JSON.stringify(caller), disk);
    check((await providerNames())['p/must-not-run'], 'source after close');
    // Saving can replace a mounted file within a single timestamp tick.
    vm.mountFile('/provider.clj', files.alternate);
    send('textDocument/didSave', {textDocument: {uri}});
    const saved = await diagnostics(1);
    check(affected(saved) === '9,11', saved);
    check((await providerNames())['p/hidden'], 'source after save');
    await close(uri);
    // The consumer never changes. A previously unavailable provider can
    // establish absence, supply ordinary values and make operands opaque.
    const unavailable = await open(uri, files.values);
    check(!unavailable.length, unavailable);
    await open(other, files.valueProvider);
    const absent = await diagnostics(1);
    for (const name of ['other/later', 'later', 'sample.other/later'])
      check(absent.some(x => x.code === 'unresolved-var' && x.message.endsWith(' ' + name)), absent);
    check(absent.some(x => x.code === 'unresolved-symbol' && x.message.includes('operand')), absent);
    // Both definitions lack a signature. Only the macro flag changes
    // how the same, untouched operand is interpreted.
    send('textDocument/didChange', {textDocument: {uri: other, version: 2},
      contentChanges: [{text: files.valueMacro}]});
    await diagnostics(2, other);
    const opaque = await diagnostics(1);
    check(JSON.stringify(opaque) === JSON.stringify(absent.filter(x => x.code === 'unresolved-var')), opaque);
    // The only new definition is read in value positions.
    send('textDocument/didChange', {textDocument: {uri: other, version: 3},
      contentChanges: [{text: files.valueMacro + files.valueReady}]});
    await diagnostics(3, other);
    const present = await diagnostics(1);
    check(!present.length, present);
    await close(uri);
    await close(other);
    // DECLARE resolves the operator throughout this test. Only a new
    // macro in the live REPL can change the operand diagnostic.
    const declared = await open(uri, files.declared);
    check(declared.some(x => x.code === 'unresolved-symbol' && x.message.includes('operand'))
      && !declared.some(x => x.message.includes('wrap')), declared);
    vm.mountFile('/value-macro.clj', files.valueMacro);
    await vm.evaluateAsync(files.installMacro, {source: '/install-macro.lisp', eof: true});
    if (!pull) send('textDocument/didSave', {textDocument: {uri}});
    const afterMacro = await diagnostics(1);
    check(!afterMacro.length, afterMacro);
    await close(uri);
    async function connectAnother() {
      const primary = handle;
      await vm.evaluateAsync(files.secondClient, {source: '/second-client.lisp', eof: true});
      const other = handle;
      return first => {handle = first ? primary : other;};
    }
    await testReferences({send, receive, open, close, check, files, encoding, pull, connectAnother,
      capabilities: init.result.capabilities});
    await vm.evaluateAsync(files.check, {source: '/check.lisp', eof: true});
    send('shutdown', {}, 99);
    check((await receive()).id === 99, 'shutdown');
    send('exit', {});
    check(errors.length === 0, errors);
    return encoding + (pull ? ' pull' : ' push') + ' passed';
  } finally { vm.close(); }
}
