// The same in-process transport and JSON messages in Node and Chromium.
export async function roundtrip(loadMiricl, image, library, files, pull, encoding, testAnalysis) {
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
  const vm = await loadMiricl(image, {modules: {worksheet}, onThreadError: e => errors.push(e.message)});
  try {
    vm.mountFile('/worksheet-lsp.wasm', library);
    for (const name of ['loaded', 'recorded', 'unreadable', 'other'])
      vm.mountFile('/' + name + '.clj', files[name]);
    vm.mountFile('/provider.clj', files.saved);
    vm.mountFile('/recorded.cljc', files.savedNs);
    await vm.evaluateAsync(files.connect, {source: '/connect.lisp', eof: true});
    await vm.evaluateAsync(files.setup, {source: '/setup.lisp', eof: true});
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
    await testAnalysis(change, files);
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
    // Both clients use only standard sync and diagnostic messages. The
    // caller does not change while its providers open, change and close.
    const provider = 'file:///provider.clj', other = 'file:///other.clj';
    const caller = await open(uri, files.caller);
    const affected = reports => reports.map(x => x.range.start.line).join(',');
    check(affected(caller) === '5,6,7,9,11' && caller[2].code === 'private-call'
      && caller[0].message.includes('sample.provider/fetch'), caller);
    check(!(await open(provider, files.alternate)).length, 'provider');
    const live = await diagnostics(1);
    check(affected(live) === '9,11', live);
    send('textDocument/didChange', {textDocument: {uri: provider, version: 2},
      contentChanges: [{text: files.saved}]});
    await diagnostics(2, provider);
    const restored = await diagnostics(1);
    check(JSON.stringify(restored) === JSON.stringify(caller), restored);
    // An unregistered namespace must not be discovered by guessing a
    // filename. Opening it supplies the missing signature, even in a cycle.
    await open(other, files.other);
    const added = await diagnostics(1);
    check(affected(added) === '5,6,7,9,11,12', added);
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
    await close(provider);
    const disk = await diagnostics(1);
    check(JSON.stringify(disk) === JSON.stringify(caller), disk);
    // Saving can replace a mounted file within a single timestamp tick.
    vm.mountFile('/provider.clj', files.alternate);
    send('textDocument/didSave', {textDocument: {uri}});
    const saved = await diagnostics(1);
    check(affected(saved) === '9,11', saved);
    await close(uri);
    await vm.evaluateAsync(files.check, {source: '/check.lisp', eof: true});
    send('shutdown', {}, 99);
    check((await receive()).id === 99, 'shutdown');
    send('exit', {});
    check(errors.length === 0, errors);
    return encoding + (pull ? ' pull' : ' push') + ' passed';
  } finally { vm.close(); }
}
