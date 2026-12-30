// Run in the real Node and browser sessions with their negotiated encoding.
export async function testReferences({send, receive, open, close, check, files, encoding,
                                      pull, capabilities, connectAnother}) {
  check(capabilities.referencesProvider && capabilities.documentHighlightProvider
    && capabilities.workspaceSymbolProvider, capabilities);
  const provider = 'file:///navigation/provider.clj', caller = 'file:///navigation/caller.cljc';
  const sites = {}, labels = [];
  function positions(uri, text) {
    for (const [line, source] of text.split('\r\n').entries()) {
      const [code, comments] = source.split(';');
      const roles = comments?.trim().split(/\s+/u) ?? [];
      function point(index) {
        const before = code.slice(0, index);
        const character = encoding === 'utf-8' ? new TextEncoder().encode(before).length
          : encoding === 'utf-32' ? [...before].length : index;
        return {line, character};
      }
      for (const match of code.matchAll(/\b(transform|hidden|late|value|a|promised|flag)\b/gu)) {
        const token = match[1];
        const value = {uri, range: {start: point(match.index), end: point(match.index + token.length)}};
        if (token === 'transform') {
          const label = roles.shift();
          check(label, source);
          labels.push({label, value});
        } else (sites[token] ??= []).push(value);
      }
    }
  }
  positions(provider, files.referenceProvider);
  positions(caller, files.references);
  const select = (...names) => labels.filter(({label}) => names.includes(label)).map(({value}) => value);
  let id = 200;
  async function request(method, params) {
    send(method, params, ++id);
    const msg = await receive();
    check(msg.id === id && !msg.error, {method, params, msg});
    return msg.result;
  }
  function at({uri, range: {start}}) {
    return {textDocument: {uri}, position: start};
  }
  const refs = (site, includeDeclaration = true) => request('textDocument/references', {
    ...at(site), context: {includeDeclaration},
  });
  const definitions = site => request('textDocument/definition', at(site));
  const highlights = site => request('textDocument/documentHighlight', at(site));
  function expect(actual, wanted) {
    function locations(entries) {
      return (entries ?? []).map(({uri, range: {start, end}}) =>
        [uri, start.line, start.character, end.line, end.character].join(' ')).sort().join('\n');
    }
    check(locations(actual) === locations(wanted), {actual, wanted});
  }
  await open(provider, files.referenceProvider);
  const issues = await open(caller, files.references);
  check(issues.some(issue => issue.code === 'invalid-arity'), issues);
  const [decl] = select('definition');
  const global = select('global'), call = global.find(site => site.uri === caller && site.range.start.line === 2);
  const qualifier = {uri: caller, range: {start: {...call.range.start,
    character: call.range.start.character - 'p/'.length}}};
  expect(await refs(decl, false), global);
  expect(await refs(qualifier), [...global, decl]);
  expect(await definitions(call), [decl]);
  check((await request('textDocument/hover', at(call)))?.contents.value.includes('[x]'), call);
  check((await request('textDocument/signatureHelp', at(call)))?.signatures[0].label.includes('[x]'), call);
  const symbols = await request('workspace/symbol', {query: 'TRANSFORM'});
  expect(symbols.filter(x => x.name === 'transform').map(x => x.location), [decl]);
  expect((await highlights(call)).map(item => ({...item, uri: caller})), global.filter(site => site.uri === caller));
  for (const kind of ['local', 'outer', 'inner']) {
    const [binding] = select(kind + '-definition');
    const uses = select(kind);
    expect(await refs(binding, false), uses);
    expect(await refs(uses[0]), [binding, ...uses]);
    expect(await definitions(uses[0]), [binding]);
    const marks = await highlights(binding);
    expect(marks.map(item => ({...item, uri: caller})), [binding, ...uses]);
    check(marks.some(item => item.kind === 3 && item.range.start.character === binding.range.start.character),
      marks);
  }
  for (const ignored of select('skip')) expect(await refs(ignored), []);
  expect(await refs(sites.hidden[0], false), []);
  expect(await definitions(sites.hidden[1]), []);
  expect(await refs(sites.late[1]), sites.late.slice(1));
  expect(await definitions(sites.late[0]), []);
  expect(await refs(sites.value[0]), sites.value.slice(0, 2));
  expect(await refs(sites.value[3]), sites.value.slice(2));
  expect(await refs(sites.a[0]), sites.a);
  expect(await refs(sites.promised[0], false), [sites.promised[1]]);
  expect(await refs(sites.promised[1]), sites.promised);
  const flags = await highlights(sites.flag[0]);
  expect(flags.map(item => ({...item, uri: caller})), sites.flag);
  expect(flags.filter(item => item.kind === 3).map(item => ({...item, uri: caller})), sites.flag.slice(0, 3));
  const wildcard = 'file:///navigation/all.cljc';
  const allText = files.references.replace('navigation.caller', 'navigation.all')
    .replace(':refer [transform]', ':refer :all').replace('(transform 2)', '(transform)');
  const allUses = global.filter(site => site.uri === caller && site.range.start.line > 1)
    .map(site => ({...site, uri: wildcard}));
  const bare = allUses.filter(site => site.range.start.line === 2).at(-1);
  const allIssues = await open(wildcard, allText);
  check(allIssues.some(issue => issue.code === 'invalid-arity' &&
    issue.range.start.line === bare.range.start.line && issue.range.start.character >= bare.range.start.character - 1),
    allIssues);
  expect(await definitions(bare), [decl]);
  expect(await refs(decl, false), [...global, ...allUses]);
  const items = (await request('textDocument/completion', at(bare))).items;
  check(items.some(item => item.label === 'transform') && !items.some(item => item.label === 'hidden'), items);
  if (pull) {
    const other = 'file:///navigation/other.clj';
    await open(other, files.referenceProvider.replace('navigation.provider', 'navigation.other'));
    send('textDocument/didChange', {textDocument: {uri: wildcard, version: 2}, contentChanges: [{
      text: allText.replace(':refer :all]', ':refer :all] [navigation.other :refer :all]'),
    }]});
    expect(await definitions(bare), []);
    send('textDocument/didChange', {textDocument: {uri: other, version: 2}, contentChanges: [{
      text: files.referenceProvider.replace('navigation.provider', 'navigation.other').replaceAll('transform', 'unused'),
    }]});
    expect(await definitions(bare), [decl]);
    await close(other);
  }
  await close(wildcard);
  if (pull) {
    // Two connections to one guest own conflicting text at identical
    // URIs and version numbers. Switch back while both are still live.
    const selectClient = await connectAnother();
    await request('initialize', {capabilities: {general: {positionEncodings: [encoding]},
      textDocument: {diagnostic: {}}}});
    send('initialized', {});
    await open(provider, '\r\n' + files.referenceProvider);
    await open(caller, files.references);
    const moved = structuredClone(decl);
    moved.range.start.line++;
    moved.range.end.line++;
    expect(await definitions(call), [moved]);
    selectClient(true);
    expect(await definitions(call), [decl]);
    selectClient(false);
    expect(await refs(call), [...global.map(site => {
      if (site.uri !== provider) return site;
      const copy = structuredClone(site);
      copy.range.start.line++;
      copy.range.end.line++;
      return copy;
    }), moved]);
    await request('shutdown', {});
    send('exit', {});
    selectClient(true);
    send('textDocument/references', {...at(call), context: {includeDeclaration: 'yes'}}, ++id);
    check((await receive()).error?.code === -32602, 'invalid reference parameters');
    send('textDocument/references', {...at(call), context: {includeDeclaration: false}}, ++id);
    send('$/cancelRequest', {id});
    const cancelled = await receive();
    check(cancelled.id === id && cancelled.error?.code === -32800, cancelled);
    expect(await refs(call, false), global);
    const start = {line: 0, character: 0};
    send('textDocument/didChange', {textDocument: {uri: caller, version: 2},
      contentChanges: [{text: '\r\n', range: {start, end: start}}]});
    for (const site of global) if (site.uri === caller) {
      site.range.start.line++;
      site.range.end.line++;
    }
    expect(await refs(decl, false), global);
    const duplicate = 'file:///navigation/conflicting.clj';
    await open(duplicate, files.referenceProvider);
    expect(await definitions(call), []);
    const found = await request('workspace/symbol', {query: 'navigation.provider/transform'});
    expect(found.map(item => item.location), [decl, {...decl, uri: duplicate}]);
    await close(duplicate);
    expect(await definitions(call), [decl]);
    send('textDocument/didChange', {textDocument: {uri: provider, version: 2},
      contentChanges: [{text: files.referenceProvider + files.incomplete}]});
    expect(await definitions(call), []);
    send('textDocument/didChange', {textDocument: {uri: provider, version: 3},
      contentChanges: [{text: files.referenceProvider}]});
    expect(await refs(call, false), global);
  }
  await close(caller);
  await close(provider);
}
