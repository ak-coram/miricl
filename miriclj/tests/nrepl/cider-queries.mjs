import assert from 'node:assert/strict';
import {readForms, connect} from './wire.mjs';

export async function ciderQueries(port) {
  const code = await readForms('cider-queries.clj');
  const peer = await connect(port);
  try {
    const session = (await peer.request({op: 'clone'}))[0]['new-session'];
    const run = async (op, options) => {
      const replies = await peer.request({op, session, ...options});
      assert.ok(!replies.some(r => r.status?.includes('eval-error')), JSON.stringify(replies));
      return replies.at(-1);
    };
    const query = async (op, options, status = 'done') => {
      const result = await run('cider/' + op, options);
      assert.ok(result.status.includes(status), JSON.stringify(result));
      if (status === 'done') assert.ok(!result.status.includes('error'), JSON.stringify(result));
      return result;
    };
    const ns = 'cider.invoice';
    const {versions, ops} = await run('describe');
    assert.ok(ops['cider/classpath']);
    assert.deepEqual((await query('classpath')).classpath, []);
    const version = (await peer.request({op: 'eval', session, code: code.version})).find(r => r.value);
    assert.equal(versions.clojure['version-string'], JSON.parse(version.value));
    assert.ok(!versions.java);
    await query('info', {sym: 'missing', ns: 'no.such.ns'}, 'no-info');
    await query('eldoc', {sym: 'missing'}, 'no-eldoc');
    const special = await query('eldoc', {sym:'if'});
    assert.equal(special.type, 'special-form');
    assert.deepEqual(special.eldoc, [['if', 'test', 'then', 'else?']]);
    // A client-supplied source location is useful for navigation but cannot
    // establish a classpath root, even if it matches the namespace exactly.
    const source = '/external/src/cider/invoice.clj';
    await run('load-file', {file: code.definitions, 'file-path': source});
    assert.deepEqual((await query('classpath')).classpath, []);
    const failed = await peer.request({op: 'eval', session, code: code['missing-referral']});
    assert.ok(failed.some(r => r.status?.includes('eval-error')), JSON.stringify(failed));
    await query('info', {sym: 'stale/charge'}, 'no-info');
    await run('eval', {code: code.aliases});
    const sym = 'inv/charge';
    const info = await query('info', {sym});
    assert.equal(info.ns, ns);
    assert.equal(info.file, source);
    assert.equal(info['arglists-str'], '[amount]\n[amount fee]');
    const hints = await query('eldoc', {sym});
    assert.deepEqual(hints.eldoc, [['amount'], ['amount', 'fee']]);
    assert.equal(hints.docstring, 'Return the total.');
    assert.deepEqual((await query('eldoc', {sym:'cider.invoice/unpack'})).eldoc, [['[x y]', '&', 'more']]);
    assert.equal((await query('eldoc', {ns, sym:'secret'})).type, 'variable');
    assert.equal((await query('eldoc', {ns, sym:'twice'})).type, 'macro');
    assert.deepEqual((await query('complete', {prefix:'inv/ch'})).completions.map(c => c.candidate), [sym]);
    const complete = async (prefix, context) =>
      (await query('complete', {prefix, context})).completions.map(c => c.candidate);
    assert.ok((await complete('js/Ma', '')).includes('js/Math'));
    assert.deepEqual(await complete('js/Math.ma', ''), ['js/Math.max']);
    assert.deepEqual(await complete('js/Math.MA', ''), []);
    assert.deepEqual(await complete('js/String.prototype.toUpper', ''), ['js/String.prototype.toUpperCase']);
    assert.deepEqual(await complete('.ma', code.method), ['.max']);
    assert.deepEqual(await complete('ma', code.long), ['max']);
    assert.deepEqual(await complete('ma', code.nested), ['max']);
    assert.deepEqual(await complete('.-pathn', code.property), ['.-pathname']);
    assert.deepEqual(await complete('.-camel', code.literal), ['.-camelCase']);
    assert.deepEqual(await complete('.incl', code.array), ['.includes']);
    assert.deepEqual(await complete('.toUpper', code.text), ['.toUpperCase']);
    assert.deepEqual(await complete('.cle', code.constructor), ['.clear']);
    assert.deepEqual(await complete('.ma', code.unknown), []);
    assert.deepEqual(await complete('.ma', code['shadowed-receiver']), []);
    assert.deepEqual(await complete('.ma', code['alternative-receiver']), ['.max']);
    const locals = async (name, prefix = '') => {
      const {completions} = await query('complete', {prefix, context: code[name]});
      return completions.filter(c => c.type === 'local').map(c => c.candidate);
    };
    for (const [name, expected] of [
      ['sequential', ['older']], ['patterns', ['named', 'hd', 'more', 'all', 'id', 'v', 'object']],
      ['alternative', ['outer-scope']], ['arities', ['right', 'rs']],
      ['mutually-recursive', ['left', 'right', 'y']], ['support', ['out', 'problem']],
      ['dynamic', ['map']], ['comprehension', ['row', 'total', 'col']],
      ['anonymous', ['outer']], ['shadowed-macro', ['let']], ['restart', ['amount', 'price']],
      ['effects', ['local', 'extra']], ['quoted', []]
    ]) assert.deepEqual(await locals(name), expected.sort(), name);
    assert.deepEqual(await locals('patterns', 'mo'), ['more']);
    const shadowed = await query('complete', {prefix: 'map', context: code.dynamic});
    assert.deepEqual(shadowed.completions.filter(c => c.candidate === 'map').map(c => c.type), ['local']);
    await query('info', {sym: 'map', context: code.dynamic}, 'no-info');
    await query('eldoc', {sym: 'map', context: code.dynamic}, 'no-eldoc');
    assert.equal((await query('info', {sym: 'map', context: code['var-only']})).ns, 'clojure.core');
    assert.ok((await complete('map', code.incomplete)).includes('map'));
    const plainLocals = await run('completions', {prefix: 'old', options: {context: code.sequential}});
    assert.ok(plainLocals.completions.some(c => c.candidate === 'older' && c.type === 'local'));
    assert.ok((await peer.request({op: 'eval', session, code: code.absent})).some(r => r.value === 'nil'));
    assert.equal((await query('info', {sym: 'js/Math.PI'}))['js-kind'], 'number');
    assert.equal((await query('eldoc', {sym: '.max', context: code.method})).type, 'function');
    const {info: member} = await run('lookup', {sym: '.-pathname', context: code.property});
    assert.equal(member.name, 'pathname');
    assert.equal(member['js-kind'], 'unknown');
    assert.deepEqual((await run('completions', {prefix: 'js/Math.ma'})).completions.map(c => c.candidate),
      ['js/Math.max']);
    await query('info', {sym: 'js/Math.nonexistent'}, 'no-info');
    const names = (await query('ns-list', {'exclude-regexps':['^cider.checkout', '^nrepl']}))['ns-list'];
    assert.ok(names.includes(ns) && !names.includes('cider.checkout') && !names.includes('nrepl.server'));
    assert.equal((await query('ns-path', {ns})).path, source);
    assert.deepEqual((await query('ns-vars', {ns}))['ns-vars'], ['charge', 'twice', 'unpack']);
    await query('ns-vars-with-meta', {ns, 'var-query':42}, 'error');
    const privateQuery = {'private?':'t', 'include-meta-key':['private']};
    const entries = (await query('ns-vars-with-meta', {ns, 'var-query':privateQuery}))['ns-vars-with-meta'];
    assert.deepEqual(Object.keys(entries), ['secret']);
    assert.equal(entries.secret.private, 'true');
    assert.ok((await query('ns-list-vars-by-name', {name:'charge'}))['var-list'].includes(ns + '/charge'));
    const matches = await query('apropos', {query:'TOTAL', 'docs?':'t', 'search-ns':ns});
    assert.deepEqual(matches['apropos-matches'].map(m => m.name), [ns + '/charge']);
    const scoped = await query('apropos', {query: '.*', exactly: [ns]});
    assert.ok(scoped['apropos-matches'].some(m => m.name === ns + '/charge'));
    assert.ok(scoped['apropos-matches'].every(m => m.name.startsWith(ns + '/')));
    await query('apropos', {query:'['}, 'apropos-regexp-error');
    assert.equal((await query('resolve-alias', {alias:'inv'})).candidates[0].ns, ns);
    assert.deepEqual((await query('resolve-alias', {alias:'pending'})).candidates,
      [{ns:'ledger.pending', source:'suggested'}]);
    const types = (await query('classify-symbols', {symbols:['inv/twice',sym]})).classification;
    assert.equal(types['inv/twice'], 'macro');
    assert.equal(types[sym], 'function');
    await query('macroexpand', {code:code.malformed}, 'macroexpand-error');
    const expansion = {code:code.expansion, 'display-namespaces':'tidy'};
    assert.equal((await query('macroexpand', {...expansion, expander:'macroexpand-1'})).expansion,
      '(+ (inv/twice 1) (inv/twice 1))');
    assert.equal((await query('macroexpand', {...expansion, expander:'macroexpand-all'})).expansion,
      '(+ (+ 1 1) (+ 1 1))');
    assert.equal((await query('macroexpand', {code:code.expansion, expander:'macroexpand'})).expansion,
      '(clojure.core/+ (inv/twice 1) (inv/twice 1))');
    assert.ok(ops['cider/resolve-missing']);
    await run('eval', {code: code.providers});
    const candidates = async (symbol, scope = 'cider.register') =>
      (await query('resolve-missing', {symbol, ns: scope})).candidates;
    const invoice = {name: ns, type: 'ns'}, payment = {name: 'cider.payment', type: 'ns'};
    // Other clients in the same guest can have their own charge Vars.
    const providers = async symbol => (await candidates(symbol)).filter(row =>
      row.name === ns || row.name === payment.name);
    assert.deepEqual(await providers('charge'), [invoice, payment]);
    assert.deepEqual(await providers(' money/charge '), [invoice, payment]);
    assert.deepEqual(await candidates(ns + '/charge'), [invoice]);
    assert.deepEqual(await candidates('twice', 'new.buffer'), [invoice]);
    for (const name of ['Receipt', '->Receipt']) assert.deepEqual(await candidates(name), [payment]);
    for (const name of ['inv/charge', 'inv/Receipt', 'js/charge', 'cider.invoice/Receipt', 'secret',
      'internal-price', 'unpaid', 'later', 'unpack', 'local-price', 'inc', 'if', 'nil', '/']) {
      assert.deepEqual(await candidates(name), [], name);
    }
    for (const symbol of ['', ' ', 'a/b/c', 'a/', 'a b', 'x]/charge', '#x', 42]) {
      const error = await query('resolve-missing', {symbol}, 'cider/resolve-missing-error');
      assert.ok(error.ex && error.status.includes('error'));
    }
    await query('undef', {ns: payment.name, sym: 'charge'});
    assert.deepEqual(await providers('charge'), [invoice]);
    assert.ok((await peer.request({op: 'eval', session, code: code.receipt})).some(r => r.value === 'true'));
    await run('close');
  } finally {peer.close();}
}
