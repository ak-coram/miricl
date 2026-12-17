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
    await query('info', {sym: 'missing', ns: 'no.such.ns'}, 'no-info');
    await query('eldoc', {sym: 'missing'}, 'no-eldoc');
    const special = await query('eldoc', {sym:'if'});
    assert.equal(special.type, 'special-form');
    assert.deepEqual(special.eldoc, [['if', 'test', 'then', 'else?']]);
    await run('load-file', {file: code.definitions, 'file-path': 'invoice.clj'});
    await run('eval', {code: code.aliases});
    const sym = 'inv/charge';
    const info = await query('info', {sym});
    assert.equal(info.ns, ns);
    assert.equal(info.file, 'invoice.clj');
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
    assert.equal((await query('ns-path', {ns})).path, 'invoice.clj');
    assert.deepEqual((await query('ns-vars', {ns}))['ns-vars'], ['charge', 'twice', 'unpack']);
    await query('ns-vars-with-meta', {ns, 'var-query':42}, 'error');
    const privateQuery = {'private?':'t', 'include-meta-key':['private']};
    const entries = (await query('ns-vars-with-meta', {ns, 'var-query':privateQuery}))['ns-vars-with-meta'];
    assert.deepEqual(Object.keys(entries), ['secret']);
    assert.equal(entries.secret.private, 'true');
    assert.ok((await query('ns-list-vars-by-name', {name:'charge'}))['var-list'].includes(ns + '/charge'));
    const matches = await query('apropos', {query:'TOTAL', 'docs?':'t', 'search-ns':ns});
    assert.deepEqual(matches['apropos-matches'].map(m => m.name), [ns + '/charge']);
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
    await run('close');
  } finally {peer.close();}
}
