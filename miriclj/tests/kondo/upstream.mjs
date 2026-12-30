// Run six whole upstream unit namespaces, then three text-only CLI tests.
// Test support is compiled into this fresh session only, never the library.
import {readFileSync} from 'node:fs';
import {openNodeSession} from '../../node.mjs';
import {verifyKondo, section} from '../../../editor/lsp/kondo/sources.mjs';

const impl = 'src/clj_kondo/impl/';
const tests = 'test/clj_kondo/';
const units = ['utils', 'config', 'parser', 'linters', 'macroexpand', 'types']
  .map(name => tests + 'impl/' + name + '_test.clj');
const extras = ['utils', 'config', 'linters', 'macroexpand', 'types', 'types/utils']
  .map(name => impl + name + '.clj');
const local = name => readFileSync(new URL(name + '.clj', import.meta.url), 'utf8');
const read = file => readFileSync(new URL('../../../vendor/clj-kondo/' + file, import.meta.url), 'utf8');

function support() {
  const [utils, config, linters, expand, types, typeUtils] = extras.map(read);
  const helpers = read(tests + 'test_utils.clj');
  return {
    double: local('double'),
    utils: local('utils') + section(utils, '(declare deep-merge)', '(defn constant?'),
    config: local('config') + section(config, '(defn expand-ignore', '(defn fq-sym->vec'),
    linters: local('linters') + section(linters, '(defn edit-distance\n', '(defn closed-maps-without-key')
      .replaceAll('(.length ', '(count ').replaceAll('(.charAt ', '(nth '),
    macroexpand: local('macroexpand') + section(expand, '(defn with-meta-of ', '(defn expand-do-template')
      .replace('Integer/parseInt', 'parse-long'),
    'types-utils': local('types-utils')
      + section(typeUtils, '(defn truthiness-tag', '(defn part-of')
      + section(typeUtils, '(defn strip-positions', '(defn not-empty-arity'),
    types: local('types')
      + section(types, '(def known-types', '(def built-in-specs')
      + section(types, '(def predicate->tag', '(defn tag-from-meta')
      + section(types, '(defn desugar-nilable', '(defn record-constraint!')
      + section(types, '(defn is-a?', '(defn intersect-all')
      + section(types, '(defn trim-trailing-nils', '(defn resolve-arity'),
    main: local('main')
      + section(helpers, '(defn normalize-filename ', '(defn regex? ')
      + section(helpers, '(defn submap?', '(defmacro assert-submap ')
      + section(read(tests + 'main_test.clj'), '(deftest map-duplicate-keys-test', '(deftest macroexpand-test'),
  };
}

const image = process.argv[2] ?? 'miriclj-lsp.wasm';
verifyKondo([...units, ...extras, tests + 'test_utils.clj', tests + 'main_test.clj']);
const session = await openNodeSession({site: process.env.MIRICLJ_TEST_SITE, onOutput: s => process.stdout.write(s)});
async function evaluate(file, text) {
  const result = await session.evaluate(text, {mode: 'native', file});
  if (result.output) process.stdout.write(result.output);
  if (result.aborted) throw Error('Aborted while loading ' + file);
  return result.value;
}
try {
  session.vm.mountFile('/lsp.wasm', readFileSync(image));
  await session.vm.evaluateAsync(readFileSync(new URL('load.lisp', import.meta.url), 'utf8'));
  for (const [name, text] of Object.entries(support())) await evaluate(name + '.clj', text);
  for (const file of units) await evaluate(file, read(file));
  if (await evaluate('run.clj', local('run')) !== ':passed') throw Error('Missing test result.');
} catch (error) {
  if (error.output) process.stderr.write(error.output);
  console.error(error.message, error.diagnostic?.primary ?? '');
  process.exitCode = 1;
} finally {
  session.close();
}
