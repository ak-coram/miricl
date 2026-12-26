// Port only build copies of the pinned parser. The analyzer and CLI have
// static JVM dependencies, so select the independent definitions by name.
import {execFileSync} from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {analysisSources} from './analysis.mjs';

const root = fileURLToPath(new URL('../../../', import.meta.url));
const upstream = path.join(root, 'vendor/clj-kondo');
const revision = 'd29df9a49a7594472ad7783a26263ab45d37337d'; // v2026.12.07
const parser = 'parser/clj_kondo/impl/rewrite_clj/';
const impl = 'src/clj_kondo/impl/';
const local = name => fs.readFileSync(new URL(name + '.clj', import.meta.url), 'utf8');

export function verifyKondo(files) {
  const git = (...args) => execFileSync('git', ['-C', upstream, ...args], {encoding: 'utf8'});
  if (git('rev-parse', 'HEAD').trim() !== revision)
    throw Error('Expected vendor/clj-kondo at ' + revision + '.');
  git('ls-files', '--error-unmatch', '--', ...files);
  git('diff', '--quiet', 'HEAD', '--', ...files);
}

// Include complete top-level forms. Fail closed if a boundary changes.
export function section(source, first, next) {
  function offset(marker) {
    const pos = source.indexOf('\n' + marker);
    if (pos < 0 || pos !== source.lastIndexOf('\n' + marker))
      throw Error('Review clj-kondo source boundary ' + marker);
    return pos + 1;
  }
  const start = offset(first), end = offset(next);
  if (start >= end) throw Error('Unexpected clj-kondo definition order at ' + first);
  return '\n' + source.slice(start, end).trimEnd() + '\n';
}

export function kondoSources(work) {
  const nodes = ['protocols', 'keyword', 'seq', 'token', 'forms', 'string', 'regex', 'quote',
    'fn', 'reader_macro'].map(name => 'node/' + name);
  const parsers = ['parser/utils', 'parser/string', 'reader', 'parser/token', 'parser/keyword',
    'parser/namespaced_map', 'parser/core', 'parser'];
  const files = [...nodes, ...parsers].map(name => parser + name + '.clj');
  const required = ['analyzer/common', 'analyzer/namespace', 'parser', 'findings', 'linters/keys', 'utils', 'config',
    'linters', 'analyzer', 'namespace'].map(name => impl + name + '.clj');
  verifyKondo([...files, ...required]);
  const copy = path.join(work, 'clj-kondo');
  for (const file of files) {
    fs.mkdirSync(path.dirname(path.join(copy, file)), {recursive: true});
    fs.copyFileSync(path.join(upstream, file), path.join(copy, file));
  }
  execFileSync('git', ['apply', '--whitespace=error-all',
    path.join(root, 'patches/clj-kondo/parser.patch')], {cwd: copy});

  const sources = new Map();
  const add = (file, text) => sources.set('/clj-kondo/' + file + '.clj', Buffer.from(text));
  const read = name => fs.readFileSync(path.join(upstream, impl + name + '.clj'), 'utf8');
  function addParser(name) {
    add(parser + name, fs.readFileSync(path.join(copy, parser + name + '.clj')));
  }

  add(impl + 'analyzer/common', read('analyzer/common'));
  nodes.forEach(addParser);
  add(parser + 'node', local('node'));
  add('cursor', local('cursor'));
  parsers.forEach(addParser);
  const utils = read('utils');
  add(impl + 'utils', local('utils')
    + section(utils, '(defn tag [', '(def map-node ')
    + section(utils, '(def condition-always-true-msg', '(defn linter-disabled?')
    + section(utils, '(defn location [', '(defn lint-unreachable-reader-conditional!')
    + section(utils, '(defn constant?', '(defn boolean-token?'));
  for (const name of ['parser', 'findings', 'linters/keys']) add(impl + name, read(name));
  add(impl + 'config', local('config')
    + section(read('config'), '(def default-config', '(defn expand-ignore'));
  const rules = read('linters');
  add(impl + 'linters', local('linters')
    + section(rules, '(defn- condition-value ', '#_(defn lint-cond-as-case!')
    + section(rules, '(defn lint-cond-even-number-of-forms!', '(defn expected-test-assertion?')
    + section(rules, '(defn lint-missing-else-branch', '(defn lint-if-nil-return')
    + section(rules, '(defn show-arities ', '(defn lint-single-operand-comparison'));
  add(impl + 'analyzer', local('analyzer')
    + section(read('analyzer'), '(defn arity-match? ', '(def inlined-vars'));
  add('lint', local('lint'));
  for (const [file, text] of analysisSources({read, section, local})) add(file, text);
  return sources;
}
