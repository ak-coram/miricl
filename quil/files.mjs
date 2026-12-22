// Pin and transform only the guest copies of the dependencies.
import fs from 'node:fs/promises';
import path from 'node:path';
import {compatibilityFiles, patchCompatibility} from '../compatibility/ports.mjs';
import {portSource} from './ports.mjs';

export const root = path.resolve(import.meta.dirname, '..');
const read = file => fs.readFile(path.join(root, file));
const infinity = (await read('quil/infinity.lisp')).toString().trim();
const libraries = [
  'mcclim/deps/alexandria', 'vendor/asdf/ext/cl-ppcre',
  ...['babel','global-vars','yason','queues','trivial-gray-streams','flexi-streams',
    'trivial-features','bordeaux-threads','split-sequence'].map(n => 'lem/deps/' + n),
  ...['alexa','cl-algebraic-data-type','cl-grnm','cl-heap','cl-permutation','cl-yacc',
    'clos-encounters','ieee-floats','interface','lparallel','magicl','mt19937',
    'parse-float','policy-cond','salza2'].map(n => 'quil/deps/' + n),
  'vendor/qvm', 'vendor/quilc'
];
const adapted = text => Buffer.from(';;;; Adapted by miricl for the browser. See quil/files.mjs and quil/ports.mjs.\n' + text);
function replaceChecked(file, text, from, to) {
  if (text?.split(from).length !== 2) throw Error('Review browser port in ' + file + ' at ' + from);
  return text.replace(from, () => to);
}
function adapt(file, text) {
  function change(from, to) { text = replaceChecked(file, text, from, to); }
  switch (file) {
    case 'vendor/quilc/src/frontend-utilities.lisp':
      change('(error "double-float-positive-infinity not available.")', infinity);
      break;
    case 'quil/deps/policy-cond/policy-cond.asd':
      change('(:feature (:not (:or :sbcl', '(:feature (:not (:or :miricl :sbcl');
      change('(:file "policy-cond")', '(:file "miricl") (:file "policy-cond")');
      break;
    case 'quil/deps/policy-cond/policy-cond.lisp':
      change('(defun declaration-information', '#-miricl (defun declaration-information');
      break;
    case 'quil/deps/cl-permutation/src/package.lisp':
      change('(:local-nicknames\n   (#:pq #:priority-queue))', '');
      break;
    case 'quil/deps/magicl/magicl.asd':
      change('               #:static-vectors\n', '');
      break;
    case 'vendor/quilc/cl-quil.asd':
      // The frontend's Clifford table writer uses Babel. On native systems
      // it arrives transitively through the optional LAPACK backend and CFFI.
      change('               #:magicl/ext-lapack      ; for gate fusion', '               #:babel');
      break;
    case 'vendor/qvm/qvm.asd':
      change('(funcall compile)', '(cl-user::compile-qvm-file compile)');
      change(':defsystem-depends-on (#:cffi-grovel)', '');
      change('(:cffi-grovel-file "grovel-system-constants" :if-feature :unix)', '');
      change('(:cffi-grovel-file "grovel-shared-memory" :if-feature :unix)', '');
      change('#:magicl/ext-lapack', '');
      change('               #:cffi\n', '');
      change('(:version #:static-vectors "1.8.3")', '');
      change('(:file "allocator")', '(:file "allocator") (:file "octets")');
      break;
  }
  return portSource(file, text);
}
export async function quilFiles() {
  const files = new Map();
  async function visit(directory, guest, top) {
    for (const entry of await fs.readdir(path.join(root, directory), {withFileTypes: true})) {
      if (entry.name.startsWith('.')) continue;
      const source = directory + '/' + entry.name, target = guest + '/' + entry.name;
      if (entry.isDirectory()) {
        if (['app','apps','bench','benchmarking','tests','test','doc','docs','examples',
             'coverage-report','lib','docker','scripts','src-test','build','out','contrib'].includes(entry.name)) continue;
        if (top && directory.startsWith('vendor/q') && entry.name !== 'src') continue;
        await visit(source, target, false);
      } else if (entry.isFile() && /\.(?:asd|lisp|cl|sexp|txt|quil|licence|md)$/iu.test(source)) {
        if (entry.name === 'cl-permutation.asd') continue;
        const bytes = await read(source);
        if (!/\.(?:asd|lisp|cl)$/iu.test(entry.name)) files.set(target, bytes);
        else {
          const original = bytes.toString(), port = adapt(source, original);
          files.set(target, port === original ? bytes : adapted(port));
        }
      }
    }
  }
  for (const d of libraries) await visit(d, d.startsWith('vendor/q') ? '/' + d : '/deps/' + path.basename(d), true);
  await visit('vendor/asdf/ext/closer-closer-mop', '/deps/closer-mop', true);
  patchCompatibility((file, edits) => {
    let text = files.get(file)?.toString();
    for (const [from, to] of edits) text = replaceChecked(file, text, from, to);
    files.set(file, adapted(text));
  });
  for (const [source, target] of [
    ...compatibilityFiles.map(([name, guest]) => ['compatibility/' + name, guest]),
    ['mcclim/compatibility/garbage.lisp','/deps/garbage.lisp'],
    ...['cl-permutation','trivial-garbage']
      .map(name => ['quil/systems/' + name + '.asd','/deps/' + name + '.asd']),
    ['quil/policy.lisp','/deps/policy-cond/miricl.lisp'],
    ['quil/octets.lisp','/vendor/qvm/src/octets.lisp'],
    ['quil/bridge.lisp','/quil/bridge.lisp'],
    ['quil/quil.asd','/quil/quil.asd']
  ]) {
    if (files.has(target)) throw Error('Duplicate guest file: ' + target);
    files.set(target, await read(source));
  }
  return files;
}
