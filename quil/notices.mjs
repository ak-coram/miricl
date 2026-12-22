import {execFileSync} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';

const root = path.resolve(import.meta.dirname, '..');
const read = async file => (await fs.readFile(path.join(root, file), 'utf8')).replaceAll('\r\n', '\n').trimEnd();
const copyright = /^(?:;+ )?Copyright .+(?:\n;+ Copyright .+)*/mu;
const system = /^ +:(?:author|licen[cs]e) "[^"\n]+"\n +:(?:author|licen[cs]e) "[^"\n]+"/mu;
const bsd = /^;;; Copyright [\s\S]*?OF THE POSSIBILITY OF SUCH DAMAGE\./mu;

// Some systems carry their terms in source headers. Keep the extra credits
// there even when the distribution also includes a shared license file.
const documents = [
  ['miricl.asd', system],
  'LICENSE',
  ['vendor/qvm/qvm.asd', system],
  ['vendor/qvm/LICENSE.txt', copyright],
  ['vendor/quilc/cl-quil.asd', system],
  'vendor/quilc/LICENSE.txt',
  ['vendor/quilc/src/analysis/fusion.lisp', /^;;; The topological sort procedure[\s\S]*?OF THE POSSIBILITY OF SUCH DAMAGE\./mu],
  ['vendor/asdf/uiop/uiop.asd', system],
  ['vendor/asdf/header.lisp', /^;;; -- LICENSE START[\s\S]*?-- LICENSE END/mu],
  ['vendor/asdf/ext/cl-ppcre/charset.lisp', copyright],
  ['vendor/asdf/ext/cl-ppcre/packages.lisp', bsd],
  'vendor/asdf/ext/closer-closer-mop/LICENSE.md',
  'quil/deps/alexa/LICENSE.txt',
  ['quil/deps/cl-algebraic-data-type/defdata.lisp', copyright],
  ['quil/deps/cl-algebraic-data-type/utilities.lisp', copyright],
  'quil/deps/cl-algebraic-data-type/LICENSE.txt',
  'quil/deps/cl-grnm/LICENSE.txt',
  ['quil/deps/cl-heap/fibonacci-heap.lisp', /^;;; Copyright [\s\S]*?gnu\.org\/licenses\/>\./mu],
  'quil/deps/cl-heap/AUTHORS',
  'quil/deps/cl-heap/COPYING',
  ['quil/deps/cl-permutation/src/combinatorial-ranking.lisp', copyright],
  ['quil/deps/cl-permutation/src/permutation.lisp', copyright],
  'quil/deps/cl-permutation/LICENSE',
  'quil/deps/cl-yacc/COPYING',
  ['quil/deps/clos-encounters/clos-encounters.asd', system],
  ['quil/deps/ieee-floats/ieee-floats.lisp', copyright],
  'quil/deps/ieee-floats/LICENSE',
  'quil/deps/interface/LICENSE',
  ['quil/deps/lparallel/src/cons-queue.lisp', copyright],
  ['quil/deps/lparallel/src/slet.lisp', copyright],
  'quil/deps/lparallel/LICENSE',
  'quil/deps/magicl/LICENSE.txt',
  ['quil/deps/mt19937/mt19937.lisp', /^;;; Mersenne Twister[\s\S]*?1997, to appear\./mu],
  'quil/deps/mt19937/LICENSE',
  ['quil/deps/parse-float/parse-float.asd', system],
  'quil/deps/policy-cond/LICENSE.txt',
  ['quil/deps/salza2/stream.lisp', copyright],
  'quil/deps/salza2/LICENSE.txt',
  'mcclim/deps/alexandria/AUTHORS',
  'mcclim/deps/alexandria/LICENCE',
  'lem/deps/babel/COPYRIGHT',
  ['lem/deps/bordeaux-threads/apiv1/bordeaux-threads.lisp', copyright],
  'lem/deps/bordeaux-threads/CONTRIBUTORS',
  'lem/deps/bordeaux-threads/LICENSE',
  ['lem/deps/flexi-streams/koi8-r.lisp', copyright],
  ['lem/deps/flexi-streams/mac.lisp', copyright],
  ['lem/deps/flexi-streams/packages.lisp', bsd],
  ['lem/deps/global-vars/global-vars.lisp', /^;;; Copyright [\s\S]*?DEALINGS IN THE SOFTWARE\./mu],
  'lem/deps/queues/LICENSE',
  'lem/deps/split-sequence/LICENSE',
  'lem/deps/trivial-features/COPYRIGHT',
  'lem/deps/trivial-gray-streams/COPYING',
  'lem/deps/yason/LICENSE'
];

export async function notices() {
  const revision = execFileSync('git', ['rev-parse', 'HEAD'], {cwd: root, encoding: 'utf8'}).trim();
  const repository = 'https://github.com/ak-coram/miricl';
  const sections = [];
  const shared = new Set();
  // The QVM license preface covers extra server systems. Only its Apache
  // library is used here, with exactly the same license text as cl-quil.
  if (!(await read('vendor/qvm/LICENSE.txt')).includes(await read('vendor/quilc/LICENSE.txt')))
    throw Error('Review the upstream QVM and cl-quil licenses.');
  for (const entry of documents) {
    const [file, excerpt] = typeof entry === 'string' ? [entry] : entry;
    if (file.startsWith('lem/deps/')) shared.add(file.split('/').slice(0, 3).join('/'));
    const source = await read(file);
    const text = excerpt ? source.match(excerpt)?.[0].replace(/^;+ ?/gmu, '') : source;
    if (!text?.trim() || text.includes('\uFFFD')) throw Error('Review the license notice in ' + file);
    sections.push('=== ' + file + ' ===\n\n' + text);
  }
  const instructions = [
    'quil / miricl',
    '',
    'Source revision for the GitHub Pages build, or base revision for a local preview',
    repository + '/tree/' + revision,
    '',
    'Install the build prerequisites in README.org. To rebuild a local preview,',
    'keep the original working tree with its local changes. To reproduce the',
    'GitHub Pages release, start with a clean checkout of the published revision.',
    '',
    'git clone -c core.autocrlf=false ' + repository + '.git',
    'cd miricl',
    'git checkout --detach ' + revision,
    '',
    'From the project root, fetch the dependencies and build the site.',
    'git -c core.autocrlf=false submodule update --init -- vendor/qvm vendor/quilc vendor/asdf vendor/quicklisp-client quil/deps mcclim/deps/alexandria',
    'git -c core.autocrlf=false submodule update --init -- ' + [...shared].join(' '),
    'git -C vendor/asdf -c core.autocrlf=false submodule update --init -- ext/cl-ppcre ext/closer-closer-mop',
    'npm ci --ignore-scripts',
    'just build-asdf',
    'just build-quil',
    '',
    'The miricl runtime is licensed under the GNU LGPL version 3 or later.',
    'CL-HEAP is licensed under the GNU GPL version 3 or later.',
    'The QVM and cl-quil libraries share the Apache License 2.0 reproduced',
    'below. The build adapts copies of these libraries for WebAssembly.',
    'See quil/files.mjs and quil/ports.mjs for the changes.'
  ];
  return [instructions.join('\n'), ...sections].join('\n\n') + '\n';
}
