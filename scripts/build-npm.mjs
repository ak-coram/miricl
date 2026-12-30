// Package the same tested launchers that go on the website. npm supplies
// the shell wrappers, so store the gzip records directly without base64.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gunzipSync} from 'node:zlib';

const [version, directory = 'build/launchers'] = process.argv.slice(2);
if (!/^(?:0|[1-9]\d*)(?:\.(?:0|[1-9]\d*)){2}$/.test(version) ||
    !version.split('.').every(n => Number.isSafeInteger(Number(n))))
  throw Error('Expected a numeric major.minor.patch version.');

const repo = 'https://github.com/ak-coram/miricl';
for (const [name, description, required] of [
  ['miricl', 'Common Lisp for WebAssembly with ASDF, Quicklisp, Swank, Slynk, MCP and LSP',
    ['command', 'startup', 'mcpNative', 'mcpInspect']],
  ['miriclj', 'Clojure for WebAssembly with nREPL, MCP and LSP', ['command', 'startup', 'compiler']],
  ['miriel', 'Emacs Lisp for WebAssembly with an interactive REPL, MCP and LSP', ['project']],
]) {
  const cl = name === 'miricl';
  const launcher = await fs.readFile(path.join(directory, name), 'utf8');
  const lines = launcher.split(/\r?\n/);
  const notice = [];
  for (const line of lines.slice(1)) {
    if (!line.startsWith('# ')) break;
    notice.push(line.slice(2));
  }
  if (!notice.join('\n').trim()) throw Error(`Missing notices in ${name}.`);
  const files = new Map();
  for (const line of lines) {
    if (!line.startsWith('#@')) continue;
    const record = /^#@(\w+) ([A-Za-z0-9+/]+=*)$/.exec(line);
    if (!record || files.has(record[1])) throw Error(`Invalid asset record in ${name}.`);
    const [, key, data] = record;
    const bytes = Buffer.from(data, 'base64');
    const raw = gunzipSync(bytes);
    if (key === 'language' && raw.toString() !== name) throw Error(`Wrong language in ${name}.`);
    files.set(key, key === 'main' ? raw : bytes);
  }
  for (const key of ['main', 'language', 'image', 'bridge', 'npm',
                     'libraryLoader', 'editors', 'lint', 'lintClient', 'mcp', 'mcpProtocol', 'mcpVersion',
                     'mcpClient', 'mcpLoader', 'mcpLanguage', ...required])
    if (!files.has(key)) throw Error(`Missing ${key} in ${name}.`);
  const editors = JSON.parse(gunzipSync(files.get('editors')));
  for (const kind of cl ? ['swank', 'slynk', 'lsp'] : ['lsp'])
    if (!editors[kind]?.length || editors[kind].some(key => !files.has(key)))
      throw Error(`Missing ${kind} in ${name}.`);

  const out = path.join('build', 'npm', name);
  await fs.mkdir(path.join(out, 'assets'), {recursive: true});
  const write = (file, data) => fs.writeFile(path.join(out, file), data);
  const include = ['npm-bin.mjs', 'npm-run.mjs'];
  for (const file of include)
    await fs.copyFile(new URL(file, import.meta.url), path.join(out, file));
  for (const [key, bytes] of files) {
    const file = key === 'main' ? 'main.mjs' : `assets/${key}.gz`;
    await write(file, bytes);
    include.push(file);
  }
  await write('LICENSE', notice.join('\n') + '\n');
  await write('README.md', [
    '# ' + name, '', description + '.', '', 'Requires Node.js 26 or newer.', '',
    '```sh', 'npm install --global ' + name, name, '```', '',
    'Run `' + name + ' --help` for options. Use `' + name + ' --version` for the runtime Git revision.',
    '', '[Getting started](' + repo + '/blob/main/' + (cl ? '' : name + '/') + 'README.org)', '',
  ].join('\n'));
  await write('package.json', JSON.stringify({
    name, version, description, type: 'module', bin: {[name]: 'npm-bin.mjs'},
    engines: {node: '>=26'}, files: include, license: 'SEE LICENSE IN LICENSE',
    repository: {type: 'git', url: 'git+' + repo + '.git'},
    homepage: repo + (cl ? '#readme' : '/tree/main/' + name + '#readme'),
    bugs: {url: repo + '/issues'},
  }, null, 2) + '\n');
}
