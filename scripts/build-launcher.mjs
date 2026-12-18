// Each shell runs a small Node bootstrap. Keep stdin for the guest and decode
// individual files on demand, without writing executable files to disk.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {rolldown} from 'rolldown';
import {isBuiltin} from 'node:module';
import {notices} from './prepare-js.mjs';
import {extractComponentCore, loadMiricl} from './miricl-loader.mjs';

export async function writeLauncher(directory, name, files, notice = '') {
  files = {...files, npm: await npmWorker()};
  // Single quotes delimit this argument in both shells. Backticks inside
  // avoid embedded double quotes in Windows PowerShell native arguments.
  const bootstrap = [
    'const lines = require(`node:fs`).readFileSync(process.argv[1], `ascii`).split(/\\r?\\n/);',
    'const asset = key => {',
    'const line = lines.find(s => s.startsWith(`#@${key} `));',
    'if (!line) throw Error(`Missing embedded file: ${key}`);',
    'return require(`node:zlib`).gunzipSync(Buffer.from(line.slice(key.length+3), `base64`));',
    '};',
    'import(`data:text/javascript;base64,${asset(`main`).toString(`base64`)}`)',
    '.then(m => m.runMiricl(asset)).catch(e => { console.error(e.message); process.exitCode = 1; });',
  ].join(' ');
  const payload = Object.entries(files).map(([key, bytes]) =>
    `#@${key} ${gzipSync(bytes, {level: 9}).toString('base64')}\n`).join('');
  const header = notice.trim().split(/\r?\n/).map(line => '# ' + line + '\n').join('');
  // sh runs a comment inside backticks. PowerShell escapes the first #,
  // then ignores the sh command inside a block comment. See
  // https://cspotcode.com/posts/polyglot-powershell-and-bash-script
  const wrapper = `#!/bin/sh
${header}echo \`# <#\` >/dev/null
exec "\${NODE:-node}" -e '${bootstrap}' -- "$0" "$@"
#> > $null
$ErrorActionPreference = 'Stop'
$node = if ($env:NODE) { $env:NODE } else { 'node' }
$code = '${bootstrap}'
if ($MyInvocation.ExpectingInput) {
  $input | & $node -e $code -- $PSCommandPath @args
} else {
  & $node -e $code -- $PSCommandPath @args
}
exit $LASTEXITCODE
`;
  await fs.mkdir(directory, {recursive: true});
  await fs.writeFile(path.join(directory, name), wrapper + payload, {mode: 0o755});
}

// Load once without a host filesystem. Each terminal restores the definitions
// before installing its own working directory and optional editor servers.
export async function terminalImage(image, library) {
  const vm = await loadMiricl(image);
  try {
    vm.mountFile('/launcher-library.wasm', library);
    await vm.evaluateAsync(await fs.readFile(new URL('./launcher-image.lisp', import.meta.url), 'utf8'));
    return vm.saveImage();
  } finally { vm.close(); }
}

if (import.meta.main) {
  const directory = process.argv[2] ?? '.';
  const read = name => fs.readFile(path.join(directory, name));
  await writeLauncher(process.argv[3] ?? 'build/launchers', 'miricl', {
    main: await read('miricl.js'),
    language: Buffer.from('miricl'),
    command: await fs.readFile(new URL('./launcher-command.lisp', import.meta.url)),
    startup: await fs.readFile(new URL('./launcher-startup.lisp', import.meta.url)),
    image: await terminalImage(await read('miricl.wasm'), await read('miricl-asdf.wasm')),
    swank: await read('miricl-swank.wasm'),
    slynk: await read('miricl-slynk.wasm'),
    bridge: extractComponentCore(await read('miricl-repl.wasm'), 'miricl.repl-bridge'),
  }, (await Promise.all(['editor/NOTICE', 'LICENSE'].map(file =>
    fs.readFile(new URL('../' + file, import.meta.url), 'utf8')))).join('\n\n'));
}

// Keep npm out of the default runtime and load it only on an explicit request.
// The worker runs as CommonJS so Arborist can use Node builtins directly.
export async function npmWorker() {
  const root = path.resolve(import.meta.dirname, '..');
  const build = await rolldown({input: path.join(root, 'scripts/npm-worker.mjs'), platform: 'node',
    // Optional integrations probed by debug and proxy-agent-negotiate.
    // Never resolve dependencies of the worker from the user's project.
    plugins: [{
      name: 'optional-npm-integrations',
      resolveId(id) { if (id === 'supports-color' || id === 'kerberos') return '\0' + id; },
      load(id) { if (id === '\0supports-color' || id === '\0kerberos') return 'throw Error("Unavailable optional npm integration")'; }
    }],
    onwarn(warning, next) {
      if (warning.code === 'UNRESOLVED_IMPORT') throw Error(warning.message);
      next(warning);
    }});
  try {
    const {output} = await build.generate({format: 'cjs', codeSplitting: false, minify: true});
    const [chunk] = output;
    if (output.length !== 1 || chunk.type !== 'chunk' ||
        [...chunk.imports, ...chunk.dynamicImports].some(id => !isBuiltin(id)))
      throw Error('Expected a standalone Node dependency worker.');
    return chunk.code + await notices(root, Object.keys(chunk.modules));
  } finally { await build.close(); }
}
