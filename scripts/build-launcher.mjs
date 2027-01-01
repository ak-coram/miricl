// Each shell runs a small Node bootstrap. Keep stdin for the guest and decode
// individual files on demand, without writing executable files to disk.
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipImage} from './image-gzip.mjs';
import {editorAssets} from './editor-images.mjs';
import {rolldown} from 'rolldown';
import {isBuiltin} from 'node:module';
import {notices} from './prepare-js.mjs';
import {extractComponentCore, loadMiricl} from './miricl-loader.mjs';
import {bundle} from './build-adapter.mjs';

const libraryLoader = new URL('./launcher-image.lisp', import.meta.url);

export async function writeLauncher(directory, name, files, notice = '',
    imageFile = path.join(directory, name + '.wasm.gz')) {
  files = {...files, ...await mcpAssets(name, files.image),
    lintClient: await fs.readFile(new URL('./launcher-lint.lisp', import.meta.url)), npm: await npmWorker()};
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
  // The standalone download and npm package use the exact launcher snapshot.
  const image = gzipImage(files.image);
  const payload = Object.entries(files).map(([key, bytes]) =>
    `#@${key} ${(key === 'image' ? image : gzipImage(bytes)).toString('base64')}\n`).join('');
  const header = notice.trim().split(/\r?\n/).map(line => '# ' + line + '\n').join('');
  // sh runs a comment inside backticks. PowerShell escapes the first #,
  // then ignores the sh command inside a block comment. See
  // https://cspotcode.com/posts/polyglot-powershell-and-bash-script
  // Only consume a prefix. A script, saved program or -main can have
  // arguments of its own named --node-arg. Preserve each argument as a
  // separate word through exec, including spaces in Node option values.
  const wrapper = `#!/bin/sh
${header}echo \`# <#\` >/dev/null
code='${bootstrap}'
case "$1" in
  --node-arg|--node-arg=*) ;;
  *) exec "\${NODE:-node}" -e "$code" -- "$0" "$@" ;;
esac
# sh has no arrays. Move Node options to the end of the argument list,
# append the bootstrap, then rotate the remaining guest arguments past it.
remaining=$#
while [ "$remaining" -gt 0 ]; do
  case "$1" in
    --node-arg) shift; remaining=$((remaining - 1)); option=$1 ;;
    --node-arg=*) option=\${1#*=} ;;
    *) break ;;
  esac
  [ "$remaining" -gt 0 ] || option=
  case "$option" in
    --?*|-[!-]*) ;;
    *) echo 'Expected a Node flag after --node-arg.' >&2; exit 1 ;;
  esac
  shift
  remaining=$((remaining - 1))
  set -- "$@" "$option"
done
set -- "$@" -e "$code" -- "$0"
while [ "$remaining" -gt 0 ]; do
  set -- "$@" "$1"
  shift
  remaining=$((remaining - 1))
done
exec "\${NODE:-node}" "$@"
#> > $null
$ErrorActionPreference = 'Stop'
$node = if ($env:NODE) { $env:NODE } else { 'node' }
$code = '${bootstrap}'
$nodeArgs = @()
$i = 0
while ($i -lt $args.Count) {
  $arg = [string]$args[$i]
  if ($arg -ceq '--node-arg') { $i++; $option = [string]$args[$i] }
  elseif ($arg.StartsWith('--node-arg=')) { $option = $arg.Substring(11) }
  else { break }
  if (!$option.StartsWith('-') -or $option.Length -lt 2 -or $option -eq '--') {
    throw 'Expected a Node flag after --node-arg.'
  }
  $nodeArgs += $option
  $i++
}
$guestArgs = @()
if ($i -lt $args.Count) { $guestArgs = $args[$i..($args.Count - 1)] }
# pwsh -File scans even untaken branches for a reference to $input.
# Look it up only for a PowerShell pipeline. Otherwise let Node inherit
# stdin intact, including the first LSP frame or MCP request.
if ($MyInvocation.ExpectingInput) {
  $OutputEncoding = [System.Text.UTF8Encoding]::new($false)
  (Get-Variable -Name input -ValueOnly) | & $node @nodeArgs -e $code -- $PSCommandPath @guestArgs
} else {
  & $node @nodeArgs -e $code -- $PSCommandPath @guestArgs
}
exit $LASTEXITCODE
`;
  await fs.mkdir(directory, {recursive: true});
  await fs.writeFile(path.join(directory, name), wrapper + payload, {mode: 0o755});
  await fs.writeFile(imageFile, image);
}

// Load the controller only on --mcp. It reuses the terminal image and the
// existing development bridge. No host Lisp or checkout files are needed.
async function mcpAssets(name, image) {
  const cl = name === 'miricl';
  const read = file => fs.readFile(new URL(file, import.meta.url));
  const vm = await loadMiricl(image);
  const libraries = {};
  try {
    vm.mountFile('/mcp/protocol.lisp', await read('../mcp/protocol.lisp'));
    if (cl) vm.mountFile('/mcp/inspect.lisp', await read('../mcp/inspect.lisp'));
    await vm.evaluateAsync((await read('../mcp/build.lisp')).toString(), {source: '/mcp/build.lisp', eof: true});
    libraries.mcpProtocol = await vm.readFile('/mcp/protocol.wasm');
    if (cl) libraries.mcpInspect = await vm.readFile('/mcp/inspect.wasm');
  } finally { vm.close(); }
  // Only link the selected guest's session adapter into a launcher.
  const plugins = ['miriclj', 'miriel'].filter(guest => guest !== name).map(guest => ({
    name: 'exclude-' + guest,
    resolveId(id) { if (id === '../' + guest + '/kernel-repl.mjs') return '\0' + guest; },
    load(id) { if (id === '\0' + guest) return 'export const ' + guest + 'Kinds = {}'; },
  }));
  return {
    mcp: await bundle('../mcp/server.mjs', {node: true, plugins}),
    ...libraries,
    mcpVersion: await read('kernel-version.lisp'),
    mcpClient: await read('../mcp/browser-client.mjs'),
    mcpLoader: await read('../mcp/browser-loader.mjs'),
    mcpLanguage: cl ? 'export const guestOptions = () => ({})' : await read('../' + name + '/browser-mcp.mjs'),
    ...(cl ? {mcpNative: await read('kernel-native.lisp')} : {}),
    libraryLoader: await fs.readFile(libraryLoader),
  };
}

// Directory-based launchers already have the image beside their entry point.
export async function writeMcpAssets(directory, name, image, component) {
  const bridge = extractComponentCore(component, 'miricl.repl-bridge');
  const files = {language: name, bridge, ...await mcpAssets(name, image)};
  await fs.mkdir(directory, {recursive: true});
  for (const [key, bytes] of Object.entries(files))
    await fs.writeFile(path.join(directory, key), bytes);
}

// Load once without a host filesystem. Each terminal restores the definitions
// before installing its own working directory and optional editor servers.
export async function terminalImage(image, library, setup) {
  const vm = await loadMiricl(image);
  try {
    vm.mountFile('/launcher-library.wasm', library);
    await vm.evaluateAsync(await fs.readFile(libraryLoader, 'utf8'));
    if (typeof setup === 'function') await setup(vm);
    else if (setup) await vm.evaluateAsync(await fs.readFile(setup, 'utf8'), {eof: true});
    return vm.saveImage();
  } finally { vm.close(); }
}

if (import.meta.main) {
  const directory = process.argv[2] ?? '.';
  const read = name => fs.readFile(path.join(directory, name));
  await writeLauncher(process.argv[3] ?? 'build/launchers', 'miricl', {
    main: await read('miricl.js'),
    language: Buffer.from('miricl'),
    lint: Buffer.from(JSON.stringify({languageId: 'common-lisp', extensions: ['.lisp', '.lsp', '.cl', '.asd']})),
    command: await fs.readFile(new URL('./launcher-command.lisp', import.meta.url)),
    startup: await fs.readFile(new URL('./launcher-startup.lisp', import.meta.url)),
    image: await terminalImage(await read('miricl.wasm'), await read('miricl-asdf.wasm')),
    ...await editorAssets(directory, 'miricl'),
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
