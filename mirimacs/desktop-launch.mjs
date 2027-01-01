// Choose the host before loading an editor VM. command-line.el still owns
// option validation, --chdir, and every user action.
import {execFile, spawn} from 'node:child_process';
import {once} from 'node:events';
import {constants, createWriteStream} from 'node:fs';
import {access, mkdir, mkdtemp, readFile, rename, rm, stat} from 'node:fs/promises';
import {homedir} from 'node:os';
import path from 'node:path';
import {promisify} from 'node:util';

const nonGraphical = new Set(['--help', '--version', '--batch', '--kill', '--script', '-x',
  '--no-window-system', '--mcp', '--daemon', '--client', '--lsp', '--stdio', '--clientProcessId']);

// Keep non-graphical invocations and malformed initial options on the
// regular launcher path, including Emacs-style option abbreviations.
export function desktopRequest(args, {options, operands}) {
  const remaining = [];
  let directory;
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (arg === '--') return {args: remaining.concat(args.slice(i)), directory};
    const equals = arg.startsWith('--') ? arg.indexOf('=') : -1;
    const key = equals < 0 ? arg : arg.slice(0, equals);
    let option = key;
    if (key.startsWith('--')) {
      const matches = options.filter(([name]) => name.startsWith(key));
      if (matches.length === 1) option = matches[0][0];
      else if (matches.length && !matches.some(([name]) => name === key)) return null;
    } else if (key.startsWith('-')) {
      option = options.find(([name, ...aliases]) => name === '-' + key || aliases.includes(key))?.[0] ?? key;
    }
    if (nonGraphical.has(option)) return null;
    if (operands.includes(option)) {
      const value = equals < 0 ? args[++i] : arg.slice(equals + 1);
      if (value === undefined) return null;
      if (option === '--profile-directory') {
        if (!value) return null;
        directory = value;
        continue;
      }
      if (equals < 0) remaining.push(arg, value);
      else remaining.push(arg);
    } else {
      if (equals >= 0 && options.some(([name]) => name === option)) return null;
      remaining.push(arg);
    }
  }
  return {args: remaining, directory};
}

// Never put the shared executable under a user-selected browser profile.
export function desktopPaths(directory, {platform = process.platform, env = process.env,
  home = homedir(), cwd = process.cwd()} = {}) {
  const {join, resolve, isAbsolute} = platform === 'win32' ? path.win32 : path.posix;
  const base = (variable, fallback) => env[variable] && isAbsolute(env[variable]) ?
    env[variable] : join(home, fallback);
  const mac = platform === 'darwin', win = platform === 'win32';
  const cache = join(win ? base('LOCALAPPDATA', 'AppData/Local') :
    mac ? join(home, 'Library/Caches') : base('XDG_CACHE_HOME', '.cache'), 'mirimacs');
  if (directory !== undefined) {
    const root = resolve(cwd, directory);
    return {cache, profile: {data: join(root, 'data'), config: join(root, 'config'),
      state: join(root, 'state'), cache: join(root, 'cache')}};
  }
  if (mac || win) {
    const root = join(mac ? join(home, 'Library/Application Support/mirimacs') : cache, 'Browser');
    return {cache, profile: {data: join(root, 'Data'), config: join(root, 'Config'),
      state: join(root, 'State'), cache: mac ? join(cache, 'Browser') : join(root, 'Cache')}};
  }
  return {cache, profile: {
    data: join(base('XDG_DATA_HOME', '.local/share'), 'mirimacs/browser'),
    config: join(base('XDG_CONFIG_HOME', '.config'), 'mirimacs/browser'),
    state: join(base('XDG_STATE_HOME', '.local/state'), 'mirimacs/browser'),
    cache: join(cache, 'browser'),
  }};
}

// Official normal builds from https://dl.nwjs.io/v0.123.0/SHASUMS256.txt
const version = '0.123.0';
const checksums = {
  'linux-arm64': '0504b0118ec788265bcfa14a2415c246f2fe53009a236e92f4ab26fe6f1d3acc',
  'linux-x64': '69e070ad3ce56116bef84146336b42440d0758f83370d3086634c18d628d2e3b',
  'osx-arm64': 'ef8cd1a198f3278bb51ed849b18cfdb494cdbf6dbce4976706eee66c5874128e',
  'osx-x64': '7be16a6a54f8b255ab0ccbefb594617bce7c9e1eb33839538853a77a363c2fbc',
  'win-arm64': '4d45be693586ff3d20f2453c8a49b7e8b4a8e082a563b705c5155848c9f2945c',
  'win-ia32': '6501c518053b17b494d387d156a32c3fa3b52ed715a50d4b8f1eadebc50e375a',
  'win-x64': 'b477834f887bb7797f5595ca98a90e051f61442d57599db61f87ef2d9d17b177',
};

function release() {
  const os = {linux: 'linux', darwin: 'osx', win32: 'win'}[process.platform];
  const target = os + '-' + process.arch;
  if (!checksums[target]) throw Error('No NW.js build for ' + process.platform + '-' + process.arch);
  const name = 'nwjs-v' + version + '-' + target;
  const executable = os === 'win' ? 'nw.exe' : os === 'osx' ? 'nwjs.app/Contents/MacOS/nwjs' : 'nw';
  const archive = name + (os === 'linux' ? '.tar.gz' : '.zip');
  return {name, executable, checksum: checksums[target], url: 'https://dl.nwjs.io/v' + version + '/' + archive};
}

async function download(archive, {name, checksum, url}) {
  const {createHash} = await import('node:crypto');
  const {setGlobalProxyFromEnv} = await import('node:http');
  const {pipeline} = await import('node:stream/promises');
  let restore;
  if (url.startsWith('https:')) {
    console.error('Downloading ' + name + ' for the first graphical launch.');
    restore = setGlobalProxyFromEnv();
  }
  try {
    const response = await fetch(url);
    if (!response.ok || !response.body) {
      await response.body?.cancel();
      throw Error('Unable to download ' + name + ' (HTTP ' + response.status + ')');
    }
    const hash = createHash('sha256');
    await pipeline(response.body, async function* (chunks) {
      for await (const chunk of chunks) {
        hash.update(chunk);
        yield chunk;
      }
    }, createWriteStream(archive, {flags: 'wx'}));
    if (hash.digest('hex') !== checksum) throw Error('NW.js checksum mismatch for ' + name);
  } finally {
    restore?.();
  }
}

async function checkExecutable(file) {
  if (!(await stat(file)).isFile()) throw Error('Expected a file at ' + file);
  await access(file, constants.X_OK);
}

export async function desktopRuntime(cache, spec = release()) {
  const {name, executable} = spec;
  const folder = path.join(cache, name);
  const binary = path.join(folder, executable);
  try {
    await checkExecutable(binary);
    return binary;
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
  await mkdir(cache, {recursive: true, mode: 0o700});
  const work = await mkdtemp(path.join(cache, '.nwjs-'));
  try {
    await download(path.join(work, 'archive'), spec);
    // macOS and Windows ship bsdtar with ZIP support. Linux releases
    // are compressed tarballs. Extract only a verified official archive.
    await promisify(execFile)('tar', ['-xf', 'archive'], {cwd: work, windowsHide: true});
    await checkExecutable(path.join(work, name, executable));
    try {
      await rename(path.join(work, name), folder);
    } catch (error) {
      // Another first launch can finish the same immutable install first.
      if (!['EEXIST', 'ENOTEMPTY', 'EPERM', 'EACCES'].includes(error.code)) throw error;
      await checkExecutable(binary);
    }
    return binary;
  } finally {
    await rm(work, {recursive: true, force: true});
  }
}

async function startDesktop(request) {
  const {profile, cache} = desktopPaths(request.directory);
  for (const dir of Object.values(profile)) {
    await mkdir(dir, {recursive: true, mode: 0o700});
    await access(dir, constants.W_OK | constants.X_OK);
  }
  const binary = await desktopRuntime(cache);
  const switches = ['--user-data-dir=' + profile.data, '--disk-cache-dir=' + profile.cache,
    path.join(import.meta.dirname, 'nw')];
  // NW.js consumes a subset of switches and may run .js arguments as
  // programs. Keep the editor's complete argv separate from Chromium.
  const launch = {args: request.args, cwd: process.cwd(), program: path.join(import.meta.dirname, 'node.mjs'), profile};
  const env = {...process.env, MIRIMACS_LAUNCH: JSON.stringify(launch)};
  if (process.platform !== 'win32') process.execve(binary, [binary, ...switches], env);
  const child = spawn(binary, switches, {stdio: 'ignore', detached: true, env});
  await once(child, 'spawn');
  child.unref();
  return true;
}

export async function launchDesktop(args) {
  if (args[0] === '-nw' || nonGraphical.has(args[0]) ||
      (process.platform === 'linux' && !process.env.DISPLAY && !process.env.WAYLAND_DISPLAY)) return false;
  const options = JSON.parse(await readFile(new URL('./desktop-options.json', import.meta.url), 'utf8'));
  const request = desktopRequest(args, options);
  if (!request) return false;
  if (process.execArgv.some(flag => flag !== '--'))
    throw Error('NW.js runs its own Node.js runtime. Remove --node-arg or use mirimacs -nw in a terminal.');
  try {
    return await startDesktop(request);
  } catch (error) {
    // Nothing has run inside the editor yet. A requested profile must
    // never silently fall back to a different host.
    const message = 'Cannot start mirimacs with NW.js. ' + error.message.replace(/[\x00-\x1f\x7f-\x9f]/gu, '?');
    if (request.directory !== undefined || !process.stdin.isTTY || !process.stdout.isTTY)
      throw Error(message + '\nUse mirimacs -nw in a terminal to skip NW.js.', {cause: error});
    console.error(message + '\nStarting in the terminal. Use mirimacs -nw to skip NW.js.');
    return false;
  }
}
